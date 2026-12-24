# erlbutt: top speed and correctness fixes

This is a read-only review. I did not profile the code and did not run the test suites. Findings are ordered by expected impact.

# Top speed items

## 1. Message ingest is one synchronous chain with per-row commits
`ssb_feed:store/2` (`ssb_feed.erl:820-829`) runs inside the feed's `gen_server`. It calls `ingest_journal:append/2` and `view_manager:ingest/1` synchronously before it replies. `view_manager` calls every view's `view_entry/1` inline (`view_manager.erl:293-297`). Most views then do one `ssb_store:write/2` per message, and each write is its own `gen_server:call` and its own SQLite commit (`ssb_store.erl:138-170`). Examples: `silkpurse_by_type.erl:131`, `silkpurse_likes.erl:165`, `silkpurse_threads.erl:427`. `ssb_links:view_entry/1` opens a transaction per message and does two SQL calls per link (`ssb_links.erl:253-287`).

Effect: all feeds serialize through one `view_manager` process and one `ssb_store` writer, and pay one commit per row per view.

Fix:
- Batch view writes per message, or per small ingest batch, into one transaction (`ssb_store:transaction/1`).
- Make view delivery asynchronous with a bounded queue, so a feed reply does not wait for views.
- Batch or buffer journal appends.
- In `ssb_links`, load interned ids into a map per transaction instead of one `RETURNING` query per link.

## 2. Message encoding and hashing are on every hot path and are quadratic
- `message.erl:escape/2` builds a binary with `<<Acc/binary, ...>>` on every byte. A long post text is O(n²). Use an iolist accumulator and reverse once.
- `ssb_encoder1` calls `lists:member(pretty, Options)` on every node, and `string:copies` per node. Pass decoded flags instead.
- Every received message is pretty-encoded twice: once in `from_value/2` for the id (`message.erl:112`) and again in `validate/2` for the signature (`message.erl:262`). Encode once and reuse the bytes.
- `ssb_hash_bytes/1` converts to a codepoint list and rebuilds a binary byte by byte (`message.erl:315`). Add an ASCII fast path (hash the binary directly), because the low byte equals the byte for ASCII.
- `msg_format:max_length/1` calls `message:value_length/1`, which re-encodes the whole message, for every checked message (`msg_format.erl:114`).

## 3. EBT anti-entropy costs one `gen_server:call` per feed per connection
`ebt:full_clock/0` and `clock_for/1` (`ebt.erl:118-145`) call `ssb_feed:current_seq/1` for every feed in the replication set. Each connection sends this clock on a timer. On a pub with thousands of feeds, that is thousands of synchronous calls per connection per round.

Fix: keep `{FeedId, Seq}` in an ETS table, updated in `ssb_feed:store/2`, and read it with one `ets:select` or `tab2list`.

## 4. `feed_store` read paths do repeated full work
- `index_of/3` does `Entry ++ Acc` per record (`feed_store.erl:218-224`). That is O(n²). Use `[Entry|Acc]` and the existing `lists:reverse`.
- `find_in_archives/2` reads and decodes every segment's hint file from disk on each lookup (`feed_store.erl:268`). `extract/4` then gunzips the whole segment for one message. Cache the hints, for example in ETS. Stream-decompress or cache the decompressed segment.
- `archive_segments/1` runs `filelib:wildcard` on every call (`feed_store.erl:288`). It is called from `lowest_archived_seq/1`, which is on the serving path for every clock entry. Cache the sorted list per feed.
- `cursor_next/1` for the live log opens and closes the file for each record (`feed_store.erl:117`, `pread_record/2` at line 320). This runs for the ingest stream and for every view fold. Read a block (for example 64 KB) per cursor step.
- `ssb_feed:read_at/3` also opens and closes the feed log for each `fetch_msg` (`ssb_feed.erl:1096`).

## 5. Per-connection work blocks the connection's `rpc_processor`
`ssb_peer` calls `rpc_processor:process/3` synchronously for every frame (`ssb_peer.erl:977`). The EBT clock slice can hold the `rpc_processor` for up to one second (`?CLOCK_SLICE_MS`), and every other request or reply on that connection waits behind it. The code has already moved source streams to a pump. Moving EBT clock work out of the shared `rpc_processor` would remove the remaining head-of-line blocking.

# Top correctness issues

## 1. No maximum RPC frame size
`rpc_parse:body_size/1` reads an untrusted 32-bit body size (`rpc_parse.erl:37-55`). When the frame is incomplete, `ssb_peer` keeps the whole partial buffer in `rpc_rem_bytes` and appends until the claimed size arrives (`ssb_peer.erl:974-1030`). A peer can announce 4 GB and make the node buffer it.

Fix: set a maximum (messages are at most 8192 bytes, `blobs.add` frames are about 64 KB) and close the connection above it.

## 2. `boxstream:unbox/3` cannot complete a zero-length box
`AlreadyHaveBytes = LenInt > 0 andalso LenInt =< size(RestData)` (`boxstream.erl:90`). `box/3` can produce a data box with length 0 for empty input. `unbox` then returns `partial` forever, so `box_rem_bytes` grows without bound. Treat `LenInt =:= 0` as a complete empty body, or reject it.

## 3. `message:decode/2` trusts the envelope `key`
Validation covers only the `value` object. `message:decode/2` keeps the `key` field as the message id (`message.erl:125`). `archive_verify:walk/4` uses `message:decode(Bin, true)` on peer-supplied archive segments (`archive_verify.erl:72`), and uses that id in the chain check. `feed_store:write_hint/2` indexes records under that same id.

Fix: derive the id from the value hash, as `from_value/2` does, or reject when `Key =/= compute_id(...)`. Trusted stored envelopes can take a fast path if you keep that flag explicit.

## 4. A view crash silently drops the message from that view
`view_manager:deliver/2` catches any `view_entry/1` error and still advances the checkpoint (`view_manager.erl:616-625`). The message is then skipped forever for that view. A swallowed crash also hides the bug. Consider not advancing on error, or writing a dead-letter row.

Related structural risk: `ssb_feed:store/2` calls `view_manager:ingest/1` with `infinity` while it holds the feed's `gen_server`. Any view that calls back into the same feed and waits deadlocks (the comment in `silkpurse_threads.erl` describes this workaround). Moving view ingest out of the feed process removes the deadlock class.

## 5. Journal failure can leave feed state ahead of memory, then duplicate a sequence
`ingest_journal:append/2` only catches `exit:{noproc,_}` (`ingest_journal.erl:62-66`). If the journal crashes or times out, the exit propagates into `ssb_feed:store/2` after `write_msg/2` and `ets:insert` succeeded, but before `last_seq` is updated (`ssb_feed.erl:820-829`). In memory the tail is stale while the log already has the message. On the next message, a duplicate sequence can be written. Make journal failure non-fatal and logged, or recover `last_seq` from the log on failure.

## 6. Format validation is warn-only in releases
`config/default.vars:18` sets `{require_valid_format, false}`. A message with null content, a non-`sha256` hash, or more than 8192 bytes is stored and then served (`ssb_feed.erl:734-756`). Peers that enforce the rules will then reject the feed at that message. If the measurement period is over, set this to `true`.

## 7. Slot claim for open log handles is not atomic
`claim_log_slot/0` reads the counter and then adds (`ssb_feed.erl:940-948`). Two feed processes can both see `Count < Max` and both pass, so the open-fd cap can be exceeded under concurrent first writes. Use one atomic update and check the result.

## 8. Smaller items
- `message:is_swapped/1` calls `lists:nth(2, PropList)` with no length check (`message.erl:206`). A short proplist raises instead of failing cleanly. On EBT it is caught, but other callers should not rely on that.
- `msg_format:utf16_length/1` falls back to `byte_size` on invalid UTF-8 (`msg_format.erl:158`). A non-UTF-8 type with an allowed byte length passes `check/1`, and encoding that message later fails.
- `utils:check_id/1` does not check that the suffix is at the end, that the base64 is canonical, or that the key is 32 bytes (`utils.erl:224`). It is weaker than `msg_format:decode_sigil/4`.
- `ssb_peer` skips a leftover box when it is exactly 34 bytes (`size(NewBoxLeftOver) > 34`, `ssb_peer.erl:960`). A final 34-byte `BOX_END` is only handled if more data arrives.

I suggest starting with items 1, 3, and 5 in speed, and items 1, 2, and 3 in correctness. Add a small benchmark for ingest and one for clock building before changing the batching, so the gain is measured.
