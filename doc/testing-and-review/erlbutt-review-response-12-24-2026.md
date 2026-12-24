# Response to "erlbutt: top speed and correctness fixes"

Thanks for the review. We checked each finding against the code at
v0.4.1. Each item below uses the same number and heading as the review,
and gives one of these verdicts:

- **Fixed:** real, and fixed (not yet released).
- **Measure first:** real, but a larger change; we want numbers before
  and after.
- **By design:** accurate, but the behaviour is deliberate.
- **Not a bug:** the claim does not hold.
- **Not verified:** plausible; we have not checked it closely yet.

The items marked Fixed are done, with tests, and will be in the next
release; nothing else has been changed yet. File references are to
v0.4.1.

## Summary

| Item | Verdict |
|---|---|
| Speed 1: synchronous ingest, per-row commits | Real; batching did not help; checkpoint interval fixed (10-20%); view schemas next |
| Speed 2: encoding and hashing | Fixed: receive path 107 to 66 us a message; `escape/2` is not quadratic |
| Speed 3: one call per feed to build the EBT clock | Measured: not worth an ETS table yet; two smaller fixes made |
| Speed 4: `feed_store` read paths | Partly real; `index_of` is not quadratic |
| Speed 5: clock work blocks the `rpc_processor` | By design |
| Correctness 1: no maximum RPC frame size | Fixed |
| Correctness 2: zero-length box | Fixed, plus a related bug |
| Correctness 3: `decode/2` trusts the envelope `key` | Fixed |
| Correctness 4: a view crash skips the message | By design |
| Correctness 5: journal failure duplicates a sequence | Not a bug |
| Correctness 6: format validation is warn-only | By design |
| Correctness 7: log slot claim is not atomic | Fixed |
| Correctness 8: smaller items | All four fixed |

# Speed items

## 1. Message ingest is one synchronous chain with per-row commits

**Real, measured, and now the largest cost on the receive path.** We
wrote a benchmark for it, as the review suggested:
`bench/erlbutt_bench_SUITE.erl`, run with `make bench` (it is not part
of `make ct`). It stores messages through the real node, every view
registered, the way EBT does, and times each stage. It runs on a fixed
synthetic corpus, or on real messages with `BENCH_SAMPLE=<file>`.

On 30,153 real messages from a local store (laptop, microseconds per
message):

| stage | us/msg |
|---|---|
| decode, signature and format checks | 91 |
| store with views paused (log, journal, feed state) | 93 |
| views | 248 |
| total | ~430 |

Tracing `view_manager` while storing live puts 218 us of the 248 inside
the views' own `view_entry/1`, mostly waiting on single-row SQLite
writes through the one `ssb_store` writer, each its own commit. Three
views are 80% of it: `ssb_links` 89 us (a transaction and queries per
link), `silkpurse_by_type` 49 us, `silkpurse_threads` 35 us. That fits
the pub: at its 7-10x slower speed, about 3-4 ms a message.

Views also cost more live than rebuilt alone (218 us against 144 us in
total); we have not yet found why.

**One transaction per message across all views: tried, no gain.** We
made it (`view_manager` wrapping each message's fan-out in one store
transaction, a view's own transactions becoming savepoints) and measured
it: medians of three runs, 365 us against 330 us without. The time in
the views' writes moved into the one commit. Batching 100 messages per
commit saved about 10%, not enough for what it costs in complexity. So
we reverted it.

The cost is not the number of commits but the pages written: about 13
4 KB pages to the WAL per message, because the views' index entries are
keyed on random message ids and land on different pages. With SQLite's
default of a checkpoint (and its fsync) every 1000 WAL pages, that was a
checkpoint every ~75 messages. **Fixed in part:** `ssb_store` now
checkpoints every 10000 pages, which cut storing by 10-20% (medians of
three runs, 351 to 320 us and 333 to 261 us). Durability is unchanged;
the WAL grows to about 40 MB between checkpoints.

The rest is the views' own write volume, mostly `ssb_links`,
`silkpurse_by_type` and `silkpurse_threads`: a schema question (fewer
indexes, binary or interned ids instead of 52-character text keys) more
than a batching one. Asynchronous delivery would hide the cost from the
feed process without reducing it, and gives up "views are current when
the store returns"; we have not done it. The benchmark now reports pages
written per message, which is steadier than time for this work.

## 2. Message encoding and hashing are on every hot path and are quadratic

**Partly real; the real parts are fixed.** Measured on 30,153 real
messages from a local store (21.7 MB), timed as EBT delivers them, the
receive path cost 99 us a message to decode and check the signature,
plus 40 us for `msg_format:check/1`. Of the 99 us:

| | us/msg |
|---|---|
| signature check (ed25519) | 45 |
| `ssb_hash_bytes/1` | 40 |
| pretty encode, done twice | 14 each |
| SHA-256 | 0.4 |
| JSON decode | 3 |

- **`escape/2` is quadratic: not a bug.** Appending to a binary
  accumulator in a tail-recursive loop (`<<Acc/binary, ...>>`) is
  optimized by the BEAM: the binary is extended in place, so the loop is
  linear. It is not visible in the numbers.
- **`ssb_hash_bytes/1` and an ASCII fast path: fixed, and the biggest
  win.** It turned every message into a codepoint list and back. For
  pure ASCII, which is 94% of the sample, the bytes are already the
  answer; it now checks for that first. 15 us down to 2.5 us on its own,
  and it is paid twice per message (the id and `value_length/1`). A
  binary comprehension over UTF-8 was no faster for non-ASCII, so that
  path is unchanged.
- **Each received message is encoded twice: fixed.** The signed form
  (without the signature) and the id form (with it) differ only by the
  last pair. `from_value/2` now encodes the signed form once for the
  check and makes the id form from it. The 235 go-ssb testdata ids, and
  all 30,153 ids in the sample, are byte-identical before and after.
- **`msg_format:max_length/1` re-encodes: still does.** Carrying the
  length with the message would mean a field in `#message{}`, which is
  part of the plugin API (a new field means a new API version and every
  plugin rebuilt). With the fast path it costs about 12 us, so not
  worth that.
- **`lists:member(pretty, Options)` per node: plausible,** and minor;
  left alone.

| | before | after |
|---|---|---|
| decode with signature check | 99 us | 54 us |
| `msg_format:check/1` | 40 us | 12 us |
| decode + check | 107 us | 66 us |

What is left is mostly the signature check (45 us), which is the floor.

## 3. EBT anti-entropy costs one `gen_server:call` per feed per connection

**Measured. The ETS table is not worth it yet; two smaller fixes made
instead.** `ebt:full_clock/0` calls `ssb_feed:current_seq/1` for every
feed in the replication set, on every connection, every 30 seconds, and
the code that serves a peer's clock does it again. That is as described.

We measured it on the EarlButt pub (a Hetzner VPS), after following back
its followers to bring the replication set from 305 to 1046 feeds. The
benchmark is `scripts/bench_clock.erl`, read-only, pasted into the
node's shell:

| | median | range |
|---|---|---|
| one full clock, 1046 feeds | 21 ms | 16–30 ms |
| four clocks built at once | 28 ms | 25–33 ms |
| serving an up-to-date peer's clock | 35 ms | 29–45 ms |
| the `current_seq` calls in a full clock | 11 ms | 7–17 ms |
| `check_id` for every feed in a full clock | 6 ms | 5–8 ms |
| one feed's `current_seq` | 7 us (p99 47 us, max 125 us) | |

A clock every 30 s on each of four connections is well under 1% of one
core. An ETS table would remove about half of a 20 ms job, so we have
not built it. The numbers found two smaller problems:

- **`check_id/1` was a quarter of a clock build.** The stricter check
  from Correctness 8 decodes and re-encodes the base64 for every lookup,
  including for feeds that already have a process. A feed with a process
  was checked when it started, so `utils:find_or_create_feed_pid/1` now
  asks the registry first (`ssb_feed_sup:lookup/1`) and checks only on a
  miss.
- **A busy feed held up the clock.** Both calls had an `infinity`
  timeout, so a feed busy storing or archiving made every clock that
  reached it wait, on every connection. The comment on
  `clock_entry_for/2` said such a feed was skipped, but with `infinity`
  it never was. Both calls now wait at most 100 ms (`current_seq/2`).
  A feed that does not answer in time is left out of that clock and
  goes in the next one. The benchmark runs found no busy feeds, so this
  case is not in the numbers above.

After deploying both fixes, the same benchmark on the pub:

| | before | after |
|---|---|---|
| one full clock, 1046 feeds | 21 ms | 9 ms (6–17) |
| four clocks built at once | 28 ms | 20 ms (18–25) |
| serving an up-to-date peer's clock | 35 ms | 25 ms (13–32) |

Repeated runs on the VPS vary by a few milliseconds even when it is
quiet, so the drop in a full clock is somewhat more than the `check_id`
cost alone accounts for.

If the replication set grows by another order of magnitude, or the
busy-feed case shows up in practice, the ETS table is the next step.

## 4. `feed_store` read paths do repeated full work

**Partly real.**

- **`index_of/3` is quadratic: not a bug.** `Entry` is either `[]` or a
  one-element list, so `Entry ++ Acc` takes constant time.
- **`cursor_next/1` opens and closes the live log for each record: real,
  but deliberate.** The comment at `feed_store.erl:111` explains why:
  holding a handle per feed during folds that interleave many feeds
  exhausted file descriptors (`emfile`) and brought the node down.
  Reading a block (for example 64 KB) per open would keep that
  protection and make far fewer system calls. This matters mostly for
  view rebuilds and large folds.
- **Hint files re-read per lookup, `filelib:wildcard` per call: real.**
  Archives are rarely read today, so this is lower priority, but caching
  is reasonable once archive serving is busier.
- **`ssb_feed:read_at/3` opens the log per fetch: real,** with the same
  reasoning and the same block-read remedy as `cursor_next/1`.

## 5. Per-connection work blocks the connection's `rpc_processor`

**By design.** The one-second clock slice is the trade-off chosen in
v0.4.1. Before it, one large clock could hold the connection for longer
than the 45-second call timeout. A worst case of about one second of
waiting on a connection is acceptable for now.

# Correctness issues

## 1. No maximum RPC frame size

**Fixed.** Confirmed: `rpc_parse:body_size/1` trusted the 32-bit size,
and `ssb_peer` kept appending until that many bytes had arrived. A peer
could not make us hold more than it sent, but nothing limited it either.

`rpc_parse:parse/1` now refuses a header that announces a body over
8 MB, before buffering any of it, and `ssb_peer` closes the connection.
That is far above any real frame (messages are at most 8192 bytes, and
blobs travel in 64 KB chunks), and leaves room for an implementation
that sends a whole 5 MB blob in one frame, or a large one-shot JSON
reply. Your suggested 64 KB would have broken those cases; 8 MB is
still a firm limit per connection.

## 2. `boxstream:unbox/3` cannot complete a zero-length box

**Fixed.** Confirmed: `AlreadyHaveBytes = LenInt > 0 andalso ...` made a
box with length 0 partial forever, so the connection stopped making
progress and its buffer grew. Length 0 is now a complete empty body.

Looking at this function turned up a worse problem next to it. When a
box failed authentication, `shs:open_box/3` returned the literal
plaintext `<<"bad">>`. For a body, those three bytes went on into the
RPC parser as if the peer had sent them; for a header, the connection
crashed with a `badmatch`. `boxstream:unbox/3` now returns an error for
either, and `ssb_peer` closes the connection, as box-stream requires.

## 3. `message:decode/2` trusts the envelope `key`

**Fixed.** Confirmed: `archive_verify:walk/4` used each record's claimed
`key` in the chain check against the next message's signed `previous`,
and the same ids went into the hint index. The practical exposure was
narrow: an author-signed message with a false key, which in practice
needs the author to have forked their feed.

`walk/4` now derives each id from the signed value (`from_value/2`,
which also checks the signature) and refuses a record whose `key` says
otherwise. That costs one encode per message, only for archives
received from peers, which are rare.

## 4. A view crash silently drops the message from that view

**By design, though it could be improved.** The crash is logged at error
level with the stack trace (`view_manager.erl:616`), so it is not
silent. Not advancing the checkpoint would stall that view permanently
on one bad message, which is worse. A dead-letter table, so skipped
messages can be retried after a fix, would be a good addition.

The deadlock risk is real in principle, and is avoided in practice by
the rule that views never call back into a feed during ingest. Moving
view ingest out of the feed process belongs with Speed 1.

## 5. Journal failure can leave feed state ahead of memory, then duplicate a sequence

**Not a bug.** `ssb_feed:store/2` does not run inside a `catch`. If
`ingest_journal:append/2` exits, the feed process exits with it, and the
whole in-memory state is lost, not just `last_seq`. When the supervisor
restarts the feed, it recovers `last_seq` from the log, so memory cannot
stay behind the log and a sequence cannot be written twice.

## 6. Format validation is warn-only in releases

**By design.** `require_valid_format` started as warn-only on purpose:
failures are logged and counted (`invalidFormat` in `admin.status` and
`sbutt health`). It will be switched on once that count has stayed at
zero long enough.

## 7. Slot claim for open log handles is not atomic

**Fixed.** Two feeds opening their logs at the same moment could both
pass the check, so the soft limit could be exceeded by a few. The count
is now an `atomics` value: `claim_log_slot/0` adds first with
`atomics:add_get/3`, checks the result, and gives the slot back if that
went over.

## 8. Smaller items

- **`message:is_swapped/1` and `lists:nth/2`: fixed.** A value with
  fewer than two fields raised. It now pattern-matches and returns
  `false`.
- **The 34-byte leftover in `ssb_peer`: fixed.** `> 34` is now `>= 34`,
  so a trailing 34-byte box (the end-of-stream box, or an empty body) is
  processed without waiting for more data. In practice the peer closed
  the connection next, so the effect was small.
- **`msg_format:utf16_length/1` on invalid UTF-8: fixed.** It fell
  back to the byte count, so a non-UTF-8 type of allowed length passed.
  It now returns `error`, and `check/1` reports "content type is not
  valid UTF-8". (Under `require_valid_format = false` this is logged and
  counted, like the other format rules.)
- **`utils:check_id/1` weaker than `msg_format:decode_sigil/4`: fixed,
  and it mattered more than it looked.** `check_id/1` guards
  `find_or_create_feed_pid/1`, so a peer could start feed processes and
  directories for ids with trailing junk or a short key. A
  non-canonical spelling of a real key (missing padding, say) also
  passed, and became a second feed process over the same directory.
  `check_id/1` now calls `decode_sigil/4`: `@`, canonical base64 of
  exactly 32 bytes, `.ed25519`, nothing after.

# Next steps

1. Done: Correctness 1, 2, 3, 7 and all of 8, each with tests (eunit
   and the CT suites pass).
2. Done: Speed 3 measured on the pub; the registry-first `check_id` and
   the clock timeout instead of an ETS table.
3. Done: Speed 2, the ASCII fast path and one encode per received
   message.
4. Speed 1: measured (`make bench`). Per-message transactions tried
   and reverted; the WAL checkpoint interval raised. Next, the write
   volume of `ssb_links`, `silkpurse_by_type` and `silkpurse_threads`.
5. Speed 4: deferred. The archive items wait until archives are read
   in earnest. The live-log block read in `cursor_next/1` and
   `read_at/3` does not depend on archives (it is about half of the
   ~40 us a message `make bench` shows for reading the store back, paid
   on every view rebuild and every catch-up served); it is the part to
   do first when this comes back.
