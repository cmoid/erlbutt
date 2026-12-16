# BushBaby in erlbutt

*How erlbutt could join BushBaby networks, the Bamboo-based protocol of
[baby_ex](https://github.com/mwmiller/baby_ex) and
[baobab_ex](https://github.com/mwmiller/baobab_ex), as a protocol
separate from SSB, with its own storage. Bamboo itself goes into a
standalone library, `bamboo_log`, in its own repository, which knows
nothing about BushBaby or SSB; its design is
[bamboo-log.md](bamboo-log.md). This note is the plan for using it in
erlbutt.*

Status: proposal, December 2026. Nothing is built. Everything about
BushBaby here comes from reading `Bushbaby.md`, the baby_ex README and
`lib/baby/{protocol,connection}.ex`, and the baobab_ex README and
`lib/baobab/{entry,persistence,identity}.ex`, in December 2026. Items
marked **verify** were inferred, not read.

---

## 1. What BushBaby is

BushBaby is a replication protocol for Bamboo logs. baobab_ex is its
Bamboo implementation and store; baby_ex is the network node. Both are
Elixir. The spec, `Bushbaby.md`, describes the reference implementation
and calls itself "descriptive and not normative" and "under heavy
development and subject to breaking changes". It has no version field.

| | SSB (erlbutt today) | BushBaby |
|---|---|---|
| Transport | TCP | TCP |
| Handshake | SHS | its own: HELLO, then AUTH |
| Network separation | the network ID, as the SHS capability | the *clump* ID, a string, mixed into HELLO and AUTH |
| After the handshake | box-stream | a NaCl secretbox per message, random 24-byte nonce, replay set |
| Framing | muxrpc | STLV (type, length, value) |
| Encoding | JSON | CBOR inside the boxes |
| Replication | EBT, request/response streams | HAVE / WANT / BAMBOO, no request/response |
| Feeds | classic JSON messages | Bamboo entries |
| Storage | erlbutt's store | DETS under `spool_dir/<clump_id>/` |
| Discovery | conn_db, peer dialer, rooms | fixed peers, mDNS (`_bushbaby._tcp`, clump in the TXT record) |

### 1.1 Handshake

Each node has a long-term Ed25519 identity, and makes an ephemeral
Curve25519 pair per connection.

1. **HELLO** (type 1), plain, 96 bytes:
   `our_pk(32) ‖ our_epk(32) ‖ mac(32)`, with
   `mac = Kcl.auth(epk, clump_id)`. A node with a different clump ID
   fails this check and is dropped.
2. **AUTH** (type 2), in a nonce box. Each side derives
   - `send_key = BLAKE2b-256(X25519(our_esk, curve(their_pk)))`
   - `recv_key = BLAKE2b-256(X25519(curve(our_sk), their_epk))`

   and sends an Ed25519 signature over `clump_id ‖ recv_key`. The peer
   checks it over `clump_id ‖ its send_key`. The two derivations meet in
   the middle, so one side's send key is the other's receive key.

After AUTH the connection is in the *replicate* state.

### 1.2 Replication

Every message after HELLO is `nonce(24) ‖ secretbox(cbor, nonce,
send_key)`, wrapped in STLV with its type. A nonce seen twice on a
connection is a replay and is rejected.

| Type | Name | CBOR body |
|---|---|---|
| 5 | HAVE | `[[author_b62, log_id, max_seq], ...]` |
| 6 | WANT | arrays of 1–4: `[author]`, `[author, log_id]`, `[author, log_id, n]` (the certificate pool of n), `[author, log_id, from, to]` |
| 8 | BAMBOO | `[entry_bytes ‖ payload, ...]` |

Types 3, 4 and 7 are unused. Flow: after AUTH each side sends HAVE. A
node that has none of a log asks for the certificate pool of the
newest entry. A node that has part of it asks for the range above what
it has, then any gaps. It answers WANTs with BAMBOO batches (ranges of
20 or more are split in two), and passes each received entry to its
verifier. Sends are paced by an outbox timer (about 75 ms, a random
prime per connection). Authors are base62 strings (43 characters).

### 1.3 Entries and storage

baobab entries follow the Bamboo spec field for field, including both
link omission rules. Payloads are raw bytes. Over the wire, an entry is
always sent whole, with its payload.

Storage is DETS, one directory per clump: `spool_dir/<clump_id>/*.dets`,
content keyed by `{author_b62, log_id, seq}`. Identities are named, and
kept unencrypted in `spool_dir/identity.dets` (shared by all clumps) as
32-byte seeds.

---

## 2. Why the network ID support doesn't help

erlbutt's multiple network IDs are SHS capabilities: a per-peer cache
of which cap a peer accepted, a config list, and SHS retry with
backoff. BushBaby has no SHS, so none of that applies. The clump plays
the same role as a network ID, keeping networks apart, but it isn't
secret: the HELLO MAC is keyed with a public value, so anyone who knows
the clump string can pass HELLO. It filters who is in a network; it
doesn't control access. Authentication comes from the AUTH signature.

What carries over is everything around the handshake:

- ranch listeners (erlbutt is on ranch 2.1.0);
- the dialer's patterns: duplicate-connection guard, per-peer backoff
  (`peer_dial_try`), connection caps;
- the data dir layout (`ssb_paths`), with a subdirectory per protocol
  and per clump;
- `ssb_crypto`, which has nearly every primitive BushBaby needs (§7).

So BushBaby is a second protocol inside erlbutt, separate from SSB, on
its own port, with its own store. It is not another network ID.

---

## 3. Options

**A. Embed baby_ex and baobab_ex.** They run on the BEAM, so rebar3 can
pull them in with `rebar_mix`, and a `spool_dir` under erlbutt's data
dir gives separate storage for free. Fastest, and compatible by
construction. Costs:

- Elixir in the build and the release.
- Dependency conflicts: both use ranch, and the versions must agree.
  Kcl, Blake2, CBOR and STLV come in with their own trees.
- The Bamboo implementation isn't ours. DETS is opened and closed on
  every action, and identity seeds are kept unencrypted.

**B. Implement it in Erlang**: Bamboo as a standalone library
(`bamboo_log`, §4), BushBaby as an app in erlbutt on top of it (§5).
More work, but one Bamboo implementation, in Erlang, reusable outside
erlbutt.

**Decision proposed: B, with baby_ex as the test oracle.** A real
baby_ex node in the test suite (§9) is better interop evidence than
test vectors alone, and it is a live implementation, not a set of
files.

---

## 4. `bamboo_log`: the standalone library

Designed in [bamboo-log.md](bamboo-log.md). Its own repository
(`github.com/cmoid/bamboo_log`, checked out at `~/code/bamboo_log`),
used by erlbutt as a git dependency pinned to a tag, as `ssb_crypto`
is. The Bamboo spec is stable and BushBaby isn't, which is what makes
it safe to extract the library from the start: its API follows the
spec, and the churn stays in erlbutt.

The rule: **`bamboo_log` knows Bamboo and nothing else.** No BushBaby,
no SSB, no transport, no processes, no persistence; only OTP's
`crypto`. What BushBaby needs beyond Bamboo stays in erlbutt:

| Not in `bamboo_log` | Where it goes |
|---|---|
| BLAKE2b-256 for the handshake | `ssb_crypto` (§7) |
| WANT forms, range splitting, pacing | `bushbaby` (§5) |
| Base62 author strings | `bushbaby_b62` |
| CBOR | `bushbaby_cbor` (§5.3) |
| The SQLite store | `bushbaby_store`, implementing `bamboo_log_store` (§6) |
| Expiring pending entries | `bushbaby_store`, using `bamboo_log`'s `pending/3` |
| Keys on disk | `bushbaby_clump` (§6.1) |
| Payload withdrawal | an application convention, deferred (Appendix A) |

erlbutt calls `bamboo_log` with `{verify, fun ssb_crypto:sign_verify_detached/3}`,
the libsodium-strict check (bamboo-log.md §9), until the question of
strictness is settled with dtBy (§11).

The library's test vectors come from baobab_ex and bamboo-rs
(bamboo-log.md §11). baobab_ex is BushBaby's Bamboo implementation, so
those vectors are the first interop check for this plan too.

---

## 5. `bushbaby`: the protocol in erlbutt

```
erlbutt
  apps/bushbaby ──► bamboo_log   (git dep, own repo)
       │
       ├────────► ssb_crypto     (git dep: X25519, secretbox, BLAKE2b-256)
       ├────────► esqlite        (the store)
       └────────► ranch
  apps/ssb        (unchanged; nothing shared with bushbaby)
```

`bushbaby` doesn't depend on `ssb`, and nothing depends on `bushbaby`.
SSB and BushBaby share a BEAM and nothing else.

| Module | Job | Processes |
|---|---|---|
| `bushbaby_stlv` | STLV encode/decode | pure |
| `bushbaby_b62` | base62 for authors | pure |
| `bushbaby_cbor` | CBOR for the wire (§5.3) | pure |
| `bushbaby_hs` | HELLO and AUTH: build, check, key derivation | pure |
| `bushbaby_box` | nonce box seal/open | pure |
| `bushbaby_msg` | HAVE / WANT / BAMBOO bodies | pure |
| `bushbaby_store` | the SQLite store, implementing `bamboo_log_store` (§6) | one per clump |
| `bushbaby_conn` | one connection: `gen_statem` with states `hello`, `auth`, `replicate`; ranch protocol for inbound | one per connection |
| `bushbaby_clump` | one clump: listener, identity, peers, dialer | one per clump |
| `bushbaby_sup` | a store and a `bushbaby_clump` per configured clump | supervisor |
| `bushbaby` | API: `clumps/0`, `status/1`, `publish/3`, `connect/3` | none |

Release: base list and devpkg, not prod. Off unless a clump is
configured.

### 5.1 Connection

`bushbaby_conn` is a `gen_statem`:

- `hello`: send our HELLO; on theirs, check the MAC, refuse our own key
  and blocked keys, derive `send_key`/`recv_key`, send AUTH.
- `auth`: open their AUTH, check the signature over
  `clump_id ‖ our send_key`. Then register the peer in the clump (the
  duplicate-connection guard, as `peer_registry` does) and send HAVE.
- `replicate`: HAVE → compute WANTs from the store; WANT → queue
  BAMBOO batches; BAMBOO → `bamboo_log:ingest/4` for each entry.
- An outbox timer drains one queued message per tick, as baby_ex does.
  The rate matters for interop with nodes that pace themselves, and it
  stops one connection from monopolising the store.
- A replay set of nonces per connection, cleared when the connection
  ends. Idle and handshake time limits, in ticks, as in the baby_ex
  README.

### 5.2 WANT forms and the store

| BushBaby WANT | Answered from |
|---|---|
| `[author]` | `bushbaby_store:logs/2`, then each log in full |
| `[author, log_id]` | `bushbaby_store:range/5`, 1 to max |
| `[author, log_id, n]` | `bamboo_log:cert_pool/1` for the seqnums, then the store |
| `[author, log_id, from, to]` | `range/5`, plus the pool entries that link it (`bamboo_log:link_path/2`) |

HAVE is answered from `bushbaby_store:have/1`: the highest verified
seqnum of each log.

Out-of-order verification (bamboo-log.md §5) is what BushBaby needs: a
node asks for the certificate pool first, then ranges, so entries
arrive newest and sparse first.

### 5.3 CBOR

CBOR has two jobs, and only one is BushBaby's:

- **Wire messages** (HAVE, WANT, BAMBOO bodies). `bushbaby_cbor`
  decodes whatever baby_ex's CBOR library produces: definite and
  indefinite lengths, any integer width, maps and arrays. It encodes
  in the shortest form.
- **Payloads**, if an application uses CBOR for content. A payload's
  hash is signed, so its encoding has to be deterministic: two encoders
  must give the same bytes for the same value. The profile would be
  RFC 8949 §4.2.1 Core Deterministic Encoding, restricted to integers,
  byte and text strings, arrays, maps with text keys sorted by encoded
  key, `true`, `false` and `null`; no floats, tags, indefinite lengths
  or duplicate keys; and a decoder that rejects anything outside it, so
  decode → encode is the identity. Whether this is needed depends on
  what BushBaby applications put in payloads (§11). Until that's known,
  payloads stay opaque bytes.

If a second user of CBOR appears, `bushbaby_cbor` becomes a library of
its own, as `bamboo_log` is.

---

## 6. Storage

Each clump has its own directory:

```
<data_dir>/bushbaby/<clump>/bamboo.sqlite
<data_dir>/bushbaby/<clump>/secret        identity (§6.1)
<data_dir>/bushbaby/<clump>/peers.cfg     fixed peers (optional)
```

`<clump>` is the clump ID, hex-encoded for the directory name, since a
clump ID is arbitrary bytes. Nothing goes into the classic store, the
views, `mess_auth` or `conn.json`.

`bushbaby_store` is one process per clump, started with that directory:

```erlang
bushbaby_store:start_link(#{dir => Dir, name => Name}) -> {ok, pid()}.
```

It implements `bamboo_log_store` (bamboo-log.md §7) for the
verification path, and adds the queries replication needs (`logs/2`,
`range/5`, `have/1`). Schema:

```sql
CREATE TABLE entry (
  author    BLOB    NOT NULL,
  log_id    INTEGER NOT NULL,
  seq       INTEGER NOT NULL,
  id        BLOB    NOT NULL UNIQUE,   -- YAMF hash of the entry
  bytes     BLOB    NOT NULL,          -- the encoded entry
  state     INTEGER NOT NULL,          -- 0 pending, 1 verified, 2 invalid
  back_seq  INTEGER,                   -- seq - 1, NULL at seq 1
  lip_seq   INTEGER,                   -- lipmaa(seq), NULL when omitted
  stored_at INTEGER NOT NULL,          -- for expiring pending entries
  PRIMARY KEY (author, log_id, seq)
);
CREATE INDEX entry_back ON entry (author, log_id, back_seq);
CREATE INDEX entry_lip  ON entry (author, log_id, lip_seq);
CREATE TABLE payload (                 -- per entry, not per hash
  author    BLOB    NOT NULL,
  log_id    INTEGER NOT NULL,
  seq       INTEGER NOT NULL,
  bytes     BLOB    NOT NULL,
  PRIMARY KEY (author, log_id, seq)
);
CREATE TABLE log (
  author    BLOB    NOT NULL,
  log_id    INTEGER NOT NULL,
  ended_at  INTEGER,
  fork_at   INTEGER,
  PRIMARY KEY (author, log_id)
);
```

The two indexes are what make `linking_to/4` cheap. Pending entries
older than an hour (configurable) are deleted by a timer in
`bushbaby_store`.

This breaks erlbutt's rule (persistence.md) that truth lives in flat
files and only derived state lives in SQLite. That's deliberate:
Bamboo entries arrive out of order and sparse, and an append-only file
per log would need its own index for that. For a first version, one
transactional file per clump is the cheaper choice. It is an open
question (§13), not a settled one.

If another erlbutt protocol ever needs Bamboo storage (the deferred
plumtree channel, an SSB testnet), the store moves out of `bushbaby`
into an app of its own. Not before.

### 6.1 Identity

One Ed25519 key per clump, in that clump's `secret` file, in the same
format as erlbutt's SSB `secret` (64-byte seed ‖ public key). baobab
stores the 32-byte seed. Importing or exporting a baobab identity is a
conversion, not a problem. Sharing the node's SSB key with a clump runs
into the "one node = one identity = one feed" decision. Separate keys
are the starting point.

---

## 7. Cryptography

| BushBaby uses | erlbutt has | Gap |
|---|---|---|
| Ed25519 sign/verify | `bamboo_log` (OTP crypto, bamboo-log.md §9); `ssb_crypto` for the handshake | none |
| Ed25519 → Curve25519, public and secret | `ssb_crypto:crypto_sign_ed25519_*_to_curve25519/1` | none |
| X25519 | `ssb_crypto:curve25519_scalarmult/2` | none |
| NaCl secretbox (XSalsa20-Poly1305) | `ssb_crypto:secretbox/3`, `secretbox_open/3` | none |
| `Kcl.auth` (HELLO MAC) | `ssb_crypto:auth/2`, HMAC-SHA-512-256, 32-byte key only | **verify** which argument is the key. If it is the clump ID (any length), use `crypto:mac(hmac, sha512, Key, Msg)` truncated to 32 bytes directly |
| BLAKE2b-256 (session keys) | none | **a pure-Erlang BLAKE2b with output length as a parameter**, in `ssb_crypto` next to `ssb_xsalsa20`, tested against the RFC 7693 vectors. Not the 64-byte BLAKE2b truncated: the length is a parameter of the hash, so the output differs. OTP's `crypto:hash(blake2b, _)` gives 64 bytes only |
| BLAKE2b-512 (YAMF) | `crypto:hash(blake2b, _)`, in `bamboo_log` | none |
| Randomness | `ssb_crypto:randombytes/1` | none |

BLAKE2b in `ssb_crypto` is a separate commit and a minor release of
`ssb_crypto`.

---

## 8. Discovery and dialing

- **Fixed peers** per clump, from config or `peers.cfg`:
  `{Host, Port, PubKey}`. The public key is optional in BushBaby; we
  store it when known, so a peer that comes back with another key is
  noticed and logged.
- **Dialing**: `bushbaby_clump` redials fixed peers with the backoff
  pattern from `peer_dialer` (`peer_dial_try`), and baby_ex's default
  period of about 17 minutes as the ceiling. It is a separate dialer,
  not the SSB one, because the two networks' peers have nothing in
  common.
- **mDNS** is later. OTP has no mDNS, and it only matters on a LAN.
  When it's wanted: advertise `_bushbaby._tcp` with the clump in the
  TXT record, browse every 60 s, dial peers in the same clump.
- **Listening**: one ranch listener per clump, port from config. No
  default port: the 8483 in the baby_ex README is an example. Choose
  with dtBy whether a conventional port is worth having.

---

## 9. Testing in erlbutt

`bamboo_log` is tested in its own repository (bamboo-log.md §11). In erlbutt:

**eunit**: STLV, base62, CBOR, the handshake (both sides in one
process, checking the two derivations meet), the box (seal/open, reject
a reused nonce), message bodies, and `bushbaby_store` against the same
ingest cases `bamboo_log` runs over its in-memory store.

**CT, `bushbaby_SUITE`, against a real baby_ex node**:

- Elixir is required, so the suite skips itself (`{skip, no_elixir}`)
  when `elixir` isn't on the path. `make test` stays green on machines
  without it. A `make ct-bushbaby` target runs it alone.
- The suite starts a baby_ex node with `mix run` in a temporary spool
  dir, with a fixed clump and port. It runs as an OS process, not a
  `peer` node, so the two implementations share nothing.

Cases:

- handshake both ways; a wrong clump is refused both ways;
- baby_ex publishes 100 entries, erlbutt replicates and verifies them
  all, and the reverse;
- a fresh erlbutt clump gets the certificate pool first, then the
  range, and ends with everything verified;
- two erlbutt nodes and one baby_ex node in a line: entries from one
  end reach the other through it;
- two erlbutt nodes alone, over BushBaby: the case the deferred
  plumtree cluster was meant to cover;
- the classic store is untouched: no new feeds, no messages, no
  `conn.json` entries;
- a bad signature, a wrong payload size, and a replayed nonce are all
  rejected.

---

## 10. Phases

0. **Talk to dtBy** (§11). Pin a commit of baby_ex/baobab_ex as the
   target, and agree on how breaking changes will be announced.
1. **`bamboo_log`**, in its own repository: the pure modules, the
   verification rules over `bamboo_log_mem`, baobab vectors. Tag
   v0.1.0.
2. **BLAKE2b in `ssb_crypto`**, with the RFC 7693 vectors. A
   `ssb_crypto` release.
3. **`bushbaby_store`** on SQLite, implementing `bamboo_log_store`, plus
   the replication queries. erlbutt takes `bamboo_log` as a dependency
   here.
4. **Handshake and framing**: `bushbaby_stlv`, `_b62`, `_cbor`, `_hs`,
   `_box`, `_conn` up to `replicate`. CT: handshake both ways with
   baby_ex.
5. **Replication**: HAVE/WANT/BAMBOO, the outbox, `bushbaby_clump`, the
   dialer. CT: the rest of §9.
6. **A live clump** with dtBy's nodes, from the laptop, then the pub
   (a separate port in the firewall, nothing shared with the SSB
   listener).
7. **Later**: mDNS; a `sbutt bushbaby` subcommand; maxbutt display of
   clump logs.

Each phase is its own commit or commits (tests in the final commit of
each phase), and each leaves `make test` green. Phases 1 and 2 can run
in either order or in parallel.

Separate from all this, and whenever it suits: move `ssb_feed_handler`
out of `apps/plumtree` into `apps/ssb` and rename it `ssb_plumtree`.
It calls `ssb` modules while `plumtree.app.src` lists only kernel,
stdlib and sasl, so today the dependency points the wrong way. The
rule is that an app implementing `plumtree_handler` depends on
plumtree, never the reverse. The new name follows the `ssb` convention
of naming modules for what they do (`ssb_links`, `ssb_archives`), not
for the behaviour they implement.

---

## 11. Questions for dtBy

1. **Stability.** Can we target a tag or a commit? Would a version
   number in HELLO, or a new clump per breaking change, be acceptable?
2. **Payloads.** What do BushBaby applications put in payloads: CBOR,
   JSON, something per application? Without this we can replicate
   entries but show nothing.
3. **`Kcl.auth` argument order** in HELLO: is the key the ephemeral
   public key (as the spec says) or the clump ID (as the call
   `Kcl.auth(epk, clump_id)` might read)? This decides §7.
4. **Signature strictness** (bamboo-log.md §9). Which Ed25519 edge cases does Kcl
   reject: non-canonical S, small-order keys, non-canonical points?
   Bamboo implementations have to agree, or they'll disagree on which
   logs are valid.
5. **Forward secrecy.** From reading the code, each direction's key
   combines one ephemeral key with the other side's long-term key. If
   that's right, a long-term key compromised later exposes recorded
   traffic in one direction. Intended, or worth a second ephemeral DH?
6. **Withdrawn payloads** (Appendix A). Would BushBaby accept an entry without
   its payload, or a "withdrawn" marker?
7. **Ports and discovery.** A conventional port? Is mDNS the expected
   way peers find each other beyond a LAN, or fixed peers only?

---

## 12. Earlier drafts

An earlier draft of this work (December 14–16) planned to try Bamboo
over a plumtree channel between our own nodes, on Erlang distribution,
with an SSB testnet as step 2. That plan is dropped for now:

- Bamboo itself is now [bamboo-log.md](bamboo-log.md), with no network
  in it.
- BushBaby replaces both the plumtree cluster and the SSB testnet. Two
  erlbutt nodes replicating over BushBaby cover what the plumtree
  cluster was for, and baby_ex gives a real interop target.
- What it contained about plumtree (named channels, bounded memory,
  node monitoring) can be redone if plumtree replication is ever
  wanted. The one piece still wanted, the `ssb_plumtree` move, is in
  §10.
- Its payload withdrawal design is kept in Appendix A, deferred.

---

## 13. Open questions for us

- **Identity sharing** (§6.1).
- **SQLite as truth** (§6).
- **`bamboo_log`'s license** (bamboo-log.md §12). `ssb_crypto` is
  GPL-2.0-only under the Commonwealth of Scuttlebutt, and the planned
  app-store exception is on hold. A library meant for other Bamboo
  projects might want something more permissive. Decide before the
  first public tag.
- **Bridging.** Should an erlbutt node ever carry the same content on
  both networks, e.g. a BushBaby log announced on SSB? Not in this
  design: two networks, kept apart. But it's the obvious next
  question once both run in one node.
- **Clump access.** The clump isn't a secret, so a public BushBaby
  listener is open to anyone who knows the string. Do we want an
  allow-list of peer keys per clump (simple, and local policy only)?

---

## Appendix A. Payload withdrawal (deferred)

Bamboo signs a payload's hash and size, so a payload can be deleted and
its entry still verifies. That makes deletion possible; it doesn't say
how a network agrees on it. This design is deferred because BushBaby
always sends an entry with its payload and has no way to say
"withdrawn" (§11, question 6). It's kept here for when that's settled.

**A payload is not a blob.** It's tempting to fetch payloads like
blobs, by hash. But:

- A payload belongs to a log position. A blob is anonymous bytes; a
  payload hangs off a signed entry, so a node holding it knows the
  author, log and seqnum, and can apply per-author policy.
- Its size is signed, so a node can decide whether to fetch it before
  asking.
- Identical bytes from two authors share a hash. Storing payloads by
  hash would make one author's deletion delete the other's, which is
  why `bushbaby_store` keys payloads by position (§6).
- Payloads are not where large media go. Large things stay a separate
  layer, referred to from inside payloads.

**The design:**

1. Payloads travel with their entries by default.
2. A missing payload is fetched **by position, not by hash**, and the
   answer is one of: the bytes (checked against the signed hash and
   size), `withdrawn` (stop asking), or `not_found` (ask someone
   else). Asking by position is what lets a peer say "withdrawn"
   rather than just "not found"; a bare-hash request can't tell "I
   don't have it yet" from "the author withdrew it", and another peer
   will serve it back.
3. **Withdrawal is a content convention.** The author publishes an
   entry whose payload says `{"type": "withdraw", "entries":
   [[LogId, Seq], ...]}`. When a node *verifies* that entry (a pending
   one has no effect), for each listed position of the same author it
   deletes the payload bytes, keeps the entry, marks the payload
   withdrawn, and from then on refuses to store or serve it. A
   withdrawal is recorded by position even if the target hasn't
   arrived yet, so arrival order doesn't matter. A withdraw entry can
   only name its own author's entries.

**What it doesn't do.** It's voluntary: a peer that never receives the
withdraw entry, or ignores it, keeps serving the bytes, and nothing
cryptographic can stop that. The entry header stays, so the fact that
an entry existed, and its size, remain public, and the withdraw entry
is itself visible. It's the right mechanism for "honest peers stop
carrying this", which is what legal erasure asks of a node operator.
It isn't a guarantee that the bytes are gone everywhere.

**Open:** should anyone besides the author be able to withdraw? Should
a withdrawal also cover large media the payload refers to? Is "honest
peers stop carrying it" enough for the EHR export's erasure needs, or
does that need encrypted payloads with key destruction on top?
