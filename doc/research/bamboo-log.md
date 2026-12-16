# bamboo_log: a Bamboo library for Erlang

*The design of `bamboo_log`, an Erlang implementation of
[Bamboo](https://github.com/AljoschaMeyer/bamboo), the signed
append-only log format with lipmaa links and partial verification. It
encodes, signs and verifies entries, computes link paths and
certificate pools, and decides when out-of-order entries become
verified. It knows nothing of networks, protocols, storage engines or
payload formats.*

Status: proposal, December 2026. Nothing is built.

---

## 1. Scope

`bamboo_log` does the parts of Bamboo that every user of Bamboo needs,
and that every user must do the same way:

- encode and decode entries, canonically;
- sign entries, and check signatures;
- compute lipmaa numbers, link paths and certificate pools;
- decide whether an entry is valid, and when an entry received out of
  order becomes verified;
- check a payload against its entry.

It does not:

- move entries between machines (no transport, no replication
  protocol);
- store anything itself: it defines a storage behaviour (§7) and ships
  an in-memory implementation for tests;
- interpret payloads, which are opaque bytes;
- keep keys: callers pass them in;
- format identities as text: keys and hashes are raw binaries, and
  callers choose their own encodings;
- start processes. Every function is pure, or runs against a store the
  caller passes in.

Its only dependency is OTP's `crypto` application.

---

## 2. Bamboo in brief

A Bamboo **log** belongs to an **author** (an Ed25519 public key) and
has a numeric **log id**, so an author can keep many logs. Entries are
numbered from 1. Each entry signs:

- a **backlink**, the hash of the previous entry;
- a **lipmaa link**, the hash of an older entry chosen so that any two
  entries are joined by a path of logarithmic length;
- the **size** and **hash of the payload**, not the payload itself.

That last point means a payload can be dropped and its entry still
verifies, and entries can be replicated without their payloads. The
lipmaa links mean an entry can be verified without the entries before
it: a reader needs only the entry's **certificate pool**, a set of
entries whose size grows with the logarithm of the log's length.
Entries can therefore arrive out of order and sparse, newest first.

A log ends with an optional **end-of-log** entry, after which nothing
may be appended.

---

## 3. The entry format

From the README of [AljoschaMeyer/bamboo](https://github.com/AljoschaMeyer/bamboo).
Field order, which is the signed and hashed encoding:

| # | Field | Encoding | Omitted when |
|---|---|---|---|
| 1 | tag | 1 byte: `0x00` entry, `0x01` end of log | never |
| 2 | author | 32-byte Ed25519 public key | never |
| 3 | log_id | canonical VarU64 | never |
| 4 | seqnum | canonical VarU64, starting at 1 | never |
| 5 | lipmaalink | YAMF hash of entry `lipmaa(seqnum)` | seqnum is 1, or `lipmaa(seqnum) = seqnum − 1` |
| 6 | backlink | YAMF hash of entry `seqnum − 1` | seqnum is 1 |
| 7 | size | canonical VarU64, payload length in bytes | never |
| 8 | payload_hash | YAMF hash of the payload | never |
| 9 | sig | 64-byte Ed25519 signature over fields 1–8 | never |

Any other tag value is invalid.

To check against the yamf-hash and varu64 specs (not yet read) and
against an existing implementation before coding:

- **YAMF hash**: a VarU64 hash type, a VarU64 length, then the digest.
  Type 0 is BLAKE2b with a 64-byte digest, so a hash is 66 bytes. OTP's
  `crypto:hash(blake2b, Data)` gives that digest.
- **VarU64**: values below 248 are one byte. Otherwise the first byte
  is `247 + N` and N big-endian bytes follow (N from 1 to 8).
  Canonical means shortest: decoding rejects any longer form.
- **Signature**: Ed25519 over fields 1–8 as encoded, with OTP's
  `crypto:sign(eddsa, none, Msg, [Seed, ed25519])`. Callers may pass a
  32-byte seed, or a 64-byte seed ‖ public key, which is the common
  libsodium layout.

The **entry id** is the YAMF hash of the whole encoded entry, signature
included. Backlinks and lipmaa links are entry ids.

A header is roughly 1 + 32 + 1 + 1–3 + 66 + 66 + 1–2 + 66 + 64 ≈ 300
bytes. The two link hashes are the largest part, and an entry whose
lipmaa link is omitted saves 66 bytes.

---

## 4. lipmaa, link paths and certificate pools

### 4.1 lipmaa

From the README's iterative version:

```erlang
lipmaa(N) when N >= 1 ->
    {M0, P0} = up(1, 3, N),
    P1 = P0 div 3,
    case M0 =:= N of
        true  -> N - P1;
        false ->
            {M, P} = down(N, P1, M0),
            N - (if M =/= P -> M; true -> P end)
    end.

up(M, P, N) when M < N -> P2 = P * 3, up((P2 - 1) div 2, P2, N);
up(M, P, _)            -> {M, P}.

down(0, P, M) -> {M, P};
down(U, P, _) -> M = (P - 1) div 2, down(U rem M, P div 3, M).
```

Run in a shell while writing this note. Vectors (n → lipmaa(n)):

```
2→1  3→2  4→1  5→4  8→4  12→8  13→4  17→13  21→17  26→13
39→26  40→13  41→40
```

These match the README's diagram (13 → 4, 40 → 13).

### 4.2 Link paths

The shortest path from entry `n` down to entry `m` (n > m): at each
step, follow the lipmaa link if it doesn't jump past `m`, otherwise
follow the backlink.

```erlang
link_path(N, M) when N > M ->
    L = lipmaa(N),
    Next = if L >= M -> L; true -> N - 1 end,
    [N | link_path(Next, M)];
link_path(M, M) -> [M].
```

**Verify** that the greedy choice gives the shortest path, against
bamboo-rs, before relying on it for pool sizes.

### 4.3 Certificate pools

From the README: the certificate pool of `x` is the union of

- the shortest link path from `x` to 1, and
- the shortest link path from `z` to `x`, where `z` is the smallest
  number ≥ `x` of the form `(3^k − 1)/2`.

The union of two entries' pools contains a link path between them, so
a reader holding the pools of the entries it keeps can verify all of
them. The second path may name entries that don't exist yet. A pool is
returned as a list of seqnums; fetching the entries is the caller's
business.

```erlang
cert_pool(X) -> lists:usort(link_path(X, 1) ++ link_path(z(X), X)).
```

---

## 5. Validity and verification

Two separate questions:

- **Is this entry well formed and signed?** It can be answered for one
  entry alone: decoding, the omission rules, the signature.
- **Is it verified?** That needs other entries: it is verified when a
  link path joins it to entry 1 through verified entries, and every
  link it makes to a stored entry matches that entry's id.

Entry states, as a store records them:

| State | Meaning |
|---|---|
| `pending` | well formed and signed; no verified path to entry 1 yet |
| `verified` | joined to entry 1 through verified entries, all links checked |
| `invalid` | part of a fork, after an end-of-log, or with a payload that contradicts its own size |

### 5.1 Ingest

`bamboo_log:ingest(StoreMod, Ref, EntryBytes, Payload | none)`, in one
store transaction:

1. **Decode.** Reject non-canonical VarU64, unknown tags, unknown hash
   types, and link fields that are present when they should be omitted
   or missing when they should be present. Nothing is stored.
2. **Check the signature.** Failure: reject. Nothing is stored.
3. **Duplicate or fork.** If the same entry is already stored, return
   its state. If a *different* entry is stored at the same
   `(author, log_id, seq)`, the author has forked the log (§5.3).
4. **Closed log.** If the log has an end-of-log entry at a lower
   seqnum, the new entry is `invalid`.
5. **Payload.** If a payload came with the entry, check it (§6).
6. **Store as `pending`, then promote** (§5.2).

It returns `{ok, verified | pending, Id}`, `{ok, invalid, Id, Reason}`,
or `{error, Reason}` for entries rejected without being stored.

### 5.2 Promotion

An entry is promoted to `verified` when:

- seqnum is 1; or
- at least one of its links points at a stored `verified` entry; and
- **every** link it makes to a stored entry, verified or not, matches
  that entry's id.

The "every" matters. Without it, an entry with a correct lipmaa link
and a false backlink would be verified, and the false link would only
be noticed later, or never. A link to an entry that isn't stored yet is
checked when that entry arrives: on storing entry `k`, the store is
asked which entries link to `k` (`linking_to/4`, §7), and each link is
compared with `k`'s id. A mismatch is fork evidence (§5.3).

Promotion **cascades**: verifying `k` re-examines the pending entries
that link to it, and those that link to them, until nothing changes.
This is what lets entries arrive newest first. A reader that fetches a
certificate pool gets a set of entries that all become verified once
entry 1, or any verified entry on the path, is present.

### 5.3 Forks

A fork is two different signed entries for the same position, or a
link whose hash doesn't match the stored entry it names (which proves
the author signed a different entry at that position). The library
records it in the log's metadata (`fork_at`, the lowest forked seqnum),
keeps both entries as evidence, marks entries at and after `fork_at`
`invalid`, and accepts nothing more past that point.

That's the default policy. The spec doesn't say what a reader should
do with a forked log; this is the conservative choice, and an open
question (§12).

### 5.4 End of log

An end-of-log entry (tag `0x01`) is an entry like any other, and is
verified the same way. Once one is verified, entries with higher
seqnums in that log are `invalid`, and the log records `ended_at`.

### 5.5 What the library leaves to the caller

- **Expiring pending entries.** Entries that never get a path could
  fill a store. When to give up on them is policy, so the library
  offers `pending/3` (oldest first, with the time they were stored) and
  the caller deletes.
- **What to do with invalid entries**: keep them as evidence, or drop
  them.
- **Whose logs to accept at all.**

---

## 6. Payloads

Payloads are opaque bytes. The library never decodes them.

- `bamboo_log:check_payload(Entry, Bytes)` returns `ok`,
  `{error, hash_mismatch}`, or `{error, size_mismatch}`.
- A payload whose hash matches but whose size doesn't is the author's
  own contradiction, and makes the log invalid from that entry on (the
  README's "zero tolerance" rule). A payload whose hash doesn't match is
  just wrong bytes from whoever sent them, and is rejected without
  harming the log.
- An entry may be stored without its payload, and verified without it.
  `bamboo_log:attach_payload/6` adds it later, after the same check.
- A store may drop a payload at any time. The entry stays verified, and
  links through it still work: that's what signing the hash, not the
  bytes, is for. Recording *why* a payload is gone is up to the
  caller.

Payloads are stored per entry, not per hash. Two entries with
identical payloads share a payload hash, and storing by hash would make
dropping one drop the other.

---

## 7. The storage behaviour

Verification has to look entries up, so the library needs storage, but
not any particular storage. A store implements `bamboo_log_store`. A
sketch; the final callbacks are settled while writing
`bamboo_log_verify`:

```erlang
-callback transaction(Ref, fun(() -> T)) -> T.

-callback get(Ref, Author, LogId, Seq) -> {ok, Stored} | not_found.
-callback put(Ref, Stored) -> ok.
-callback set_state(Ref, Author, LogId, Seq, pending | verified | invalid) -> ok.
-callback linking_to(Ref, Author, LogId, Seq) -> [Seq].
-callback pending(Ref, Limit, OlderThan) -> [{Author, LogId, Seq, StoredAt}].

-callback put_payload(Ref, Author, LogId, Seq, Bytes) -> ok.
-callback get_payload(Ref, Author, LogId, Seq) -> {ok, Bytes} | not_found.

-callback log_meta(Ref, Author, LogId) -> #{ended_at => Seq, fork_at => Seq}.
-callback set_log_meta(Ref, Author, LogId, Meta) -> ok.
```

`Stored` holds the entry bytes, its id, its decoded links and its
state. `linking_to/4` returns the seqnums of stored entries whose
backlink or lipmaa link names `Seq`. It makes both the cascade and the
late link checks cheap, so a persistent store should index it.

A store needs, per entry: author, log id, seqnum, id, bytes, state, the
two link seqnums, and the time it was stored. Per log: `ended_at` and
`fork_at`. Per payload: the entry's position and the bytes.

`bamboo_log_mem` implements the behaviour over a map held by the caller
(`Ref` is the map; each callback returns the new one through
`transaction/2`). It's for tests and for callers who need no
persistence.

---

## 8. API

```erlang
%% Writing
bamboo_log:append(StoreMod, Ref, Secret, LogId, Payload) -> {ok, EntryBytes, Id}.
bamboo_log:end_log(StoreMod, Ref, Secret, LogId)          -> {ok, EntryBytes, Id}.

%% Reading and checking
bamboo_log:ingest(StoreMod, Ref, EntryBytes, Payload | none) -> ...   % §5.1
bamboo_log:attach_payload(StoreMod, Ref, Author, LogId, Seq, Bytes) -> ok | {error, _}.
bamboo_log:decode(EntryBytes) -> {ok, Entry} | {error, Reason}.
bamboo_log:check_payload(Entry, Bytes) -> ok | {error, _}.
bamboo_log:id(EntryBytes) -> Id.

%% Structure
bamboo_log:lipmaa(N) -> M.
bamboo_log:link_path(N, M) -> [Seq].
bamboo_log:cert_pool(N) -> [Seq].
```

`append/5` reads the log's newest entry and the lipmaa target from the
store, builds and signs the entry, and ingests it, so an author's own
entries go through the same checks as anyone else's.

Lower-level functions (`bamboo_log_entry:encode/1`, `sign/2`, the VarU64
and YAMF codecs) are exported for callers that need them, such as tools
that make test vectors.

---

## 9. Signature strictness

Ed25519 implementations disagree on edge cases: non-canonical `S`
values, small-order public keys, non-canonical point encodings. If two
Bamboo implementations disagree on one signature, they disagree on
whether a log is valid, and so on what it contains.

`bamboo_log` uses OTP's `crypto:verify(eddsa, ...)` by default, and
takes an option `{verify, fun((Msg, Sig, PublicKey) -> boolean())}`
for callers that need a stricter check, such as libsodium's. Which
behaviour Bamboo should require is an open question (§12), and the
answer should come from agreeing with the other implementations, not
from choosing alone.

---

## 10. The repository

- **Name**: `bamboo_log`. The hex.pm name `bamboo` belongs to an
  unrelated Elixir library, and Erlang's module and application
  namespace is global, so every module is prefixed `bamboo_log_`.
- **Repository**: `github.com/cmoid/bamboo_log`, built with rebar3.
  Users depend on a git tag.
- **OTP**: needs `crypto` with EdDSA and BLAKE2b, so OTP 24 or later.
  Tested on the current OTP.
- **Dependencies**: none beyond OTP.

| Module | Job |
|---|---|
| `bamboo_log` | the API (§8) |
| `bamboo_log_varu64` | VarU64 |
| `bamboo_log_yamf` | YAMF hashes |
| `bamboo_log_lipmaa` | lipmaa, link paths, certificate pools |
| `bamboo_log_entry` | encoding, decoding, signing, signature checks |
| `bamboo_log_verify` | ingest, promotion, forks, end-of-log (§5) |
| `bamboo_log_store` | the storage behaviour (§7) |
| `bamboo_log_mem` | the in-memory store |

---

## 11. Tests

eunit only; nothing to start.

- **VarU64**: round trip at every length boundary; non-canonical forms
  rejected.
- **YAMF**: round trip; unknown types and wrong lengths rejected.
- **lipmaa**: the vectors in §4.1; link paths and pool sizes for a few
  n; agreement with bamboo-rs for 1..10 000.
- **Entries**: round trip; the omission rules at seq 1, 2, 4, 5, 13, 14;
  every field corrupted in turn is rejected.
- **Vectors from other implementations**, as fixtures in
  `test/vectors/`: entries made by baobab_ex (Elixir) and bamboo-rs
  (Rust) from fixed seeds, seq 1 to 50 over two logs, with their ids.
  The tests decode, verify and re-encode them byte for byte. Entries
  made here are checked by those implementations, by small scripts
  kept beside the fixtures and run by hand. This is the library's
  interop evidence, so it's required.
- **Ingest over `bamboo_log_mem`**:
  - in order, and shuffled (e.g. 13, 4, 1, 12, 2, …), ending all
    verified;
  - a certificate pool alone, then the rest;
  - a correct lipmaa link with a false backlink: not verified, and fork
    evidence once the real entry arrives;
  - two entries at one seqnum; end-of-log followed by more entries;
  - a payload with the wrong hash (rejected, log unharmed) and with the
    right hash and wrong size (log invalid);
  - an entry stored without its payload, verified, then the payload
    attached; a payload dropped and the log still verified.
- **Property tests** (PropEr, as a test-only dependency): any log built
  by `append/5`, delivered in any order, ends all verified.

### Measurements

Recorded in the README once the code exists:

- header size by seqnum (with and without the lipmaa link);
- time to verify an entry, in order and out of order;
- certificate pool size against log length, at 100, 10 000 and
  1 000 000 entries.

---

## 12. Open questions

- **Which Bamboo?** The README now prefers the term "append-or-delete
  log", and the repository has a `bamboo2_draft.md` and points to
  [reed](https://aljoscha-meyer.de/reed/) as a newer linking scheme.
  Read both before writing code. If the other implementations have
  moved on, follow them.
- **Signature strictness** (§9). Settle it with the other
  implementations.
- **Forks** (§5.3). Is "invalid from the fork on" right, or should a
  reader keep the entries before the fork and stop there?
- **Hash agility.** YAMF allows other hash types; the library accepts
  only type 0. A second type would be added when another implementation
  uses one.
- **Signature schemes.** The tag byte is Bamboo's extension point for
  other signing schemes. Nothing here uses it, but a post-quantum or
  hybrid scheme would come in through it.
- **License**, before the first public tag. A library meant for other
  Bamboo projects might want something more permissive than GPL.
