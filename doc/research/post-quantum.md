# Post-quantum cryptography for erlbutt

*What a large quantum computer would break in SSB, what it would not,
and the order in which erlbutt could move to post-quantum algorithms
without breaking the network it lives on. §5 records a related
experiment: replacing enacl with OTP crypto.*

This is a survey and a proposed plan, not a build. Nothing here is
decided except the inventory: the primitives erlbutt uses today, and
which of them a cryptographically relevant quantum computer (CRQC)
defeats.

---

## The problem

SSB uses public-key cryptography for three different jobs:

1. **Authenticity.** Every message is signed with the author's Ed25519
   key, and the feed ID *is* that public key.
2. **Transport.** The secret handshake (SHS) authenticates both peers
   and derives the keys for boxstream, using X25519 Diffie-Hellman.
3. **Private messages.** private-box (box1) wraps a body key for up to
   seven recipients with X25519, using keys converted from their Ed25519
   feed keys.

Shor's algorithm breaks all three curve operations. But the three jobs
face the threat on different timelines, and they cost very different
amounts to change. A single "migrate to PQ" project would get the order
wrong, so this note treats them separately.

## Inventory

From `apps/*/src`, December 2026:

| Primitive | Calls | Where | Under a CRQC |
|---|---|---|---|
| Ed25519 | `enacl:sign_detached`, `sign_verify_detached`, `sign_keypair`, `sign_seed_keypair` | `message.erl`, `msg_format.erl`, `keys.erl`, `invite.erl` | **Broken** (Shor) |
| X25519 | `enacl:curve25519_scalarmult`, `box_keypair`, `crypto_sign_ed25519_{public,secret}_to_curve25519` | `shs.erl`, `private_box.erl` | **Broken** (Shor) |
| XSalsa20-Poly1305 | `enacl:secretbox`, `secretbox_open` | `boxstream.erl`, `private_box.erl`, `shs.erl` | Fine: 256-bit key, Grover halves it |
| HMAC-SHA-512/256 | `enacl:auth`, `auth_verify` | `shs.erl` (network-key capability) | Fine |
| SHA-256 | `crypto:hash` | message IDs, blob IDs, SHS key derivation, EBT, GC, views | Fine |

The symmetric and hashing layers stay as they are. Message IDs, blob IDs,
boxstream framing and secretbox need no change. Everything that has to
change sits on Curve25519.

### Library support

No new NIF is needed. OTP 28 as built here links OpenSSL 3.5.2, and
stock `crypto` already offers the NIST algorithms:

```erlang
1> proplists:get_value(kems, crypto:supports()).
[mlkem512,mlkem768,mlkem1024]
2> proplists:get_value(public_keys, crypto:supports()).
[rsa,dss,dh,ec_gf2m,ecdsa,ecdh,eddsa,eddh,srp,mldsa44,mldsa65,mldsa87]
```

SLH-DSA (SPHINCS+) is not exposed. The catch: an erlbutt built against
an older OpenSSL would lose these algorithms, so a PQ build needs an
OpenSSL floor (3.5) in packaging, and a clear error when it is missing.

The classical half of a hybrid scheme does not have to stay on enacl
either. §5 tests whether OTP `crypto` can replace enacl outright, so
that all of erlbutt's cryptography sits behind one library.

### Sizes

The numbers that shape every design below, in bytes:

| Algorithm | Public key | Signature / ciphertext | Standard |
|---|---|---|---|
| Ed25519 | 32 | 64 | RFC 8032 |
| X25519 | 32 | 32 (ephemeral key) | RFC 7748 |
| ML-DSA-44 | 1312 | 2420 | FIPS 204 |
| ML-DSA-65 | 1952 | 3309 | FIPS 204 |
| Falcon-512 (FN-DSA) | 897 | ~666 | standard pending |
| SLH-DSA-128s | 32 | 7856 | FIPS 205 |
| ML-KEM-512 | 800 | 768 | FIPS 203 |
| ML-KEM-768 | 1184 | 1088 | FIPS 203 |

Two SSB constants make these sizes hurt. A classic message may be at
most 8192 bytes, measured over the whole message value (`msg_format.erl`,
`?MAX_MSG_LENGTH`). And everything travels as base64, which adds a third.

---

## 1. Private messages

**The most exposed job, and the one where the past cannot be repaired.**

Harvest-now-decrypt-later is the main quantum threat to confidentiality.
SSB is close to its worst case:

- box1 ciphertext sits in append-only logs replicated to every peer that
  follows the author. No attacker has to record anything: the network
  archives it for them, forever.
- The recipient keys are feed IDs, which are public.
- Logs are immutable, so old messages cannot be re-encrypted.

Once a CRQC exists, **every box1 message ever sent becomes readable** by
anyone with a copy of the author's feed. A migration stops new exposure
and does nothing for old messages. Users should be told this plainly,
in the client and in the docs.

### Why a new format and not a patched box1

box1 (`private_box.erl`) puts one ephemeral X25519 public key in the
header. Each recipient slot is 49 bytes: a secretbox of
`num_recipients || body_key`, keyed by DH between the ephemeral key and
the recipient's curve key. Several things stop ML-KEM dropping in:

- **A KEM is not Diffie-Hellman.** There is no shared ephemeral key
  that works against every recipient. Each slot needs its own
  encapsulation: 1088 bytes for ML-KEM-768, against 49 today. Seven
  recipients add about 7.6 KB, about 10 KB as base64. That is past the
  8192-byte message limit before the body is counted. Either the
  recipient count drops (to two or three at ML-KEM-768) or the format
  is not classic SSB at all.
- **Recipients need a KEM key separate from their signing key.** Today
  one Ed25519 key does both jobs, through the ed→curve conversion.
  Nothing like that exists between ML-DSA and ML-KEM. Every identity
  needs a second keypair, and its public half has to be published
  somewhere signed before anyone can write to it. That is the
  identity-model question in §4.
- **Recipient anonymity.** box1 does not say who a message is for, and
  every node trial-decrypts every private message. A PQ format has to
  keep that. Before relying on it, confirm that the chosen KEM provides
  key privacy (a ciphertext does not reveal which public key it was made
  for). Speed is not a concern: ML-KEM decapsulation costs about the
  same as an X25519 scalar multiplication.

### Direction

The SSB community's box2 envelope spec already separates key slots
from the body and is group-capable. A post-quantum slot type (hybrid
X25519 + ML-KEM, both secrets fed into the slot key) fits that design
far better than a box1 variant. erlbutt implements only box1 today, so
this is new work either way.

---

## 2. SHS and boxstream

**The easiest job to change, and less urgent than it looks.**

### What it actually protects

On mainnet, most of what boxstream carries is public: feed messages
anyone can replicate, plus box1 ciphertext that is already in the logs.
Its real confidentiality value is **metadata**: who connects to whom,
and who replicates which feeds.

**Private networks are better off.** `shs.erl` hashes the network key
into the session secret
(`sha256(NetId || ab || aB || Ab)`, then on to the box keys). On a
network whose key is actually secret, recorded traffic stays safe after
X25519 falls, for as long as the network key stays secret. On mainnet
the key is public, so this gives nothing.

### Why it is not a drop-in swap

SHS gets mutual authentication and client identity hiding from three DH
exchanges, two of them involving static keys: `ab` (ephemeral-ephemeral),
`aB` (client ephemeral, server static) and `Ab` (client static, server
ephemeral). KEMs have no static-static or static-ephemeral DH. A
post-quantum SHS is a redesign along PQNoise or KEMTLS lines:

- The client already knows the server's identity before dialling (the
  SHS dial address carries it). So it can encapsulate to the server's
  static KEM key in its first message, which gives server
  authentication.
- The client authenticates either with an encapsulation to it from the
  server, or with a signature over the transcript. Encrypting that step
  keeps the client's identity hidden from passive observers, as SHS
  does now.
- The network-key HMAC capability stays as it is.

Again, this requires a published KEM key for every peer (§4).

### Hybrid, negotiated

- **Hybrid key derivation.** Feed both the X25519 secrets and the
  ML-KEM secrets into the boxstream keys, as TLS (X25519MLKEM768),
  Signal (PQXDH) and Apple iMessage (PQ3) do. The result is never weaker
  than today's SHS, even if an ML-KEM implementation turns out flawed.
- **Rollout.** Transport is point-to-point and negotiable. erlbutt-to-
  erlbutt connections can use SHS v2, and everything else falls back to
  classic SHS. No log format changes, no ecosystem agreement needed to
  start. The negotiation itself must not allow a downgrade between two
  v2 peers (for example by binding the offered versions into the
  transcript).
- **Rooms.** A tunnel carries an inner SHS between the two endpoints,
  so rooms need the same upgrade end to end. Otherwise the room's outer
  connection is PQ and the conversation inside it is not.

---

## 3. Signatures and feeds

**No harvest-now threat, but the longest lead time and the hardest
change.**

Forging a signature needs the quantum computer to exist, so there is
nothing to harvest today. But the migration takes years, and in SSB
**the feed ID is the Ed25519 public key**, so the change reaches
everywhere.

### Size

ML-DSA-44 adds 2420 bytes of signature to every message, about 3.2 KB
as base64. Carrying the author's public key in each message, as classic
SSB does with `author`, adds another 1.7 KB. Together that is more than
half the 8192-byte budget, on every message, before content. EBT
bandwidth and store size grow in proportion.

- **Falcon-512** halves the signature, but constant-time signing needs
  careful floating-point code, and OTP does not expose it.
- **SLH-DSA** rests only on hash functions (the most conservative
  choice) but its signatures run 8 to 17 KB.
- **ML-DSA-44** is the practical default: standardised, in OTP today,
  and acceptable if the format leaves out the per-message public key.

### IDs cannot be the raw key any more

A feed ID of about 1.7 KB of base64 is unworkable in links, mentions,
contact messages and EBT clocks. A post-quantum ID has to be a **hash**
of the public keys (signing key ‖ KEM key), with the full keys carried
once: in the feed's first message or a signed key announcement, from
which readers cache them.

### A new feed format, and a split network

The classic format is frozen by its canonical JSON and the `.ed25519`
suffix. A post-quantum feed is a new feed format, as SSB has tried
before (gabbygrove, bendy butt, buttwoo). The consequences:

- **Other clients** (silkpurse, Patchwork, Tildefriends, ssb-db2) will
  not read it until they implement it. Until then, PQ feeds are an
  erlbutt island.
- **EBT** needs feed-format negotiation, so peers only ask for formats
  they can validate.
- **Inside erlbutt**, `@….ed25519` parsing is in `msg_format`, the
  message-ID hashing, EBT clock keys, `conn_db`, the friends and social
  graph, feed GC and archive segments. Each needs a format-aware ID type
  rather than a string match on the suffix.

### The migration window closes

The natural migration is a **succession statement**, signed by the old
Ed25519 key: "my successor is post-quantum feed X". The existing SSB
pattern for this is metafeeds (`ssb-meta-feeds`): a root feed announces
subfeeds of other formats, signed by both.

But once Ed25519 can be forged, an attacker can forge a competing
succession statement and fork the identity. Peers who saw the real
statement first are protected. Newcomers cannot tell the two apart.
**Cross-signing only works if it happens well before a CRQC exists.**
The deadline for this job is set by forged successions, not by today's
threat.

For a sense of scale: NIST's transition draft (IR 8547) deprecates
quantum-vulnerable signatures around 2030 and disallows them around
2035.

### Hybrid during the transition

Sign new-format messages with both Ed25519 and ML-DSA, and require both
to verify. A flaw in a young ML-DSA implementation then cannot forge
anything, and the Ed25519 half can be dropped by a later format
version once confidence is earned.

This also interacts with the decision that one node is one identity is
one feed: a succession makes one identity span two feeds. The node still
writes to one feed at a time, but the social layer, mentions and
profile views must treat the pair as one person.

---

## 4. The identity model

Every section above needs the same thing: a post-quantum identity that
carries **two keypairs** (ML-DSA for signing, ML-KEM for key
establishment), named by a **hash** of both public keys, with the keys
published once in signed form.

This is the decision that has to come first, because SHS v2 (§2),
the new private format (§1) and the new feed format (§3) all address
peers by it.

Open questions:

- Where the KEM key is published for a peer who still has only a classic
  feed: a classic message announcing it (signed by Ed25519, so forgeable
  after a CRQC), or only on the PQ feed.
- Whether the KEM key rotates, and how readers learn the current one.
- How the hash ID is spelled, so that it is never confused with an
  Ed25519 ID: a new sigil suffix, as `.ed25519` is today.

---

## 5. Replacing enacl with OTP crypto

A post-quantum erlbutt would use OTP `crypto` for ML-KEM and ML-DSA.
If the classical primitives moved there too, erlbutt could drop enacl
and its libsodium build dependency, which matters for the Linux and
Windows releases still unbuilt. These are the results of trying, on an
Apple M4 with OTP 28, OpenSSL 3.5.2 and libsodium 1.0.20 (December
2026).

### Call by call

Each enacl call erlbutt makes was run against its `crypto` equivalent,
and the outputs compared:

| enacl call | OTP replacement | Result |
|---|---|---|
| `sign_seed_keypair`, `sign_keypair` | `crypto:generate_key(eddsa, ed25519[, Seed])` | Same public key. enacl's 64-byte secret is `seed ‖ pk`; crypto takes the 32-byte seed, so slice it when loading `secret`. |
| `sign_detached` | `crypto:sign(eddsa, none, Msg, [Seed, ed25519])` | Same signature bytes |
| `sign_verify_detached` | `crypto:verify(eddsa, none, Msg, Sig, [Pk, ed25519])` | Accepts more than libsodium: see below |
| `box_keypair` | `crypto:generate_key(ecdh, x25519)` | Equivalent |
| `curve25519_scalarmult` | `crypto:compute_key(ecdh, Pub, Priv, x25519)` | Same shared secret. On a low-order point enacl returns `{error, _}`, crypto **raises** |
| `auth`, `auth_verify` | `crypto:mac(hmac, sha512, K, M)` cut to 32 bytes, `crypto:hash_equals/2` | Same bytes |
| `randombytes` | `crypto:strong_rand_bytes` | Equivalent |
| `ed25519_secret_to_curve25519` | first 32 bytes of `sha512(seed)` | Same DH result (X25519 clamps the key) |
| `ed25519_public_to_curve25519` | none | Pure Erlang: `u = (1+y)/(1−y) mod p`. libsodium also rejects invalid and small-order points, so a port must check them too |
| `secretbox`, `secretbox_open` | none | OpenSSL has no Salsa20 or XSalsa20 |

### secretbox in pure Erlang

XSalsa20-Poly1305 is fixed by the wire format: SHS, every boxstream
packet, and private-box. A prototype implements the Salsa20 core and
HSalsa20 in Erlang (about 80 lines of add, rotate and xor) and takes
Poly1305 from `crypto:mac(poly1305, …)`.

**Correctness.** Output matched libsodium byte for byte at every length
from 0 to 300 bytes, at 511–513, 1000, 4095–4097 and 65536, and on
6000 boxes with random keys and nonces at boxstream's sizes (18, 34 and
4096 bytes). Plain XSalsa20 matched `enacl:stream_xor`. Flipping any
byte of the tag or ciphertext makes the box fail to open.

**Speed**, one process:

| Size | enacl | Erlang | Slower by |
|---|---|---|---|
| 18 B (boxstream header) | 66 MB/s | 5.1 MB/s | 13× |
| 256 B | 406 MB/s | 25 MB/s | 16× |
| 1 KB | 582 MB/s | 36 MB/s | 16× |
| 4 KB (boxstream body) | 660 MB/s | 39 MB/s | 17× |

- A full boxstream packet (18-byte header box plus 4 KB body box)
  takes 107 µs against 6.6 µs: about 38 MB/s of payload per connection.
- Across 10 schedulers it reaches 271 MB/s, since each connection is
  its own process.
- Each box runs the 20-round core twice before any data (subkey and
  Poly1305 key), which is why small boxes are worst. Tuning might give
  1.5×, not more.

38 MB/s per connection is above most home links, so syncing from one
peer is not slowed. The cost is CPU: at 10 MB/s of traffic, about a
quarter of a core against under 2% with enacl. Pubs serving many peers
feel it most.

### Ed25519 verification is a consensus question

libsodium and OpenSSL agree on every honestly made signature but not on
crafted ones. In SSB, verification decides what enters the log. If two
implementations disagree, a hostile feed can write a message one
accepts and replicates while the other rejects it.

The 12 vectors from *Taming the many EdDSAs* (Chalkias, Garillot,
Nikolaenko, 2020; the `ed25519-speccheck` repository) give:

| # | Case | libsodium | OpenSSL |
|---|---|---|---|
| 0 | small-order A and R, S = 0 | reject | **accept** |
| 1 | small-order A | reject | **accept** |
| 2 | small-order R | reject | **accept** |
| 3 | mixed-order A and R | accept | accept |
| 4–10 | cofactored-only, S ≥ L, non-canonical R, non-canonical A (reduced for hash) | reject | reject |
| 11 | non-canonical A, not reduced for hash | reject | **accept** |

Every disagreement goes one way: OpenSSL accepts what libsodium
rejects. So OpenSSL can be made to match by rejecting those inputs
first, which is what libsodium does before it verifies:

- S not canonical (S ≥ L). OpenSSL rejects this too.
- R of small order.
- A not canonically encoded (y ≥ p).
- A of small order.

All four are byte comparisons. The small-order list is the y encodings
of the eight 8-torsion points plus the two non-canonical spellings
y = p and y = p+1. The prototype (`ed25519_strict`) recomputes that
list with curve arithmetic and checks that each point has order
dividing 8, rather than trusting a copied table.

The wrapper and libsodium agreed on all 12 vectors, 5000 valid
signatures, 5000 single-bit corruptions of them, a grid of 19,663 edge
cases (every small-order and non-canonical R and A with both sign bits,
against S = 0, L−1, L, L+1, S+L and 2²⁵⁶−1), and 5000 random inputs.

Limits:

- **Tests are not a proof.** The equivalence rests on the structure of
  libsodium's `crypto_sign_ed25519_verify_detached`. Check the wrapper
  against that source before relying on it.
- **libsodium is the reference because erlbutt already uses it.** Node
  clients (Patchwork, silkpurse, through sodium-native) use it too. But
  the network is not uniform: TweetNaCl, used by some browser builds,
  accepts cases 0, 1, 2, 6, 7 and 11, and libsodium before 1.0.16
  accepted small-order keys. Matching libsodium keeps erlbutt's own
  behaviour unchanged, which is what a library swap must do.
- **OpenSSL verifies more slowly**: 40 µs for a 600-byte message
  against 24 µs. The extra checks cost nothing measurable.

### Overall

Replacing enacl is feasible. Per replicated 600-byte message, crypto
goes from about 26 µs (enacl verify plus open) to about 64 µs (OpenSSL
verify plus Erlang open). That is still small next to JSON parsing and
SQLite, but erlbutt would then own wire-format crypto code. Its tests
need fixed vectors taken from libsodium, so they keep working once
enacl is gone.

The minimum OpenSSL for this step is lower than for post-quantum work:
Ed25519, X25519 and Poly1305 need 1.1.1, while ML-KEM and ML-DSA need
3.5.

**Done, December 2026.** This is now the `ssb_crypto` library
(ssb_git, mirrored at github.com/cmoid/ssb_crypto), which erlbutt uses
in place of enacl from v0.1.0 on. It has enacl's API, the XSalsa20
secretbox above, the libsodium verification checks, and a start-time
check of the OpenSSL capabilities. It differs from enacl in one way:
where enacl returned uninitialised memory (converting a public key
libsodium rejects, or deriving a keypair from a seed that is not 32
bytes), it raises `badarg`.

---

## Proposed order

0. ~~Optionally, move off enacl first~~ (§5): done, `ssb_crypto`. One
   crypto library for both the classical and post-quantum halves of
   hybrid schemes.
1. **Decide the identity model** (§4). Paper only, cheap, and it blocks
   everything else.
2. **SHS v2**: hybrid X25519 + ML-KEM, negotiated, erlbutt to erlbutt
   only, rooms tunnels included. Self-contained, no log changes, and it
   builds practical experience with KEMs in OTP `crypto`.
3. **A post-quantum private message format**: box2-style slots, hybrid.
   It closes the only harvest-now exposure that covers content.
4. **A post-quantum feed format with cross-signed succession**, probably
   as metafeeds. The largest piece, and it needs agreement across
   implementations to be more than an erlbutt island. Its deadline is
   the forged-succession risk in §3.

Choices still open:

- Whether erlbutt goes ahead as a PQ island before other clients follow,
  or waits for a shared spec.
- ML-DSA-44 message size against Falcon-512's implementation risk.
- The OpenSSL floor for packaging, and what an erlbutt without PQ
  support does when a peer offers SHS v2 or writes a PQ feed.
