# Pubs and rooms: what erlbutt supports

*As of December 2026.*

## Pubs: on by default

Every erlbutt node accepts inbound connections and redeems pub invites.
`invite.use` publishes a follow of the person redeeming the invite.
Nothing needs enabling.

## Rooms: opt in

Set these in `ssb.cfg`:

| key | default | meaning |
|---|---|---|
| `room` | `false` | act as a room |
| `room_name` | `<<"erlbutt room">>` | the name reported to clients |
| `room_privacy` | `open` | `open`, `community` or `restricted` |

Everything runs over SHS and muxrpc. There is no HTTP.

## What a room serves

| feature | RPCs | notes |
|---|---|---|
| Room detection | `room.metadata` (2.0), `tunnel.isRoom` (1.0) | metadata reports name, membership and features |
| Presence | `room.attendants` (2.0), `tunnel.endpoints` (1.0) | attendants streams join/leave changes; endpoints streams the full list each time |
| Relay | `tunnel.connect` | end-to-end encrypted: the two peers run their own SHS inside the tunnel, so the room sees only ciphertext. EBT, blobs and history all work through it |
| Membership | `invite.use` | a pub invite redeemed at a room adds a member instead of publishing a follow. Members are kept in `room_members.tab`. `community` and `restricted` rooms let only members tunnel. Members are in the replication set |

## What is not built

- **Aliases:** `room.registerAlias`, `room.revokeAlias`, `room.listAliases`,
  and resolving alias URLs such as `alias.room.example`.
- **The HTTP side:** web invite links (`claim-http-invite`), sign-in with
  SSB (`httpAuth`), and the room's web pages. erlbutt has no HTTP server.
- **Membership management:** the `room.members` stream, a deny list, and
  moderator or admin roles. `community` and `restricted` behave the same;
  "members may invite" is not implemented.
- **Rooms 1.0 extras:** `tunnel.announce`, `tunnel.leave`, `tunnel.ping`.

## Known gaps

- **Client side.** A node connected to someone else's room does not
  subscribe to its attendants or dial them through the tunnel on its own.
  `ssb_peer:tunnel_connect/3` exists, but only the CT suites call it, and
  `peer_dialer` does not use it.
- **The features list claims too much.** `room.metadata` advertises
  `room1` and `room2`, so clients such as Manyverse may try the alias or
  HTTP flows and fail.
- **End of a tunnel.** The relay closes a tunnel when either connection
  drops, not when a peer sends the muxrpc end flag.

## In practice

Manyverse and ponchowonky can join an erlbutt room with an invite code,
see who is present, and connect to each other through it. Aliases and web
onboarding are not available.
