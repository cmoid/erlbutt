# Moving an SSB feed into erlbutt

Converting a flume store into an erlbutt node that then
*owns* that identity: erlbutt becomes the database for the feed, and
clients (silkpurse in remote mode, maxbutt) talk to it over muxrpc. It's
critical to understand that once this is done, one can't go back and publish against that flume log. Think of this conversion routine as a databse importer.

## The rule that matters

**After the cutover, nothing but this erlbutt node may ever publish to
that feed again.**

Two databases holding the same secret and appending to their own copies of
the log is a fork, and on the real network a forked feed is what other
clients refuse. It is not a risk you take once and get away with — the
divergence is permanent, signed by you, and cannot be retracted.

So: convert from a **backup copy**, verify, and then retire the original
store rather than leaving it runnable. Renaming it is enough; the point is
that double-clicking the old client must not start a second writer.

## Use the prod profile, specifically

`config/prod.vars` is what selects the real network:

```erlang
{network_id, "1KHLiKZvAvjbY1ziZEHMXawbCEIM6qwjCDm3VYRan\/s="}.
```

`default.vars` carries an almost-identical id that differs in its last few
characters, so `make rel`, `make devpkg`, eunit and CT can never reach the
real network by accident. **Choosing a prod build is the deliberate act of
joining it**, whether you build one or download one — there is no config
file to hand-edit, and editing one by hand is how you end up on a network
of one.

The dev package is the other artifact on a release, and it is not this: it
carries the development network id, so a node built or downloaded that way
will talk to nobody on the real network no matter how it is configured.

A prod release dials out by default. For a conversion that is the wrong
default, so step 2 turns the dialer off before the node first starts: a
freshly installed node then holds your identity but talks to nobody until
you say so, which is what makes the sequence below safe.

## 1. Install a prod release

Either download one or build one — the result is the same tarball.

### Download it

Prod packages are attached to each release on GitHub, named for the
platform they were built on (`darwin-arm64`, `linux-x86_64`, …). They
bundle their own Erlang runtime, so nothing needs to be installed first.

```shell
gh release download <tag> -R cmoid/erlbutt -p 'erlbutt-prod-*-darwin-arm64.tar.gz*'
shasum -a 256 -c erlbutt-prod-*.sha256

mkdir -p ~/erlbutt-ssb
tar -xzf erlbutt-prod-*.tar.gz -C ~/erlbutt-ssb
```

**Extract from a terminal, not by double-clicking it.** macOS marks
anything downloaded with a quarantine attribute, and Archive Utility
copies that mark onto every file it unpacks — including the bundled VM and
its native libraries, which Gatekeeper then refuses to load. Command-line
`tar` does not propagate it. If you have already unpacked it the other
way:

```shell
xattr -dr com.apple.quarantine ~/erlbutt-ssb
```

There is no code signature on these builds, so that is the only thing
standing between a download and a node that starts.

### Or build it

```shell
cd <code-path>/erlbutt
make prodpkg                     # -> dist/erlbutt-prod-<vsn>-<platform>.tar.gz

mkdir -p ~/erlbutt-ssb
tar -xzf dist/erlbutt-prod-*.tar.gz -C ~/erlbutt-ssb
```

Building is a native build, not a cross-compile: the artifact carries the
OS and CPU of the machine that made it.

### Either way

Install anywhere outside the build tree. `_build/default/rel/ssb/` is a bad
home for an identity you cannot re-create: `SSB_HOME` defaults to `.`, so a
node run from there puts its data *inside the release directory*, where the
next `make rel` is one command away from confusing the two.

`sbutt.escript` ships inside the release and defaults to the dev build's
path, so set `SSB_HOME` when running it against this install:

```shell
cd ~/erlbutt-ssb && SSB_HOME=. ./sbutt.escript health
```


## 2. Give it the identity

```shell
mkdir -p ~/erlbutt-ssb/.ssberl
cp /path/to/backup/secret ~/erlbutt-ssb/.ssberl/secret
chmod 600 ~/erlbutt-ssb/.ssberl/secret
echo '{peer_dialer, false}.' > ~/erlbutt-ssb/.ssberl/ssb.cfg
```

The `ssb.cfg` line keeps the node off the network until step 6. Do not
skip it: a prod release otherwise starts dialing peers as soon as it
boots, before you have checked the conversion.

`SSB_HOME` is the *parent*: data lands in `$SSB_HOME/.ssberl/`. Getting
this wrong nests a `.ssberl` inside a `.ssberl` and the node starts as a
stranger — which is recoverable, but only if you notice.

## 3. Make the log reachable

`converter:convert/4` resolves its first argument against
the current working directory, not as an absolute path:

```erlang
{ok, Cwd} = file:get_cwd(),
File = Cwd ++ OffsetLog,
```

So symlink the backup in rather than fighting it:

```shell
ln -s /path/to/backup/flume/log.offset ~/erlbutt-ssb/log.offset
```

## 4. Convert, with the views paused

```shell
SSB_HOME=~/erlbutt-ssb SSB_NODE=moid@127.0.0.1 SSB_DIST_PORT=9300 \
  ~/erlbutt-ssb/bin/ssb console
```

Give the node a host part with a dot, such as `127.0.0.1`. A long name like
`moid@localhost` starts, but no other Erlang node can connect to it
(`Hostname localhost is illegal`), so `bin/ssb remote_console` fails
with `Could not connect`. Attach later with the same two variables:
`SSB_NODE=moid@127.0.0.1 SSB_DIST_PORT=9300 ~/erlbutt-ssb/bin/ssb remote_console`.

Then, in that shell:

```erlang
%% Confirm the identity BEFORE writing anything.
keys:pub_key_disp().

%% Drop the indexes for the bulk load.
{ok, _} = view_manager:pause_ingest().

converter:convert("log.offset", 200, [all],
                  "/path/to/backup/blobs").

%% Build them once, from the store.
{ok, _} = view_manager:resume_ingest().
```

Pausing matters: every stored message otherwise fans out to ten views
synchronously, each writing to SQLite, paid a couple of million times for
an index that is built once at the end either way.

The blob source must be given explicitly — it defaults to `~/.ssb/blobs`,
which is not yours. Blobs are copied *before* each message is stored, so
that importing them does not raise a want for a blob already in hand.

`resume_ingest/0` returns as soon as the folds are scheduled, not when they
finish. Watch for one `caught up` line per view:

```erlang
view_manager:info().    %% {Mod, Class, Version, FeedsCheckpointed}
```

## 5. Verify before trusting it

```erlang
Id  = keys:pub_key_disp(),
Pid = utils:find_or_create_feed_pid(Id),
ssb_feed:current_seq(Pid).          %% matches the JS client's last sequence?
ssb_feed:fetch_last_msg(Pid).       %% your most recent post?
```

Then point silkpurse at it in remote mode and read the timeline. Compare
against the old client — same posts, same avatars, same follows — while
the old client is still runnable and before anything has been published.

The dialer is off, so none of this touches the network.

## 6. Join the network

Only once the above looks right:

```erlang
peer_dialer:enable().
```

That persists in `overrides.cfg`, which wins over `ssb.cfg`, so the node
stays dialing across restarts. Delete the `{peer_dialer, false}.` line
from `ssb.cfg` as well, so the two files do not disagree.

Then retire the old store, so it cannot become a second writer:

```shell
mv ~/.silkpurse-moid ~/.silkpurse-moid.RETIRED-$(date +%Y%m%d)
```

## If it goes wrong

Before step 6 nothing has been published and nothing has been sent: delete
`~/erlbutt-moid` and start again. The backup is untouched throughout —
the converter only ever reads it.

After step 6, a mistake is a published mistake. That asymmetry is the
reason for the order.
