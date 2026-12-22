#!/usr/bin/env escript
%%! -noshell -noinput
%% -*- mode: erlang;erlang-indent-level: 4;indent-tabs-mode: nil -*-
%%
%% sbot — CLI client for a running erlbutt node.
%%
%% Usage:
%%   sbot <command> [args...]
%%
%% Commands:
%%   init            Create this node's identity, or adopt one (--from DIR)
%%   whoami          Show the local node's SSB identity
%%   id              Alias for whoami
%%   ping            Ping the local node
%%   about           Set own profile name/description/avatar image
%%   glimpse         Publish, read or promote a feed glimpse
%%   health          Node, view and derived-store health report
%%   census encoding Count stored messages that cannot be encoded for a client
%%   export          Write feeds + their blobs out as a portable bundle
%%   import          Verify and load a bundle into the running node
%%   gc plan         Which stored feeds fell out of the replication set
%%   gc run          Remove them into a quarantine (node stopped)
%%   gc restore      Put a quarantine back (node stopped)
%%   gc list|purge   Show / delete quarantines
%%   gc blobs plan   Which stored blobs nothing references any more
%%   gc blobs run    Move them into a quarantine (node running)
%%
%% The escript connects to the local erlbutt node on port 8008 (or SSB_PORT) using the
%% node's own secret key, found the same way the node finds it (ssb_paths) (same approach as sbot in Node.js: two processes,
%% one SHS connection, same identity on both sides).

-define(INFO(Fmt, Args), io:format(Fmt, Args)).
%% The node's listen port, overridable with SSB_PORT exactly as the node's
%% own is (config/sys.config.src), so a CLI and node started in the same
%% environment agree — a second node on 8009 is reachable as itself.
-define(DEFAULT_PORT, "8008").

%% Idle timeout while draining a source stream: how long to wait for the
%% NEXT frame, not for the whole stream.  A long history keeps arriving, so
%% a total timeout would abort a perfectly healthy fetch.
-define(STREAM_IDLE_MS, 30000).

main(["init"])            -> cmd_init();
main(["init", "--check"]) -> cmd_init_check();
main(["init", "--from", Src]) -> cmd_init_from(Src);
main(["health"])          -> run(fun cmd_health/1);
main(["census", "encoding" | Args]) ->
    run_local(fun() -> cmd_census_encoding(Args) end);
main(["export", Dir | Feeds]) ->
    run_local(fun() -> cmd_export(Dir, Feeds) end);
main(["import", Dir]) ->
    run(fun(P) -> cmd_import(P, Dir) end);
main(["gc", "plan" | Args]) ->
    run(fun(P) -> cmd_gc_plan(P, Args) end);
main(["gc", "blobs", "run" | Args]) ->
    {Opts, Yes} = gc_blobs_run_args(Args, [], false),
    run(fun(P) -> cmd_gc_blobs_run(P, Opts, Yes) end);
main(["gc", "blobs", "plan" | Args]) ->
    Opts = gc_blobs_args(Args, []),
    run(fun(P) -> cmd_gc_blobs_plan(P, Opts) end);
main(["gc", "run" | Args]) ->
    {Opts, Yes} = gc_run_args(Args, #{}, false),
    run_offline(fun() -> cmd_gc_run(Opts, Yes) end);
main(["gc", "restore", Stamp]) ->
    %% a feed quarantine goes back with the node stopped, a blob one
    %% through the running node; the manifest says which this is
    init_paths(),
    case catch feed_gc:read_manifest(feed_gc:quarantine_dir(Stamp)) of
        #{kind := blobs} ->
            run(fun(P) -> cmd_gc_blobs_restore(P, Stamp) end);
        #{} ->
            run_offline(fun() -> cmd_gc_restore(Stamp) end);
        {refuse, Why} ->
            io:format(standard_error, "gc restore: ~p~n", [Why]),
            erlang:halt(1)
    end;
main(["gc", "list"]) ->
    run_local(fun cmd_gc_list/0);
main(["gc", "purge", Stamp]) ->
    run_local(fun() -> cmd_gc_purge(Stamp) end);
main(["version"])         -> cmd_version();
main(["--version"])       -> cmd_version();
main(["whoami"])          -> run(fun cmd_whoami/1);
main(["id"])              -> run(fun cmd_whoami/1);
main(["ping"])            -> run(fun cmd_ping/1);
main(["publish" | Args])  -> run(fun(P) -> cmd_publish(P, Args) end);
main(["about" | Args])    -> run(fun(P) -> cmd_about(P, Args) end);
main(["glimpse", "publish" | Args]) ->
    run(fun(P) -> cmd_glimpse_publish(P, Args) end);
main(["glimpse", "show", Id]) ->
    run(fun(P) -> cmd_glimpse_show(P, Id) end);
main(["glimpse", "show"]) ->
    run(fun(P) -> cmd_glimpse_show(P, keys:pub_key_disp()) end);
main(["glimpse", "edge"]) ->
    run(fun cmd_glimpse_edge/1);
main(["glimpse", "promote", Id]) ->
    run(fun(P) -> cmd_glimpse_act(P, <<"promote">>, Id) end);
main(["glimpse", "demote", Id]) ->
    run(fun(P) -> cmd_glimpse_act(P, <<"demote">>, Id) end);
main(["get", Key])        -> run(fun(P) -> cmd_get(P, Key) end);
main(["invite", "create", Host, PortStr]) ->
    run(fun(P) -> cmd_invite_create(P, Host, list_to_integer(PortStr)) end);
main(["log"])             -> run(fun cmd_log/1);
main(["feed"])            -> run(fun cmd_log/1);
main(["hist", "--id", Id | Rest]) ->
    Limit = case Rest of
        ["--limit", N] -> list_to_integer(N);
        _              -> -1
    end,
    run(fun(P) -> cmd_hist(P, Id, Limit) end);
main([Cmd | _])     ->
    io:format("Unknown command: ~s~n~n", [Cmd]),
    usage(),
    erlang:halt(1);
main([]) ->
    usage(),
    erlang:halt(1).

%%% Setup ------------------------------------------------------------------

run(CmdFun) ->
    setup(),
    case connect() of
        {ok, Peer} ->
            CmdFun(Peer),
            %% The peer process stops itself when the connection drops,
            %% which on a busy node can happen while a command is still
            %% running.  Stopping an already-dead process raised noproc
            %% AFTER the command had printed its results — including
            %% clobbering health's exit code, which is meant to be usable
            %% as a post-deploy gate.
            catch gen_server:stop(Peer),
            ok;
        {error, Reason} ->
            io:format("Failed to connect to local erlbutt: ~p~n", [Reason]),
            erlang:halt(1)
    end.

%% For commands that read the node's files directly instead of calling it.
%%
%% The logs are append-only, so folding them alongside a running node is
%% safe and — more to the point — free: a census of a few million messages
%% takes minutes, and doing that inside the node would block whatever
%% process ran it for the duration.  No connection, no keys, no blobs;
%% config is the only thing needed, to find the feed store.
run_local(CmdFun) ->
    init_paths(),
    CmdFun().

%% For commands that change the store's files and so need the node
%% STOPPED: take the node's own LOCK (which also stops the node starting
%% underneath us), check the data version as the node would, and open the
%% store — nothing else.  CmdFun returns the exit status; the lock is
%% released before exiting either way.
run_offline(CmdFun) ->
    init_paths(),
    start_keys(),
    Dir = config:ssb_repo_loc(),
    case store_lock:acquire(Dir) of
        ok ->
            ok;
        {error, {locked, Holder}} ->
            io:format(standard_error,
                      "The node is running (~0p).~n"
                      "Stop it first: this command changes the store's files.~n",
                      [Holder]),
            erlang:halt(1);
        {error, Reason} ->
            io:format(standard_error, "Cannot lock ~s: ~p~n", [Dir, Reason]),
            erlang:halt(1)
    end,
    Code = try
               ok = data_version:check(),
               {ok, _} = ssb_store:start_link(),
               {ok, _} = room_store:start_link(),
               CmdFun()
           catch Class:Why:St ->
               io:format(standard_error, "failed: ~p:~p~n~p~n", [Class, Why, St]),
               1
           after
               catch gen_server:stop(room_store),
               catch gen_server:stop(ssb_store),
               store_lock:release(Dir)
           end,
    erlang:halt(Code).

setup() ->
    init_paths(),
    start_keys(),
    {ok, _} = network_id_cache:start_link(),
    %% ssb_peer is a full bidirectional peer, so the node we call answers
    %% back — in particular with blob `createWants`, which the connection
    %% tries to serve.  Against a node holding real blobs that arrives
    %% immediately, so blobs has to exist here too or the connection dies
    %% before any reply is read.
    %%
    %% Only blobs.  Starting node services in a client is a slope: each
    %% one drags in whatever IT depends on, and this escript is not the
    %% node.  mess_auth used to be started here as well, on the guess that
    %% an inbound handler might want it; when mess_auth moved into
    %% ssb_store that guess turned into a boot crash on every invocation,
    %% because a client has no business opening the node's database.
    {ok, _} = blobs:start_link().

%% Load the node's identity, never create one.  A client minting a secret
%% wherever it happened to look is how a typo in SSB_DATA used to become a
%% second identity; creating one is `sbutt init`, on purpose.
start_keys() ->
    application:set_env(ssb, mint_identity, false),
    Old = process_flag(trap_exit, true),
    %% A refused start is reported below, in words; the gen_server's crash
    %% report for it would only bury that.
    #{level := Level} = logger:get_primary_config(),
    logger:set_primary_config(level, none),
    Started = keys:start_link(),
    logger:set_primary_config(level, Level),
    case Started of
        {ok, _} ->
            process_flag(trap_exit, Old),
            ok;
        {error, no_identity} ->
            io:format(standard_error,
                      "No identity in ~s.~n"
                      "Create one with `sbutt init` (or adopt an existing "
                      "one with `sbutt init --from DIR`), or set SSB_DATA if "
                      "the node keeps its data elsewhere.~n",
                      [config:ssb_repo_loc()]),
            erlang:halt(1);
        {error, Reason} ->
            io:format(standard_error, "Cannot load the identity in ~s: ~p~n",
                      [config:ssb_repo_loc(), Reason]),
            erlang:halt(1)
    end.

%% Find the release, then let ssb_paths find the data exactly as the node
%% does — so the CLI uses the node's keys without being told where they
%% are.
init_paths() ->
    case whereis(config) of
        undefined -> init_paths1();
        _         -> ok          %% already done (gc restore looks first)
    end.

init_paths1() ->
    logger:set_primary_config(level, error),
    Root = release_root(),
    add_code_paths(Root),
    application:set_env(ssb, release_root, Root),
    {ok, _} = config:start_link(ssb_paths:release_cfg()).

%% SSB_HOME if set: the legacy setting, which names the release and (inside
%% ssb_paths) still decides the data directory.  Otherwise the directory
%% this script sits in, when that is a release — `bin/ssb escript` runs it
%% from the release root — and otherwise the dev release of a checkout.
release_root() ->
    case os:getenv("SSB_HOME") of
        Home when is_list(Home), Home =/= "" ->
            Home;
        _ ->
            Here = filename:dirname(filename:absname(escript:script_name())),
            case filelib:is_regular(filename:join(Here, "ssb.cfg"))
                andalso filelib:is_dir(filename:join(Here, "lib")) of
                true  -> Here;
                false -> "./_build/default/rel/ssb"
            end
    end.

%% Find the beams in either layout.
%%
%% The dev tree (_build/default/lib/*/ebin) exists only in a checkout; a
%% deployed node has the release layout (<home>/lib/<app>-<vsn>/ebin) and
%% no _build at all, which is why this used to crash on the box with
%% `undef` before it could report anything useful.  Neither has to exist.
%% esqlite's NIF is loaded on demand, so a missing one only matters if a
%% command touches the store.
%%
%% In a release, the CURRENT release's app versions go to the FRONT of the
%% path.  lib/ accumulates every version ever unpacked there — a tarball
%% extracted over an install, a _build/<profile>/rel rebuilt again and
%% again — and neither default picks the right one: a VM booted on the
%% bundled ERTS has already put the highest version of every app first
%% (wrong after rolling back by extracting an older tarball over a newer
%% one), and a glob with add_path appends in sort order, so the oldest
%% wins.  The current release is named in releases/start_erl.data, and
%% its .rel lists the exact versions the node boots with.
add_code_paths(SSBHome) ->
    [code:add_path(P) || P <- filelib:wildcard("./_build/default/lib/*/ebin")],
    add_release_paths(SSBHome),
    case code:ensure_loaded(ssb_peer) of
        {module, _} ->
            ok;
        _ ->
            io:format("Cannot find the erlbutt beams.~n"
                      "Looked in ./_build/default/lib and ~s/lib.~n"
                      "Run it as <release>/bin/sbutt, "
                      "or set SSB_HOME to the release directory.~n",
                      [SSBHome]),
            erlang:halt(1)
    end.

add_release_paths(Root) ->
    case release_apps(Root) of
        {ok, Apps} ->
            [begin
                 code:add_patha(filename:join(Dir, "ebin")),
                 code:add_pathz(filename:join(Dir, "priv"))
             end || {App, AV} <- Apps,
                    Dir <- [filename:join([Root, "lib", AV])],
                    filelib:is_dir(filename:join(Dir, "ebin")),
                    not owned_by_runtime(App, Root)];
        error ->
            %% Not a relx release (or a damaged one): the old glob, which
            %% is right whenever lib/ holds one version of each app.
            [code:add_path(P)
             || P <- filelib:wildcard(filename:join(Root, "lib/*/ebin"))
                    ++ filelib:wildcard(filename:join(Root, "lib/*/priv"))]
    end.

%% An OTP app the running VM already provides from a DIFFERENT root — a
%% system Erlang running a release built without ERTS.  Its kernel and
%% stdlib are the ones this VM must use; the release's copies may be
%% another OTP version.
owned_by_runtime(App, Root) ->
    case code:lib_dir(App) of
        {error, bad_name} -> false;
        LibDir ->
            RuntimeLib = filename:join(code:root_dir(), "lib"),
            filename:dirname(LibDir) =:= RuntimeLib
                andalso filename:absname(Root) =/= filename:absname(code:root_dir())
    end.

%% {ok, [{ssb, "ssb-0.1.0"}, ...]} for the release the node runs.
release_apps(Root) ->
    Rels = filename:join(Root, "releases"),
    try
        {ok, Data} = file:read_file(filename:join(Rels, "start_erl.data")),
        [_ErtsVsn, RelVsn] = string:lexemes(string:trim(Data), " "),
        [RelFile] = filelib:wildcard(filename:join([Rels, binary_to_list(RelVsn), "*.rel"])),
        {ok, [{release, _, _, Apps}]} = file:consult(RelFile),
        {ok, [{element(1, A),
               atom_to_list(element(1, A)) ++ "-" ++ element(2, A)} || A <- Apps]}
    catch _:_ ->
        error
    end.

connect() ->
    %% Both sides share the same key — we're connecting to ourselves locally.
    RemotePk = base64:decode(keys:pub_key()),
    case ssb_peer:start("localhost", port(), RemotePk) of
        {ok, Peer} -> {ok, Peer};
        Err        -> {error, Err}
    end.

port() ->
    case os:getenv("SSB_PORT") of
        P when is_list(P), P =/= "" -> list_to_integer(P);
        _ -> list_to_integer(?DEFAULT_PORT)
    end.

%%% Commands ---------------------------------------------------------------

%% `sbutt version`: this sbutt's version, then the running node's.
%%
%% They differ more often than you would think: after installing a new
%% release and before restarting the node, or with a PATH that finds an
%% older install's sbutt.  So both are printed, and the node's comes from
%% the node itself (admin.status), not from the files on disk.
%%
%% Exits 1 when the node cannot be asked, after printing what it can.
cmd_version() ->
    init_paths(),
    io:format("sbutt  ~s~n", [local_version()]),
    setup(),
    case connect() of
        {ok, Peer} ->
            Line = case admin_call(Peer, [<<"admin">>, <<"status">>]) of
                       {Props} when is_list(Props) -> node_version_line(Props);
                       Other -> io_lib:format("unavailable: ~p", [Other])
                   end,
            io:format("node   ~s~n", [Line]),
            catch gen_server:stop(Peer),
            ok;
        {error, Reason} ->
            io:format("node   not reachable: ~p~n", [Reason]),
            erlang:halt(1)
    end.

%% The ssb app this escript loaded: the current release's (see
%% add_release_paths), or the checkout's in a dev tree.
local_version() ->
    _ = application:load(ssb),
    case application:get_key(ssb, vsn) of
        {ok, Vsn} -> Vsn;
        undefined -> "unknown"
    end.

%% A node older than 0.4.2 has no version in admin.status.
node_version_line(Props) ->
    case gv(<<"version">>, Props, null) of
        null -> "unknown (older than 0.4.2)";
        Vsn  -> io_lib:format("~s (OTP ~s)", [Vsn, gv(<<"otp">>, Props, <<"?">>)])
    end.

%% One-shot health report over the admin namespace.
%%
%% Everything here is owner-only, and this escript authenticates with the
%% node's own key, so it connects as owner — which also makes running it
%% an end-to-end check that SHS, muxrpc, the plugin registry and the admin
%% app are all working, before it reports on anything else.
%%
%% Exits non-zero if a view is not caught up or the store looks empty, so
%% it can be used as a post-deploy gate.
%% Each section is fetched and printed before the next is asked for.
%%
%% Gathering all four first meant one failed call threw away the three
%% that had succeeded — and on a node mid-resync the connection really
%% does get dropped, so the report has to survive losing it partway.
cmd_health(Peer) ->
    Status = admin_call(Peer, [<<"admin">>, <<"status">>]),
    io:format("~n== node ==~n"),
    case Status of
        {Props} ->
            io:format("  id              ~s~n", [gv(<<"id">>, Props, <<"?">>)]),
            io:format("  version         ~s~n", [node_version_line(Props)]),
            io:format("  uptime          ~s~n",
                      [fmt_uptime(gv(<<"uptimeMs">>, Props, 0))]),
            io:format("  feeds on disk   ~p~n", [gv(<<"feeds">>, Props, 0)]),
            io:format("  replication     ~p hops, dialer ~s~n",
                      [gv(<<"replicationHops">>, Props, 0),
                       onoff(gv(<<"dialerEnabled">>, Props, false))]),
            io:format("  views           ~p registered~n",
                      [gv(<<"views">>, Props, 0)]),
            io:format("  invalid sigs    ~s~n", [sig_line(Props)]),
            io:format("  bad format      ~s~n",
                      [rejects_line(Props, <<"invalidFormat">>,
                                    <<"requireValidFormat">>)]);
        Other ->
            io:format("  UNAVAILABLE: ~p~n", [Other])
    end,
    BadSigs = case Status of
                  {P0} -> gv(<<"invalidSignatures">>, P0, 0);
                  _    -> 0
              end,

    Views = admin_call(Peer, [<<"admin">>, <<"views">>, <<"list">>]),
    io:format("~n== views ==~n"),
    Lagging = report_views(Views),

    %% count(*) over every table, and SQLite has no cheaper way: on a
    %% converted store that is 3.1M link rows and 2.3M type rows, each a
    %% full scan, which comfortably outruns the ten seconds that suit
    %% every other call here.  It timed out and reported the store
    %% UNAVAILABLE on a node that was perfectly healthy.
    Tables = admin_call(Peer, [<<"admin">>, <<"store">>, <<"tables">>],
                        120000),
    io:format("~n== store ==~n"),
    EmptyStore = report_tables(Tables),

    Peers = admin_call(Peer, [<<"admin">>, <<"peers">>, <<"connected">>]),
    io:format("~n== peers ==~n"),
    case Peers of
        L when is_list(L), L =/= [] ->
            [io:format("  connected  ~s~n", [gv(<<"id">>, P, <<"?">>)])
             || {P} <- L];
        _ ->
            io:format("  (none connected)~n")
    end,

    io:format("~n"),
    case {Lagging, EmptyStore, BadSigs} of
        {[], false, 0} ->
            io:format("OK~n");
        {[], false, N} ->
            %% Not a failure in itself — during the measure phase this is
            %% the number we are here to find — but it is exactly what a
            %% gate should stop on rather than let scroll past.
            io:format("WARNING: ~s message(s) failed the signature check~n",
                      [num(N)]),
            erlang:halt(2);
        {[], true, _} ->
            io:format("WARNING: derived store has no rows yet~n"),
            erlang:halt(2);
        {Mods, _, _} ->
            io:format("WARNING: still catching up: ~s~n",
                      [lists:join(", ", Mods)]),
            erlang:halt(2)
    end.

%%% Feed GC plan ------------------------------------------------------------
%%
%% Which stored feeds have fallen out of the replication set, and what a
%% gc run would remove (feed_gc, via admin.gc.plan).  Removes nothing.
%% The node remembers when each feed was first seen outside the set, in
%% <data>/gc/candidates, so that a feed becomes eligible only after the
%% grace period; --no-record leaves that ledger alone.
cmd_gc_plan(Peer, Args) ->
    Opts = gc_plan_args(Args, []),
    Name = [<<"admin">>, <<"gc">>, <<"plan">>],
    %% walks every feed directory and the whole ingest journal
    Reply = try ssb_peer:rpc_call(Peer, Name, <<"async">>, [{Opts}], 600000) of
                {ok, Body} -> utils:nat_decode(Body);
                Err        -> {error, Err}
            catch Class:Reason -> {error, {Class, Reason}}
            end,
    case Reply of
        {Props} when is_list(Props) ->
            ok = gc_reply_ok(Props, <<"candidates">>),
            report_gc_plan(Props);
        Other ->
            io:format("gc plan failed: ~p~n", [Other]),
            erlang:halt(1)
    end.

gc_plan_args([], Acc) -> Acc;
gc_plan_args(["--grace", D | Rest], Acc) ->
    gc_plan_args(Rest, [{<<"graceDays">>, list_to_integer(D)} | Acc]);
gc_plan_args(["--top", "all" | Rest], Acc) ->
    gc_plan_args(Rest, [{<<"top">>, <<"all">>} | Acc]);
gc_plan_args(["--top", N | Rest], Acc) ->
    gc_plan_args(Rest, [{<<"top">>, list_to_integer(N)} | Acc]);
gc_plan_args(["--no-record" | Rest], Acc) ->
    gc_plan_args(Rest, [{<<"record">>, false} | Acc]);
gc_plan_args([Other | _], _) ->
    io:format("gc plan: unknown option ~s~n"
              "usage: sbutt gc plan [--grace DAYS] [--top N|all] [--no-record]~n",
              [Other]),
    erlang:halt(1).

report_gc_plan(P) ->
    {C} = gv(<<"candidates">>, P, {[]}),
    {E} = gv(<<"eligible">>, P, {[]}),
    Grace = gv(<<"graceDays">>, P, 0),
    io:format("~n== keep ==~n"),
    io:format("  replication     ~p hops; keep set ~s feeds~n",
              [gv(<<"hops">>, P, 0), group(gv(<<"keepSet">>, P, 0))]),
    io:format("  on disk         ~s feed dirs, ~s kept (~s)~n",
              [group(gv(<<"feedsOnDisk">>, P, 0)),
               group(gv(<<"keptOnDisk">>, P, 0)),
               human_bytes(gv(<<"keptBytes">>, P, 0))]),
    case gv(<<"unrecognisedDirs">>, P, 0) of
        0 -> ok;
        U -> io:format("  unrecognised    ~s dirs under feeds/ (left alone)~n",
                       [group(U)])
    end,
    io:format("~n== outside the keep set ==~n"),
    io:format("  ~-20s ~14s ~14s~n",
              ["", "candidates", io_lib:format("eligible ~bd+", [Grace])]),
    Row = fun(Label, Key, Fmt) ->
                  io:format("  ~-20s ~14s ~14s~n",
                            [Label, Fmt(gv(Key, C, 0)), Fmt(gv(Key, E, 0))])
          end,
    Row("feeds",            <<"feeds">>,       fun group/1),
    Row("on disk",          <<"bytes">>,       fun human_bytes/1),
    Row("messages",         <<"messages">>,    fun group/1),
    Row("journal refs",     <<"journalRefs">>, fun group/1),
    Row("view checkpoints", <<"checkpoints">>, fun group/1),
    Row("validation floors", <<"floors">>,     fun group/1),
    Row("feed_meta rows",   <<"feedMeta">>,    fun group/1),
    Row("of them blocked",  <<"blocked">>,     fun group/1),
    io:format("  (ingest journal holds ~s refs in all; other view rows are "
              "rebuilt, not counted)~n", [group(gv(<<"journalRefs">>, P, 0))]),
    case gv(<<"top">>, P, []) of
        [] -> ok;
        Top ->
            io:format("~n== largest candidates ==~n"),
            io:format("  ~9s ~8s  ~-10s  ~-12s  ~s~n",
                      ["size", "msgs", "last msg", "eligible", "name / id"]),
            [begin
                 Elig = case gv(<<"eligible">>, F, false) of
                            true  -> "yes";
                            false -> io_lib:format("in ~bd",
                                                   [ceil_days(gv(<<"graceLeft">>, F, 0))])
                        end,
                 Who = case gv(<<"name">>, F, null) of
                           null -> gv(<<"id">>, F, <<"?">>);
                           N    -> [N, "  ", gv(<<"id">>, F, <<"?">>)]
                       end,
                 io:format("  ~9s ~8s  ~-10s  ~-12s  ~ts~n",
                           [human_bytes(gv(<<"bytes">>, F, 0)),
                            case gv(<<"seq">>, F, null) of
                                null -> "?";
                                S    -> group(S)
                            end,
                            ms_date(gv(<<"last">>, F, null)),
                            Elig, Who])
             end || {F} <- Top]
    end,
    io:format("~nledger: ~s (~s)~n",
              [gv(<<"ledger">>, P, <<"?">>),
               case gv(<<"recorded">>, P, false) of
                   true  -> "updated";
                   false -> "not updated"
               end]),
    io:format("Nothing was removed.~n").

%% sbutt gc run — remove the eligible feeds into a quarantine.  Without
%% --yes it only says what it would do.
cmd_gc_run(Opts, Yes) ->
    case feed_gc:run(Opts#{dry_run => not Yes}) of
        {ok, #{done := false, eligible := 0} = R} ->
            gc_run_summary(R),
            io:format("~nNothing to remove.~n"),
            0;
        {ok, #{done := false} = R} ->
            gc_run_summary(R),
            io:format("~nThis removes them into a quarantine under ~s~n"
                      "(undo with `sbutt gc restore`).~s~n"
                      "Re-run with --yes to do it.~n",
                      [filename:dirname(feed_gc:ledger_file()),
                       case maps:get(rebuild_views, R) of
                           true  -> " Every view rebuilds at the next start.";
                           false -> ""
                       end]),
            0;
        {ok, #{done := true} = R} ->
            gc_run_summary(R),
            #{stamp := Stamp, quarantine := Q, moved := Moved, failed := Failed,
              journal := J, derived := D} = R,
            io:format("~nRemoved ~s feeds into ~s~n", [group(Moved), Q]),
            [io:format("  NOT moved: ~s (~p)~n", [Id, Why]) || {Id, _, Why} <- Failed],
            case J of
                #{present := true, kept := K, dropped := Dr} ->
                    io:format("  ingest journal  ~s refs kept, ~s dropped~n",
                              [group(K), group(Dr)]);
                _ -> ok
            end,
            [io:format("  ~-15s ~s rows~n", [atom_to_list(T), group(N)])
             || {T, N} <- lists:sort(maps:to_list(D)), T =/= views_reset],
            case maps:get(views_reset, D, 0) of
                0 -> ok;
                V -> io:format("~n~s views will rebuild when the node starts; "
                               "they fill in while it runs.~n", [group(V)])
            end,
            io:format("Undo:        sbutt gc restore ~s~n"
                      "Free space:  sbutt gc purge ~s~n", [Stamp, Stamp]),
            case Failed of [] -> 0; _ -> 2 end;
        {error, {unfinished, Stamps}} ->
            io:format(standard_error,
                      "An earlier gc run did not finish: ~s~n"
                      "Put it back first with `sbutt gc restore STAMP`.~n",
                      [lists:join(", ", Stamps)]),
            1;
        {error, Why} ->
            io:format(standard_error, "gc run refused: ~p~n", [Why]),
            1
    end.

gc_run_args([], O, Y) -> {O, Y};
gc_run_args(["--yes" | R], O, _) -> gc_run_args(R, O, true);
gc_run_args(["--keep-views" | R], O, Y) ->
    gc_run_args(R, O#{rebuild_views => false}, Y);
gc_run_args(["--grace", D | R], O, Y) ->
    gc_run_args(R, O#{grace_days => list_to_integer(D)}, Y);
gc_run_args([Other | _], _, _) ->
    io:format(standard_error, "gc run: unknown option ~s~n"
              "usage: sbutt gc run [--grace DAYS] [--keep-views] [--yes]~n",
              [Other]),
    erlang:halt(1).

gc_run_summary(R) ->
    io:format("eligible        ~s feeds (~s), outside the keep set for ~bd+~n",
              [group(maps:get(eligible, R)), human_bytes(maps:get(bytes, R)),
               maps:get(grace_days, R)]),
    io:format("still in grace  ~s feeds outside the set~n",
              [group(maps:get(waiting, R))]),
    case maps:get(back_in_set, R) of
        0 -> ok;
        B -> io:format("back in the set ~s feeds a plan had named (kept)~n",
                       [group(B)])
    end.

cmd_gc_restore(Stamp) ->
    case feed_gc:restore(Stamp) of
        {ok, R} ->
            #{restored := N, clashes := C, journal := J, floors := F,
              msg_author := A} = R,
            io:format("Restored ~s feeds from ~s~n", [group(N), Stamp]),
            io:format("  ingest journal  ~p~n  floors          ~s~n"
                      "  msg_author      ~s rows~n", [J, group(F), group(A)]),
            [io:format("  KEPT IN QUARANTINE: ~s (fetched again since; the "
                       "copy in the store wins)~n", [Id]) || Id <- C],
            io:format("Views fold the restored feeds in when the node starts.~n"),
            0;
        {error, Why} ->
            io:format(standard_error, "gc restore refused: ~p~n", [Why]),
            1
    end.

cmd_gc_list() ->
    case feed_gc:quarantines() of
        [] ->
            io:format("No quarantines.~n");
        Qs ->
            [io:format("~s  ~8s ~-5s  ~-15s ~s~n",
                       [S, group(N), atom_to_list(K), atom_to_list(St), D])
             || #{stamp := S, kind := K, count := N, step := St, dir := D} <- Qs]
    end.

cmd_gc_purge(Stamp) ->
    case feed_gc:purge(Stamp) of
        {ok, #{bytes := B}} ->
            io:format("Purged ~s (~s freed).~n", [Stamp, human_bytes(B)]);
        {error, Why} ->
            io:format(standard_error, "gc purge refused: ~p~n", [Why]),
            erlang:halt(1)
    end.

%% sbutt gc blobs plan — which blobs nothing references (blob_gc, via
%% admin.gc.blobs.plan).  Removes nothing, writes nothing.
gc_blobs_args([], Acc) -> Acc;
gc_blobs_args(["--grace", D | R], Acc) ->
    gc_blobs_args(R, [{<<"graceDays">>, list_to_integer(D)} | Acc]);
gc_blobs_args(["--top", "all" | R], Acc) ->
    gc_blobs_args(R, [{<<"top">>, <<"all">>} | Acc]);
gc_blobs_args(["--top", N | R], Acc) ->
    gc_blobs_args(R, [{<<"top">>, list_to_integer(N)} | Acc]);
gc_blobs_args([Other | _], _) ->
    io:format(standard_error, "gc blobs plan: unknown option ~s~n"
              "usage: sbutt gc blobs plan [--grace DAYS] [--top N|all]~n",
              [Other]),
    erlang:halt(1).

cmd_gc_blobs_plan(Peer, Opts) ->
    Name = [<<"admin">>, <<"gc">>, <<"blobs">>, <<"plan">>],
    Reply = try ssb_peer:rpc_call(Peer, Name, <<"async">>, [{Opts}], 1800000) of
                {ok, Body} -> utils:nat_decode(Body);
                Err        -> {error, Err}
            catch Class:Reason -> {error, {Class, Reason}}
            end,
    case Reply of
        {P} when is_list(P) ->
            ok = gc_reply_ok(P, <<"candidates">>),
            report_gc_blobs_plan(P);
        Other ->
            io:format("gc blobs plan failed: ~p~n", [Other]),
            erlang:halt(1)
    end.

%% An error frame decodes to an object too ({name, message, ...}); without
%% this it was printed as a report full of zeros.  Key is a field every
%% real answer has.
gc_reply_ok(Props, Key) ->
    case lists:keymember(Key, 1, Props) of
        true ->
            ok;
        false ->
            io:format(standard_error, "the node said: ~ts~n",
                      [gv(<<"message">>, Props, io_lib:format("~p", [Props]))]),
            erlang:halt(1)
    end.

gc_blobs_run_args([], Acc, Y) -> {Acc, Y};
gc_blobs_run_args(["--yes" | R], Acc, _) -> gc_blobs_run_args(R, Acc, true);
gc_blobs_run_args(["--grace", D | R], Acc, Y) ->
    gc_blobs_run_args(R, [{<<"graceDays">>, list_to_integer(D)} | Acc], Y);
gc_blobs_run_args([Other | _], _, _) ->
    io:format(standard_error, "gc blobs run: unknown option ~s~n"
              "usage: sbutt gc blobs run [--grace DAYS] [--yes]~n", [Other]),
    erlang:halt(1).

%% sbutt gc blobs run — on the running node.  Without --yes it only says
%% what it would move.
cmd_gc_blobs_run(Peer, Opts, Yes) ->
    Name = [<<"admin">>, <<"gc">>, <<"blobs">>, <<"run">>],
    Args = [{[{<<"dryRun">>, not Yes} | Opts]}],
    Reply = try ssb_peer:rpc_call(Peer, Name, <<"async">>, Args, 1800000) of
                {ok, Body} -> utils:nat_decode(Body);
                Err        -> {error, Err}
            catch Class:Reason -> {error, {Class, Reason}}
            end,
    case Reply of
        {P} when is_list(P) ->
            ok = gc_reply_ok(P, <<"candidates">>),
            N = gv(<<"candidates">>, P, 0),
            io:format("candidates      ~s blobs (~s), referenced by nothing, "
                      "unchanged for ~bd+~n",
                      [group(N), human_bytes(gv(<<"bytes">>, P, 0)),
                       gv(<<"graceDays">>, P, 0)]),
            case {gv(<<"done">>, P, false), N} of
                {_, 0} ->
                    io:format("~nNothing to remove.~n");
                {false, _} ->
                    io:format("~nThis moves them into a quarantine (undo with "
                              "`sbutt gc restore`).~nRe-run with --yes to do it.~n");
                {true, _} ->
                    Stamp = gv(<<"stamp">>, P, <<"?">>),
                    io:format("~nMoved ~s blobs (~s) into ~s~n",
                              [group(gv(<<"moved">>, P, 0)),
                               human_bytes(gv(<<"movedBytes">>, P, 0)),
                               gv(<<"quarantine">>, P, <<"?">>)]),
                    case gv(<<"putBack">>, P, 0) of
                        0 -> ok;
                        B -> io:format("  ~s put back: referenced while the "
                                       "run worked~n", [group(B)])
                    end,
                    [io:format("  NOT moved: ~s (~s)~n",
                               [gv(<<"id">>, F, <<"?">>), gv(<<"error">>, F, <<"?">>)])
                     || {F} <- gv(<<"failed">>, P, [])],
                    io:format("Undo:        sbutt gc restore ~s~n"
                              "Free space:  sbutt gc purge ~s~n", [Stamp, Stamp])
            end;
        Other ->
            io:format("gc blobs run failed: ~p~n", [Other]),
            erlang:halt(1)
    end.

cmd_gc_blobs_restore(Peer, Stamp) ->
    Name = [<<"admin">>, <<"gc">>, <<"blobs">>, <<"restore">>],
    case catch ssb_peer:rpc_call(Peer, Name, <<"async">>,
                                 [list_to_binary(Stamp)], 600000) of
        {ok, Body} ->
            {P} = utils:nat_decode(Body),
            io:format("Restored ~s blobs from ~s (~s were back already)~n",
                      [group(gv(<<"restored">>, P, 0)), Stamp,
                       group(gv(<<"alreadyPresent">>, P, 0))]);
        Other ->
            io:format(standard_error, "gc blobs restore failed: ~p~n", [Other]),
            erlang:halt(1)
    end.

report_gc_blobs_plan(P) ->
    Tot = fun({T}) -> io_lib:format("~10s blobs  ~10s",
                                    [group(gv(<<"blobs">>, T, 0)),
                                     human_bytes(gv(<<"bytes">>, T, 0))])
          end,
    {K} = gv(<<"kept">>, P, {[]}),
    io:format("~n== blobs on disk ==~n"),
    io:format("  ~s blobs, ~s~n", [group(gv(<<"blobsOnDisk">>, P, 0)),
                                   human_bytes(gv(<<"bytesOnDisk">>, P, 0))]),
    case gv(<<"unrecognised">>, P, 0) of
        0 -> ok;
        U -> io:format("  ~s other files under blobs/ (left alone)~n", [group(U)])
    end,
    io:format("~n== kept ==~n"),
    io:format("  referenced by stored feeds        ~s~n", [Tot(gv(<<"feeds">>, K, {[]}))]),
    io:format("  referenced by quarantined feeds   ~s~n", [Tot(gv(<<"quarantine">>, K, {[]}))]),
    io:format("  named by other tables             ~s~n", [Tot(gv(<<"tables">>, K, {[]}))]),
    io:format("  changed in the last ~3bd          ~s~n",
              [gv(<<"graceDays">>, P, 0), Tot(gv(<<"recent">>, K, {[]}))]),
    io:format("~n== referenced by nothing ==~n"),
    io:format("  candidates                        ~s~n", [Tot(gv(<<"candidates">>, P, {[]}))]),
    [io:format("    ~-8s                        ~10s blobs  ~10s~n",
               [gv(<<"size">>, B, <<"?">>), group(gv(<<"blobs">>, B, 0)),
                human_bytes(gv(<<"bytes">>, B, 0))])
     || {B} <- gv(<<"bySize">>, P, [])],
    case gv(<<"quarantines">>, P, 0) of
        0 -> ok;
        Q -> io:format("  (~p feed quarantine(s) still hold their feeds' blobs; "
                       "`sbutt gc purge` frees them for the next plan)~n", [Q])
    end,
    case gv(<<"referencedMissing">>, P, 0) of
        0 -> ok;
        M -> io:format("  (~s referenced blobs are not on disk)~n", [group(M)])
    end,
    case gv(<<"top">>, P, []) of
        [] -> ok;
        Top ->
            io:format("~n== largest candidates ==~n"),
            [io:format("  ~10s  ~s  ~s~n",
                       [human_bytes(gv(<<"bytes">>, B, 0)),
                        ms_date(gv(<<"mtime">>, B, 0) * 1000),
                        gv(<<"id">>, B, <<"?">>)])
             || {B} <- Top]
    end,
    io:format("~nNothing was removed.~n").

ceil_days(S) when is_integer(S) -> (S + 86399) div 86400;
ceil_days(_)                    -> 0.

ms_date(null) -> "?";
ms_date(Ms) when is_number(Ms) ->
    try calendar:system_time_to_universal_time(round(Ms), millisecond) of
        {{Y, M, D}, _} -> io_lib:format("~4..0b-~2..0b-~2..0b", [Y, M, D])
    catch _:_ -> "?"
    end;
ms_date(_) -> "?".

human_bytes(B) when is_integer(B), B >= 1 bsl 30 ->
    io_lib:format("~.1f GB", [B / (1 bsl 30)]);
human_bytes(B) when is_integer(B), B >= 1 bsl 20 ->
    io_lib:format("~.1f MB", [B / (1 bsl 20)]);
human_bytes(B) when is_integer(B), B >= 1 bsl 10 ->
    io_lib:format("~.1f KB", [B / (1 bsl 10)]);
human_bytes(B) when is_integer(B) -> io_lib:format("~b B", [B]);
human_bytes(_) -> "?".

%% 1234567 -> "1,234,567"
group(N) when is_integer(N), N < 0 -> [$- | group(-N)];
group(N) when is_integer(N) ->
    S = integer_to_list(N),
    Lead = length(S) rem 3,
    {H, T} = lists:split(Lead, S),
    string:join([H || H =/= ""] ++ chunks3(T), ",");
group(_) -> "?".

chunks3([]) -> [];
chunks3([A, B, C | R]) -> [[A, B, C] | chunks3(R)].

%%% Encoding census ---------------------------------------------------------
%%
%% Count the stored messages that cannot be encoded for a client.
%%
%% This was written to measure a problem that, on the evidence, does not
%% exist in stored content, and it is kept because that is worth being
%% able to demonstrate rather than assume.
%%
%% The premise was that stored SSB content is not guaranteed to be valid
%% UTF-8 — messages from the wild carry latin1 bytes — so a message could
%% replicate, validate and store perfectly and still be unservable, which
%% is what rpc_processor's `{invalid_byte, 252}` looked like.  But Erlang's
%% json module rejects a bad byte symmetrically: raw latin1, an overlong
%% sequence and a lone surrogate escape all fail on DECODE.  A frame that
%% will not decode never gets stored, and one that does decode holds only
%% binaries json already accepted.  So an unencodable STORED message is
%% close to unreachable, and an `{invalid_byte, _}` on a reply points at a
%% term erlbutt built — a raw key or hash that never went through JSON —
%% rather than at anything a peer sent us.
%%
%% Both columns are therefore worth having.  `encode failures` should be
%% zero and its job is to keep saying so, cheaply, whenever the encoder or
%% the json module changes under us.  `decode failures` is the one that
%% can move, and it means damaged storage — a torn or corrupted frame —
%% which is a different problem reported differently.
%% Export runs against the store's files, not through the node: the logs
%% are append-only and blob files are immutable, so reading them beside
%% a running node is safe, and a big export never blocks a connection.
%% keys is needed for our own feed id and to find the blobs our private
%% messages reference.
cmd_export(Dir, Feeds) ->
    {ok, _} = keys:start_link(),
    Opts = case Feeds of
               [] -> #{};
               _  -> #{feeds => [list_to_binary(F) || F <- Feeds]}
           end,
    case feed_export:export(Dir, Opts) of
        {ok, #{feeds := Done, blobs := Blobs, missingBlobs := Missing,
               refused := Refused}} ->
            io:format("~nExported to ~s~n", [filename:absname(Dir)]),
            [io:format("  ~s  messages 1..~s~n", [Id, num(To)])
             || #{id := Id, to := To} <- Done],
            io:format("  ~s blob(s) included", [num(length(Blobs))]),
            case Missing of
                [] -> io:format("~n");
                _  -> io:format(", ~s referenced but not held here~n",
                                [num(length(Missing))])
            end,
            [io:format("  NOT exported ~s: ~s~n", [Id, Why])
             || #{id := Id, reason := Why} <- Refused],
            ok;
        {error, Why} ->
            io:format("Export failed: ~s~n", [feed_export:describe_error(Why)]),
            erlang:halt(1)
    end.

%% Import goes through the node (new messages are stored by the feed
%% processes, like replicated ones), so the bundle path must be one the
%% node can read — absolutized here, since the node's cwd is not ours.
%% No timeout: a large bundle legitimately takes a while.
cmd_import(Peer, Dir) ->
    Abs = list_to_binary(filename:absname(Dir)),
    case catch ssb_peer:rpc_call(Peer, [<<"admin">>, <<"import">>],
                                 <<"async">>, [Abs], infinity) of
        {ok, Body} ->
            case catch json:decode(Body) of
                #{<<"feeds">> := Feeds, <<"blobs">> := Blobs} ->
                    report_import(Abs, Feeds, Blobs);
                _ ->
                    io:format("Import failed: ~s~n", [Body]),
                    erlang:halt(1)
            end;
        Other ->
            io:format("Import failed: ~p~n", [Other]),
            erlang:halt(1)
    end.

report_import(Dir, Feeds, Blobs) ->
    io:format("~nImported from ~s~n", [Dir]),
    [io:format("  ~s  ~s: +~s (held ~s)~s~n",
               [Id, Status, num(maps:get(<<"added">>, F, 0)),
                num(maps:get(<<"held">>, F, 0)),
                case maps:get(<<"reason">>, F, null) of
                    null -> "";
                    Why  -> ["  ", Why]
                end])
     || #{<<"id">> := Id, <<"status">> := Status} = F <- Feeds],
    #{<<"stored">> := Stored, <<"present">> := Present,
      <<"missing">> := Missing, <<"bad">> := Bad} = Blobs,
    io:format("  blobs: ~s stored, ~s already held, ~s missing, ~s BAD~n",
              [num(Stored), num(Present), num(length(Missing)),
               num(length(Bad))]),
    [io:format("  BAD blob (does not hash to its id): ~s~n", [B]) || B <- Bad],
    Failed = [F || #{<<"status">> := S} = F <- Feeds,
                   S =:= <<"refused">> orelse S =:= <<"stopped">>],
    case Failed =:= [] andalso Bad =:= [] of
        true  -> ok;
        false -> erlang:halt(2)
    end.

cmd_census_encoding(Args) ->
    Limit = arg_int(Args, "--limit", -1),
    Feeds = feed_store:feed_dirs(),
    io:format("~nScanning ~s feed(s)", [num(length(Feeds))]),
    case Limit > 0 of
        true  -> io:format(" (stopping after ~s messages)", [num(Limit)]);
        false -> ok
    end,
    io:format("...~n"),
    T0 = erlang:monotonic_time(millisecond),
    Acc = census_fold(Feeds, Limit),
    Ms  = erlang:monotonic_time(millisecond) - T0,
    report_census(Acc, length(Feeds), Ms).

%% Folded feed by feed rather than through feed_store:fold_all/2 so a
%% failure can be attributed to a directory.  A decode failure has no
%% author or sequence to report — that is exactly what could not be read —
%% so without the directory there would be no way to find it again.
census_fold(Feeds, Limit) ->
    Acc0 = #{total => 0, decode => 0, encode => 0,
             reasons => #{}, feeds => #{}, bad_feeds => #{}, samples => []},
    %% foldl cannot stop early, so --limit unwinds with a throw
    try lists:foldl(
          fun(Dir, A) ->
                  feed_store:fold_feed(
                    fun(Data, A1) -> census_one(Data, A1, Dir, Limit) end,
                    A, Dir)
          end, Acc0, Feeds)
    catch throw:{limit, A} -> A
    end.

census_one(_Data, #{total := N} = Acc0, _Dir, Limit) when Limit > 0, N >= Limit ->
    throw({limit, Acc0});
%% Deliberately NOT message:decode/2 + message:encode/1: the term that
%% actually fails is the one rpc_processor hands to encode_json, which is
%% the decoded stored frame itself.  Going through the record would also
%% mean matching on #message{} from an escript, where -include_lib cannot
%% resolve until the code path is set — which is too late.
census_one(Data, #{total := N} = Acc0, Dir, _Limit) ->
    Acc = progress(Acc0#{total := N + 1}),
    case (catch utils:nat_decode(Data)) of
        {Props} when is_list(Props) ->
            try iolist_to_binary(
                  message:ssb_encoder({Props}, fun message:ssb_encoder/3,
                                      [pretty])) of
                Bin when is_binary(Bin) -> Acc
            catch Class:Reason ->
                    note_failure(Props, {Class, Reason}, Acc)
            end;
        Err ->
            note_undecodable(Dir, Err, Acc)
    end.

note_undecodable(Dir, Err, #{decode := D, bad_feeds := B, reasons := R} = Acc) ->
    Reason = case Err of
                 {'EXIT', {Cause, _Stack}} -> Cause;
                 Other                     -> Other
             end,
    Acc#{decode    := D + 1,
         bad_feeds := maps:update_with(Dir, fun(C) -> C + 1 end, 1, B),
         reasons   := maps:update_with({decode, Reason},
                                       fun(C) -> C + 1 end, 1, R)}.

note_failure(Props, Reason, #{encode := E, reasons := R, feeds := F,
                              samples := S} = Acc) ->
    Id = gv(<<"key">>, Props, <<"?">>),
    {Author, Seq} =
        case gv(<<"value">>, Props, undefined) of
            {V} when is_list(V) -> {gv(<<"author">>, V, <<"?">>),
                                    gv(<<"sequence">>, V, 0)};
            _                   -> {<<"?">>, 0}
        end,
    Acc#{encode  := E + 1,
         reasons := maps:update_with(Reason, fun(C) -> C + 1 end, 1, R),
         feeds   := maps:update_with(Author, fun(C) -> C + 1 end, 1, F),
         samples := case length(S) < 10 of
                        true  -> S ++ [{Author, Seq, Id, Reason}];
                        false -> S
                    end}.

%% A full corpus takes minutes; say something so it does not look hung.
progress(#{total := N} = Acc) when N rem 250000 =:= 0 ->
    io:format("  ...~s messages~n", [num(N)]),
    Acc;
progress(Acc) ->
    Acc.

report_census(#{total := Total, decode := Dec, encode := Enc,
                reasons := Reasons, feeds := Feeds, bad_feeds := BadFeeds,
                samples := Samples},
              NumFeeds, Ms) ->
    io:format("~n== encoding census ==~n"),
    io:format("  scanned         ~s messages in ~s feeds (~s ms)~n",
              [num(Total), num(NumFeeds), num(Ms)]),
    io:format("  decode failures ~s~s~n", [num(Dec), pct(Dec, Total)]),
    io:format("  encode failures ~s~s~n", [num(Enc), pct(Enc, Total)]),
    case Reasons =:= #{} of
        true  -> ok;
        false ->
            io:format("~n  by reason~n"),
            [io:format("    ~-30s ~s~n", [io_lib:format("~p", [R]), num(C)])
             || {R, C} <- sort_desc(Reasons)]
    end,
    case BadFeeds =:= #{} of
        true  -> ok;
        false ->
            %% by directory, not by author: an undecodable frame is one we
            %% could not read an author out of
            io:format("~n  undecodable frames by feed directory~n"),
            [io:format("    ~s  ~s~n", [D, num(C)]) || {D, C} <- sort_desc(BadFeeds)]
    end,
    case Feeds =:= #{} of
        true  -> ok;
        false ->
            io:format("~n  unencodable messages by feed~n"),
            [io:format("    ~s  ~s~n", [A, num(C)]) || {A, C} <- sort_desc(Feeds)],
            io:format("~n  first failures~n"),
            [io:format("    ~s seq ~s  ~s~n", [A, num(Sq), Id])
             || {A, Sq, Id, _R} <- Samples]
    end,
    io:format("~n"),
    case {Dec, Enc} of
        {0, 0} ->
            io:format("OK — every stored message decodes and encodes~n"),
            erlang:halt(0);
        {_, 0} ->
            %% Not the encoder: a frame that will not decode was never
            %% readable, so this is damage on disk, not a serving bug.
            io:format("WARNING: ~s frame(s) could not be decoded — this is "
                      "damaged storage,~n         not an encoding problem~n",
                      [num(Dec)]),
            erlang:halt(2);
        _ ->
            io:format("WARNING: ~s message(s) cannot be served to a client~n",
                      [num(Enc)]),
            erlang:halt(2)
    end.

sort_desc(Map) ->
    lists:sort(fun({_, A}, {_, B}) -> A >= B end, maps:to_list(Map)).

pct(_N, 0)     -> "";
pct(N, Total)  -> io_lib:format("  (~.4f%)", [N * 100 / Total]).

arg_int(Args, Flag, Default) ->
    case lists:dropwhile(fun(A) -> A =/= Flag end, Args) of
        [_, V | _] -> try list_to_integer(V) catch _:_ -> Default end;
        _          -> Default
    end.

%% Returns the modules that are not caught up.
report_views([]) ->
    io:format("  (none registered)~n"),
    [];
report_views(L) when is_list(L) ->
    lists:filtermap(
      fun({P}) ->
              Mod   = gv(<<"module">>, P, <<"?">>),
              Class = gv(<<"class">>, P, <<"?">>),
              Ready = gv(<<"caughtUp">>, P, false),
              io:format("  ~-24s ~-5s v~-3s ~6s feeds  ~s~n",
                        [Mod, Class,
                         num(gv(<<"version">>, P, 0)),
                         num(gv(<<"feeds">>, P, 0)),
                         case Ready of true -> "ready"; _ -> "CATCHING UP" end]),
              case Ready of
                  true -> false;
                  _    -> {true, binary_to_list(Mod)}
              end
      end, L);
report_views(Other) ->
    io:format("  UNAVAILABLE: ~p~n", [Other]),
    [].

%% Returns true when every table is empty (a store that exists but holds
%% nothing, which after a resync means indexing is not happening).
report_tables([]) ->
    io:format("  (store unavailable)~n"),
    true;
report_tables(L) when is_list(L) ->
    Counts = [begin
                  Rows = gv(<<"rows">>, P, -1),
                  io:format("  ~-24s ~8s rows~n",
                            [gv(<<"table">>, P, <<"?">>), num(Rows)]),
                  Rows
              end || {P} <- L],
    %% ssb_schema and ssb_view_state are bookkeeping; ignore them when
    %% deciding whether anything real got indexed.
    Real = [R || {{P}, R} <- lists:zip(L, Counts),
                 not lists:member(gv(<<"table">>, P, <<>>),
                                  [<<"ssb_schema">>, <<"ssb_view_state">>])],
    lists:all(fun(R) -> R =< 0 end, Real);
report_tables(Other) ->
    io:format("  UNAVAILABLE: ~p~n", [Other]),
    true.

%% A dropped connection or a slow reply must degrade this report, not end
%% it — the sections already printed are the ones you came for.
admin_call(Peer, Name) ->
    admin_call(Peer, Name, 10000).

admin_call(Peer, Name, Timeout) ->
    try ssb_peer:rpc_call(Peer, Name, <<"async">>, [], Timeout) of
        {ok, Body} ->
            try utils:nat_decode(Body)
            catch _:_ -> {error, undecodable}
            end;
        Err ->
            {error, Err}
    catch
        exit:{shutdown, conn_closed} -> {error, connection_closed};
        exit:{timeout, _}            -> {error, timeout};
        Class:Reason                 -> {error, {Class, Reason}}
    end.

gv(Key, Props, Default) ->
    case lists:keyfind(Key, 1, Props) of
        {Key, V} -> V;
        false    -> Default
    end.

onoff(true) -> "on";
onoff(_)    -> "off".

%% Peer messages whose signature did not verify, since boot, plus which
%% mode the node is in.  A count above zero during the measure phase is
%% the whole point of the exercise, so it is stated plainly rather than
%% only when something is wrong.
sig_line(Props) ->
    rejects_line(Props, <<"invalidSignatures">>, <<"requireValidSigs">>).

%% Shown, but not (yet) a reason for health to exit non-zero: format
%% enforcement is in its measure phase, and peers re-serving old malformed
%% messages are expected to show up here.
rejects_line(Props, CountKey, ModeKey) ->
    N    = gv(CountKey, Props, 0),
    Mode = case gv(ModeKey, Props, false) of
               true -> "rejecting";
               _    -> "warn only, still stored"
           end,
    %% Plain ASCII only: this escript formats with ~s throughout, and a
    %% non-ASCII character in the format string (an em dash, say) is a
    %% codepoint above 255 that ~s refuses.
    case N of
        0 -> io_lib:format("none (~s)", [Mode]);
        _ -> io_lib:format("~s SEEN (~s); see the per-feed lines in the log",
                           [num(N), Mode])
    end.

%% ~p does not accept a negative (left-justifying) field width, so numbers
%% are rendered to a string first and padded with ~s.
num(N) when is_integer(N) -> integer_to_list(N);
num(N)                    -> io_lib:format("~p", [N]).

fmt_uptime(Ms) when is_integer(Ms) ->
    S = Ms div 1000,
    io_lib:format("~pd ~ph ~pm", [S div 86400, (S rem 86400) div 3600,
                                  (S rem 3600) div 60]);
fmt_uptime(_) ->
    "?".

%% sbutt init — create the identity for this node's data directory.
%%
%% The node would mint one on first start anyway; doing it here first means
%% the id is known (and can be backed up) before anything runs, and that
%% the directory the node will use is the one you meant.  Refuses wherever
%% the node itself would refuse: a directory that held an identity before
%% and has lost its secret is a lost key, not a new node.
cmd_init() ->
    init_paths(),
    Repo = binary_to_list(config:ssb_repo_loc()),
    Secret = Repo ++ "secret",
    case filelib:is_regular(Secret) of
        true ->
            case keys:check_secret(Secret) of
                {ok, Id} ->
                    io:format("Already initialised: ~s~n  data: ~s~n", [Id, Repo]);
                {error, Reason} ->
                    die("~s exists but is unusable (~p); not touching it.~n",
                        [Secret, Reason])
            end;
        false ->
            case keys:prior_identity(Repo) of
                {previous, Evidence} ->
                    die("~s has no secret but was already in use (~0p).~n"
                        "Restore its secret rather than creating a new "
                        "identity over it, or set SSB_DATA to a fresh "
                        "directory.~n", [Repo, Evidence]);
                none ->
                    {ok, _} = keys:start_link(),
                    io:format("Created ~s~n  data: ~s~n"
                              "Back up ~s now: it IS the identity, and "
                              "nothing can recover it.~n",
                              [keys:pub_key_disp(), Repo, Secret])
            end
    end.

%% sbutt init --check — exit 0 when the data directory holds a usable
%% identity, 1 otherwise.  Silent; for scripts (bin/install-service).
cmd_init_check() ->
    init_paths(),
    Secret = binary_to_list(config:ssb_repo_loc()) ++ "secret",
    case filelib:is_regular(Secret) andalso keys:check_secret(Secret) of
        {ok, _} -> erlang:halt(0);
        _       -> erlang:halt(1)
    end.

%% sbutt init --from DIR — adopt an existing erlbutt data directory.
%%
%% DIR is a .ssberl, or a directory holding one (an old SSB_HOME).  The
%% copy is checked before and after: the source must have a usable secret,
%% must not be in use by a node, and must not be from a newer erlbutt; the
%% destination must not already be anyone's.  It copies rather than moves,
%% so the source is a rollback until you delete it — but it holds the same
%% identity, so it must never run again alongside this one.
cmd_init_from(Src0) ->
    init_paths(),
    Dest = binary_to_list(config:ssb_repo_loc()),
    Src = adopt_source(Src0),
    same_dir(Src, Dest) andalso
        die("~s is already this node's data directory.~n", [Src]),
    Id = case keys:check_secret(filename:join(Src, "secret")) of
             {ok, I} -> I;
             {error, R} -> die("The secret in ~s is unusable: ~p~n", [Src, R])
         end,
    case store_lock:holder(Src) of
        {live, Holder} ->
            die("~s is in use by a running node (~0p).~n"
                "Stop it first.  If it is truly gone (e.g. it crashed on "
                "another machine), delete ~s/LOCK.~n", [Src, Holder, Src]);
        _ ->
            ok
    end,
    case read_data_version(Src) of
        V when is_integer(V) ->
            V > data_version:current() andalso
                die("~s was written by a newer erlbutt (data version ~p; "
                    "this one understands ~p).  Upgrade first.~n",
                    [Src, V, data_version:current()]);
        _ ->
            ok
    end,
    case filelib:is_regular(filename:join(Dest, "secret")) of
        true ->
            {ok, Existing} = keys:check_secret(filename:join(Dest, "secret")),
            die("~s already holds the identity ~s.~n"
                "Move it aside first if you mean to replace it.~n",
                [Dest, Existing]);
        false ->
            ok
    end,
    has_files(Dest) andalso
        die("~s is not empty.  Move it aside, or set SSB_DATA to an "
            "empty directory.~n", [Dest]),
    io:format("Copying ~s~n     to ~s ...~n", [Src, Dest]),
    copy_tree(Src, Dest),
    _ = file:delete(filename:join(Dest, "LOCK")),
    ok = file:change_mode(filename:join(Dest, "secret"), 8#600),
    case keys:check_secret(filename:join(Dest, "secret")) of
        {ok, Id} ->
            io:format("Adopted ~s~n  data: ~s~n"
                      "~s still holds the same identity.  Keep it only as a "
                      "cold backup: never run a node on it again while this "
                      "one exists.~n", [Id, Dest, Src]);
        Other ->
            die("Copy finished but the secret in ~s does not verify (~p).~n",
                [Dest, Other])
    end.

%% The .ssberl itself, or a directory with one in it.  A JS ssb directory
%% has a secret too, but its data is a flume log, which is a conversion.
adopt_source(Dir0) ->
    Dir = filename:absname(Dir0),
    Nested = filename:join(Dir, ".ssberl"),
    Src = case {filelib:is_regular(filename:join(Dir, "secret")),
                filelib:is_regular(filename:join(Nested, "secret"))} of
              {true, _}      -> Dir;
              {false, true}  -> Nested;
              {false, false} -> die("No secret in ~s (or ~s).~n", [Dir, Nested])
          end,
    filelib:is_dir(filename:join(Src, "flume")) andalso
        die("~s looks like a JS ssb directory (it has flume/), not an "
            "erlbutt one.  See doc/guide/moving-from-ssb.md.~n", [Src]),
    Src.

same_dir(A, B) ->
    real(A) =:= real(B).

real(Dir) ->
    {ok, Cwd} = file:get_cwd(),
    try ok = file:set_cwd(Dir), {ok, R} = file:get_cwd(), R
    catch _:_ -> filename:absname(Dir)
    after file:set_cwd(Cwd)
    end.

read_data_version(Dir) ->
    case file:read_file(filename:join(Dir, "data_version")) of
        {ok, B} -> try binary_to_integer(string:trim(B)) catch _:_ -> bad end;
        _       -> none
    end.

%% Any regular file at all.  The empty feeds/ and blobs/ directories that
%% config creates on start do not make a directory "in use".
has_files(Dir) ->
    try
        filelib:fold_files(Dir, ".*", true,
                           fun(_, _) -> throw(found) end, false)
    catch throw:found -> true
    end.

%% cp, not a copy loop: the data can be tens of gigabytes, and cp keeps
%% modes and times (-p) and copies symlinks as links.  "Src/." copies the
%% contents into Dest, which BSD and GNU cp both understand.
copy_tree(Src, Dest) ->
    ok = filelib:ensure_dir(filename:join(Dest, "x")),
    Cp = os:find_executable("cp"),
    Port = open_port({spawn_executable, Cp},
                     [exit_status, stderr_to_stdout,
                      {args, ["-Rp", filename:join(Src, "."), Dest]}]),
    case collect(Port, []) of
        {0, _} -> ok;
        {N, Out} -> die("cp failed (~p): ~s~n", [N, Out])
    end.

collect(Port, Acc) ->
    receive
        {Port, {data, D}}        -> collect(Port, [Acc, D]);
        {Port, {exit_status, N}} -> {N, lists:flatten(Acc)}
    end.

die(Fmt, Args) ->
    io:format(standard_error, Fmt, Args),
    erlang:halt(1).

cmd_whoami(Peer) ->
    case ssb_peer:rpc_call(Peer, [<<"whoami">>], <<"async">>) of
        {ok, Body} ->
            io:format("~s~n", [Body]);
        Err ->
            io:format("Error: ~p~n", [Err])
    end.

cmd_ping(Peer) ->
    case ssb_peer:rpc_call(Peer, [<<"gossip">>, <<"ping">>], <<"duplex">>) of
        {ok, Body} ->
            io:format("pong: ~s~n", [Body]);
        Err ->
            io:format("Error: ~p~n", [Err])
    end.

cmd_publish(Peer, Args) ->
    KVs = parse_kv(Args, []),
    Type = proplists:get_value(type, KVs, "post"),
    Text = proplists:get_value(text, KVs, ""),
    Content = {[{<<"type">>, list_to_binary(Type)},
                {<<"text">>, list_to_binary(Text)}]},
    case ssb_peer:rpc_call(Peer, [<<"publish">>], <<"async">>, [Content]) of
        {ok, Body} ->
            io:format("~s~n", [Body]);
        Err ->
            io:format("Error: ~p~n", [Err])
    end.

%% Publish an "about" message describing our own feed: name, description and
%% an avatar image. The image is stored as a content-addressed blob (in the
%% repo blob dir shared with the running node) and referenced by its hash.
cmd_about(Peer, Args) ->
    KVs    = parse_kv(Args, []),
    Self   = keys:pub_key_disp(),
    Base   = [{<<"type">>, <<"about">>}, {<<"about">>, Self}],
    Fields = Base
        ++ opt_field(<<"name">>, proplists:get_value(name, KVs))
        ++ opt_field(<<"description">>, proplists:get_value(description, KVs))
        ++ image_field(proplists:get_value(image, KVs)),
    case Fields of
        Base ->
            io:format("Nothing to set: pass at least one of "
                      "--name, --description, --image~n"),
            erlang:halt(1);
        _ ->
            Content = {Fields},
            case ssb_peer:rpc_call(Peer, [<<"publish">>], <<"async">>, [Content]) of
                {ok, Body} -> io:format("~s~n", [Body]);
                Err        -> io:format("Error: ~p~n", [Err])
            end
    end.

%%% Glimpses ---------------------------------------------------------------
%%
%% A glimpse is what this feed says about itself, for somebody at the edge
%% of the graph deciding whether to replicate it.  The node assembles the
%% payload (profile, recent posts, channels); the only thing that has to
%% come from a person is the statement, which is the part no index can
%% write for them.
%%
%% Publishing again replaces nothing: each glimpse is an ordinary message
%% and the newest wins, so `glimpse publish` is safe to re-run whenever
%% the statement stops being true.

cmd_glimpse_publish(Peer, Args) ->
    KVs  = parse_kv(Args, []),
    Opts = opt_field(<<"statement">>, proplists:get_value(statement, KVs)),
    case rpc_json(Peer, [<<"glimpses">>, <<"publish">>], [{Opts}]) of
        {ok, Body} -> io:format("~s~n", [Body]);
        Err        -> io:format("Error: ~p~n", [Err])
    end.

cmd_glimpse_show(Peer, Id) ->
    case rpc_json(Peer, [<<"glimpses">>, <<"get">>],
                  [list_to_binary_id(Id)]) of
        {ok, Body} -> io:format("~s~n", [Body]);
        Err        -> io:format("Error: ~p~n", [Err])
    end.

cmd_glimpse_edge(Peer) ->
    case rpc_json(Peer, [<<"glimpses">>, <<"edge">>], []) of
        {ok, Body} -> io:format("~s~n", [Body]);
        Err        -> io:format("Error: ~p~n", [Err])
    end.

cmd_glimpse_act(Peer, Method, Id) ->
    case rpc_json(Peer, [<<"glimpses">>, Method], [list_to_binary_id(Id)]) of
        {ok, Body} -> io:format("~s~n", [Body]);
        Err        -> io:format("Error: ~p~n", [Err])
    end.

rpc_json(Peer, Name, Args) ->
    ssb_peer:rpc_call(Peer, Name, <<"async">>, Args).

list_to_binary_id(Id) when is_list(Id)   -> list_to_binary(Id);
list_to_binary_id(Id) when is_binary(Id) -> Id.

opt_field(_Key, undefined) -> [];
opt_field(Key, Value)      -> [{Key, list_to_binary(Value)}].

%% Read the image file, store it as a blob, and return [{<<"image">>, Ref}].
image_field(undefined) -> [];
image_field(Path) ->
    case file:read_file(Path) of
        {ok, Data} ->
            {ok, _} = blobs:start_link(),
            BlobId  = blobs:store(Data),
            io:format("stored avatar blob ~s~n", [BlobId]),
            [{<<"image">>, BlobId}];
        {error, Reason} ->
            io:format("Cannot read image ~s: ~p~n", [Path, Reason]),
            erlang:halt(1)
    end.

cmd_get(Peer, Key) ->
    case ssb_peer:rpc_call(Peer, [<<"get">>], <<"async">>, [list_to_binary(Key)]) of
        {ok, Body} ->
            io:format("~s~n", [Body]);
        Err ->
            io:format("Error: ~p~n", [Err])
    end.

%% Ask the running node to mint a pub invite code for clients reaching us at
%% Host:Port. The node stores the invite keypair in its own invite_store so it
%% can later validate the redemption (invite.use); creating it in this escript's
%% process would store it in a store the node never sees.
cmd_invite_create(Peer, Host, Port) ->
    Args = [list_to_binary(Host), Port],
    case ssb_peer:rpc_call(Peer, [<<"invite">>, <<"create">>], <<"async">>, Args) of
        {ok, Body} ->
            io:format("~s~n", [Body]);
        Err ->
            io:format("Error: ~p~n", [Err])
    end.

cmd_log(Peer) ->
    case ssb_peer:rpc_stream_call(Peer, [<<"createLogStream">>], []) of
        {ok, Bodies} ->
            lists:foreach(fun(B) -> io:format("~s~n", [B]) end, Bodies);
        Err ->
            io:format("Error: ~p~n", [Err])
    end.

%% Print each message as it arrives.  This used to use rpc_stream_call/3,
%% which accumulates the whole history and returns it as one list — so
%% nothing reached stdout until the last message had been fetched, and with
%% `--limit` defaulting to -1 (unlimited) that is the entire feed.  At a
%% terminal it looked slow; through a pipe it looked hung, because Erlang
%% block-buffers stdout when it is not a tty, so the buffer did not even
%% flush until the end.  rpc_stream_call also imposes a single 30s call
%% timeout on the whole fetch, which a long feed will exceed.
%%
%% open_source/4 delivers frames as they arrive instead, so output starts
%% immediately, memory stays flat, and the timeout below is per-frame
%% (idle) rather than for the entire history.
cmd_hist(Peer, Id, Limit) ->
    Args = [{[{<<"id">>, list_to_binary(Id)},
              {<<"limit">>, Limit},
              {<<"keys">>, true}]}],
    case ssb_peer:open_source(Peer, [<<"createHistoryStream">>], Args, self()) of
        {ok, Ref} ->
            stream_hist(Ref);
        Err ->
            io:format("Error: ~p~n", [Err])
    end.

stream_hist(Ref) ->
    receive
        {stream_data, Ref, Body} ->
            io:format("~s~n", [Body]),
            stream_hist(Ref);
        {stream_done, Ref} ->
            ok
    after ?STREAM_IDLE_MS ->
        %% stderr, so a stalled stream does not inject a non-JSON line into
        %% a pipeline that is feeding jq
        io:format(standard_error,
                  "sbutt: no data for ~ps, giving up~n", [?STREAM_IDLE_MS div 1000]),
        ok
    end.

%%% Helpers ----------------------------------------------------------------

parse_kv(["--type", V | Rest], Acc)        -> parse_kv(Rest, [{type, V} | Acc]);
parse_kv(["--text", V | Rest], Acc)        -> parse_kv(Rest, [{text, V} | Acc]);
parse_kv(["--name", V | Rest], Acc)        -> parse_kv(Rest, [{name, V} | Acc]);
parse_kv(["--description", V | Rest], Acc) -> parse_kv(Rest, [{description, V} | Acc]);
parse_kv(["--image", V | Rest], Acc)       -> parse_kv(Rest, [{image, V} | Acc]);
parse_kv(["--statement", V | Rest], Acc)   -> parse_kv(Rest, [{statement, V} | Acc]);
parse_kv([_ | Rest], Acc)                  -> parse_kv(Rest, Acc);
parse_kv([], Acc)                          -> Acc.

usage() ->
    io:format("Usage: sbot <command> [args...]~n~n"),
    io:format("Commands:~n"),
    io:format("  init                          Create this node's identity~n"),
    io:format("  init --from DIR               Adopt an existing .ssberl (copied)~n"),
    io:format("  init --check                  Exit 0 if there is an identity~n"),
    io:format("  install-service --user|--system [...]~n"),
    io:format("                                Run this release as a service~n"),
    io:format("                                (bin/install-service --help)~n"),
    io:format("  version                       Show sbutt's and the node's version~n"),
    io:format("  whoami                        Show local SSB identity~n"),
    io:format("  id                            Alias for whoami~n"),
    io:format("  ping                          Ping local erlbutt node~n"),
    io:format("  publish --type T --text TEXT  Publish a message~n"),
    io:format("  about [--name N] [--description D] [--image PATH]~n"),
    io:format("                                Set own profile name/description/avatar~n"),
    io:format("  glimpse publish [--statement S]~n"),
    io:format("                                Publish what this feed says about itself~n"),
    io:format("  glimpse show [FEEDID]         Show a glimpse (default: your own)~n"),
    io:format("  glimpse edge                  Glimpses staged from the graph's edge~n"),
    io:format("  glimpse promote FEEDID        Start replicating a feed, locally~n"),
    io:format("  glimpse demote FEEDID         Stop replicating it~n"),
    io:format("  get MSGKEY                    Fetch a message by key~n"),
    io:format("  invite create HOST PORT       Mint a pub invite code~n"),
    io:format("  log                           Stream all messages~n"),
    io:format("  feed                          Alias for log~n"),
    io:format("  hist --id FEEDID [--limit N]  Stream one feed's history~n"),
    io:format("  health                        Node/view/store health report~n"),
    io:format("  census encoding [--limit N]   Count stored messages that cannot~n"),
    io:format("                                be encoded for a client (reads the~n"),
    io:format("                                logs directly; no node needed)~n"),
    io:format("  export DIR [FEEDID ...]       Write feeds (default: your own) and~n"),
    io:format("                                their blobs to a new directory DIR~n"),
    io:format("                                (reads the store directly)~n"),
    io:format("  import DIR                    Verify a bundle and load what is new~n"),
    io:format("                                into the running node~n"),
    io:format("  gc plan [--grace DAYS] [--top N|all] [--no-record]~n"),
    io:format("                                Feeds outside the replication set and~n"),
    io:format("                                what removing them would touch~n"),
    io:format("                                (removes nothing)~n"),
    io:format("  gc run [--grace DAYS] [--keep-views] [--yes]~n"),
    io:format("                                Move the eligible feeds into a~n"),
    io:format("                                quarantine (node stopped)~n"),
    io:format("  gc restore STAMP              Put a quarantine back (feeds: node~n"),
    io:format("                                stopped; blobs: node running)~n"),
    io:format("  gc list                       List quarantines~n"),
    io:format("  gc purge STAMP                Delete a quarantine for good~n"),
    io:format("  gc blobs run [--grace DAYS] [--yes]~n"),
    io:format("                                Move them into a quarantine~n"),
    io:format("                                (node running)~n"),
    io:format("  gc blobs plan [--grace DAYS] [--top N|all]~n"),
    io:format("                                Blobs nothing references any more~n"),
    io:format("                                (removes nothing)~n").
