%% SPDX-License-Identifier: GPL-2.0-only
%%
%% Copyright (C) 2023 Charles Moid
-module(ssb_app).

-include_lib("kernel/include/file.hrl").
-behaviour(application).

%% Application callbacks
-export([start/2, prep_stop/1, stop/1]).

-include_lib("ssb/include/ssb.hrl").

-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").
-endif.
%% ===================================================================
%% Application callbacks
%% ===================================================================
start(_StartType, _StartArgs) ->
    LogLevel = application:get_env(ssb, ssb_log_level, notice),
    logger:set_primary_config(level, LogLevel),
    logger:set_module_level(supervisor, error),
    ?LOG(LogLevel, "Log level ~p set from env ~n", [LogLevel]),

    %% Before anything opens a socket or touches the store: refuse to run
    %% against data written by a newer build.  Not binding the port is part
    %% of not running — a half-started node that answers peers while
    %% declining to read its own floors is worse than one that stopped.
    %%
    %% And before even that: one node per data directory (store_lock).
    Dir = ssb_paths:repo_dir(),
    case store_lock:acquire(Dir) of
        ok ->
            case data_version:check() of
                ok ->
                    case start_node(LogLevel) of
                        {ok, _} = Ok -> Ok;
                        Err          -> _ = store_lock:release(Dir), Err
                    end;
                {error, _} = Err ->
                    _ = store_lock:release(Dir),
                    Err
            end;
        {error, {locked, Holder}} = Err ->
            ?SSB_ERROR("REFUSING TO START: ~s is in use by another erlbutt "
                       "node (~p).  Two nodes on one store fork the "
                       "identity.  Stop that one first; if it is truly "
                       "gone, delete ~sLOCK.", [Dir, Holder, Dir]),
            Err;
        {error, Reason} = Err ->
            ?SSB_ERROR("REFUSING TO START: cannot lock ~s: ~p", [Dir, Reason]),
            Err
    end.

start_node(_LogLevel) ->
    Port = application:get_env(ssb, port, 8008),
    catch ranch:stop_listener(erlbutt_listener),
    {ok, _} = ranch:start_listener(erlbutt_listener,
                                   ranch_tcp,
                                   #{socket_opts => [{port, Port}
                                                     | utils:send_timeout_opts()],
                                     max_connections => 10,
                                     num_acceptors => 5},
                                   ssb_peer, []),

    {ok, Sup} = ssb_sup:start_link(),
    %% After the tree: a local client is the owner, and its first call may
    %% need any part of the node.
    ok = start_local_listener(config:local_socket()),
    load_extra_code(os:getenv("SSB_EXTRA_PA", "")),
    {ok, Sup}.

%% Extra code — the maxbutt package's ebin, with distel — is put on the
%% path by `-pa ${SSB_EXTRA_PA}` in vm.args, but a release boots in
%% embedded mode, where nothing on the path loads by being called.  Every
%% maxbutt call from Emacs is then `undef', and distel's own upload of its
%% modules races the first command (Dec 21).  So load them here, once.
%%
%% Only what is not loaded already: a module of the release is never
%% replaced by a same-named one from outside it.  Nothing here may stop
%% the node starting.
load_extra_code(Env) ->
    Mods = [M || M <- extra_modules(Env), code:is_loaded(M) =:= false],
    Loaded = [M || M <- Mods,
                   element(1, catch code:load_file(M)) =:= module],
    case {Mods, Loaded} of
        {[], _} -> ok;
        _ ->
            ?LOG(notice, "Loaded extra code from SSB_EXTRA_PA: ~p~s~n",
                 [Loaded, case Mods -- Loaded of
                              []     -> "";
                              Failed -> io_lib:format(" (failed: ~p)",
                                                      [Failed])
                          end])
    end.

%% The modules in the beam files of the directories named in Env,
%% space-separated as in vm.args.  Missing directories, and the "." the
%% vm.args default puts there, add nothing.
extra_modules(Env) ->
    Dirs = [D || D <- string:lexemes(Env, " "), D =/= "."],
    lists:usort([list_to_atom(filename:basename(F, ".beam"))
                 || D <- Dirs,
                    F <- filelib:wildcard(filename:join(D, "*.beam"))]).

%% The local socket: muxrpc for the node's owner, with no handshake and no
%% box-stream (ssb_peer, local = true).  Off unless {local_socket, Path} is
%% configured, and only ever a Unix socket — never a TCP port, which would
%% hand owner access to the network.  Its protection is the file system:
%% the socket is made owner-only (0600), and on a phone it lives in the
%% app's sandbox.
start_local_listener(undefined) ->
    ok;
start_local_listener(Path) ->
    catch ranch:stop_listener(erlbutt_local),
    ok = filelib:ensure_dir(Path),
    %% A socket file left by a node that did not stop cleanly makes the
    %% listen fail with eaddrinuse; nothing can be listening on it, since
    %% the store lock already proved no other node runs on this data.
    _ = file:delete(Path),
    Bind = case bind_path(Path) of
               {ok, B} -> B;
               {error, Why} -> ?SSB_ERROR("no local socket: ~s", [Why]),
                               error({local_socket, Why})
           end,
    {ok, _} = ranch:start_listener(erlbutt_local,
                                   ranch_tcp,
                                   #{socket_opts => [{ip, {local, Bind}},
                                                     {port, 0}
                                                     | utils:send_timeout_opts()],
                                     max_connections => 10,
                                     num_acceptors => 2},
                                   ssb_peer, [local]),
    ok = file:change_mode(Path, 8#600),
    ?SSB_INFO("local socket at ~s~n", [Path]),
    ok.

%% What to bind.  A Unix socket address holds at most 104 bytes of path
%% on macOS and iOS (108 on Linux), and an app's data directory on a phone
%% is longer than that.  The limit is on the string passed, not on where
%% it leads, so a path too long to bind is bound relative to the working
%% directory instead, when the socket sits directly in it — on iOS the
%% embedding app sets the working directory to the data directory, and its
%% own client, in the same process, connects to the same short name.
bind_path(Path0) ->
    Path = unicode:characters_to_list(Path0),
    case length(Path) < 104 of
        true -> {ok, Path};
        false ->
            {ok, Cwd} = file:get_cwd(),
            case same_dir(filename:dirname(Path), Cwd) of
                true -> {ok, filename:basename(Path)};
                false -> {error, io_lib:format(
                           "~s is too long for a Unix socket address (~w bytes; "
                           "the limit is 103): use a shorter path, or run the "
                           "node with its working directory set to ~s",
                           [Path, length(Path), filename:dirname(Path)])}
            end
    end.

%% By identity, not by spelling: on iOS /var is a link to /private/var,
%% so the app's home and getcwd() can name one directory two ways.
same_dir(A, B) ->
    case {file:read_file_info(A), file:read_file_info(B)} of
        {{ok, #file_info{major_device = D, inode = I}},
         {ok, #file_info{major_device = D, inode = I}}} -> true;
        _ -> false
    end.

%% Before the supervision tree goes: end the connections.  They are not
%% in it (inbound ones are ranch's, outbound ones are started unlinked by
%% peer_dialer), so they used to outlive keys and the feed processes and
%% each one crashed on the way down — noproc on keys, {shutdown, ...} from
%% a feed it was mid-call to — burying a stop in crash reports (pub
%% error.log, Dec 20).
prep_stop(State) ->
    catch ranch:stop_listener(erlbutt_listener),
    catch ranch:stop_listener(erlbutt_local),
    Peers = try peer_registry:all() catch _:_ -> [] end,
    [exit(Pid, shutdown) || {_, Pid} <- Peers, is_pid(Pid)],
    State.

stop(_State) ->
    %% ranch deletes the socket file when the listener goes.
    catch ranch:stop_listener(erlbutt_local),
    _ = store_lock:release(ssb_paths:repo_dir()),
    ok.

-ifdef(TEST).

%% Short paths bind as they are; a long one binds by name when it sits in
%% the working directory, and is refused, with a reason, anywhere else.
bind_path_test() ->
    {ok, Cwd} = file:get_cwd(),
    ?assertEqual({ok, "/tmp/erlbutt.sock"}, bind_path(<<"/tmp/erlbutt.sock">>)),
    Long = lists:duplicate(110, $x) ++ ".sock",
    ?assertEqual({ok, Long}, bind_path(filename:join(Cwd, Long))),
    ?assertMatch({error, _}, bind_path(filename:join("/elsewhere", Long))),
    %% the same directory by another name (a link to it) still counts
    Link = "/tmp/ssb_app_cwd_link_" ++ os:getpid(),
    _ = file:delete(Link),
    ok = file:make_symlink(Cwd, Link),
    try
        ?assertEqual({ok, Long}, bind_path(filename:join(Link, Long)))
    after
        file:delete(Link)
    end.

extra_modules_test() ->
    Dir = filename:join("/tmp", "ssb_app_extra_" ++ os:getpid()),
    ok = filelib:ensure_dir(filename:join(Dir, "x")),
    try
        ok = file:write_file(filename:join(Dir, "zz_extra_a.beam"), <<>>),
        ok = file:write_file(filename:join(Dir, "zz_extra_b.beam"), <<>>),
        ok = file:write_file(filename:join(Dir, "notes.txt"), <<>>),
        ?assertEqual([zz_extra_a, zz_extra_b],
                     extra_modules(". " ++ Dir ++ " /no/such/dir")),
        ?assertEqual([], extra_modules("")),
        ?assertEqual([], extra_modules("."))
    after
        [file:delete(F) || F <- filelib:wildcard(filename:join(Dir, "*"))],
        file:del_dir(Dir)
    end.

simple_test() ->
    %% Port 0 asks the OS for an ephemeral one.  This used to take the real
    %% listen port, so the whole suite failed with eaddrinuse whenever a
    %% node happened to be running on the same machine — which is exactly
    %% when you are most likely to be running the tests.
    application:set_env(ssb, port, 0),
    application:ensure_all_started(ssb),
    ?assertNot(undefined == whereis(ssb_sup)),
    application:stop(ssb).

-endif.
