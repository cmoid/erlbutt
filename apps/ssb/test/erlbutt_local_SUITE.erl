%% SPDX-License-Identifier: GPL-2.0-only
%%
%% Copyright (C) 2026 Commonwealth of Scuttlebutt
%%
%% The local socket: muxrpc for the node's owner over a Unix socket, with
%% no handshake and no box-stream (ssb_app:start_local_listener/1, ssb_peer
%% local = true).  Each case talks raw muxrpc to an isolated peer node, the
%% way an embedding app or a local client would.
-module(erlbutt_local_SUITE).

-export([all/0, init_per_suite/1, end_per_suite/1,
         init_per_testcase/2, end_per_testcase/2]).
-export([whoami_is_the_node/1,
         owner_can_publish_and_stream/1,
         socket_is_owner_only_and_cleaned_up/1,
         long_path_binds_relative_to_cwd/1,
         off_by_default/1]).

-include_lib("common_test/include/ct.hrl").
-include_lib("eunit/include/eunit.hrl").

all() ->
    [whoami_is_the_node,
     owner_can_publish_and_stream,
     socket_is_owner_only_and_cleaned_up,
     long_path_binds_relative_to_cwd,
     off_by_default].

init_per_suite(Config) ->
    ok = ssb_ct_helper:ensure_distributed(),
    Config.

end_per_suite(Config) ->
    Config.

%% A fresh node per case, with its socket under /tmp: the CT data dirs are
%% too long for a Unix socket address (see long_path_binds_relative_to_cwd).
init_per_testcase(off_by_default, Config) ->
    start(Config, []);
init_per_testcase(long_path_binds_relative_to_cwd, Config) ->
    Config;
init_per_testcase(_Case, Config) ->
    Sock = "/tmp/ebl_" ++ integer_to_list(erlang:unique_integer([positive])) ++ ".sock",
    start([{sock, Sock} | Config], [{local_socket, Sock}]).

end_per_testcase(_Case, Config) ->
    case ?config(peer, Config) of
        undefined -> ok;
        Peer -> catch peer:stop(Peer)
    end,
    %% peer:stop/1 kills the node without stopping ssb, so ranch never
    %% removes the socket file.
    case ?config(sock, Config) of
        undefined -> ok;
        Sock -> _ = file:delete(Sock)
    end,
    Config.

start(Config, Env) ->
    Name = list_to_atom("ebl" ++ integer_to_list(erlang:unique_integer([positive]))),
    Home = filename:join(?config(priv_dir, Config), atom_to_list(Name)),
    {ok, Peer, Node} = ssb_ct_helper:start_ssb_node(Name, Home, 0,
                                                    ssb_ct_helper:pa_args(), Env),
    [{peer, Peer}, {node, Node} | Config].

%%%===================================================================
%%% Cases
%%%===================================================================

whoami_is_the_node(Config) ->
    C = connect(?config(sock, Config)),
    {ok, Reply} = call(C, 1, [<<"whoami">>], []),
    Me = rpc:call(?config(node, Config), keys, pub_key_disp, []),
    ?assertEqual(Me, maps:get(<<"id">>, Reply)),
    gen_tcp:close(C).

%% publish is owner-only, so this is the class check as well as the
%% transport: a local connection is the node's owner.  Then a source stream
%% back over the same connection.
owner_can_publish_and_stream(Config) ->
    C = connect(?config(sock, Config)),
    {ok, Msg} = call(C, 1, [<<"publish">>], [#{<<"type">> => <<"post">>,
                                             <<"text">> => <<"from the local socket">>}]),
    Value = maps:get(<<"value">>, Msg),
    Me = rpc:call(?config(node, Config), keys, pub_key_disp, []),
    ?assertEqual(Me, maps:get(<<"author">>, Value)),
    ?assertEqual(1, maps:get(<<"sequence">>, Value)),
    {ok, Items} = source(C, 2, [<<"createHistoryStream">>], [#{<<"id">> => Me}]),
    ?assertMatch([#{<<"value">> := #{<<"content">> := #{<<"text">> := <<"from the local socket">>}}}],
                 Items),
    gen_tcp:close(C).

socket_is_owner_only_and_cleaned_up(Config) ->
    Sock = ?config(sock, Config),
    {ok, Info} = file:read_file_info(Sock),
    ?assertEqual(8#600, element(8, Info) band 8#777),
    ok = rpc:call(?config(node, Config), application, stop, [ssb]),
    ?assertEqual({error, enoent}, file:read_file_info(Sock)).

%% A socket address holds about 104 bytes of path.  Longer than that, the
%% node binds the name relative to its working directory when the socket
%% sits directly in it — the iOS arrangement, where an app's data
%% directory is longer than the limit — and a client there connects with
%% the same short name.
long_path_binds_relative_to_cwd(Config) ->
    Name = list_to_atom("ebl" ++ integer_to_list(erlang:unique_integer([positive]))),
    Home = filename:join(?config(priv_dir, Config), atom_to_list(Name)),
    Data = filename:join(Home, lists:duplicate(60, $d)),
    Sock = filename:join(Data, "erlbutt.sock"),
    ?assert(length(Sock) >= 104),
    ok = filelib:ensure_dir(Sock),
    {ok, Peer, Node} = peer:start(#{name => Name, args => ssb_ct_helper:pa_args()}),
    try
        ok = rpc:call(Node, file, set_cwd, [Data]),
        ok = rpc:call(Node, application, set_env, [ssb, ssb_home, Home]),
        ok = rpc:call(Node, application, set_env, [ssb, port, 0]),
        ok = rpc:call(Node, application, set_env, [ssb, local_socket, Sock]),
        {ok, _} = rpc:call(Node, application, ensure_all_started, [ssb]),
        {ok, Cwd} = file:get_cwd(),
        ok = file:set_cwd(Data),
        C = try connect("erlbutt.sock") after file:set_cwd(Cwd) end,
        {ok, Reply} = call(C, 1, [<<"whoami">>], []),
        ?assertEqual(rpc:call(Node, keys, pub_key_disp, []), maps:get(<<"id">>, Reply)),
        gen_tcp:close(C)
    after
        peer:stop(Peer)
    end.

off_by_default(Config) ->
    Node = ?config(node, Config),
    ?assertEqual(undefined, rpc:call(Node, config, local_socket, [])),
    Listeners = rpc:call(Node, ranch, info, []),
    ?assert(maps:is_key(erlbutt_listener, Listeners)),
    ?assertNot(maps:is_key(erlbutt_local, Listeners)).

%%%===================================================================
%%% A minimal muxrpc client: 9-byte header, then the body.
%%% Header: flags (stream 8, end/error 4, type 2 = JSON), length, req.
%%%===================================================================

connect(Path) ->
    {ok, C} = gen_tcp:connect({local, Path}, 0, [binary, {active, false}], 5000),
    C.

send(C, Req, Flags, Body) ->
    ok = gen_tcp:send(C, <<Flags:8, (byte_size(Body)):32, Req:32/signed, Body/binary>>).

recv(C) ->
    {ok, <<Flags:8, Len:32, Req:32/signed>>} = gen_tcp:recv(C, 9, 5000),
    {ok, Body} = case Len of 0 -> {ok, <<>>}; _ -> gen_tcp:recv(C, Len, 5000) end,
    {Flags, Req, Body}.

request(Name, Args, Type) ->
    iolist_to_binary(json:encode(#{<<"name">> => Name, <<"args">> => Args,
                                   <<"type">> => Type})).

call(C, Req, Name, Args) ->
    send(C, Req, 2, request(Name, Args, <<"async">>)),
    {Flags, Resp, Body} = recv(C),
    ?assertEqual(-Req, Resp),
    case Flags band 4 of
        0 -> {ok, json:decode(Body)};
        _ -> {error, Body}
    end.

source(C, Req, Name, Args) ->
    send(C, Req, 8 bor 2, request(Name, Args, <<"source">>)),
    collect(C, Req, []).

collect(C, Req, Acc) ->
    {Flags, Resp, Body} = recv(C),
    ?assertEqual(-Req, Resp),
    case Flags band 4 of
        0 -> collect(C, Req, [json:decode(Body) | Acc]);
        _ -> {ok, lists:reverse(Acc)}
    end.
