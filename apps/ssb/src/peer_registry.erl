%% SPDX-License-Identifier: GPL-2.0-only
%%
%% Copyright (C) 2026 Charles Moid
%%
%% Tracks active peer connections (inbound and outbound) keyed by raw public
%% key bytes.  Serialises register/2 through a gen_server to avoid TOCTOU;
%% is_connected/1 reads the ETS table directly for a cheap pre-flight check.
-module(peer_registry).

-behaviour(gen_server).

%% Our register/2 and unregister/1 share names with the process-registry
%% BIFs; a local call here always means ours.
-compile({no_auto_import, [register/2, unregister/1]}).

-export([start_link/0,
         register/2,
         unregister/1,
         is_connected/1,
         find/1,
         all/0,
         register_inbound/2,
         unregister/2]).

-export([init/1, handle_call/3, handle_cast/2, handle_info/2,
         terminate/2, code_change/3]).

-include_lib("ssb/include/ssb.hrl").

-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").
-endif.

-define(TAB, peer_connections).

%%%===================================================================
%%% API
%%%===================================================================

start_link() ->
    gen_server:start_link({local, ?MODULE}, ?MODULE, [], []).

%% Register Pid as the active connection for PubKey, one we dialed.
%% Returns ok, or {duplicate, ExistingPid} if already connected.
register(PubKey, Pid) ->
    gen_server:call(?MODULE, {register, PubKey, Pid}).

%% Register Pid, a connection PubKey opened to us.  As register/2, except
%% that when the connection already held is ALSO one PubKey opened, the
%% new one replaces it: the old one is told {superseded, Pid} and goes.
%%
%% A peer dials again when it has given up on its connection, and it can
%% know that long before we do.  A phone that iOS froze for ten minutes,
%% or one that moved from Wi-Fi to cellular, has a dead socket that this
%% end will not notice until a send times out or TCP gives up, and until
%% then every redial was refused as a duplicate: the phone could not
%% reach its pub for as long as the pub kept the corpse.  The peer proved
%% who it is in the handshake, so only that peer can replace its own
%% connection.
%%
%% A connection WE dialed still wins over an inbound one: that is the
%% case where both ends dial at once, and keeping one of the two is the
%% point of the guard.
register_inbound(PubKey, Pid) ->
    gen_server:call(?MODULE, {register_inbound, PubKey, Pid}).

%% Deregister PubKey on connection teardown.  Safe to call with undefined.
unregister(undefined) -> ok;
unregister(PubKey) ->
    gen_server:cast(?MODULE, {unregister, PubKey}).

%% Deregister PubKey only if Pid still holds it: a superseded connection
%% going away must not take its replacement's entry with it.
unregister(undefined, _Pid) -> ok;
unregister(PubKey, Pid) ->
    gen_server:cast(?MODULE, {unregister, PubKey, Pid}).

%% Cheap ETS read — no gen_server round-trip.
is_connected(PubKey) ->
    case ets:lookup(?TAB, PubKey) of
        [{PubKey, Pid}] -> is_process_alive(Pid);
        []              -> false
    end.

%% Return {ok, Pid} if a live connection for PubKey exists, miss otherwise.
find(PubKey) ->
    case ets:lookup(?TAB, PubKey) of
        [{PubKey, Pid}] ->
            case is_process_alive(Pid) of
                true  -> {ok, Pid};
                false -> miss
            end;
        [] ->
            miss
    end.

%% Return [{PubKey, Pid}] for all currently registered connections.
all() ->
    ets:tab2list(?TAB).

%%%===================================================================
%%% gen_server callbacks
%%%===================================================================

%% State: the connections registered as inbound, Pid => monitor.
init([]) ->
    ets:new(?TAB, [set, named_table, public]),
    {ok, #{}}.

handle_call({register_inbound, PubKey, Pid}, _From, Inbound) ->
    case ets:lookup(?TAB, PubKey) of
        [{PubKey, Existing}] when is_map_key(Existing, Inbound) ->
            case is_process_alive(Existing) of
                true ->
                    ?SSB_INFO("peer_registry: ~s reconnected; replacing "
                              "its earlier connection~n",
                              [utils:display_pub(PubKey)]),
                    Existing ! {superseded, Pid};
                false ->
                    ok
            end,
            {reply, ok, add_inbound(PubKey, Pid, Inbound)};
        [{PubKey, Existing}] ->
            case is_process_alive(Existing) of
                true  -> {reply, {duplicate, Existing}, Inbound};
                false -> {reply, ok, add_inbound(PubKey, Pid, Inbound)}
            end;
        [] ->
            {reply, ok, add_inbound(PubKey, Pid, Inbound)}
    end;

handle_call({register, PubKey, Pid}, _From, State) ->
    Reply = case ets:lookup(?TAB, PubKey) of
        [{PubKey, Existing}] ->
            case is_process_alive(Existing) of
                true  -> {duplicate, Existing};
                false ->
                    ets:insert(?TAB, {PubKey, Pid}),
                    ok
            end;
        [] ->
            ets:insert(?TAB, {PubKey, Pid}),
            ok
    end,
    {reply, Reply, State};

handle_call(_Request, _From, State) ->
    {reply, ok, State}.

handle_cast({unregister, PubKey, Pid}, State) ->
    ets:delete_object(?TAB, {PubKey, Pid}),
    {noreply, State};

handle_cast({unregister, PubKey}, State) ->
    ets:delete(?TAB, PubKey),
    {noreply, State};

handle_cast(_Msg, State) ->
    {noreply, State}.

handle_info({'DOWN', _Ref, process, Pid, _}, Inbound) ->
    {noreply, maps:remove(Pid, Inbound)};

handle_info(_Info, State) ->
    {noreply, State}.

add_inbound(PubKey, Pid, Inbound) ->
    ets:insert(?TAB, {PubKey, Pid}),
    Inbound#{Pid => monitor(process, Pid)}.

terminate(_Reason, _State) ->
    ok.

code_change(_OldVsn, State, _Extra) ->
    {ok, State}.

%%%===================================================================
%%% Tests
%%%===================================================================

-ifdef(TEST).

%% A stand-in connection: reports {superseded, New} to the test, then exits.
conn(Test) ->
    spawn(fun() ->
                  receive
                      {superseded, New} -> Test ! {superseded, self(), New};
                      stop -> ok
                  end
          end).

registry_test_() ->
    {foreach,
     fun() -> {ok, P} = start_link(), unlink(P), P end,
     fun(P) -> Ref = monitor(process, P), exit(P, kill),
               receive {'DOWN', Ref, _, _, _} -> ok end end,
     [fun reconnect_replaces_own_inbound/0,
      fun dialed_connection_wins_over_inbound/0,
      fun inbound_does_not_replace_dialed/0,
      fun superseded_unregister_keeps_replacement/0,
      fun dead_entry_is_replaced/0]}.

reconnect_replaces_own_inbound() ->
    Old = conn(self()),
    New = conn(self()),
    ok = register_inbound(<<"k">>, Old),
    ok = register_inbound(<<"k">>, New),
    receive {superseded, Old, New} -> ok after 1000 -> error(not_told) end,
    ?assertEqual({ok, New}, find(<<"k">>)).

dialed_connection_wins_over_inbound() ->
    Dialed = conn(self()),
    In = conn(self()),
    ok = register(<<"k">>, Dialed),
    ?assertEqual({duplicate, Dialed}, register_inbound(<<"k">>, In)),
    ?assertEqual({ok, Dialed}, find(<<"k">>)),
    receive {superseded, _, _} -> error(told) after 50 -> ok end.

inbound_does_not_replace_dialed() ->
    In = conn(self()),
    Dialed = conn(self()),
    ok = register_inbound(<<"k">>, In),
    ?assertEqual({duplicate, In}, register(<<"k">>, Dialed)).

%% The superseded connection's terminate runs after its replacement is
%% registered; it must not remove the replacement.
superseded_unregister_keeps_replacement() ->
    Old = conn(self()),
    New = conn(self()),
    ok = register_inbound(<<"k">>, Old),
    ok = register_inbound(<<"k">>, New),
    unregister(<<"k">>, Old),
    _ = sys:get_state(?MODULE),
    ?assertEqual({ok, New}, find(<<"k">>)),
    unregister(<<"k">>, New),
    _ = sys:get_state(?MODULE),
    ?assertEqual(miss, find(<<"k">>)).

dead_entry_is_replaced() ->
    Dead = spawn(fun() -> ok end),
    Ref = monitor(process, Dead),
    receive {'DOWN', Ref, _, _, _} -> ok end,
    ok = register(<<"k">>, Dead),
    New = conn(self()),
    ?assertEqual(ok, register_inbound(<<"k">>, New)),
    ?assertEqual({ok, New}, find(<<"k">>)).

-endif.
