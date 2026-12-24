%% SPDX-License-Identifier: GPL-2.0-only
%%
%% Copyright (C) 2026 Charles Moid
%%
%% Ingest benchmark: what storing a received message costs, stage by
%% stage.  Run with `make bench`; it is not part of `make ct`, because it
%% measures rather than asserts and takes a while.
%%
%% Each message goes the way EBT takes it (ebt:store_message/1): decode
%% the value JSON with the signature check, find the feed process, then
%% ssb_feed:store_msg_checked/2, which checks the format again, appends
%% to the log and journal, and fans the message out to every view.  The
%% node is the real one, ssb and silkpurse with all their views, in a
%% fresh data directory.
%%
%% Stages, each in microseconds per message:
%%
%%   decode          message:decode_value/2 + msg_format:check/1
%%   store, no views store_msg_checked/2 with view ingest paused
%%   store, live     store_msg_checked/2 with every view current
%%   views           the difference between those two
%%   live, traced    view_manager traced while storing live: time inside
%%                   its ingest call, and inside each view's view_entry/1
%%                   (which includes waiting on ssb_store); and the pages
%%                   SQLite wrote to store.db's WAL per message
%%   rebuild alone   each view rebuilt on its own from the store, less
%%                   the time to read and decode the store
%%
%% The corpus is two halves of the same shape with different authors: the
%% first is stored with views paused and then used to rebuild each view
%% in turn; the second is stored live on top of it, its first part
%% untraced for the totals and the rest traced.
%%
%% Corpus:
%%   synthetic (default)  BENCH_AUTHORS authors (40), BENCH_MSGS messages
%%                        per half (4000); a fixed mix of posts, replies,
%%                        votes, follows, abouts, channel subscriptions
%%                        and private messages, from a fixed seed.
%%   BENCH_FEEDS=Dir      real messages, read from a feeds directory
%%                        (a node's .ssberl/feeds, or a copy of one).
%%                        Read only, through feed_store's cursor, so the
%%                        node may be running.  Takes up to
%%                        BENCH_FEED_MSGS messages (200) from each of up
%%                        to BENCH_FEED_LIMIT feeds (400), in directory
%%                        order.
%%   BENCH_SAMPLE=File    real messages: term_to_binary of a list of
%%                        stored {key,value,timestamp} envelopes or bare
%%                        value JSON.
%%
%% Real feeds are kept from sequence 1 up to their first gap, since the
%% chain check refuses anything else; an archived feed whose live part
%% starts later is dropped.
%%
%% BENCH_PRAGMA="PRAGMA ...;" runs SQL on store.db before measuring, to
%% try a setting without changing ssb_store.  (The traced pass sets
%% wal_autocheckpoint itself, so leave that one to the untraced totals.)
%%
%% Results are printed and written to _build/test/bench-latest.txt.
-module(erlbutt_bench_SUITE).

-include_lib("common_test/include/ct.hrl").
-include_lib("ssb/include/ssb.hrl").

-export([all/0, suite/0, init_per_suite/1, end_per_suite/1]).
-export([ingest/1]).

-define(TEST_PORT, 8031).

suite() -> [{timetrap, {minutes, 60}}].

all() -> [ingest].

init_per_suite(Config) ->
    DataDir = ?config(priv_dir, Config),
    write_cfg(DataDir),
    application:stop(silkpurse),
    application:stop(ssb),
    application:set_env(ssb, ssb_home, DataDir),
    application:set_env(ssb, port, ?TEST_PORT),
    {ok, _} = application:ensure_all_started(silkpurse),
    Config.

end_per_suite(_Config) ->
    application:stop(silkpurse),
    application:stop(ssb),
    ok.

ingest(_Config) ->
    {Source, HalfA, HalfB} = corpus(),
    Views = wait_views(),
    wait_caught_up(Views),
    Pragma = os:getenv("BENCH_PRAGMA", ""),
    Pragma =/= "" andalso (ok = ssb_store:exec(Pragma)),
    NA = length(HalfA),
    NB = length(HalfB),

    %% decode, on the first half
    Decode = per_msg(fun() -> [msg_format:check(message:decode_value(V, true))
                               || V <- HalfA] end, NA),

    %% store with views paused
    MsgsA = [message:decode_value(V, true) || V <- HalfA],
    {ok, _} = view_manager:pause_ingest(),
    StoreNoViews = per_msg(fun() -> store_all(MsgsA) end, NA),

    %% each view alone, from the store
    Read = per_msg(fun read_store/0, NA),
    PerView = [{Mod, per_msg(fun() -> rebuild(Mod) end, NA) - Read}
               || Mod <- Views],
    {ok, _} = view_manager:resume_ingest(),
    wait_caught_up(Views),

    %% store live, on top of the first half: the first part of the
    %% second half untraced for the totals, the rest traced for where the
    %% time goes (tracing adds a little to every call it times)
    MsgsB = [message:decode_value(V, true) || V <- HalfB],
    {MsgsB1, MsgsB2} = lists:split(NB div 2, MsgsB),
    StoreLive = per_msg(fun() -> store_all(MsgsB1) end, length(MsgsB1)),
    {Traced, Pages} = pages_written(fun() -> trace_live(MsgsB2, Views) end),
    NT = length(MsgsB2),
    Live = fun(Key) -> maps:get(Key, Traced, 0) / NT end,

    Lines =
        [io_lib:format("erlbutt ingest benchmark, ~s~n", [describe()]),
         io_lib:format("corpus: ~s, ~p + ~p messages, ~p views~n",
                       [Source, NA, NB, length(Views)]),
         io_lib:format("store pragmas: ~s~n~n",
                       [case Pragma of "" -> "defaults"; _ -> Pragma end]),
         row("decode + format check", Decode),
         row("store, views paused", StoreNoViews),
         row("store, live", StoreLive),
         row("  of which views", StoreLive - StoreNoViews),
         io_lib:format("~nlive, traced (~p messages):~n", [NT]),
         row("  view_manager ingest call", Live(ingest)),
         row("  sum of view_entry", lists:sum([Live(M) || M <- Views])),
         io_lib:format("  ~-30s ~9.1f pages/msg~n", ["store.db pages written",
                                                     Pages / NT]),
         io_lib:format("~nper view, us/msg            live (traced)    rebuild alone~n"
                       "  (rebuild less ~.1f us to read the store)~n", [Read])]
        ++ [io_lib:format("  ~-28s ~9.1f ~16.1f~n", [Mod, float(Live(Mod)), float(T)])
            || {Mod, T} <- lists:reverse(lists:keysort(2, PerView))]
        ++ [io_lib:format("  ~-28s ~9.1f ~16.1f~n",
                          ["sum", float(lists:sum([Live(M) || M <- Views])),
                           float(lists:sum([T || {_, T} <- PerView]))])],
    Report = iolist_to_binary(Lines),
    io:format(user, "~n~s~n", [Report]),
    ct:log("~s", [Report]),
    Out = filename:join(filename:dirname(filename:dirname(code:lib_dir(ssb))), "bench-latest.txt"),
    ok = file:write_file(Out, Report),
    io:format(user, "written to ~s~n", [filename:absname(Out)]),
    ok.

%%--------------------------------------------------------------------
%% Stages
%%--------------------------------------------------------------------

store_all(Msgs) ->
    [stored = ssb_feed:store_msg_checked(
                utils:find_or_create_feed_pid(M#message.author), M)
     || M <- Msgs],
    ok.

%% What a rebuild spends reading: every feed through feed_store's cursor,
%% each record decoded as view_manager decodes it.
read_store() ->
    [read_cursor(feed_store:cursor_open(Dir)) || Dir <- feed_store:feed_dirs()],
    ok.

read_cursor(Cursor) ->
    case feed_store:cursor_next(Cursor) of
        eof          -> feed_store:cursor_close(Cursor);
        {Data, Next} -> _ = message:decode(Data, false), read_cursor(Next)
    end.

%% Store Msgs live with view_manager traced: wall time inside its ingest
%% handle_call, and inside each view's view_entry/1 (which includes
%% waiting on ssb_store).  Returns #{ingest | Mod => native time}.
trace_live(Msgs, Views) ->
    VM = whereis(view_manager),
    Tracer = spawn_link(fun() -> tracer([], #{}) end),
    1 = erlang:trace(VM, true, [call, monotonic_timestamp, {tracer, Tracer}]),
    Ret = [{'_', [], [{return_trace}]}],
    [erlang:trace_pattern({M, view_entry, 1}, Ret, [global]) || M <- Views],
    erlang:trace_pattern({view_manager, handle_call, 3},
                         [{[{ingest, '_'}, '_', '_'], [], [{return_trace}]}],
                         [local]),
    store_all(Msgs),
    erlang:trace(VM, false, [call]),
    erlang:trace_pattern({'_', '_', '_'}, false, [local]),
    erlang:trace_pattern({'_', '_', '_'}, false, [global]),
    Ref = erlang:trace_delivered(VM),
    receive {trace_delivered, VM, Ref} -> ok end,
    Tracer ! {done, self()},
    receive {sums, Sums} ->
            maps:map(fun(_, T) -> erlang:convert_time_unit(T, native, microsecond) end,
                     Sums)
    end.

tracer(Stack, Sums) ->
    receive
        {trace_ts, _, call, {view_manager, handle_call, _}, T0} ->
            tracer([{ingest, T0} | Stack], Sums);
        {trace_ts, _, call, {Mod, view_entry, _}, T0} ->
            tracer([{Mod, T0} | Stack], Sums);
        {trace_ts, _, return_from, _, _, T1} ->
            [{Key, T0} | Rest] = Stack,
            tracer(Rest, maps:update_with(Key, fun(S) -> S + T1 - T0 end,
                                          T1 - T0, Sums));
        {done, From} ->
            From ! {sums, Sums};
        _ ->
            tracer(Stack, Sums)
    end.

%% Fun's result, and how many pages SQLite wrote to the WAL meanwhile:
%% the store's real unit of work per message.  Automatic checkpoints are
%% held off for the count (they would empty the WAL part way through),
%% then put back as they were.
pages_written(Fun) ->
    [[Was]] = ssb_store:q("PRAGMA wal_autocheckpoint;"),
    ok = ssb_store:exec("PRAGMA wal_autocheckpoint=0;"),
    [[_, _, _]] = ssb_store:q("PRAGMA wal_checkpoint(TRUNCATE);"),
    Res = Fun(),
    [[_, Frames, _]] = ssb_store:q("PRAGMA wal_checkpoint(PASSIVE);"),
    [[_, _, _]] = ssb_store:q("PRAGMA wal_checkpoint(TRUNCATE);"),
    ok = ssb_store:exec("PRAGMA wal_autocheckpoint=" ++ integer_to_list(Was) ++ ";"),
    {Res, Frames}.

rebuild(Mod) ->
    ok = view_manager:rebuild(Mod),
    wait_caught_up([Mod]).

%%--------------------------------------------------------------------
%% Timing and the report
%%--------------------------------------------------------------------

per_msg(Fun, N) ->
    {Us, _} = timer:tc(Fun),
    Us / N.

row(Name, Us) ->
    io_lib:format("~-32s ~9.1f us/msg~n", [Name, float(Us)]).

describe() ->
    Vsn = case application:get_key(ssb, vsn) of
              {ok, V} -> V;
              _       -> "?"
          end,
    io_lib:format("ssb ~s, OTP ~s, ~s", [Vsn, erlang:system_info(otp_release),
                                        erlang:system_info(system_architecture)]).

%%--------------------------------------------------------------------
%% The node
%%--------------------------------------------------------------------

wait_views() ->
    wait_views(200).

%% Plugin views register a moment after the app starts; wait until the
%% count stops growing.
wait_views(0) ->
    view_manager:views(any);
wait_views(N) ->
    V1 = view_manager:views(any),
    timer:sleep(50),
    case view_manager:views(any) of
        V1 when length(V1) >= 11 -> V1;
        _                        -> wait_views(N - 1)
    end.

wait_caught_up(Mods) ->
    [wait_caught_up1(Mod) || Mod <- Mods],
    ok.

wait_caught_up1(Mod) ->
    case view_manager:caught_up(Mod) of
        true  -> ok;
        false -> timer:sleep(2), wait_caught_up1(Mod)
    end.

write_cfg(DataDir) ->
    FeedDir = filename:join(DataDir, "feeds/"),
    BlobDir = filename:join(DataDir, "blobs/"),
    ok = filelib:ensure_dir(FeedDir),
    ok = filelib:ensure_dir(BlobDir),
    ok = file:write_file(
           filename:join(DataDir, "ssb.cfg"),
           io_lib:format("{feed_store_location, \"~s\"}.~n"
                         "{blob_store_location, \"~s\"}.~n"
                         "{network_id, \"1KHLiKZvAvjbY1ziZEHMXawbCEIM6qwjCDm3VYnaR/s=\"}.~n",
                         [FeedDir, BlobDir])).

%%--------------------------------------------------------------------
%% Corpus: {Description, HalfA, HalfB}, each a list of value JSON in an
%% order the chain check accepts.
%%--------------------------------------------------------------------

corpus() ->
    case {os:getenv("BENCH_FEEDS"), os:getenv("BENCH_SAMPLE")} of
        {false, false} ->
            synthetic(env_int("BENCH_AUTHORS", 40), env_int("BENCH_MSGS", 4000));
        {false, File} ->
            {ok, Bin} = file:read_file(File),
            real(binary_to_term(Bin),
                 io_lib:format("sample ~s", [filename:basename(File)]));
        {Dir, _} ->
            Envs = read_feeds(Dir, env_int("BENCH_FEED_LIMIT", 400),
                              env_int("BENCH_FEED_MSGS", 200)),
            real(Envs, io_lib:format("feeds in ~s", [Dir]))
    end.

%% Up to PerFeed stored envelopes from each of up to Limit feed
%% directories under Dir (laid out <Dir>/<2 hex>/<rest>, as feed_store
%% lays them out).
read_feeds(Dir, Limit, PerFeed) ->
    Root = filename:absname(string:trim(Dir, trailing, "/")),
    Dirs = [D || D <- filelib:wildcard(filename:join(Root, "*/*")),
                 filelib:is_dir(D)],
    Dirs =/= [] orelse ct:fail({no_feed_dirs_under, Root}),
    lists:append([read_feed(feed_store:cursor_open(D), PerFeed, [])
                  || D <- lists:sublist(Dirs, Limit)]).

read_feed(Cursor, 0, Acc) ->
    ok = feed_store:cursor_close(Cursor),
    lists:reverse(Acc);
read_feed(Cursor, N, Acc) ->
    case feed_store:cursor_next(Cursor) of
        eof          -> ok = feed_store:cursor_close(Cursor),
                        lists:reverse(Acc);
        {Data, Next} -> read_feed(Next, N - 1, [Data | Acc])
    end.

env_int(Name, Default) ->
    case os:getenv(Name) of
        false -> Default;
        S     -> list_to_integer(S)
    end.

real(Records, Source) ->
    Values = [value_json(E) || E <- Records],
    Msgs = [message:decode_value(V, false) || V <- Values],
    ByAuthor = maps:groups_from_list(fun(#message{author = A}) -> A end, Msgs),
    Feeds = [from_one(lists:keysort(#message.sequence, Ms))
             || Ms <- maps:values(ByAuthor)],
    Kept = [F || F <- Feeds, F =/= []],
    {A, B} = halves(lists:sort(Kept)),
    Desc = io_lib:format("~s (~p feeds)", [Source, length(Kept)]),
    {Desc, interleave(A), interleave(B)}.

value_json(Bin) ->
    case utils:nat_decode(Bin) of
        {Props} ->
            case proplists:get_value(~"value", Props) of
                undefined -> Bin;
                _         -> message:encode_value(message:decode(Bin, false))
            end
    end.

%% The run of a feed from sequence 1 to its first gap, as value JSON.
from_one(Msgs) ->
    from_one(Msgs, 1, []).

from_one([#message{sequence = S} = M | Rest], S, Acc) ->
    from_one(Rest, S + 1, [message:encode_value(M) | Acc]);
from_one(_, _, Acc) ->
    lists:reverse(Acc).

halves(Feeds) ->
    {A, B} = lists:foldl(fun(F, {X, Y}) -> {Y, [F | X]} end, {[], []}, Feeds),
    {A, B}.

%% Round robin over the feeds, keeping each feed's own order: closer to a
%% node receiving from several peers than one feed at a time.
interleave(Feeds) ->
    interleave(Feeds, []).

interleave([], Acc) ->
    lists:reverse(Acc);
interleave(Feeds, Acc) ->
    Heads = [H || [H | _] <- Feeds],
    Tails = [T || [_ | T] <- Feeds, T =/= []],
    interleave(Tails, lists:reverse(Heads, Acc)).

synthetic(Authors, PerHalf) ->
    rand:seed(exsss, {20261224, 7, 13}),
    A = gen(Authors, PerHalf),
    B = gen(Authors, PerHalf),
    {io_lib:format("synthetic, ~p authors per half", [Authors]), A, B}.

%% PerHalf messages from Authors fresh feeds, round robin, each message
%% signed and chained, returned as the compact value JSON a peer sends.
gen(Authors, Total) ->
    Keys = [begin
                {Pub, Priv} = utils:create_key_pair(),
                {utils:display_pub(Pub), Priv}
            end || _ <- lists:seq(1, Authors)],
    Ids = [Id || {Id, _} <- Keys],
    Feeds0 = maps:from_list([{Id, {Priv, nil, 0}} || {Id, Priv} <- Keys]),
    gen(Total, Ids, Ids, Feeds0, [], []).

gen(0, _Order, _Ids, _Feeds, _Recent, Acc) ->
    lists:reverse(Acc);
gen(N, [], Ids, Feeds, Recent, Acc) ->
    gen(N, Ids, Ids, Feeds, Recent, Acc);
gen(N, [Id | Order], Ids, Feeds, Recent, Acc) ->
    {Priv, Prev, Seq} = maps:get(Id, Feeds),
    Content = content(Id, Ids, Recent),
    #message{id = MsgId} = Msg =
        message:new_msg(Prev, Seq + 1, Content, {Id, Priv}),
    Recent1 = lists:sublist([MsgId | Recent], 500),
    gen(N - 1, Order, Ids, Feeds#{Id := {Priv, MsgId, Seq + 1}}, Recent1,
        [message:encode_value(Msg) | Acc]).

%% Roughly the mix of a real store: votes and posts dominate.
content(Me, Ids, Recent) ->
    R = rand:uniform(100),
    if R =< 35 -> vote(Recent);
       R =< 70 -> post(Ids, Recent);
       R =< 80 -> {[{~"type", ~"contact"}, {~"contact", pick(Ids)},
                    {~"following", true}]};
       R =< 85 -> {[{~"type", ~"about"}, {~"about", Me},
                    {~"name", words(2)}, {~"description", words(12)}]};
       R =< 90 -> {[{~"type", ~"channel"}, {~"channel", pick(channels())},
                    {~"subscribed", true}]};
       true    -> iolist_to_binary([base64:encode(rand:bytes(200 + rand:uniform(400))),
                                    ".box"])
    end.

vote([]) ->
    {[{~"type", ~"post"}, {~"text", words(5)}]};
vote(Recent) ->
    {[{~"type", ~"vote"},
      {~"vote", {[{~"link", pick(Recent)}, {~"value", 1},
                  {~"expression", ~"Like"}]}}]}.

post(Ids, Recent) ->
    Text = text(),
    Mentions = case rand:uniform(10) =< 3 of
                   true  -> [{~"mentions", [{[{~"link", pick(Ids)},
                                              {~"name", words(1)}]}]}];
                   false -> []
               end,
    Thread = case Recent =/= [] andalso rand:uniform(10) =< 4 of
                 true  -> Root = pick(Recent),
                          [{~"root", Root}, {~"branch", [pick([Root | Recent])]}];
                 false -> []
             end,
    Channel = case rand:uniform(10) =< 2 of
                  true  -> [{~"channel", pick(channels())}];
                  false -> []
              end,
    {[{~"type", ~"post"}, {~"text", Text}] ++ Thread ++ Mentions ++ Channel}.

%% Post lengths from a few words to a long essay; about 6% non-ASCII,
%% the share in a real store.
text() ->
    Len = pick([5, 12, 30, 60, 120, 300]),
    Base = words(Len),
    case rand:uniform(100) =< 6 of
        true  -> <<Base/binary, " caf\x{E9} \x{2014} \x{1F600}"/utf8>>;
        false -> Base
    end.

words(N) ->
    iolist_to_binary(lists:join(" ", [pick(vocab()) || _ <- lists:seq(1, N)])).

pick(List) ->
    lists:nth(rand:uniform(length(List)), List).

channels() ->
    [~"erlang", ~"scuttlebutt", ~"gardening", ~"music", ~"solarpunk", ~"books"].

vocab() ->
    [~"the", ~"a", ~"and", ~"of", ~"to", ~"in", ~"is", ~"that", ~"it", ~"for",
     ~"feed", ~"peer", ~"pub", ~"message", ~"replicate", ~"garden", ~"boat",
     ~"offline", ~"gossip", ~"friend", ~"blob", ~"thread", ~"reply", ~"#sailing",
     ~"#erlang", ~"today", ~"really", ~"think", ~"maybe", ~"build", ~"slow",
     ~"local", ~"first", ~"software", ~"community", ~"weather", ~"bread"].
