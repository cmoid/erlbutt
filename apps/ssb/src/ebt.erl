%% SPDX-License-Identifier: GPL-2.0-only
%%
%% Copyright (C) 2025 Charles Moid
-module(ebt).

-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").
-endif.

-include_lib("ssb/include/ssb.hrl").

-behaviour(gen_server).
-behavior(rpc_behavior).

%% API
-export([start_link/0,
         initial_vector/0,
         full_clock/0,
         clock_for/1,
         replicate_feed/1,
         refresh_repl_set/0,
         compute_repl_set/0,
         handle_data/3,
         continue_data/2]).

%% gen_server callbacks
-export([init/1, handle_call/3, handle_cast/2, handle_info/2,
         terminate/2, code_change/3]).

-compile({no_auto_import,[size/1]}).
-import(utils, [size/1]).

-define(SERVER, ?MODULE).

%% Cached replication set: the feeds we will store and serve.  Recomputed
%% from the follow graph + room members − blocks, on a timer and on demand.
-define(REPL_SET, ebt_repl_set).
-define(REPL_REFRESH_MS, 20000).

%% Acks: a receiver tells the sender how far it has got, at most once per
%% ?ACK_MS for all the feeds that moved, not once per message.  What is left
%% when a burst ends goes with the next anti-entropy clock (ssb_peer, every
%% ?DEFAULT_EBT_ENTROPY_MS), which carries every feed anyway.
-define(ACK_MS, 1000).

%% How long one slice of a peer's clock may run before handing the rest
%% back to the connection (see handle_clock/5).
-define(CLOCK_SLICE_MS, 1000).

%% How long a clock waits for one feed's sequence.  An idle feed answers in
%% microseconds (pub, Dec 24: p99 47 us, max 125 us); one busy storing or
%% archiving is left out of this clock and goes in the next one, instead
%% of holding up every connection whose clock reaches it.
-define(FEED_SEQ_TIMEOUT_MS, 100).
%% How long one feed's catch-up may go on sending before it stops and
%% comes back (see send_from/7).  Counted from its first send, not from the
%% start of the clock slice: reaching the first unsent message means
%% reading and decoding everything the peer already has, and on a big feed
%% that alone used up a 1 s slice.  Well under ssb_peer's 45 s call timeout,
%% with room for one send that runs to the 30 s send timeout.
-define(FEED_SEND_MS, 5000).

%% A note below what this connection has already sent means the messages
%% are still in flight, not that the peer is behind: for this long after
%% the last send.  Past it, a note still that low is believed and the feed
%% is sent again from there, so a message the peer really did not take is
%% not lost for the life of the connection.
-define(IN_FLIGHT_MS, 60000).

%% ebt is both a gen_server (supervised singleton in ssb_sup) and an
%% rpc_behavior (callbacks invoked per-connection by each rpc_processor).
%% The gen_server carries no state; all connection context arrives via args.
%% debounce is the timer ref for a pending event-triggered repl-set
%% refresh (undefined when none is queued).
%% quiet: Pid => {FirstSeenQuiet, AlreadyWarned}.  A connection is allowed
%% to be briefly quiet — the EBT stream is asked for just after the
%% handshake — so the warning waits out ?QUIET_GRACE_MS and then fires
%% once per connection.
-record(state, {debounce, quiet = #{}}).

%% How long a connection may sit with no EBT stream before it is worth
%% mentioning.  Generous on purpose: the point is to catch connections
%% that will NEVER replicate, not to nag about the moment after a
%% handshake.
-define(QUIET_GRACE_MS, 60000).

start_link() ->
    gen_server:start_link({local, ?SERVER}, ?MODULE, [], []).

initial_vector() ->
    full_clock().

%% Build a full vector clock from the feeds we hold that are within our
%% replication set.  Each entry is {FeedId, encoded_int} with receive=true so
%% the peer pushes us updates.
full_clock() ->
    %% Build the clock from our replication set (the feeds we WANT), not just the
    %% in-memory feed registry.  Feeds load lazily, so right after a restart the
    %% registry is empty — advertising only registry feeds made us send an empty
    %% clock `{}` and request nothing, so the peer pushed nothing and replication
    %% (and therefore blob discovery) stalled until the registry happened to warm
    %% up.  Loading each replication-set feed here also drives the bootstrap: we
    %% advertise wanting it (at seq 0 when we hold nothing), the peer pushes it,
    %% and the set grows as we learn follows-of-follows.
    {lists:filtermap(
       fun(FeedId) ->
               case utils:find_or_create_feed_pid(FeedId) of
                   bad -> false;
                   Pid ->
                       case clock_entry_for(FeedId, Pid) of
                           skip  -> false;
                           Entry -> {true, Entry}
                       end
               end
       end, repl_set_feeds())}.

%% A clock with only Feeds in it (those we can answer for now).
clock_for(Feeds) ->
    {lists:filtermap(
       fun(FeedId) ->
               case utils:find_or_create_feed_pid(FeedId) of
                   bad -> false;
                   Pid ->
                       case clock_entry_for(FeedId, Pid) of
                           skip  -> false;
                           Entry -> {true, Entry}
                       end
               end
       end, Feeds)}.

%% Notice connections that are up but replicating nothing.
%%
%% Opening a connection and asking it to replicate are two steps, and only
%% peer_dialer does both.  A hand-dialled peer therefore handshakes,
%% answers RPC and serves archive boundaries while replicating NOTHING —
%% with no error anywhere, and nothing to distinguish it from a working
%% connection.  That has cost three debugging sessions; the state was
%% readable throughout and simply nobody read it.
%%
%% Warns once per connection, then stays quiet: a signpost, not an alarm.
%% A node deliberately holding a client connection should not have its log
%% filled by it.
check_replicating(Quiet) ->
    Now  = erlang:monotonic_time(millisecond),
    Live = [{Pid, ssb_peer:replicating(Pid)}
            || {_PubKey, Pid} <- peer_registry:all(), is_process_alive(Pid)],
    %% Rebuilt from the live set each tick, so a peer that starts
    %% replicating, disconnects or dies falls out on its own.
    lists:foldl(fun({Pid, St}, Acc) -> note(Pid, St, Now, Quiet, Acc) end,
                #{}, Live).

%% true -> replicating, forget it.  unknown -> too busy to answer within
%% the timeout, which for a peer means it is mid-fold writing messages to
%% a socket: the opposite of the symptom, so never counted as one.
note(_Pid, true, _Now, _Was, Acc)    -> Acc;
note(_Pid, unknown, _Now, _Was, Acc) -> Acc;
note(Pid, false, Now, Was, Acc) ->
    case maps:get(Pid, Was, undefined) of
        undefined       -> Acc#{Pid => {Now, false}};
        {Since, Warned} -> Acc#{Pid => {Since, warn_once(Pid, Now - Since, Warned)}}
    end.

warn_once(_Pid, _Elapsed, true) ->
    true;
warn_once(Pid, Elapsed, false) when Elapsed >= ?QUIET_GRACE_MS ->
    ?SSB_INFO("ebt: peer ~p connected ~p s with no EBT stream; it will "
              "replicate nothing until request_ebt/1 is called on it. "
              "peer_dialer does that automatically, a hand-dialled "
              "connection does not.~n", [Pid, Elapsed div 1000]),
    true;
warn_once(_Pid, _Elapsed, false) ->
    false.

%% Feed ids in our current replication set (see recompute_repl_set/0).
repl_set_feeds() ->
    try [FeedId || {FeedId} <- ets:tab2list(?REPL_SET)]
    catch error:badarg -> []
    end.

%% Whether we replicate (store/serve) FeedId: our own feed, anyone within our
%% follow horizon, or an explicit room member — minus anyone we block.  Reads
%% the cached set; if the table is absent (ebt not started, e.g. isolated
%% eunit) it fails open so unrelated paths keep working.
replicate_feed(FeedId) ->
    try ets:member(?REPL_SET, FeedId)
    catch error:badarg -> true
    end.

%% Recompute the cached replication set now (e.g. after a new follow/block or
%% room member). Synchronous so callers/tests see the effect immediately.
refresh_repl_set() ->
    gen_server:call(?SERVER, refresh_repl_set).

%% Called by rpc_processor for each subsequent message on an open EBT
%% duplex stream (after the initial ebt.replicate handshake).
%%
%% The peer sends either:
%%   - a vector clock (JSON object keyed by @feed.ed25519 IDs)
%%   - a feed message (JSON with "key"/"value"/"timestamp")
handle_data(ReqNo, Body, #ssb_conn{socket = Socket,
                                    nonce = Nonce,
                                    secret_box = Key}) ->
    Decoded = utils:nat_decode(Body),
    case is_vector_clock(Decoded) of
        true ->
            ?SSB_DEBUG("EBT: received vector clock ~n", []),
            handle_clock(ReqNo, Decoded, Socket, Nonce, Key);
        false ->
            case is_peer_error(Decoded) of
                true ->
                    Nonce;
                false ->
                    ?SSB_DEBUG("EBT: received message from peer ~n", []),
                    case store_message(Body) of
                        {ok, FeedId, Seq} ->
                            ack_later(FeedId, Seq),
                            flush_acks(-ReqNo, Socket, Nonce, Key);
                        _ ->
                            %% skipped (duplicate) or error: no ack.
                            Nonce
                    end
            end
    end.

init([]) ->
    process_flag(trap_exit, true),
    ets:new(?REPL_SET, [set, named_table, public]),
    recompute_repl_set(),
    schedule_repl_refresh(),
    %% Follow/block changes land in the social graph view; refresh the
    %% replication set when they do instead of waiting for the periodic
    %% timer (kept as anti-entropy).  No manager in some eunit setups.
    catch view_manager:subscribe(ssb_social_graph),
    {ok, #state{}}.

handle_call(refresh_repl_set, _From, State) ->
    recompute_repl_set(),
    {reply, ok, State};

handle_call(_Request, _From, State) ->
    {reply, ok, State}.

handle_cast(_Request, State) ->
    {noreply, State}.

handle_info(refresh_repl_set, #state{quiet = Quiet} = State) ->
    recompute_repl_set(),
    schedule_repl_refresh(),
    {noreply, State#state{quiet = check_replicating(Quiet)}};

%% A follow or block changed in the social graph view.  Debounce: one
%% recompute per second no matter how many contact messages land in a
%% replication burst.
handle_info({view_event, ssb_social_graph, _Event}, #state{debounce = undefined} = State) ->
    Ref = erlang:send_after(1000, self(), debounced_refresh),
    {noreply, State#state{debounce = Ref}};
handle_info({view_event, ssb_social_graph, _Event}, State) ->
    {noreply, State};

handle_info(debounced_refresh, State) ->
    recompute_repl_set(),
    {noreply, State#state{debounce = undefined}};

handle_info(_Info, State) ->
    {noreply, State}.

terminate(_Reason, _State) ->
    ok.

code_change(_OldVsn, State, _Extra) ->
    {ok, State}.

%%%===================================================================
%%% Internal functions
%%%===================================================================

schedule_repl_refresh() ->
    erlang:send_after(?REPL_REFRESH_MS, self(), refresh_repl_set).

%% Replication set = {self} ∪ follows(self, hops) ∪ room members ∪ local
%% pins − blocks(self).  A block wins even over membership or a pin.
%%
%% Pins are the only member of that union not derived from something
%% published: they are how this node's operator says "carry this one
%% anyway", which is what promoting a glimpse does (see feed_pins).
recompute_repl_set() ->
    try
        announce(replace_repl_set(compute_repl_set()))
    catch Class:Reason ->
        ?SSB_INFO("EBT: repl set recompute failed: ~p~n", [{Class, Reason}]),
        ok
    end.

%% Make the cached set Set without a moment in which a feed that stays in
%% it is missing: insert the new set (one insert, atomic to readers), then
%% delete only what left.
%%
%% It used to empty the table and refill it.  replicate_feed/1 is asked for
%% every message received, and a message that arrived in between was
%% dropped as "not replicated" (logged at debug only).  On a phone storing
%% 1,200 messages a second that happened on the 20 s refresh: one message
%% lost, the rest of the feed rejected as chain-broken, and an 80 s wait
%% until the sender sent it again.
%%
%% Answers the feeds that joined, for announce/1.
replace_repl_set(Set) ->
    Added = [F || F <- lists:usort(Set), not ets:member(?REPL_SET, F)],
    true = ets:insert(?REPL_SET, [{F} || F <- Set]),
    Keep = sets:from_list(Set, [{version, 2}]),
    [ets:delete(?REPL_SET, F) || {F} <- ets:tab2list(?REPL_SET),
                                 not sets:is_element(F, Keep)],
    Added.

%% Tell every connection about feeds that just joined the set, so each
%% sends its peer a note for them now (ssb_peer, {ebt_note, Feeds}).
%%
%% Otherwise a peer hears that we want a feed only with the next
%% anti-entropy clock, up to ?DEFAULT_EBT_ENTROPY_MS later.  A new follow
%% sat idle that long; so did a phone restored onto an empty store, whose
%% follows come back with its own feed: 25 s of a 45 s first sync.
announce([]) ->
    ok;
announce(Added) ->
    Peers = [Pid || {_, Pid} <- peer_registry:all()],
    ?SSB_INFO("EBT: replicating ~p more feed(s); telling ~p peer(s)~n",
              [length(Added), length(Peers)]),
    [Pid ! {ebt_note, Added} || Pid <- Peers],
    ok.

%% The replication set, computed fresh rather than read from the cache.
%% Shared with feed_gc so that "what we replicate" and "what we keep" can
%% never disagree.  Note the readers under it answer [] when the store
%% cannot be read rather than raising; that fails safe here (replicate
%% less for twenty seconds) but not for a collector, so feed_gc checks
%% the store itself before trusting this.
compute_repl_set() ->
    Self    = keys:pub_key_disp(),
    Follows = ssb_social_graph:follows(Self, config:replication_hops()),
    Members = room_store:members(),
    Pinned  = feed_pins:all(),
    Blocked = ssb_social_graph:blocks(Self),
    Combined = lists:usort([Self | Follows] ++ Members ++ Pinned),
    [F || F <- Combined, not lists:member(F, Blocked)].

%% A vector clock's top-level keys all start with "@" (feed IDs).
%% A message's keys are "key", "value", "timestamp".
is_vector_clock({[]}) -> true;
is_vector_clock({[{<<$@, _/binary>>, _} | _]}) -> true;
is_vector_clock(_) -> false.

%% Peer error responses (e.g. PW's "reconnected to peer" JSON) have a "name"
%% key but no "author" key.  Discard them silently — they are the remote
%% peer's internal diagnostics, not SSB data.
is_peer_error({Props}) when is_list(Props) ->
    lists:keymember(~"name", 1, Props) andalso
        not lists:keymember(~"author", 1, Props);
is_peer_error(_) -> false.

%% For each feed in the peer's clock, send them any messages they are
%% missing (i.e. messages with sequence > their last known sequence).
%%
%% The entry for our OWN feed is also the fork guard's evidence: the peer's
%% sequence for it, ahead of ours, means the feed went on without this
%% store (see own_feed).
%%
%% A clock is worked through in slices of ?CLOCK_SLICE_MS.  When a slice
%% runs out with feeds left, the answer is {continue, Nonce, Cont}: the
%% rpc_processor hands Cont to the connection, which queues it behind
%% whatever has arrived meanwhile and passes it back to continue_data/2.
%%
%% It used to run the whole clock in one call.  The connection's ssb_peer
%% waits on that call with a 45 s timeout, and on a pub a clock of some
%% 1,500 feeds took longer: the peer crashed, the connection dropped, and
%% the next clock started over.  A blobs.get on the same connection waited
%% behind the clock and never got its answer, so blobs did not replicate
%% from the pub at all.
%%
%% A clock that arrives while one is still being worked through joins it:
%% its entries replace or add to those not yet done.  Without that, a peer
%% whose anti-entropy clocks come faster than we get through them would
%% start a new pass for each.
handle_clock(ReqNo, {PeerClock}, Socket, Nonce, Key) ->
    case join_clock(ReqNo, PeerClock) of
        started -> clock_slice(ReqNo, Socket, Nonce, Key);
        joined  -> Nonce
    end.

%% The rest of a clock that handle_clock/5 did not finish.
continue_data({clock, ReqNo}, #ssb_conn{socket = Socket,
                                        nonce = Nonce,
                                        secret_box = Key}) ->
    clock_slice(ReqNo, Socket, Nonce, Key).

%% Note a clock as this connection's work in hand for ReqNo: `started` if
%% there was none, `joined` if it went into one already under way.
join_clock(ReqNo, PeerClock) ->
    case get({ebt_clock, ReqNo}) of
        undefined ->
            put({ebt_clock, ReqNo}, {PeerClock, 0}),
            started;
        {Rest, Done} ->
            Merged = maps:merge(maps:from_list(Rest), maps:from_list(PeerClock)),
            put({ebt_clock, ReqNo}, {maps:to_list(Merged), Done}),
            joined
    end.

%% An entry is the peer's {FeedId, EncodedInt}, or {FeedId, {resume, Seq}}
%% for a feed whose catch-up a slice stopped part way through, Seq being
%% the last message sent.  A resume is not the peer's word, so it is not
%% evidence for the fork guard.
clock_slice(ReqNo, Socket, Nonce, Key) ->
    Self = keys:pub_key_disp(),
    Deadline = now_ms() + ?CLOCK_SLICE_MS,
    Step = fun({FeedId, {resume, Seq}}, N) ->
                   send_feed_msgs_after(FeedId, {true, true, Seq}, -ReqNo,
                                        Socket, N, Key);
              ({FeedId, EncodedInt}, N) ->
                   {Rep, Rec, PeerSeq} = ebt_vc:decode_clock_int(EncodedInt),
                   FeedId =:= Self andalso own_feed:peer_note({Rep, PeerSeq}),
                   send_feed_msgs_after(FeedId, {Rep, Rec, PeerSeq}, -ReqNo,
                                        Socket, N, Key)
           end,
    run_slice(ReqNo, Deadline, fun now_ms/0, Step, Nonce).

%% Apply Step to the clock entries in hand for ReqNo until they run out or
%% Now() reaches Deadline, and always to at least one.  What is left stays
%% in hand and the answer says to come back for it.
%%
%% Step answers the new nonce, or {more, Nonce, Entry} when it stopped at
%% the deadline part way through one feed: Entry, the rest of that feed,
%% goes back at the front.  Without that a single feed was one step, and a
%% catch-up of thousands of messages to a slow reader ran past ssb_peer's
%% 45 s call timeout on its own (pub error.log, Dec 20).
%%
%% Nothing in hand means the continuation is stale (the clock was finished
%% by another pass): there is nothing to do.
run_slice(ReqNo, Deadline, Now, Step, Nonce) ->
    case get({ebt_clock, ReqNo}) of
        undefined ->
            Nonce;
        {Feeds, Done} ->
            run_slice(ReqNo, Feeds, Done, Deadline, Now, Step, Nonce)
    end.

run_slice(ReqNo, [], Done, _Deadline, _Now, _Step, Nonce) ->
    erase({ebt_clock, ReqNo}),
    ?SSB_INFO("EBT: handle_clock: processed ~p clocks ~n", [Done]),
    Nonce;
run_slice(ReqNo, [Entry | Rest], Done, Deadline, Now, Step, Nonce) ->
    check_feed_cnt(Done),
    case Step(Entry, Nonce) of
        {more, NewNonce, Left} ->
            put({ebt_clock, ReqNo}, {[Left | Rest], Done}),
            {continue, NewNonce, {clock, ReqNo}};
        NewNonce ->
            slice_next(ReqNo, Rest, Done, Deadline, Now, Step, NewNonce)
    end.

slice_next(ReqNo, Rest, Done, Deadline, Now, Step, NewNonce) ->
    case Rest =/= [] andalso Now() >= Deadline of
        true ->
            put({ebt_clock, ReqNo}, {Rest, Done + 1}),
            {continue, NewNonce, {clock, ReqNo}};
        false ->
            run_slice(ReqNo, Rest, Done + 1, Deadline, Now, Step, NewNonce)
    end.

send_feed_msgs_after(_, {false, _, _}, _, _, Nonce, _) -> Nonce;

send_feed_msgs_after(_, {true, false, _}, _, _, Nonce, _) -> Nonce;

%% Iterate through a feed and send all messages with sequence > AfterSeq.
%% Each message is re-encoded: only the "value" field is sent, not the full
%% {key, value, timestamp} envelope stored on disk.
send_feed_msgs_after(FeedId, {true, true, AfterSeq}, OutReqNo, Socket, Nonce, Key) ->
    case replicate_feed(FeedId) of
        false -> Nonce;
        true  -> send_feed_msgs_after_ok(FeedId, AfterSeq, OutReqNo, Socket, Nonce, Key)
    end.

send_feed_msgs_after_ok(FeedId, PeerSeq, OutReqNo, Socket, Nonce, Key) ->
    Pid = utils:find_or_create_feed_pid(FeedId),
    AfterSeq = sent_floor(FeedId, PeerSeq, now_ms()),
    case Pid of
        bad ->
            Nonce;
        _ ->
            case has_more_than(Pid, AfterSeq) andalso
                     ssb_feed:servable_from(Pid, AfterSeq) of
                false           -> Nonce;
                true            -> send_from(FeedId, Pid, AfterSeq, OutReqNo,
                                             Socket, Nonce, Key);
                {false, Lowest} -> refuse(FeedId, AfterSeq, Lowest, Nonce)
            end
    end.

%% Is there anything past AfterSeq to send?  Asked of the feed's state, not
%% its log.  Without it, a feed the peer already holds to the end was read
%% and decoded in full only to find nothing to send — for every feed in
%% every clock, so an up-to-date peer cost as much as a new one: ~10,000
%% feeds per clock, a clock every 30 s per erlbutt connection (pub, Dec 21:
%% the CPU profile was nearly all JSON decoding).
%%
%% A feed too busy to answer within ?FEED_SEQ_TIMEOUT_MS counts as nothing
%% to send: the peer's next clock asks again.
has_more_than(Pid, AfterSeq) ->
    try ssb_feed:current_seq(Pid, ?FEED_SEQ_TIMEOUT_MS) of
        Seq when is_integer(Seq) -> Seq > AfterSeq;
        _                        -> false
    catch
        exit:_ -> false
    end.

%%%-------------------------------------------------------------------
%%% What this connection has sent, and acks not yet sent
%%%
%%% Both are per connection, so they live in the process dictionary of the
%%% process that runs handle_data/3 and handle_clock/5: the connection's
%%% rpc_processor.  They go when the connection does.
%%%
%%% Why the sender keeps count: every note used to start a catch-up from
%%% the note's sequence.  A receiver acked each message it stored, so a
%%% sender that had just sent 1..12969 read 12969 acks and, for each,
%%% sent the rest of the feed again: quadratic, and hidden only because
%%% the two ends deadlocked first (the acks filled the TCP buffers while
%%% the sender was not reading).
%%%-------------------------------------------------------------------

%% Where to send FeedId from, given the peer's note: the note, unless this
%% connection has sent further recently enough for the rest to be in
%% flight.
sent_floor(FeedId, PeerSeq, Now) ->
    case get({ebt_sent, FeedId}) of
        {Sent, At} when Sent > PeerSeq, Now - At < ?IN_FLIGHT_MS -> Sent;
        _ -> PeerSeq
    end.

mark_sent(_FeedId, Last, From, _Now) when Last =< From -> ok;
mark_sent(FeedId, Last, _From, Now) -> put({ebt_sent, FeedId}, {Last, Now}), ok.

ack_later(FeedId, Seq) ->
    Pending = case get(ebt_acks) of undefined -> #{}; P -> P end,
    put(ebt_acks, Pending#{FeedId => max(Seq, maps:get(FeedId, Pending, 0))}),
    ok.

%% Send the pending acks as one note if ?ACK_MS has passed since the last.
%% The first message of a burst is acked at once.
flush_acks(OutReqNo, Socket, Nonce, Key) ->
    Now = now_ms(),
    Last = case get(ebt_acks_at) of undefined -> Now - ?ACK_MS; T -> T end,
    case get(ebt_acks) of
        Pending when is_map(Pending), map_size(Pending) > 0, Now - Last >= ?ACK_MS ->
            put(ebt_acks, #{}),
            put(ebt_acks_at, Now),
            send_clock_note(Pending, OutReqNo, Socket, Nonce, Key);
        _ ->
            Nonce
    end.

now_ms() -> erlang:monotonic_time(millisecond).

%% The peer is below what our live log can chain to.
%%
%% EBT has no per-feed error channel — a note is a vector clock and nothing
%% else — so the honest answer is to send nothing and let the peer get that
%% history from a node that holds it.  Sending anyway would deliver
%% messages it cannot link; see ssb_feed:servable_from/2 for why that is
%% worse than silence.
refuse(FeedId, AfterSeq, Lowest, Nonce) ->
    ?SSB_DEBUG("EBT: not serving ~p from ~p, live log starts at ~p~n",
               [FeedId, AfterSeq, Lowest]),
    Nonce.

%%
%% The fold runs in this connection's process (fold_servable/5 reads the
%% log itself), so a slow peer holds up only its own connection.  It still
%% must not outlive the connection: after the first failed send (the peer is gone, or stopped
%% reading and the send timed out — see utils:send_timeout_opts/0) every
%% remaining message is passed over without being decoded, encoded or
%% sent.  It used to carry on through the whole feed, boxing thousands of
%% messages for a socket that was already closed while every other user
%% of the feed waited.
%%
%% After ?FEED_SEND_MS of sending the catch-up stops the same way, and
%% answers {more, Nonce, {FeedId, {resume, LastSent}}} for run_slice/7 to
%% come back to.  (The fold is not thrown out of: the log's file would be
%% left open in this long-lived process.)
%%
%% A resume reads the log from the start again, decoding what the peer
%% already has, so it must be rare next to the sending it buys.  It was
%% not: stopped at the clock slice's 1 s deadline, which the skipped
%% prefix of a big feed had already used up, each resume sent ONE message
%% and re-read the feed — quadratic, and with ~50 peers catching up it
%% pinned both of the pub's cores until no handshake finished inside its
%% 5 s (pub, Dec 20: silkpurse and sbutt health could not connect).
send_from(FeedId, Pid, AfterSeq, OutReqNo, Socket, Nonce, Key) ->
    Send = fun(MsgData, N) -> send_msg_data(MsgData, OutReqNo, Socket, N, Key) end,
    erase(ebt_sending_since),
    Stop = fun() -> sent_for_long_enough(now_ms()) end,
    {Result, NewNonce, Last} =
        ssb_feed:fold_servable(FeedId, Pid, AfterSeq,
                               fun(MsgData, Acc) ->
                                       send_step(MsgData, AfterSeq, Send, Stop, Acc)
                               end,
                               {ok, Nonce, AfterSeq}),
    mark_sent(FeedId, Last, AfterSeq, now_ms()),
    case Result of
        ok ->
            NewNonce;
        stopped ->
            {more, NewNonce, {FeedId, {resume, Last}}};
        {failed, Reason, Seq} ->
            ?SSB_INFO("EBT: stopped sending ~s to the peer at seq ~p: ~p~n",
                      [FeedId, Seq, Reason]),
            NewNonce
    end.

%% One message of a catch-up: send it if the peer lacks it, unless a send
%% has already failed or the slice is out of time.  Acc is
%% {ok | stopped | {failed, Reason, Seq}, Nonce, LastSent}; LastSent is the
%% sequence of the last message that went out.  `stopped` is only reached
%% once a message has been sent, so every slice makes progress.
%% Called after each send: the first starts this feed's ?FEED_SEND_MS.
sent_for_long_enough(Now) ->
    case get(ebt_sending_since) of
        undefined -> put(ebt_sending_since, Now), false;
        Since     -> Now - Since >= ?FEED_SEND_MS
    end.

send_step(_MsgData, _AfterSeq, _Send, _Stop, {{failed, _, _}, _, _} = Acc) ->
    Acc;
send_step(_MsgData, _AfterSeq, _Send, _Stop, {stopped, _, _} = Acc) ->
    Acc;
send_step(MsgData, AfterSeq, Send, Stop, {ok, Nonce, Last} = Acc) ->
    try message:decode(MsgData, false) of
        #message{sequence = Seq} when Seq > AfterSeq ->
            case Send(MsgData, Nonce) of
                {ok, N}            -> {case Stop() of true -> stopped; false -> ok end,
                                       N, Seq};
                {{error, Why}, N}  -> {{failed, Why, Seq}, N, Last}
            end;
        #message{} ->
            Acc
    catch
        _:Err ->
            ?SSB_INFO("EBT: skipping bad stored msg: ~p~n", [Err]),
            Acc
    end.

%% Send a single raw message binary over the duplex stream, answering
%% {gen_tcp:send result, NewNonce}.
%% Only the "value" object is sent (not the full {key,value,timestamp} envelope),
%% consistent with how createHistoryStream works with keys:false.
send_msg_data(MsgData, OutReqNo, Socket, Nonce, Key) ->
    {PropList} = utils:nat_decode(MsgData),
    SendData = iolist_to_binary(
                   message:ssb_encoder(proplists:get_value(~"value", PropList),
                                       fun message:ssb_encoder/3, [pretty, use_nil])),
    %%?SSB_DEBUG("EBT: sending msg ~p to output req ~p~n", [SendData, OutReqNo]),
    Flags = rpc_processor:create_flags(1, 0, 2),
    Header = rpc_processor:create_header(Flags, size(SendData), OutReqNo),
    utils:send_data_checked(utils:combine(Header, SendData), Socket, Nonce, Key).

%% A note acknowledging what we have stored: for each feed in Seqs, that we
%% hold it up to that sequence and still want more.
send_clock_note(Seqs, OutReqNo, Socket, Nonce, Key) ->
    Ack = utils:encode_rec({[{FeedId, ebt_vc:encode_clock_int(true, true, Seq)}
                             || FeedId := Seq <- Seqs]}),
    Flags = rpc_processor:create_flags(1, 0, 2),
    Header = rpc_processor:create_header(Flags, size(Ack), OutReqNo),
    utils:send_data(utils:combine(Header, Ack), Socket, Nonce, Key).

%% Build the {FeedId, encoded_int} clock entry for one feed, or `skip` if the
%% feed process can't answer promptly.  During heavy replication a feed gen_server
%% could be blocked for seconds inside a foldl (it did the socket sends for EBT,
%% which now run in the connection's process instead; a big store or an
%% archive can still keep it busy), and a default 5s gen_server:call timeout here used to crash the whole
%% connection (full DB → many busy feeds).  Skipping a momentarily busy feed just
%% omits it from this clock; it is re-advertised on the next clock/anti-entropy.
%%
%% Reads the feed's sequence from its STATE, not from the last stored
%% message.  Two reasons: it is a gen_server reply rather than a disk read
%% per feed per clock build, and — the correctness one — a feed carrying a
%% validation floor has a sequence but no stored messages yet.  Asking the
%% log would report 0 for such a feed and ask the peer to send the entire
%% history we deliberately declined to fetch.
%%
%% The skip depends on the timeout: with the old `infinity` it never
%% happened, and a busy feed held up the clock.
clock_entry_for(FeedId, Pid) ->
    try ssb_feed:current_seq(Pid, ?FEED_SEQ_TIMEOUT_MS) of
        S when is_integer(S) -> {FeedId, ebt_vc:encode_clock_int(true, true, S)};
        _                    -> {FeedId, ebt_vc:encode_clock_int(true, true, 0)}
    catch
        _:_ ->
            ?SSB_DEBUG("EBT: skipping busy/unavailable feed in clock: ~p~n", [FeedId]),
            skip
    end.

%% Decode an incoming message and store it in the appropriate feed.
%% Body is the value-only JSON (no key/timestamp wrapper), as sent by EBT
%% and createHistoryStream with keys:false.
%% Returns {ok, FeedId, Seq} on success so the caller can send a clock ack.
store_message(Body) ->
    try
        Msg = message:decode_value(Body, true),
        case replicate_feed(Msg#message.author) of
            false ->
                ?SSB_DEBUG("EBT: dropping msg for non-replicated feed ~p~n",
                           [Msg#message.author]),
                error;
            true ->
                case utils:find_or_create_feed_pid(Msg#message.author) of
                    bad ->
                        ?SSB_INFO("EBT: bad author in received message: ~p~n",
                            [{Msg#message.author, Msg#message.id}]),
                        error;
                    Pid ->
                        case ssb_feed:store_msg_checked(Pid, Msg) of
                            stored ->
                                {ok, Msg#message.author, Msg#message.sequence};
                            skipped when Msg#message.validated =:= false ->
                                %% Failed its signature check: keep what the
                                %% peer sent, the only evidence of whether
                                %% it was forged or we re-encoded it wrong.
                                _ = rejected_msgs:keep(Msg, Body),
                                skipped;
                            _ ->
                                %% Duplicate, or a chain-broken message we
                                %% reject: don't ack, so we don't re-invite the
                                %% peer to resend.
                                skipped
                        end
                end
        end
    catch
        Class:Reason ->
            %% Name the feed and sequence.  Without them this line says a
            %% message was dropped but not which one, and a single
            %% undecodable message silently stalls its whole feed: every
            %% later message fails the chain check against a tail that
            %% never advanced past the hole.  Reconstructing that from the
            %% resulting rejection spam took an hour once; it should take
            %% one line.
            ?SSB_INFO("EBT: dropped message ~s: ~p:~p — this feed will "
                      "stall here until the peer resends from our tail~n",
                      [describe(Body), Class, Reason]),
            error
    end.

%% Best-effort "which message was that" for one we could not handle.
%% Deliberately its own decode with validation off: whatever broke the
%% real one may well break this too, so it must never raise.
describe(Body) ->
    try
        {Props} = utils:nat_decode(Body),
        io_lib:format("~s seq ~p",
                      [?pgv(~"author", Props), ?pgv(~"sequence", Props)])
    catch _:_ ->
        io_lib:format("(undecodable, ~p bytes)", [byte_size(Body)])
    end.

check_feed_cnt(Cnt) when Cnt rem 1000 =:= 0 ->
    ?SSB_DEBUG("EBT: feeds processed: ~p~n", [Cnt]);
check_feed_cnt(_) ->
    ok.

-ifdef(TEST).

%% A catch-up stops at the first failed send: nothing after it is sent,
%% and the failure says where.  Messages the peer already has are passed
%% over without a send.
send_step_stops_at_first_failure_test() ->
    Msg = fun(Seq) ->
              message:encode(#message{id = <<"%m", (integer_to_binary(Seq))/binary>>,
                                      previous = nil, author = <<"@a.ed25519">>,
                                      sequence = Seq, timestamp = 1, hash = ~"sha256",
                                      content = {[{~"type", ~"t"}]},
                                      signature = ~"sig", received = 1, swapped = false})
          end,
    Self = self(),
    %% The peer has 1 and 2; the send of 4 fails.
    Send = fun(Data, N) ->
               #message{sequence = S} = message:decode(Data, false),
               Self ! {sent, S},
               case S of
                   4 -> {{error, timeout}, N + 1};
                   _ -> {ok, N + 1}
               end
           end,
    Never = fun() -> false end,
    Result = lists:foldl(fun(M, Acc) -> send_step(M, 2, Send, Never, Acc) end,
                         {ok, 0, 2}, [Msg(S) || S <- lists:seq(1, 8)]),
    %% 3 went out, 4 failed
    ?assertEqual({{failed, timeout, 4}, 2, 3}, Result),
    Sent = fun Loop(Acc) -> receive {sent, S} -> Loop([S | Acc]) after 0 -> lists:reverse(Acc) end end,
    ?assertEqual([3, 4], Sent([])).

%% Out of time, a catch-up stops after the message in hand and says where
%% it got to; it never stops before sending one, and messages the peer has
%% do not count as progress.
send_step_stops_at_deadline_test() ->
    Msg = fun(Seq) ->
              message:encode(#message{id = <<"%m", (integer_to_binary(Seq))/binary>>,
                                      previous = nil, author = <<"@a.ed25519">>,
                                      sequence = Seq, timestamp = 1, hash = ~"sha256",
                                      content = {[{~"type", ~"t"}]},
                                      signature = ~"sig", received = 1, swapped = false})
          end,
    Send = fun(_Data, N) -> {ok, N + 1} end,
    Always = fun() -> true end,
    Run = fun(Stop) -> lists:foldl(fun(M, Acc) -> send_step(M, 2, Send, Stop, Acc) end,
                                   {ok, 0, 2}, [Msg(S) || S <- lists:seq(1, 8)])
          end,
    ?assertEqual({stopped, 1, 3}, Run(Always)),
    %% time runs out after the third send
    put(sends, 0),
    AfterThree = fun() -> N = get(sends) + 1, put(sends, N), N >= 3 end,
    ?assertEqual({stopped, 3, 5}, Run(AfterThree)),
    ?assertEqual({ok, 6, 8}, Run(fun() -> false end)).

%% A feed's sending time starts at its first send, not at the start of
%% the slice: skipping what the peer already has costs none of it.
feed_budget_starts_at_first_send_test() ->
    erase(ebt_sending_since),
    ?assertNot(sent_for_long_enough(100000)),
    ?assertNot(sent_for_long_enough(100000 + ?FEED_SEND_MS - 1)),
    ?assert(sent_for_long_enough(100000 + ?FEED_SEND_MS)),
    erase(ebt_sending_since).

%% A step that stops part way through a feed puts the rest of that feed
%% back at the front and comes back for it, before the feeds after it.
slice_resumes_a_feed_cut_short_test() ->
    erase(),
    started = join_clock(7, [{a, 1}, {b, 1}]),
    Step = fun({a, 1}, N) -> {more, N + 1, {a, {resume, 40}}};
              ({F, _}, N) -> put({did, F}, true), N + 1
           end,
    ?assertEqual({continue, 1, {clock, 7}},
                 run_slice(7, 999999, fun() -> 0 end, Step, 0)),
    ?assertEqual({[{a, {resume, 40}}, {b, 1}], 0}, get({ebt_clock, 7})),
    ?assertEqual(undefined, get({did, b})),
    %% the peer's own note for a feed wins over a resume of it
    joined = join_clock(7, [{a, 50}]),
    {Rest, 0} = get({ebt_clock, 7}),
    ?assertEqual([{a, 50}, {b, 1}], lists:sort(Rest)).

%% While the set is replaced over and over, a feed in every version of it
%% is never reported missing.
replace_repl_set_has_no_gap_test() ->
    Owned = case ets:info(?REPL_SET) of
                undefined -> ets:new(?REPL_SET, [set, named_table, public]), true;
                _ -> false
            end,
    Stay = <<"@stay.ed25519">>,
    [Stay] = replace_repl_set([Stay]),
    Self = self(),
    Reader = spawn(fun() -> Self ! {misses, read_loop(Stay, 0, 0)} end),
    [replace_repl_set([Stay | [<<"@f", (integer_to_binary(I))/binary>>
                               || I <- lists:seq(1, N rem 50)]])
     || N <- lists:seq(1, 20000)],
    Reader ! stop,
    receive {misses, M} -> ?assertEqual(0, M) end,
    [] = replace_repl_set([]),
    %% what joined, and only that
    ?assertEqual([<<"@a">>, <<"@b">>], replace_repl_set([<<"@b">>, <<"@a">>])),
    ?assertEqual([<<"@c">>], replace_repl_set([<<"@a">>, <<"@b">>, <<"@c">>])),
    ?assertEqual([], replace_repl_set([<<"@a">>])),
    [] = replace_repl_set([]),
    ?assertNot(replicate_feed(Stay)),
    Owned andalso ets:delete(?REPL_SET).

read_loop(F, N, Misses) ->
    receive stop -> Misses
    after 0 ->
        read_loop(F, N + 1, Misses + case replicate_feed(F) of true -> 0; false -> 1 end)
    end.

%% A note below what was sent recently is in flight; an old one, or one at
%% or above what was sent, is believed.
%% A feed process that takes the call and never answers, like one stuck in
%% a long store: the clock leaves it out instead of waiting.
busy_feed_is_skipped_test() ->
    Busy = spawn(fun() -> receive _ -> timer:sleep(infinity) end end),
    F = <<"@busy.ed25519">>,
    T0 = erlang:monotonic_time(millisecond),
    ?assertEqual(skip, clock_entry_for(F, Busy)),
    Busy2 = spawn(fun() -> receive _ -> timer:sleep(infinity) end end),
    ?assertEqual(false, has_more_than(Busy2, 0)),
    ?assert(erlang:monotonic_time(millisecond) - T0 < 5 * ?FEED_SEQ_TIMEOUT_MS),
    exit(Busy, kill), exit(Busy2, kill).

sent_floor_test() ->
    F = <<"@f.ed25519">>,
    erase({ebt_sent, F}),
    ?assertEqual(5, sent_floor(F, 5, 1000)),
    ok = mark_sent(F, 100, 5, 1000),
    ?assertEqual(100, sent_floor(F, 5, 1000 + 59999)),
    ?assertEqual(5, sent_floor(F, 5, 1000 + 60000)),
    ?assertEqual(120, sent_floor(F, 120, 1000)),
    %% nothing sent past the start: nothing recorded
    ok = mark_sent(<<"@g.ed25519">>, 7, 7, 1000),
    ?assertEqual(undefined, get({ebt_sent, <<"@g.ed25519">>})),
    erase({ebt_sent, F}).

%% Many stored messages, one note: the first at once, the rest held for
%% ?ACK_MS and then sent together with each feed's highest sequence.
acks_coalesce_test() ->
    erase(ebt_acks), erase(ebt_acks_at),
    {ok, L} = gen_tcp:listen(0, [binary, {active, false}]),
    {ok, Port} = inet:port(L),
    {ok, C} = gen_tcp:connect("localhost", Port, [binary, {active, false}]),
    {ok, A} = gen_tcp:accept(L),
    Notes = fun Recv(Acc) ->
                    case gen_tcp:recv(A, 0, 200) of
                        {ok, B} -> Recv(<<Acc/binary, B/binary>>);
                        {error, timeout} -> notes(Acc)
                    end
            end,
    ack_later(<<"@a">>, 1),
    flush_acks(-1, {plain, C}, 0, key),
    ?assertEqual([#{<<"@a">> => 1}], Notes(<<>>)),
    [begin ack_later(<<"@a">>, S), flush_acks(-1, {plain, C}, 0, key) end
     || S <- lists:seq(2, 50)],
    ack_later(<<"@b">>, 7),
    flush_acks(-1, {plain, C}, 0, key),
    ?assertEqual([], Notes(<<>>)),
    put(ebt_acks_at, now_ms() - ?ACK_MS),
    flush_acks(-1, {plain, C}, 0, key),
    ?assertEqual([#{<<"@a">> => 50, <<"@b">> => 7}], Notes(<<>>)),
    [gen_tcp:close(S) || S <- [A, C, L]],
    erase(ebt_acks), erase(ebt_acks_at).

%% Decode the clock frames in Bin: [#{Feed => Seq}].
notes(<<>>) -> [];
notes(<<_Flags, Len:32, _Req:32/signed, Body:Len/binary, Rest/binary>>) ->
    {Props} = utils:nat_decode(Body),
    [maps:from_list([{F, element(3, ebt_vc:decode_clock_int(V))} || {F, V} <- Props])
     | notes(Rest)].

full_clock_test() ->
    config:start_link("test/ssb.cfg"),
    keys:start_link(),
    ssb_feed_sup:start_link(),

    %% Register three feeds in the local registry.
    {PubA, _} = utils:create_key_pair(),
    {PubB, _} = utils:create_key_pair(),
    FeedA = utils:display_pub(PubA),
    FeedB = utils:display_pub(PubB),
    OwnFeed = keys:pub_key_disp(),
    _ = utils:find_or_create_feed_pid(FeedA),
    _ = utils:find_or_create_feed_pid(FeedB),
    _ = utils:find_or_create_feed_pid(OwnFeed),

    %% full_clock/0 builds from the replication set, so seed it directly here
    %% (this unit test has no social graph to drive recompute_repl_set/0).
    case ets:info(?REPL_SET) of
        undefined -> ets:new(?REPL_SET, [set, named_table, public]);
        _         -> ets:delete_all_objects(?REPL_SET)
    end,
    [ets:insert(?REPL_SET, {F}) || F <- [FeedA, FeedB, OwnFeed]],

    {Clock} = full_clock(),
    ?assert(is_list(Clock)),

    %% All three feeds must appear in the clock.
    ?assert(lists:keymember(FeedA, 1, Clock)),
    ?assert(lists:keymember(FeedB, 1, Clock)),
    ?assert(lists:keymember(OwnFeed, 1, Clock)),

    %% Every entry must decode to {replicate=true, receive=true, seq>=0}.
    lists:foreach(fun({_Id, Enc}) ->
        {true, true, Seq} = ebt_vc:decode_clock_int(Enc),
        ?assert(Seq >= 0)
    end, Clock),

    %% We created ?REPL_SET ourselves (ebt is not started in this test); drop it
    %% so later tests' ebt:init/1 can create it fresh.
    catch ets:delete(?REPL_SET),

    process_flag(trap_exit, true),
    exit(whereis(ssb_feed_sup), shutdown),
    receive {'EXIT', _, _} -> ok after 1000 -> ok end,
    gen_server:stop(keys),
    gen_server:stop(config).

%% Gate logic: the replication set admits our own feed, direct follows and
%% room members, rejects strangers, and lets a block win even over membership.
repl_set_test_() ->
    {setup, fun rs_setup/0, fun rs_cleanup/1, fun(_) -> ?_test(repl_set_logic()) end}.

rs_setup() ->
    catch gen_server:stop(ebt),
    catch gen_server:stop(room_store),
    catch gen_server:stop(ssb_social_graph),
    catch gen_server:stop(ssb_store),
    catch gen_server:stop(keys),
    catch gen_server:stop(config),
    Home = filename:join("/tmp", "ebt_rs_"
                         ++ integer_to_list(erlang:system_time(microsecond))),
    ok = filelib:ensure_dir(Home ++ "/"),
    application:set_env(ssb, ssb_home, Home),
    {ok, _} = config:start_link("test/ssb.cfg"),
    {ok, _} = keys:start_link(),
    {ok, _} = ssb_store:start_link(),
    {ok, _} = ssb_social_graph:start_link(),
    {ok, _} = room_store:start_link(),
    {ok, _} = ebt:start_link(),
    Home.

rs_cleanup(Home) ->
    catch gen_server:stop(ebt),
    catch gen_server:stop(room_store),
    catch gen_server:stop(ssb_social_graph),
    catch gen_server:stop(ssb_store),
    catch gen_server:stop(keys),
    catch gen_server:stop(config),
    os:cmd("rm -rf " ++ Home),
    application:unset_env(ssb, ssb_home),
    ok.

rs_fresh_feed() ->
    #{public := Pub} = ssb_crypto:sign_keypair(),
    <<"@", (base64:encode(Pub))/binary, ".ed25519">>.

%% Assert one contact edge by folding a contact message into the view,
%% the same path a stored message takes.
rs_edge(Source, Dest, Field, Value) ->
    Msg = #message{author = Source, sequence = 1,
                   content = {[{~"type", ~"contact"},
                               {~"contact", Dest},
                               {Field, Value}]}},
    _ = ssb_social_graph:view_entry(Msg),
    ok.

repl_set_logic() ->
    Self     = keys:pub_key_disp(),
    Follow   = rs_fresh_feed(),
    Member   = rs_fresh_feed(),
    Blocked  = rs_fresh_feed(),
    Stranger = rs_fresh_feed(),
    %% Seed the graphs through the view, not by poking its storage — it
    %% is store-backed now, and a test that knew the table name was
    %% coupled to an implementation detail it had no business knowing.
    ok = rs_edge(Self, Follow,  ~"following", true),
    ok = rs_edge(Self, Blocked, ~"blocking",  true),
    ok = room_store:add_member(Member),
    ok = refresh_repl_set(),
    ?assert(replicate_feed(Self)),         %% our own feed
    ?assert(replicate_feed(Follow)),       %% a direct follow
    ?assert(replicate_feed(Member)),       %% a room member
    ?assertNot(replicate_feed(Blocked)),   %% blocked
    ?assertNot(replicate_feed(Stranger)),  %% neither followed nor a member
    %% A block wins even over membership.
    ok = rs_edge(Self, Member, ~"blocking", true),
    ok = refresh_repl_set(),
    ?assertNot(replicate_feed(Member)).

%% Only just gone quiet: start a clock, say nothing.  The first tick after
%% a handshake always catches some peers before their stream is up.
quiet_starts_a_clock_rather_than_warning_test() ->
    Pid = self(),
    ?assertEqual({1000, false}, maps:get(Pid, note(Pid, false, 1000, #{}, #{}))).

%% Still quiet past the grace period: warn, and remember having warned.
quiet_past_the_grace_period_warns_once_test() ->
    Pid = self(),
    Acc = note(Pid, false, ?QUIET_GRACE_MS + 1, #{Pid => {0, false}}, #{}),
    ?assertEqual({0, true}, maps:get(Pid, Acc)),
    Acc2 = note(Pid, false, ?QUIET_GRACE_MS * 10, Acc, #{}),
    ?assertEqual({0, true}, maps:get(Pid, Acc2)).

%% A peer that starts replicating drops out, so a later reconnect gets a
%% fresh clock rather than an instant warning.
replicating_peer_is_forgotten_test() ->
    Pid = self(),
    ?assertEqual(#{}, note(Pid, true, 999999, #{Pid => {0, true}}, #{})).

%% Too busy to answer means mid-fold, writing messages to a socket. That
%% is the opposite of the symptom and must never be reported as one.
busy_peer_is_not_a_symptom_test() ->
    Pid = self(),
    ?assertEqual(#{}, note(Pid, unknown, ?QUIET_GRACE_MS * 10,
                           #{Pid => {0, false}}, #{})).


%% A clock longer than one slice stops at the deadline with the rest in
%% hand, picks up where it stopped, and is forgotten once done.
clock_runs_in_slices_test() ->
    erase(),
    put(tick, 0),
    Now = fun() -> T = get(tick) + 400, put(tick, T), T end,
    Step = fun({F, _}, N) -> [F | N] end,
    started = join_clock(7, [{a, 1}, {b, 1}, {c, 1}, {d, 1}]),
    %% 400 then 800 are short of 1000; the third feed's tick reaches it.
    ?assertEqual({continue, [c, b, a], {clock, 7}},
                 run_slice(7, 1000, Now, Step, [])),
    ?assertEqual({[{d, 1}], 3}, get({ebt_clock, 7})),
    ?assertEqual([d, c, b, a], run_slice(7, 999999, Now, Step, [c, b, a])),
    ?assertEqual(undefined, get({ebt_clock, 7})).

%% A slice that starts past its deadline still does one feed, so a busy
%% connection cannot stall a clock for ever.
slice_always_makes_progress_test() ->
    erase(),
    started = join_clock(7, [{a, 1}, {b, 1}]),
    ?assertMatch({continue, [a], _},
                 run_slice(7, 0, fun() -> 1 end, fun({F, _}, N) -> [F | N] end, [])).

%% A clock arriving mid-pass joins it rather than starting another: its
%% entries win over those not yet done, and new feeds are added.
clock_mid_pass_joins_test() ->
    erase(),
    started = join_clock(7, [{a, 1}, {b, 1}]),
    put({ebt_clock, 7}, {[{b, 1}], 1}),
    joined = join_clock(7, [{b, 5}, {c, 2}]),
    {Rest, 1} = get({ebt_clock, 7}),
    ?assertEqual([{b, 5}, {c, 2}], lists:sort(Rest)),
    %% another stream's clock is its own
    started = join_clock(9, [{a, 1}]).

%% A continuation that arrives after its clock is done (a second one, as a
%% stale connection response once queued) does nothing and does not crash.
stale_continuation_is_harmless_test() ->
    erase(),
    Step = fun(_, _) -> error(must_not_run) end,
    ?assertEqual(nonce, run_slice(7, 999999, fun() -> 0 end, Step, nonce)).

-endif.
