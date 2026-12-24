%% SPDX-License-Identifier: GPL-2.0-only
%%
%% Copyright (C) 2023 Charles Moid
%%
%% Per-feed gen_server.  Each SSB feed gets one instance, managed by
%% ssb_feed_sup.  Owns one append-only file: log.offset, this feed's
%% messages, plus the archived segments and hints beside it.
%%
-module(ssb_feed).

-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").
-endif.

-include_lib("ssb/include/ssb.hrl").

-behaviour(gen_server).

%% API
-export([start_link/1]).

-export([whoami/1,
         post_content/2,
         post_private/3,
         store_msg/2,
         store_msg_checked/2,
         fetch_msg/2,
         fetch_last_msg/1,
         foldl/3,
         archive/1,
         archive_boundary/1,
         seed_floor/2,
         current_seq/1,
         current_seq/2,
         lowest_seq/1,
         servable_from/2,
         fold_servable/5,
         reset_log_slots/0]).

%% gen_server callbacks
-export([init/1, handle_call/3, handle_cast/2, handle_info/2,
         terminate/2, code_change/3]).

-compile({no_auto_import,[size/1]}).
-import(utils, [load_term/1,
                 size/1]).

%% How long a feed may hold its log write handle without writing before
%% giving the fd back.  Long enough to span a replication burst, short
%% enough that an idle node settles back to no open logs.
-define(LOG_IDLE_MS, 30_000).

%% Ceiling on log write handles held across the whole node, and the thing
%% that actually bounds fd use — see log_fd/1.  Deliberately well under any
%% plausible RLIMIT_NOFILE, because these compete with sockets, blobs and
%% SQLite for the same budget: the handles are an optimisation, and running
%% out of fds is not a degradation but an outage.  Override with
%% {max_open_feed_logs, N} in the ssb app env.
-define(MAX_OPEN_LOGS, 64).
-define(LOG_SLOTS, {?MODULE, open_log_slots}).


-record(state, {id,
                %% is this the feed of the key the node booted with?  Fixed
                %% for the life of the process: the key only changes across
                %% a restart.
                own = false,
                last_msg = null,
                last_seq = 0,
                feed,
                msg_cache,
                %% has the whole live log been indexed into msg_cache in
                %% this run?  Reset whenever the live log is replaced.
                indexed = false,
                %% write handle for the live log, opened on first write and
                %% held while the feed stays busy.  undefined whenever the
                %% log it pointed at has been replaced (see close_log/1),
                %% or after an idle period (see close_idle_log).
                fd,
                %% has fd been written to since the last idle tick?  Drives
                %% the release of a quiet feed's handle.
                fd_used = false,
                %% undefined, or {FirstRejectedSeq, Count} while a peer is
                %% offering messages that do not link our tail.  Keeps the
                %% rejection log to one line per stall instead of one per
                %% message.
                chain_break,
                %% same shape, for messages that failed the signature check
                bad_sig,
                %% and for messages that failed msg_format:check/1
                bad_format}).
%%%===================================================================
%%% API
%%%===================================================================

start_link(FeedId) ->
    gen_server:start_link(?MODULE, [FeedId], []).

whoami(FeedPid) ->
    gen_server:call(FeedPid, whoami).

post_content(FeedPid, Content) ->
    gen_server:call(FeedPid, {post, Content}, infinity).

%% Encrypt Content as a private-box message addressed to RecipientIds
%% (list of <<"@pubkey.ed25519">> strings) and post it to the feed.
post_private(FeedPid, Content, RecipientIds) ->
    JsonContent = iolist_to_binary(message:ssb_encoder(Content, fun message:ssb_encoder/3, [])),
    Encrypted = private_box:encrypt(JsonContent, RecipientIds),
    gen_server:call(FeedPid, {post, Encrypted}, infinity).

store_msg(FeedPid, Msg) ->
    gen_server:call(FeedPid, {store, Msg}, infinity).

%% Like store_msg/2 but rejects a message that does not continue the feed's
%% chain (wrong `previous`, or a gap).  Used by the untrusted EBT ingest path;
%% trusted/local callers use store_msg/2.
store_msg_checked(FeedPid, Msg) ->
    gen_server:call(FeedPid, {store_checked, Msg}, infinity).

%% The message with id Key from this feed's history — the live log first,
%% then the archived segments — or `not_found` if the feed does not hold it.
fetch_msg(FeedPid, Key) ->
    gen_server:call(FeedPid, {fetch, Key}).

fetch_last_msg(FeedPid) ->
    gen_server:call(FeedPid, {fetch_last_msg}).

foldl(FeedPid, Fun, Acc) ->
    gen_server:call(FeedPid, {foldl, Fun, Acc}, infinity).

archive(FeedPid) ->
    gen_server:call(FeedPid, archive, infinity).

%% The newest archive boundary this feed can offer a peer, or `none`.
%%
%% do_archive/1 deletes the live log and writes the genesis as the first
%% record of the new one, so the first record of log.offset IS the newest
%% archive genesis — for a feed that has ever archived.  For any other feed
%% the first record is just its ordinary seq 1.  No index needed, one pread.
archive_boundary(FeedPid) ->
    gen_server:call(FeedPid, archive_boundary, infinity).

%% The lowest sequence this node can serve for the feed — the sequence of
%% the first record in the live log.
%%
%% 1 for an ordinary feed.  Above 1 whenever the early history is gone,
%% which happens two ways: we archived it (the frozen segments are not
%% served), or we adopted a validation floor and never fetched it.  Both
%% collapse to the same question, which is why this asks the log rather
%% than consulting feed_floor — the archiver has no floor record.
lowest_seq(FeedPid) ->
    element(1, gen_server:call(FeedPid, seq_bounds, infinity)).

%% Fold Fun(MsgBinary, Acc) over what we can serve for this feed, in
%% sequence order, taking the cheapest read that covers the request.
%%
%% The live log alone whenever the caller is already at or above where it
%% starts, which is the overwhelmingly common case and stays exactly as
%% fast as it was: a gen_server call, consistent with concurrent writes.
%%
%% Segments plus live log only when the caller asks below that and archive
%% serving is on.  That read deliberately does NOT go through the feed
%% process: the segments are immutable once written, so no lock is needed,
%% and decompressing one while holding the gen_server would block every
%% store and every other reader for the duration.
%%
%% Callers still filter by sequence themselves — this decides which bytes
%% to walk, not which to send.
%%
%% The live log is read here too, in the CALLER's process, not inside the
%% feed process.  Both callers send to a peer as they go (EBT catch-up,
%% createHistoryStream), and a fold inside the feed process meant every
%% send to a slow or silent peer held that feed — so one phone pulling a
%% long feed over a stalling link froze the feed for every other client
%% of the node, and for its own stores.  Reading outside is safe: the feed
%% process is the only writer and only ever appends, without
%% delayed_write, so a reader sees every stored frame; a frame being
%% written as we reach it is torn, and the fold stops cleanly before it
%% (that message is pushed live, or comes with the next clock).  Archiving
%% deletes the live log rather than rewriting it, so a fold already
%% reading finishes on the old file, whose messages are all still valid.
fold_servable(FeedId, FeedPid, AfterSeq, Fun, Acc) ->
    {Lowest, LiveStart, LiveLog} = gen_server:call(FeedPid, read_bounds, infinity),
    %% Lowest < LiveStart is the only case where segments are both present
    %% AND allowed: lowest_held_seq/2 has already applied the archive
    %% serving policy, so this never has to ask it again — and a node with
    %% serving off never touches a segment even though it has them.
    case AfterSeq >= LiveStart - 1 orelse Lowest >= LiveStart of
        true ->
            utils:fold_log_file(Fun, Acc, LiveLog);
        false ->
            feed_store:fold_feed(Fun, Acc, ?b2l(utils:feed_dir(FeedId)))
    end.

%% May a peer that already holds AfterSeq be served from this feed?
%%
%% Our live log starts at Lowest, so the first message we would send
%% carries previous = id(Lowest - 1).  A peer can only chain it if it
%% already holds Lowest - 1; anyone below that receives messages it cannot
%% link to anything.
%%
%% That is a correctness guard rather than a politeness.  A strict client
%% rejects the orphans, which is merely noisy.  A LENIENT one — and not
%% every client validates the previous-chain — stores them as though they
%% were the feed and then relays them, which is how one truncated feed
%% becomes several corrupted replicas.
%%
%% Expressed once, here, because EBT and createHistoryStream both need it
%% and a rule stated twice is a rule that drifts.
servable_from(FeedPid, AfterSeq) ->
    case lowest_seq(FeedPid) of
        Lowest when AfterSeq >= Lowest - 1 -> true;
        Lowest                             -> {false, Lowest}
    end.

%% Adopt Genesis as this feed's validation floor: hold it from that
%% sequence on, and never fetch what lies below.
%%
%% The mechanism is deliberately NOT a new case in chain validation.
%% Seeding {last_seq, last_msg} with {Seq - 1, previous(Genesis)} makes the
%% genesis an ordinary in-chain successor, so chain_continues/2 — and every
%% guard built on it — keeps working untouched.  A floor is a statement
%% about where we started, not a hole in validation.
seed_floor(FeedPid, #message{} = Genesis) ->
    gen_server:call(FeedPid, {seed_floor, Genesis}, infinity).

%% This feed's current sequence, from state rather than from disk.
current_seq(FeedPid) ->
    gen_server:call(FeedPid, current_seq, infinity).

%% The same with a timeout, for callers that would rather do without the
%% answer than wait on a feed busy storing or archiving (clock building).
%% Exits {timeout, _} like any gen_server:call.
current_seq(FeedPid, Timeout) ->
    gen_server:call(FeedPid, current_seq, Timeout).


%%%===================================================================
%%% gen_server callbacks
%%%===================================================================
init([FeedId]) ->
    process_flag(trap_exit, true),
    Feed = init_directories(FeedId),
    State = #state{id = FeedId,
                   own = is_own(FeedId),
                   feed = Feed,
                   msg_cache = ets:new(messages, [])},
    %% Register in the global feed registry when running under ssb_feed_sup.
    %% The guard keeps direct start_link/1 calls (e.g. in unit tests) working.
    case ets:info(ssb_feed_registry) of
        undefined -> ok;
        _         -> ets:insert(ssb_feed_registry, {FeedId, self()})
    end,
    {ok, check_owner_feed(State)}.

handle_call(archive, _From, #state{id = Id, last_seq = LastSeq} = State) ->
    CanPost = Id == keys:pub_key_disp(),
    if not CanPost ->
            {reply, {error, not_owner}, State};
       LastSeq =:= 0 ->
            %% Nothing to freeze.  This used to badmatch on the absent log
            %% and take the feed process down with it — and a feed process
            %% is shared by every caller, so one bad archive call was an
            %% outage for that feed (cf. do_fetch/2's note).
            {reply, {error, nothing_to_archive}, State};
       true ->
            case do_archive(State) of
                {error, Reason}    -> {reply, {error, Reason}, State};
                {NewState, BlobId} -> {reply, {ok, BlobId}, NewState}
            end
    end;

handle_call(archive_boundary, _From, #state{feed = FeedFile} = State) ->
    {reply, read_archive_boundary(FeedFile), State};

handle_call({seed_floor, Genesis}, _From, State) ->
    {Reply, NewState} = do_seed_floor(Genesis, State),
    {reply, Reply, NewState};

handle_call(current_seq, _From, #state{last_seq = Seq} = State) ->
    {reply, Seq, State};

%% {lowest we can serve, where the live log starts}.  The first drives the
%% servability guard, the second decides whether a read has to touch the
%% frozen segments at all.  They differ only on a feed that has archived
%% while archive serving is on.
handle_call(seq_bounds, _From, #state{id = Id, feed = FeedFile,
                                      last_seq = LastSeq} = State) ->
    Live = first_seq(FeedFile, LastSeq),
    {reply, {lowest_held_seq(Id, Live), Live}, State};

%% The same, plus the live log's path, for fold_servable/5 to read it
%% outside this process.
handle_call(read_bounds, _From, #state{id = Id, feed = FeedFile,
                                       last_seq = LastSeq} = State) ->
    Live = first_seq(FeedFile, LastSeq),
    {reply, {lowest_held_seq(Id, Live), Live, FeedFile}, State};

handle_call(whoami, _From, #state{id = Id} = State) ->
    {reply, Id, State};

%% A given peer can only post to the feed it owns, and only when the
%% fork guard says this store is not behind that feed's real head.
handle_call({post, _Content}, _From, #state{own = false} = State) ->
    {reply, no_post, State};
handle_call({post, Content}, _From, State) ->
    case own_feed:may_publish() of
        ok ->
            case post(Content, State) of
                {ok, NewState}      -> {reply, ok, NewState};
                {error, _} = Refused -> {reply, Refused, State}
            end;
        {error, _} = Refused ->
            {reply, Refused, State}
    end;

handle_call({store, Msg}, _From, #state{last_seq = Before} = State) ->
    NewState = store(Msg, State),
    %% store/2 skips sequences we already have; report which happened so EBT
    %% only acks (and re-invites the peer) for genuinely new messages.
    Status = case NewState#state.last_seq > Before of
        true  -> stored;
        false -> skipped
    end,
    {reply, Status, NewState};

%% Ingest from an untrusted peer: verify the signature, the format, then
%% the chain.
%%
%% Independent guards, and none subsumes another.  The chain check stops
%% a hole being spliced into a feed and served onward; the signature
%% check stops content being attributed to an author who never wrote it;
%% the format check stops us keeping a message every other peer refuses.
%% A forged message can chain perfectly, a genuine message can arrive out
%% of order, and a well-signed one can still be malformed.
handle_call({store_checked, Msg}, _From,
            #state{last_seq = Before, last_msg = LastMsg, id = FeedId} = State) ->
    case signature_ok(Msg, FeedId, State) of
        {false, State1} ->
            {reply, skipped, State1};
        {true, State1} ->
            case format_ok(Msg, FeedId, State1) of
                {false, State2} ->
                    {reply, skipped, State2};
                {true, State2} ->
                    store_if_chained(Msg, LastMsg, Before, FeedId, State2)
            end
    end;


handle_call({fetch, Key}, _From, State) ->
    {Reply, NewState} = do_fetch(Key, State),
    {reply, Reply, NewState};

handle_call({fetch_last_msg}, _From, #state{feed = Feed,
                                           msg_cache = Messages} = State) ->
    Resp = feed_get_last(Feed),
    case Resp of
        {Pos, Msg, Key} ->
            ets:insert(Messages, {Key, Pos}),
            {reply, message:decode(Msg, false), State};
        Else ->
            {reply, Else, State}
    end;

handle_call({foldl, Fun, Acc}, _From, #state{feed = Feed} = State) ->
    {reply, utils:fold_log_file(Fun, Acc, Feed), State}.

handle_cast(_Request, State) ->
    {noreply, State}.

%% info

%% Idle tick for the live log's write handle.  A feed written since the
%% last tick keeps its handle and re-arms; a quiet one gives the fd back.
%% Nothing re-arms once the handle is gone — the next write opens it and
%% starts a fresh timer — so this cannot accumulate timers.
handle_info(close_idle_log, #state{fd = undefined} = State) ->
    {noreply, State};
handle_info(close_idle_log, #state{fd_used = true} = State) ->
    erlang:send_after(?LOG_IDLE_MS, self(), close_idle_log),
    {noreply, State#state{fd_used = false}};
handle_info(close_idle_log, State) ->
    {noreply, close_log(State)};

handle_info(Info, State) ->
    ?LOG_INFO("WTF: ~p ~n",[Info]),
    {noreply, State}.

%%

terminate(Reason, #state{id = FeedId} = State) ->
    _ = close_log(State),
    ?LOG_INFO("Closed gen_server: ~p ~n", [Reason]),
    case ets:info(ssb_feed_registry) of
        undefined -> ok;
        _         -> ets:delete(ssb_feed_registry, FeedId)
    end,
    ok.

code_change(_OldVsn, State, _Extra) ->
    {ok, State}.

%%%===================================================================
%%% Internal functions
%%%===================================================================

%% A message over the limit is refused before it is stored.  Every other
%% implementation (ssb-validate) rejects it, and with it every later
%% message in the feed, so signing one would silently stop the feed
%% replicating anywhere but here.
post(Content, #state{id = FeedId, last_msg = Prev,
                     last_seq = Seq} = State) ->
    #message{id = Id} = Msg =
        message:new_msg(Prev, Seq + 1, Content,
                        {FeedId, keys:priv_key()}),
    case message:value_length(Msg) of
        Len when Len > ?MAX_MSG_LENGTH ->
            {error, {too_large, Len}};
        _ ->
            State1 = store(Msg, State),
            State2 = State1#state{last_msg = Id, last_seq = Seq + 1},
            {ok, maybe_archive(State2)}
    end.

maybe_archive(#state{last_seq = Seq} = State) ->
    case archive_length() of
        undefined ->
            State;
        Len when Seq rem Len =:= 0 ->
            case do_archive(State) of
                {error, _}    -> State;
                {NewState, _} -> NewState
            end;
        _ ->
            State
    end.

archive_length() ->
    config:archive_length().

do_archive(#state{id = FeedId, last_seq = LastSeq, last_msg = PrevId,
                  feed = FeedFile, msg_cache = Messages} = State) ->
    case file:read_file(FeedFile) of
        {ok, LogData} when byte_size(LogData) > 0 ->
            do_archive(LogData, FeedId, LastSeq, PrevId, FeedFile, Messages,
                       State);
        _ ->
            {error, nothing_to_archive}
    end.

do_archive(LogData, FeedId, LastSeq, PrevId, FeedFile, Messages, State) ->
    %% Every indexed offset points into the live log we are about to
    %% delete, and the messages themselves are moving into the segment
    %% (where the hint file addresses them).  Drop the index and mark the
    %% new live log un-indexed; store/2 below re-seeds it with the
    %% archive-genesis message.
    ets:delete_all_objects(Messages),
    %% The segment's range comes from its own content: the first record
    %% of the live log.  (A tracked segment_start used to be guessed at
    %% restart and produced archives whose filenames lied about their
    %% ranges — content cannot.)
    {From, FromTs, ToTs} = segment_bounds(LogData),
    GzData = zlib:gzip(LogData),
    ArchiveFile = archive_filename(FeedFile, From, LastSeq),
    ok = file:write_file(ArchiveFile, GzData),
    %% Index the segment while its uncompressed bytes are still in hand,
    %% so later lookups need no decompress-and-scan (feed_store hints).
    _ = feed_store:write_hint(?b2l(ArchiveFile), LogData),
    BlobId = blobs:store(GzData),
    ok = file:delete(FeedFile),
    %% The handle we hold points at the log just deleted; an append to it
    %% would land on the unlinked inode and vanish.  Drop it so store/2
    %% below opens the new live log.
    State0 = close_log(State),
    %% Everything a reader needs to DECIDE about this archive without
    %% fetching it.  Sequence range alone gives the message count but not
    %% the cost, so a client offering "fetch the earlier history" could
    %% only name a price by paying it first.
    %%
    %% `size` is the gzipped blob's byte count — what the fetch actually
    %% costs on the wire.
    %%
    %% The timestamps are the first and last in the segment, and are
    %% author-asserted like every SSB timestamp: fine for labelling a
    %% range in a UI, not to be trusted for ordering or anything else.
    Content = {[{~"type",           ~"archive"},
                {~"archive",        BlobId},
                {~"from_sequence",  From},
                {~"to_sequence",    LastSeq},
                {~"size",           byte_size(GzData)},
                {~"from_timestamp", FromTs},
                {~"to_timestamp",   ToTs}]},
    NewSeq = LastSeq + 1,
    %% The genesis carries its REAL predecessor, not `null`.
    %%
    %% It used to be published with previous = null, on the reading that
    %% archiving starts the feed over.  That cost two things:
    %%
    %%   Replication.  A peer already holding 1..LastSeq applies
    %%   chain_continues/2 to this message, which requires
    %%   `previous =:= last_msg` — a null there is a chain break, so
    %%   archiving a feed anyone else replicates stopped their copy dead.
    %%   Nothing in the ingest path ever special-cased type = archive.
    %%
    %%   The seam.  The point of the archive is deferred validation:
    %%   hold the recent chain now, fetch the blob later and PROVE it is
    %%   this feed's own history.  That proof is exactly
    %%   `id(last message in the blob) =:= previous(genesis)`.  With a
    %%   null there is nothing to check against, and the blob can only be
    %%   shown to be internally consistent — not to be ours.
    %%
    %% Keeping the real previous makes this an ordinary message that
    %% happens to carry an unknown `type`, which every SSB client already
    %% ignores safely.  Starting a reader partway down the feed is then a
    %% RECEIVER-side decision, not a property of what was written.
    #message{id = NewId} = Msg =
        message:new_msg(PrevId, NewSeq, Content, {FeedId, keys:priv_key()}),
    State1 = store(Msg, State0#state{indexed = true}),
    {State1#state{last_msg = NewId,
                  last_seq = NewSeq}, BlobId}.

%% Read the first record of the live log and return it if it is an archive
%% genesis.  One pread of the length prefix, one of the record.
read_archive_boundary(FeedFile) ->
    case file:open(FeedFile, [read, binary, raw]) of
        {ok, Fd} ->
            Res = try first_record(Fd) of
                      {ok, Raw} -> classify_boundary(Raw);
                      none      -> none
                  catch _:_ -> none
                  end,
            _ = file:close(Fd),
            Res;
        _ ->
            none
    end.

%% The lowest sequence we can actually serve for this feed.
%%
%% With archive serving on, that is the start of the oldest frozen segment:
%% the bytes are on disk and fold_feed/3 walks them, so an archived feed is
%% servable from 1 again and the guard permits everyone.  This is where
%% archiving becomes invisible to the network.
%%
%% With it off — or on a FLOORED feed, which has no segments because it
%% never held that history — the answer is the live log's first record, and
%% requests below it are refused.  That difference is the whole of the
%% setting: one node declines to carry its history, the other never had it.
lowest_held_seq(FeedId, Live) ->
    case serving_archives() of
        false -> Live;
        true  ->
            case feed_store:lowest_archived_seq(?b2l(utils:feed_dir(FeedId))) of
                none                       -> Live;
                Seq when is_integer(Seq)   -> min(Seq, Live)
            end
    end.

%% Absent config (tests, tools) reads as on, matching the default.
serving_archives() ->
    try config:archive_serving() of
        Bool when is_boolean(Bool) -> Bool;
        _                          -> true
    catch _:_ -> true
    end.

%% Sequence of the first record in the live log.
%%
%% An empty or unreadable log reports LastSeq + 1, which reads as "there is
%% nothing here to serve" — true for a floor seeded before anything has
%% replicated, and harmless for a feed we have never seen, where the fold
%% would send nothing anyway.
first_seq(FeedFile, LastSeq) ->
    case file:open(FeedFile, [read, binary, raw]) of
        {ok, Fd} ->
            Res = try first_record(Fd) of
                      {ok, Raw} ->
                          #message{sequence = Seq} = message:decode(Raw, false),
                          Seq;
                      none -> LastSeq + 1
                  catch _:_ -> LastSeq + 1
                  end,
            _ = file:close(Fd),
            Res;
        _ ->
            LastSeq + 1
    end.

first_record(Fd) ->
    case file:pread(Fd, 0, 4) of
        {ok, <<Len:32>>} ->
            case file:pread(Fd, 4, Len) of
                {ok, Raw} when byte_size(Raw) =:= Len -> {ok, Raw};
                _                                     -> none
            end;
        _ ->
            none
    end.

%% An archive-typed record is only a usable boundary if a peer could
%% actually seed from it: it needs a predecessor to chain onto and a
%% sequence above 1.  A feed whose very FIRST message is typed "archive"
%% satisfies neither — feed_floor:set/2 refuses it — so do not offer it
%% and make a peer discover that for themselves.
classify_boundary(Raw) ->
    case message:decode(Raw, false) of
        #message{} = Msg -> boundary_if_usable(Msg);
        _                -> none
    end.

boundary_if_usable(#message{sequence = Seq, previous = Prev,
                            content = {Props}} = Msg) when Seq > 1 ->
    IsArchive = proplists:get_value(~"type", Props) =:= ~"archive",
    case IsArchive andalso not message:is_null_ref(Prev) of
        true  -> {ok, Msg};
        false -> none
    end;
boundary_if_usable(_) ->
    none.

%% Seed the feed at a floor.  Only ever onto an EMPTY feed: raising a floor
%% over history we already hold would be discarding validated messages, and
%% lowering one is what fetching the archive is for.
do_seed_floor(_Genesis, #state{last_seq = LastSeq} = State) when LastSeq > 0 ->
    {{error, {already_holding, LastSeq}}, State};
do_seed_floor(#message{author = Author}, #state{id = Id} = State)
  when Author =/= Id ->
    {{error, {wrong_author, Author}}, State};
do_seed_floor(#message{sequence = Seq, previous = Prev} = Genesis,
              #state{id = FeedId} = State) ->
    case feed_floor:set(FeedId, Genesis) of
        {error, Reason} ->
            {{error, Reason}, State};
        ok ->
            ?SSB_INFO("feed ~s: floor at seq ~p (skipping 1..~p)",
                      [FeedId, Seq, Seq - 1]),
            %% The genesis itself is not stored here.  We claim to hold up
            %% to Seq-1 so the chain check accepts it as the next message,
            %% and it arrives by the ordinary ingest path like anything else.
            {ok, State#state{last_seq = Seq - 1, last_msg = Prev}}
    end.

%% One pass over a raw log segment for the three things the archive
%% message reports about it: the sequence it starts at, and the first and
%% last timestamps.
%%
%% Frame is write_msg/2's <<Len:32, Msg:Len/binary, Len:32, Next:32>> —
%% twelve bytes of framing, not four.  Binding the trailing length to the
%% same Len checks the framing as it walks.  The cost of the walk is
%% nothing beside the gzip of the same bytes.
segment_bounds(<<Len:32, Msg:Len/binary, Len:32, _Next:32, Rest/binary>>) ->
    #message{sequence = Seq, timestamp = Ts} = message:decode(Msg, false),
    {Seq, Ts, last_timestamp(Rest, Ts)}.

last_timestamp(<<>>, Ts) ->
    Ts;
last_timestamp(<<Len:32, Msg:Len/binary, Len:32, _Next:32, Rest/binary>>, _Ts) ->
    #message{timestamp = Ts} = message:decode(Msg, false),
    last_timestamp(Rest, Ts).

archive_filename(FeedFile, From, To) ->
    <<FeedFile/binary, ".",
      (integer_to_binary(From))/binary, "-",
      (integer_to_binary(To))/binary, ".gz">>.

store_if_chained(Msg, LastMsg, Before, FeedId, State) ->
    case chain_continues(Msg, State) of
        false ->
            {reply, skipped, note_chain_break(Msg, LastMsg, Before, FeedId, State)};
        true ->
            NewState = store(Msg, State),
            Status = case NewState#state.last_seq > Before of
                true  -> stored;
                false -> skipped
            end,
            {reply, Status, clear_chain_break(Status, FeedId, NewState)}
    end.

%% Does this message carry a signature we verified?
%%
%% `#message.validated` is set by message:decode_value/2 and, until now,
%% was written by every ingest path and read by none — so a message with
%% a bad or absent signature was stored as readily as a good one, and
%% then re-served to other peers.
%%
%% Three outcomes, and the third is the one worth naming: `not_checked`
%% means the ingest site decoded without asking for verification, which
%% is a bug at that call site rather than an attack, and is reported
%% differently so it cannot hide among genuine failures.
%%
%% Releases REJECT ({require_valid_sigs, true} in config/default.vars,
%% since Aug 2026, after the measured rate on a real corpus was zero).
%% With no ssb.cfg (eunit) the record default is false: COUNT AND WARN.
%% Setting it back to false is the escape hatch — erlbutt re-encodes
%% canonically to check a signature, and if that ever disagrees with what
%% was originally signed the messages at stake are genuine ones.
signature_ok(#message{validated = true}, _FeedId, State) ->
    {true, State};
signature_ok(#message{sequence = Seq, validated = V}, FeedId, State) ->
    Reason = case V of
                 false -> ~"signature did not verify";
                 _     -> ~"ingest path did not verify the signature"
             end,
    count_bad_signature(),
    State1 = note_bad_signature(Seq, Reason, FeedId, State),
    {not config:require_valid_sigs(), State1}.

%% One line per feed, with the rest counted — a peer replaying a bad feed
%% would otherwise flood the log exactly when it is least readable.
note_bad_signature(Seq, Reason, FeedId, #state{bad_sig = undefined} = State) ->
    ?SSB_ERROR("feed ~s: seq ~p REJECTED BY SIGNATURE CHECK — ~s.  Mode is "
               "~s.  Further occurrences for this feed are counted, not "
               "logged; the running total is in admin.status as "
               "invalidSignatures.~n",
               [FeedId, Seq, Reason,
                case config:require_valid_sigs() of
                    true  -> ~"reject";
                    false -> ~"warn only, message stored"
                end]),
    State#state{bad_sig = {Seq, 1}};
note_bad_signature(_Seq, _Reason, _FeedId,
                   #state{bad_sig = {First, N}} = State) ->
    State#state{bad_sig = {First, N + 1}}.

%% Node-wide count, kept in the feed registry table so it survives any
%% one feed process and needs no owner of its own.
count_bad_signature() ->
    try ets:update_counter(ssb_feed_registry, '$invalid_sigs', {2, 1},
                           {'$invalid_sigs', 0})
    catch error:badarg -> 0          %% no registry (bare eunit): don't count
    end.

%% Does this message keep the rules every JS peer enforces on its shape?
%%
%% Same two modes as signature_ok/3, under {require_valid_format, Bool},
%% and the same one-line-per-feed logging.  Unlike signatures, releases
%% still ship warn-only: the rules are new to erlbutt, and a genuine
%% message they wrongly refused would wedge its feed exactly as a
%% genuine message with a misjudged signature did.
format_ok(#message{sequence = Seq} = Msg, FeedId, State) ->
    case msg_format:check(Msg) of
        ok ->
            {true, State};
        {error, Reason} ->
            count_bad_format(),
            State1 = note_bad_format(Seq, Reason, FeedId, State),
            {not config:require_valid_format(), State1}
    end.

note_bad_format(Seq, Reason, FeedId, #state{bad_format = undefined} = State) ->
    ?SSB_ERROR("feed ~s: seq ~p BREAKS A MESSAGE FORMAT RULE — ~s.  Mode is "
               "~s.  Further occurrences for this feed are counted, not "
               "logged; the running total is in admin.status as "
               "invalidFormat.~n",
               [FeedId, Seq, Reason,
                case config:require_valid_format() of
                    true  -> ~"reject";
                    false -> ~"warn only, message stored"
                end]),
    State#state{bad_format = {Seq, 1}};
note_bad_format(_Seq, _Reason, _FeedId,
                #state{bad_format = {First, N}} = State) ->
    State#state{bad_format = {First, N + 1}}.

count_bad_format() ->
    try ets:update_counter(ssb_feed_registry, '$invalid_format', {2, 1},
                           {'$invalid_format', 0})
    catch error:badarg -> 0
    end.

%% A peer offered a message that does not link our tail.
%%
%% One line per stall, not per message.  A peer whose EBT clock has run
%% ahead of us re-offers every message from its position onward, and at
%% one log line each that is thousands of lines that bury the one fact
%% worth knowing.  The first line carries the diagnosis — where the hole
%% is, how big, and why it will not close by itself — and the rest are
%% counted silently until the feed recovers.
note_chain_break(#message{sequence = Seq, previous = Prev}, LastMsg, Tail,
                 FeedId, #state{chain_break = undefined} = State) ->
    ?SSB_INFO("feed ~s: STALLED at seq ~p — a peer is offering seq ~p, a gap "
              "of ~p message(s).  Its EBT clock is ahead of ours and will not "
              "rewind, so nothing will close this gap until that peer's clock "
              "for us is reset (stop the peer, delete its stored clock for our "
              "id, restart).  Tail id ~p; offered previous ~p.  Further "
              "rejections for this feed are counted, not logged.~n",
              [FeedId, Tail, Seq, max(Seq - Tail - 1, 0), LastMsg, Prev]),
    State#state{chain_break = {Seq, 1}};
note_chain_break(_Msg, _LastMsg, _Tail, _FeedId,
                 #state{chain_break = {First, N}} = State) ->
    State#state{chain_break = {First, N + 1}}.

%% A store succeeded, so the stall is over — report what it cost.
clear_chain_break(stored, FeedId, #state{chain_break = {First, N},
                                         last_seq = Seq} = State) ->
    ?SSB_INFO("feed ~s: resumed at seq ~p after rejecting ~p message(s) "
              "from seq ~p~n", [FeedId, Seq, N, First]),
    State#state{chain_break = undefined};
clear_chain_break(_Status, _FeedId, State) ->
    State.

%% Whether a received message may be stored: a sequence we already hold (it
%% will be dedup-skipped), or the very next sequence whose `previous` matches
%% the id of our current tail.  Guards the received-message path against
%% chain-broken junk; local authoring (post/2) bypasses this.
chain_continues(#message{sequence = Seq}, #state{last_seq = LastSeq})
  when Seq =< LastSeq ->
    true;
chain_continues(#message{sequence = Seq, previous = Prev},
                #state{last_seq = LastSeq, last_msg = LastMsg}) ->
    Seq =:= LastSeq + 1 andalso same_ref(Prev, LastMsg).

%% Message-id equality that treats every "no previous" spelling (genesis) as
%% equal to an empty tail, so a genuine genesis (previous = null) is accepted.
same_ref(A, A) -> true;
same_ref(A, B) ->
    message:is_null_ref(A) andalso message:is_null_ref(B).

store(#message{sequence = Seq},
      #state{last_seq = LastSeq} = State) when Seq =< LastSeq ->
    %% Already have this sequence or earlier — skip silently.
    State;
store(#message{id = Id, sequence = Seq, author = Auth} = Msg,
      #state{msg_cache = Messages} = State0) ->
    mess_auth:put(Id, Auth),
    {Offset, State} = write_msg(Msg, State0),
    %% Keep the offset index current on the write path, so a message just
    %% stored is readable by id without re-scanning the live log.
    ets:insert(Messages, {Id, Offset}),
    %% arrival-order ref; the message body lives only in the feed's own log
    ingest_journal:append(Auth, Seq),
    social_msg:dispatch(Msg),
    view_manager:ingest(Msg),
    State#state.own andalso own_feed:stored(Auth, Seq),
    State#state{last_msg = Id, last_seq = Seq}.

write_msg(#message{} = DecMsg, State) ->
    write_msg(message:encode(DecMsg), State);

%% On-disk frame: <<Len:32, Msg:Len/binary, Len:32, NextOffset:32>>
%% Trailing Len enables backward seek to find the last record.
%% NextOffset is the absolute file position of the following record's Len field,
%% used by scan/3 to step forward without re-reading the leading length.
write_msg(Msg, State0) ->
    DataSiz = size(Msg),
    {Fd, State} = log_fd(State0),
    %% The record starts where the file currently ends; returned so the
    %% caller can index it without re-reading what it just wrote.  An lseek
    %% on the handle we already hold, where this was a path-based stat.
    {ok, Offset} = file:position(Fd, eof),
    %% NextOffset is arithmetic rather than a second stat: the record is
    %% the message plus its two 4-byte lengths and this 4-byte field.
    Next = Offset + DataSiz + 12,
    %% One write, not two: the frame is contiguous, so splitting it only
    %% doubled the syscalls.
    ok = file:write(Fd, <<DataSiz:32, Msg/binary, DataSiz:32, Next:32>>),
    %% A handle that could not be cached (the node is at its open-log cap)
    %% is given back immediately; a cached one is left for the next write.
    case State#state.fd of
        undefined -> ok = file:close(Fd);
        _         -> ok
    end,
    {Offset, State}.

%% The live log's write handle, opened on first use and kept.
%%
%% This used to be an open and a close around every single message, with a
%% filelib:file_size/1 stat on either side of the write — six syscalls per
%% stored message, on the hottest path in the system.  Holding the handle
%% costs one fd per live feed and removes all of it.
%%
%% `raw` matters as much as the reuse: a non-raw handle routes every
%% operation through the file server process, making each write a message
%% round trip rather than a syscall.  Raw handles may only be used by the
%% process that opened them, which is exactly the case here — the feed
%% gen_server is the sole writer of its own log.
%%
%% NOTE: do NOT add the `sync` flag.  It forces an fsync on every
%% file:write, and a stored message can hit more than one file (the
%% per-feed log, plus a references entry in each linked feed) — i.e.
%% several fsyncs per stored message.  On Linux that is ~60ms each, which
%% throttled EBT replication to ~4 msgs/sec and left peers stuck in
%% "Downloading new messages"/"Scuttling…" during a full-DB sync.  Plain
%% [append] still writes through to the OS, so the on-disk frame layout
%% stays correct; the OS flushes lazily, and any messages lost in a crash
%% are recovered by re-replication.
%%
%% Nor `delayed_write`: read_at/3 and scan/3 open their own handles, and a
%% buffered write would be invisible to them, so a fetch straight after a
%% store could miss the message it just wrote.
%% The handle is held for a burst, not forever: one fd per live feed would
%% otherwise be one fd per feed the node has ever touched, and a bulk
%% import touching thousands of feeds exhausts the limit in seconds —
%% emfile, mid-write, taking the feed down with it.  An idle timer alone
%% does NOT bound this: the handles are all claimed long before the first
%% tick fires.  So the handles are a bounded pool, and the timer is only
%% what returns a quiet feed's slot early.
%%
%% Past the cap a feed still writes — it just opens and closes around each
%% write, which is where this code started, except still ~2x faster than
%% the original thanks to `raw` and the dropped stats.  So the degradation
%% is graceful: a working set that fits keeps the handles (replication,
%% which writes a handful of feeds at a time), one that does not falls
%% back per write (a full conversion).
log_fd(#state{fd = Fd} = State) when Fd =/= undefined ->
    {Fd, State#state{fd_used = true}};
log_fd(#state{feed = Feed} = State) ->
    Fd = open_log(Feed),
    case claim_log_slot() of
        true ->
            erlang:send_after(?LOG_IDLE_MS, self(), close_idle_log),
            {Fd, State#state{fd = Fd, fd_used = true}};
        false ->
            %% not cached: write_msg/2 closes it again straight away
            {Fd, State}
    end.

open_log(Feed) ->
    case file:open(Feed, [append, raw, binary]) of
        {ok, Fd}        -> Fd;
        {error, Reason} -> error({log_open_failed, Feed, Reason})
    end.

%% Zero the open-handle count.  Called by ssb_feed_sup when it (re)starts,
%% at which point no feed it supervises is alive to hold a handle.
reset_log_slots() ->
    Ref = log_slots(),
    atomics:put(Ref, 1, 0),
    ok.

%% Global count of cached log handles, as a lock-free atomic: this is
%% consulted on every cache miss, so it must not serialise feeds through a
%% process.  An atomic rather than a `counters` counter because claiming
%% needs add-and-read in one step (claim_log_slot/0).  Created by ssb_feed_sup before any feed exists; the lazy
%% branch is for tests that start a feed on its own.
log_slots() ->
    case persistent_term:get(?LOG_SLOTS, undefined) of
        undefined ->
            Ref = atomics:new(1, [{signed, true}]),
            persistent_term:put(?LOG_SLOTS, Ref),
            persistent_term:get(?LOG_SLOTS);
        Ref ->
            Ref
    end.

%% Take a slot by adding first and checking the result, and give it back
%% if that went over.  Reading and then adding let two feeds both see
%% Count < Max and both take one, so the cap could be exceeded.
claim_log_slot() ->
    Ref = log_slots(),
    Max = application:get_env(ssb, max_open_feed_logs, ?MAX_OPEN_LOGS),
    case atomics:add_get(Ref, 1, 1) =< Max of
        true  -> true;
        false -> atomics:sub(Ref, 1, 1), false
    end.

release_log_slot() ->
    atomics:sub(log_slots(), 1, 1).

%% Drop the write handle.  Called wherever the live log is replaced: an
%% append handle on a deleted inode still accepts writes, and they go
%% nowhere visible, so the next write must reopen.
close_log(#state{fd = undefined} = State) ->
    State;
close_log(#state{fd = Fd} = State) ->
    _ = file:close(Fd),
    release_log_slot(),
    State#state{fd = undefined, fd_used = false}.

init_directories(FeedId) ->
    FeedDir = utils:feed_dir(FeedId),
    Feed = <<FeedDir/binary,~"/"/binary,~"log.offset"/binary>>,
    filelib:ensure_dir(Feed),
    Feed.

%% Without keys (the offline converter) there is no own feed.
is_own(FeedId) ->
    whereis(keys) =/= undefined andalso FeedId =:= keys:pub_key_disp().

%% Only feed corresponding to the owner of the peer can post.
%% All the other feeds are only meant to be read
check_owner_feed(#state{feed = Feed,
                       msg_cache = Messages} = State) ->
    ok = repair_tail(Feed),
    Resp = feed_get_last(Feed),
    case Resp of
        no_file ->
            %% No live log.  Normally a brand-new feed — but if archives
            %% exist, this is the crash window in do_archive (old log
            %% deleted, genesis not yet stored): recover last_seq from
            %% the newest archive's content so we do not restart at 0
            %% and re-store duplicate sequences.
            maybe_restore_floor(recover_from_archives(State));
        done ->
            maybe_restore_floor(State);
        {Pos, Msg, Key} ->
            ets:insert(Messages, {Key, Pos}),
            #message{sequence = Seq} = message:decode(Msg, false),
            State#state{last_msg = Key,
                        last_seq = Seq}
    end.

%% A feed with no history of its own may still have a floor: we adopted an
%% archive boundary and have not yet received the genesis that sits on it.
%% Without this the floor would be forgotten across a restart and the feed
%% would advertise seq 0, asking a peer to send the whole history we
%% deliberately declined.
%%
%% Only consulted when there is nothing in the log — once any message is
%% stored, last_seq comes from the log itself and is authoritative.
maybe_restore_floor(#state{last_seq = 0, id = FeedId} = State) ->
    case feed_floor:get(FeedId) of
        {ok, #{floor_seq := Seq, prev_id := Prev}} ->
            ?SSB_INFO("feed ~s: restored floor at seq ~p", [FeedId, Seq]),
            State#state{last_seq = Seq - 1, last_msg = Prev};
        none ->
            State
    end;
maybe_restore_floor(State) ->
    State.

recover_from_archives(#state{id = FeedId, feed = Feed} = State) ->
    Dir = filename:dirname(?b2l(Feed)),
    case filelib:wildcard(filename:join(Dir, "log.offset.*.gz")) of
        [] ->
            State;
        _Archives ->
            %% Content-derived (filenames of old archives can lie):
            %% the highest sequence anywhere in the archived history.
            {LastSeq, LastId} = feed_store:fold_feed(
                fun(Data, {SeqAcc, IdAcc}) ->
                        try message:decode(Data, false) of
                            #message{sequence = S, id = Id} when S > SeqAcc ->
                                {S, Id};
                            _ -> {SeqAcc, IdAcc}
                        catch _:_ -> {SeqAcc, IdAcc}
                        end
                end, {0, null}, Dir),
            ?SSB_INFO("feed ~s: no live log but archives present; "
                      "recovered last_seq ~p", [FeedId, LastSeq]),
            State#state{last_seq = LastSeq, last_msg = LastId}
    end.

%% Fetch a message by id: the live log's offset index first, then the
%% archived segments.
%%
%% msg_cache maps MsgId -> byte offset in log.offset.  It used to be a
%% read-through cache in front of a linear scan, so a cold lookup walked
%% the whole live log and a miss walked it to the end.  It is now an
%% index: the first miss indexes the entire live log in one pass, and
%% every lookup after that is a pread.  `indexed` records whether that
%% pass has happened in this run.  A message this feed does not hold
%% returns not_found rather than crashing the process, which is shared by
%% every caller of the feed.
do_fetch(Key, #state{feed = Feed, msg_cache = Messages} = State) ->
    case ets:lookup(Messages, Key) of
        [{Key, Offset}] ->
            case read_at(Feed, Offset, Key) of
                {ok, Msg} ->
                    {message:decode(Msg, false), State};
                stale ->
                    %% The log moved under an offset we recorded (an
                    %% external truncate or rewrite; do_archive resets the
                    %% index itself).  Drop the entry AND clear `indexed`,
                    %% so the retry re-indexes rather than concluding the
                    %% message is only in the archives — every other
                    %% offset is suspect for the same reason.
                    ets:delete(Messages, Key),
                    fetch_uncached(Key, State#state{indexed = false})
            end;
        [] ->
            fetch_uncached(Key, State)
    end.

fetch_uncached(Key, #state{indexed = true} = State) ->
    {fetch_archived(Key, State#state.feed), State};
fetch_uncached(Key, #state{feed = Feed, msg_cache = Messages} = State) ->
    build_index(Feed, Messages),
    do_fetch(Key, State#state{indexed = true}).

%% Index every record in the live log as MsgId -> Offset.  One pass, held
%% in memory: the live log is bounded by config:archive_length() when one
%% is set, so this is a few MB, and it only runs for feeds someone
%% actually reads from — doing it in init/1 instead would put a full scan
%% of every feed on the boot path.
build_index(Feed, Messages) ->
    case file:read_file(Feed) of
        {ok, Bin} -> index_frames(Bin, 0, Messages);
        _         -> ok            %% no live log yet: nothing to index
    end.

index_frames(<<Len:32, Msg:Len/binary, Len:32, _Next:32, Rest/binary>>,
             Offset, Tab) ->
    try ets:insert(Tab, {extract_key(Msg), Offset})
    catch _:_ -> ok                %% undecodable record: not addressable
    end,
    index_frames(Rest, Offset + 4 + Len + 8, Tab);
index_frames(_Rest, _Offset, _Tab) ->
    ok.

%% Read the record at Offset and confirm it is the one we expect.  The
%% verification is what makes a stale index detectable rather than a
%% source of wrong answers.
read_at(Feed, Offset, Key) ->
    case file:open(Feed, [read, binary, raw]) of
        {ok, Fd} ->
            Res = try
                      {ok, <<Len:32>>} = file:pread(Fd, Offset, 4),
                      {ok, Msg} = file:pread(Fd, Offset + 4, Len),
                      Len = byte_size(Msg),
                      Key = extract_key(Msg),
                      {ok, Msg}
                  catch _:_ -> stale
                  end,
            ok = file:close(Fd),
            Res;
        {error, _} ->
            stale
    end.

%% Look Key up in the feed's archived segments.  feed_store consults each
%% segment's hint file, so only a segment that actually contains Key is
%% decompressed.  Offsets inside an archive are not live-log positions, so
%% a hit here is deliberately not added to msg_cache.
fetch_archived(Key, Feed) ->
    Dir = filename:dirname(?b2l(Feed)),
    case feed_store:find_in_archives(Dir, Key) of
        {ok, Msg}  -> message:decode(Msg, false);
        not_found  -> not_found
    end.

%% Cut a torn final frame off the live log before anything reads or
%% appends to it.
%%
%% Logs are not fsynced (see log_fd/1), so a power loss can leave the last
%% frame half written, or the file extended with zeros.  The readers stop
%% cleanly at such a tail, but feed_get_last/1 badmatched on it — the feed
%% process could not start, and for our own feed that is no publishing at
%% all — and anything appended after the debris would be unreachable.
%%
%% The common case costs two preads: the final frame's leading and
%% trailing lengths agree.  Only when they do not is the log walked from
%% the front, by lengths alone (NextOffset is not trusted for this), to
%% the last whole frame.  The cut bytes are kept beside the log.
repair_tail(Feed) ->
    %% `write` would create the log: a feed with none must stay without one
    case filelib:is_regular(Feed) andalso file:open(Feed, [read, write, raw, binary]) of
        false ->
            ok;
        {ok, Fd} ->
            try
                {ok, Size} = file:position(Fd, eof),
                case tail_is_whole(Fd, Size) of
                    true  -> ok;
                    false -> cut_tail(Fd, Feed, Size, last_whole_frame(Fd, Size, 0))
                end
            after
                file:close(Fd)
            end;
        {error, Reason} ->
            %% e.g. read-only: nothing to repair with; let the read path report it
            ?LOG_WARNING("feed log ~s: cannot check tail: ~p", [Feed, Reason]),
            ok
    end.

tail_is_whole(_Fd, 0) ->
    true;
tail_is_whole(Fd, Size) when Size >= 12 ->
    case file:pread(Fd, Size - 8, 4) of
        {ok, <<Len:32>>} when Len > 0, Size - Len - 12 >= 0 ->
            file:pread(Fd, Size - Len - 12, 4) =:= {ok, <<Len:32>>};
        _ ->
            false
    end;
tail_is_whole(_Fd, _Size) ->
    false.

%% Offset just past the last frame whose leading and trailing lengths agree.
last_whole_frame(Fd, Size, Pos) ->
    case file:pread(Fd, Pos, 4) of
        {ok, <<Len:32>>} when Len > 0, Pos + Len + 12 =< Size ->
            case file:pread(Fd, Pos + 4 + Len, 4) of
                {ok, <<Len:32>>} -> last_whole_frame(Fd, Size, Pos + Len + 12);
                _                -> Pos
            end;
        _ ->
            Pos
    end.

cut_tail(Fd, Feed, Size, Good) ->
    {ok, Debris} = file:pread(Fd, Good, Size - Good),
    ok = file:write_file(?b2l(Feed) ++ ".torn", Debris, [append]),
    {ok, Good} = file:position(Fd, Good),
    ok = file:truncate(Fd),
    ?LOG_WARNING("feed log ~s: cut a torn tail of ~p bytes at offset ~p",
                 [Feed, Size - Good, Good]),
    ok.

feed_get_last(Feed) ->
    case filelib:is_file(Feed) of
        true ->
            case file:open(Feed, [read, binary]) of
                {ok, IoDev} ->
                    %% Last 8 bytes = trailing Len(4) + NextOffset(4) of final record.
                    %% Read trailing Len, then seek back Len+4 to reach record start.
                    Beg = filelib:file_size(Feed) - 8,
                    file:position(IoDev, Beg),
                    case file:read(IoDev, 4) of
                        {ok, <<TermLenInt:32/integer>>} ->
                            file:position(IoDev, Beg - (TermLenInt + 4)),
                            {ok, Data} = load_term(IoDev),
                            file:close(IoDev),
                            Key = extract_key(Data),
                            {Beg - (TermLenInt + 4), Data, Key};
                        _Else ->
                            file:close(IoDev),
                            done
                    end;
               {error, Error} ->
                    ?LOG_INFO("Probably bad input ~p ~n",[{Error, Feed}]),
                    done
            end;
        false ->
            no_file
    end.

extract_key(Data) ->
    {DataProps} = utils:nat_decode(Data),
    ?pgv(~"key", DataProps).



-ifdef(TEST).

feed_test_() ->
    {foreach,
     fun setup/0,
     fun teardown/1,
     [fun post_and_fetch_test/1,
      fun post_to_foreign_feed_refused_test/1,
      fun sequence_increments_test/1,
      fun fetch_last_msg_test/1,
      fun store_msg_dedup_test/1,
      fun store_msg_checked_chain_test/1,
      fun chain_break_is_counted_then_cleared_test/1,
      fun bad_signature_warns_but_stores_test/1,
      fun bad_signature_rejected_when_enforcing_test/1,
      fun bad_format_warns_but_stores_test/1,
      fun bad_format_rejected_when_enforcing_test/1,
      fun no_profile_or_contacts_files_test/1,
      fun fetch_missing_msg_test/1,
      fun archive_manual_test/1,
      fun archive_genesis_continues_chain_test/1,
      fun archive_blob_joins_at_the_seam_test/1,
      fun archive_reports_size_and_range_test/1,
      fun floor_records_real_archive_genesis_test/1,
      fun seed_floor_accepts_genesis_test/1,
      fun seed_floor_refuses_non_empty_test/1,
      fun seed_floor_refuses_null_previous_test/1,
      fun seed_floor_refuses_unverified_test/1,
      fun archive_boundary_test/1,
      fun floor_survives_restart_test/1,
      fun archive_typed_genesis_is_not_a_boundary_test/1,
      fun archive_empty_feed_is_safe_test/1,
      fun archived_history_is_not_served_test/1,
      fun archiver_refuses_below_its_live_log_test/1,
      fun floored_feed_refuses_below_its_floor_test/1,
      fun ordinary_feed_serves_from_one_test/1,
      fun archived_history_is_servable_test/1,
      fun fold_servable_runs_outside_the_feed_test/1,
      fun archive_serving_off_restores_the_guard_test/1,
      fun fetch_archived_msg_test/1,
      fun archive_writes_hint_test/1,
      fun live_index_survives_stale_offset_test/1,
      fun cold_fetch_indexes_whole_live_log_test/1,
      fun missing_hint_rebuilt_test/1,
      fun corrupt_hint_tolerated_test/1,
      fun post_after_archive_test/1,
      fun second_archive_naming_test/1,
      fun restart_then_archive_naming_test/1,
      fun crash_window_recovery_test/1,
      fun frame_chain_is_walkable_test/1,
      fun torn_tail_recovers_test/1,
      fun zero_filled_tail_recovers_test/1,
      fun whole_log_is_left_alone_test/1,
      fun idle_releases_log_handle_test/1,
      fun log_handles_are_capped_test/1,
      fun oversized_post_refused_test/1]}.

%% Only the feed of the key the node booted with can be signed.  A post
%% to any other feed would sign with the wrong key — an invalid message
%% stored under someone else's id — so it is refused and nothing written.
post_to_foreign_feed_refused_test({_Pid, _FeedId, _}) ->
    fun() ->
        {OtherPub, _} = utils:create_key_pair(),
        Other = utils:display_pub(OtherPub),
        {ok, OtherPid} = ssb_feed:start_link(Other),
        ?assertEqual(no_post, ssb_feed:post_content(OtherPid, ~"not mine")),
        ?assertEqual({error, not_owner}, ssb_feed:archive(OtherPid)),
        ?assertEqual(0, ssb_feed:current_seq(OtherPid)),
        ?assertNot(filelib:is_file(feed_file(Other))),
        ok = gen_server:stop(OtherPid)
    end.

%% Fully isolated home per test: these tests archive and restart the
%% own feed, and a home shared across eunit runs accumulates
%% overlapping archives (the old setup deleted only the live log,
%% which is exactly the do_archive crash window).
setup() ->
    teardown(ignore),
    Home = filename:join("/tmp", "feed_" ++
                          integer_to_list(erlang:system_time(microsecond))),
    ok = filelib:ensure_dir(Home ++ "/"),
    application:set_env(ssb, ssb_home, Home),
    {ok, _} = config:start_link("no-such-cfg"),
    {ok, _} = keys:start_link(),
    {ok, _} = ssb_store:start_link(),
    {ok, _} = mess_auth:start_link(),
    {ok, _} = blobs:start_link(),
    {ok, _} = feed_floor:start_link(),
    FeedId = keys:pub_key_disp(),
    {ok, Pid} = ssb_feed:start_link(FeedId),
    {Pid, FeedId, Home}.

teardown(ignore) ->
    [catch gen_server:stop(Name)
     || Name <- [feed_floor, blobs, mess_auth, ssb_store, keys, config]],
    ok;
teardown({Pid, _, Home}) ->
    catch gen_server:stop(Pid),
    teardown(ignore),
    os:cmd("rm -rf " ++ Home),
    application:unset_env(ssb, ssb_home),
    ok.

feed_file(FeedId) ->
    Location = config:feed_loc(),
    DecId = utils:decode_id(FeedId),
    <<Dir:2/binary, Rest/binary>> = DecId,
    <<Location/binary, Dir/binary, "/", Rest/binary, "/log.offset">>.

%% Writing to more feeds than the cap allows must not exhaust fds.
%%
%% Regression for an emfile that killed a feed mid-write during a bulk
%% import: handles were held per feed with only an idle timer to release
%% them, and an import claims thousands of them long before the first tick
%% fires.  Feeds past the cap must still store — uncached, reopening per
%% write — rather than crash.
log_handles_are_capped_test({_Pid, _FeedId, _}) ->
    fun() ->
        Cap = 3,
        application:set_env(ssb, max_open_feed_logs, Cap),
        reset_log_slots(),
        Feeds = [begin
                     Id = <<"@", (base64:encode(crypto:hash(sha256,
                              <<"cap feed ", (integer_to_binary(N))/binary>>)))/binary,
                            ".ed25519">>,
                     {ok, P} = ssb_feed:start_link(Id),
                     {P, Id}
                 end || N <- lists:seq(1, Cap * 3)],
        %% every feed stores, whether or not it got a handle
        [begin
             M = message:new_msg(null, 1,
                                 {[{~"type", ~"post"}, {~"text", ~"capped"}]},
                                 {Id, keys:priv_key()}),
             ?assertEqual(stored, ssb_feed:store_msg(P, M))
         end || {P, Id} <- Feeds],
        %% at most Cap of them kept one, and the count agrees with reality
        Held = [P || {P, _} <- Feeds, feed_fd(P) =/= undefined],
        ?assert(length(Held) =< Cap),
        ?assertEqual(length(Held), atomics:get(log_slots(), 1)),
        %% and every message really landed
        [?assertMatch(#message{sequence = 1}, ssb_feed:fetch_last_msg(P))
         || {P, _} <- Feeds],
        [gen_server:stop(P) || {P, _} <- Feeds],
        application:unset_env(ssb, max_open_feed_logs),
        reset_log_slots()
    end.

%% Claims racing from many processes never take more than the cap, and
%% the count ends equal to the slots actually taken.  Check-then-add let
%% two claimants both pass at Count = Max - 1.
concurrent_claims_respect_the_cap_test() ->
    Cap = 5,
    application:set_env(ssb, max_open_feed_logs, Cap),
    reset_log_slots(),
    try
        Self = self(),
        Go = make_ref(),
        Pids = [spawn(fun() ->
                          receive Go -> ok end,
                          Self ! {claimed, self(), claim_log_slot()}
                      end) || _ <- lists:seq(1, 200)],
        [P ! Go || P <- Pids],
        Results = [receive {claimed, P, R} -> R end || P <- Pids],
        Taken = length([true || true <- Results]),
        ?assertEqual(Cap, Taken),
        ?assertEqual(Cap, atomics:get(log_slots(), 1))
    after
        application:unset_env(ssb, max_open_feed_logs),
        reset_log_slots()
    end.

%% A quiet feed gives its log handle back, and writing again reopens it.
%%
%% The handle is held so a burst of stores costs one open instead of one
%% per message, but holding it forever would mean an fd per feed the node
%% has ever written — emfile on a node following a few thousand.  Drives
%% the tick directly rather than waiting ?LOG_IDLE_MS.
idle_releases_log_handle_test({Pid, FeedId, _}) ->
    fun() ->
        ok = ssb_feed:post_content(Pid, ~"before idle"),
        ?assertNotEqual(undefined, feed_fd(Pid)),
        %% first tick: written since the last one, so the handle stays
        Pid ! close_idle_log,
        ?assertNotEqual(undefined, feed_fd(Pid)),
        %% second tick with no write in between: released
        Pid ! close_idle_log,
        ?assertEqual(undefined, feed_fd(Pid)),
        %% and the feed still writes, reopening as it goes
        ok = ssb_feed:post_content(Pid, ~"after idle"),
        ?assertNotEqual(undefined, feed_fd(Pid)),
        #message{id = Key, sequence = 2} = ssb_feed:fetch_last_msg(Pid),
        #message{content = ~"after idle"} = ssb_feed:fetch_msg(Pid, Key),
        %% both records are on disk and the chain still walks
        {ok, Bin} = file:read_file(feed_file(FeedId)),
        ?assertEqual({2, byte_size(Bin)}, walk_frames(Bin, 0, 0))
    end.

%% A message the rest of the network would reject is never signed into
%% the feed: the post is refused, and the next one takes the sequence it
%% would have had.  The boundary is checked from both sides by measuring
%% a message and growing its content to land exactly on the limit.
oversized_post_refused_test({Pid, _FeedId, _}) ->
    fun() ->
        ok = ssb_feed:post_content(Pid, ~"first"),
        #message{} = Probe = ssb_feed:fetch_last_msg(Pid),
        %% content ~"first" (5 chars); grow it by the remaining room, which
        %% the next message (seq 2, a longer previous) shares to within a
        %% few characters — so step down until it fits, then one over
        Room = ?MAX_MSG_LENGTH - message:value_length(Probe),
        Fits = fit(Pid, 5 + Room),
        ?assertMatch({error, {too_large, L}} when L > ?MAX_MSG_LENGTH,
                     ssb_feed:post_content(Pid, binary:copy(~"x", Fits + 1))),
        ?assertMatch(#message{sequence = 1}, ssb_feed:fetch_last_msg(Pid)),
        ok = ssb_feed:post_content(Pid, binary:copy(~"x", Fits)),
        #message{sequence = 2} = Last = ssb_feed:fetch_last_msg(Pid),
        ?assertEqual(?MAX_MSG_LENGTH, message:value_length(Last))
    end.

%% The longest run of x's that would fit as the next message, found by
%% measuring unsigned candidates rather than posting them.
fit(Pid, N) ->
    #state{id = Id, last_msg = Prev, last_seq = Seq} = sys:get_state(Pid),
    M = message:new_msg(Prev, Seq + 1, binary:copy(~"x", N), {Id, keys:priv_key()}),
    case message:value_length(M) > ?MAX_MSG_LENGTH of
        true  -> fit(Pid, N - 1);
        false -> N
    end.

%% The feed's current log handle, via a sys call so the assertions read
%% real state rather than a value the test kept for itself.  element/2
%% rather than record syntax, matching the other state peeks below.
feed_fd(Pid) ->
    element(#state.fd, sys:get_state(Pid)).

%% Walk the live log using only the NextOffset field of each frame and
%% land exactly on every record, then exactly on EOF.
%%
%% write_msg/2 computes NextOffset arithmetically (Offset + Len + 12);
%% it used to re-stat the file after writing the record.  The two agree
%% only if the frame really is Len + two 4-byte lengths + this 4-byte
%% field, so this asserts that layout rather than trusting the sum —
%% scan/3 steps through the log on these offsets, so an error here would
%% surface far away, as a catch-up fold silently reading garbage.
frame_chain_is_walkable_test({Pid, FeedId, _}) ->
    fun() ->
        [ok = ssb_feed:post_content(Pid, <<"frame ", (integer_to_binary(N))/binary>>)
         || N <- lists:seq(1, 5)],
        {ok, Bin} = file:read_file(feed_file(FeedId)),
        ?assertEqual({5, byte_size(Bin)}, walk_frames(Bin, 0, 0))
    end.

%% A crash (power loss, not a process kill: one frame is one write) can
%% leave the last frame half on disk.  The feed must come back at the
%% last whole frame and chain the next post onto it, leaving a log that
%% still walks — not refuse to start, and not append after the debris.
%% A message that never fully reached disk cannot have reached a peer
%% either: store/2 writes before EBT sees it.
torn_tail_recovers_test({Pid, FeedId, _}) ->
    fun() ->
        ok = ssb_feed:post_content(Pid, ~"one"),
        ok = ssb_feed:post_content(Pid, ~"two"),
        #message{id = TwoId} = ssb_feed:fetch_last_msg(Pid),
        {ok, Whole} = file:read_file(feed_file(FeedId)),
        ok = ssb_feed:post_content(Pid, ~"three, torn"),
        ok = gen_server:stop(Pid),
        {ok, Bin} = file:read_file(feed_file(FeedId)),
        Torn = (byte_size(Bin) - byte_size(Whole)) div 2,
        ok = file:write_file(feed_file(FeedId),
                             binary:part(Bin, 0, byte_size(Whole) + Torn)),
        {ok, Pid2} = ssb_feed:start_link(FeedId),
        ?assertEqual(2, ssb_feed:current_seq(Pid2)),
        ok = ssb_feed:post_content(Pid2, ~"three, again"),
        #message{sequence = 3, previous = Prev} = ssb_feed:fetch_last_msg(Pid2),
        ?assertEqual(TwoId, Prev),
        {ok, After} = file:read_file(feed_file(FeedId)),
        ?assertEqual({3, byte_size(After)}, walk_frames(After, 0, 0)),
        ?assertEqual({ok, binary:part(Bin, byte_size(Whole), Torn)},
                     file:read_file(?b2l(feed_file(FeedId)) ++ ".torn")),
        ok = gen_server:stop(Pid2)
    end.

%% The other shape power loss leaves: the file was extended but the
%% data never landed, so the tail reads as zeros — which a length check
%% alone would take for an empty frame.
zero_filled_tail_recovers_test({Pid, FeedId, _}) ->
    fun() ->
        ok = ssb_feed:post_content(Pid, ~"one"),
        #message{id = OneId} = ssb_feed:fetch_last_msg(Pid),
        ok = gen_server:stop(Pid),
        {ok, _} = file:read_file(feed_file(FeedId)),
        ok = file:write_file(feed_file(FeedId), <<0:(64*8)>>, [append]),
        {ok, Pid2} = ssb_feed:start_link(FeedId),
        ?assertEqual(1, ssb_feed:current_seq(Pid2)),
        ok = ssb_feed:post_content(Pid2, ~"two"),
        #message{sequence = 2, previous = OneId} = ssb_feed:fetch_last_msg(Pid2),
        {ok, After} = file:read_file(feed_file(FeedId)),
        ?assertEqual({2, byte_size(After)}, walk_frames(After, 0, 0)),
        ok = gen_server:stop(Pid2)
    end.

%% And a log that ends cleanly is not touched.
whole_log_is_left_alone_test({Pid, FeedId, _}) ->
    fun() ->
        ok = ssb_feed:post_content(Pid, ~"one"),
        ok = ssb_feed:post_content(Pid, ~"two"),
        ok = gen_server:stop(Pid),
        {ok, Before} = file:read_file(feed_file(FeedId)),
        {ok, Pid2} = ssb_feed:start_link(FeedId),
        ?assertEqual({ok, Before}, file:read_file(feed_file(FeedId))),
        ?assertNot(filelib:is_file(?b2l(feed_file(FeedId)) ++ ".torn")),
        ok = gen_server:stop(Pid2)
    end.

%% Returns {RecordsSeen, FinalOffset}; crashes if a NextOffset does not
%% point at a frame boundary.
walk_frames(Bin, Pos, N) when Pos =:= byte_size(Bin) ->
    {N, Pos};
walk_frames(Bin, Pos, N) ->
    <<_:Pos/binary, Len:32, _Msg:Len/binary, Len:32, Next:32, _/binary>> = Bin,
    ?assertEqual(Pos + Len + 12, Next),
    walk_frames(Bin, Next, N + 1).

post_and_fetch_test({Pid, _, _}) ->
    fun() ->
        ok = ssb_feed:post_content(Pid, ~"hello world"),
        #message{id = Key, sequence = 1} = ssb_feed:fetch_last_msg(Pid),
        #message{content = ~"hello world"} = ssb_feed:fetch_msg(Pid, Key)
    end.

sequence_increments_test({Pid, _, _}) ->
    fun() ->
        ok = ssb_feed:post_content(Pid, ~"first"),
        ok = ssb_feed:post_content(Pid, ~"second"),
        ok = ssb_feed:post_content(Pid, ~"third"),
        #message{sequence = 3} = ssb_feed:fetch_last_msg(Pid)
    end.

fetch_last_msg_test({Pid, _, _}) ->
    fun() ->
        ok = ssb_feed:post_content(Pid, ~"a"),
        ok = ssb_feed:post_content(Pid, ~"b"),
        ok = ssb_feed:post_content(Pid, ~"c"),
        #message{content = ~"c"} = ssb_feed:fetch_last_msg(Pid)
    end.

%% store_msg reports `stored` for a new sequence and `skipped` for a
%% duplicate, so EBT can avoid re-acking (and re-inviting) duplicates.
store_msg_dedup_test({Pid, FeedId, _}) ->
    fun() ->
        Msg = message:new_msg(null, 1, {[{~"type", ~"post"}, {~"text", ~"once"}]},
                              {FeedId, keys:priv_key()}),
        ?assertEqual(stored,  ssb_feed:store_msg(Pid, Msg)),
        ?assertEqual(skipped, ssb_feed:store_msg(Pid, Msg))
    end.

%% store_msg_checked/2 accepts a genesis and an in-chain successor, but
%% rejects a (validly signed) message whose `previous` does not link the tail
%% — the shape of the chain-broken junk lenient peers re-gossip.
store_msg_checked_chain_test({Pid, FeedId, _}) ->
    fun() ->
        Priv = keys:priv_key(),
        Post = fun(Prev, Seq, T) ->
                   message:new_msg(Prev, Seq,
                                   {[{~"type", ~"post"}, {~"text", T}]},
                                   {FeedId, Priv})
               end,
        Gen = Post(null, 1, ~"g"),
        ?assertEqual(stored,  ssb_feed:store_msg_checked(Pid, Gen)),
        Two = Post(Gen#message.id, 2, ~"two"),
        ?assertEqual(stored,  ssb_feed:store_msg_checked(Pid, Two)),
        %% seq 3 whose previous points at a bogus (non-canonical) id is rejected
        Bogus = <<"%", (binary:copy(~"A", 43))/binary, "=.sha256">>,
        Bad   = Post(Bogus, 3, ~"bad"),
        ?assertEqual(skipped, ssb_feed:store_msg_checked(Pid, Bad)),
        %% the correct seq 3 (previous = seq 2's id) is still accepted after
        Good  = Post(Two#message.id, 3, ~"three"),
        ?assertEqual(stored,  ssb_feed:store_msg_checked(Pid, Good))
    end.

%% Storing about and contact messages no longer writes the per-feed
%% `profile` and `contacts` side-logs.  They duplicated message bodies for
%% a lazy loader that no longer exists (doc/research/persistence.md §3); the feed
%% directory should now hold only log.offset and references.
no_profile_or_contacts_files_test({Pid, FeedId, _}) ->
    fun() ->
        Priv = keys:priv_key(),
        About = message:new_msg(null, 1,
                                {[{~"type",  ~"about"},
                                  {~"about", FeedId},
                                  {~"name",  ~"tester"}]},
                                {FeedId, Priv}),
        ?assertEqual(stored, ssb_feed:store_msg(Pid, About)),
        Contact = message:new_msg(About#message.id, 2,
                                  {[{~"type",      ~"contact"},
                                    {~"contact",   FeedId},
                                    {~"following", true}]},
                                  {FeedId, Priv}),
        ?assertEqual(stored, ssb_feed:store_msg(Pid, Contact)),
        Dir = filename:dirname(?b2l(feed_file(FeedId))),
        ?assertNot(filelib:is_file(filename:join(Dir, "profile"))),
        ?assertNot(filelib:is_file(filename:join(Dir, "contacts"))),
        %% the messages themselves are still stored
        ?assertMatch(#message{sequence = 2}, ssb_feed:fetch_last_msg(Pid))
    end.

%% An id this feed does not hold answers not_found — it must not badmatch
%% and take down the feed process, which is shared by every caller.
fetch_missing_msg_test({Pid, _, _}) ->
    fun() ->
        ok = ssb_feed:post_content(Pid, ~"only message"),
        Absent = <<"%", (binary:copy(~"A", 43))/binary, "=.sha256">>,
        ?assertEqual(not_found, ssb_feed:fetch_msg(Pid, Absent)),
        ?assert(is_process_alive(Pid)),
        %% the live log is still readable afterwards
        #message{id = Key} = ssb_feed:fetch_last_msg(Pid),
        #message{content = ~"only message"} = ssb_feed:fetch_msg(Pid, Key)
    end.

%% Once history is archived it is no longer in log.offset, but fetch_msg
%% must still resolve it — previously this returned not_found from the
%% live-log scan and crashed the feed on the {Pos, Msg} badmatch.
fetch_archived_msg_test({Pid, _, _}) ->
    fun() ->
        ok = ssb_feed:post_content(Pid, ~"archived one"),
        #message{id = Key} = ssb_feed:fetch_last_msg(Pid),
        ok = ssb_feed:post_content(Pid, ~"archived two"),
        {ok, _} = ssb_feed:archive(Pid),
        %% the live log now holds only the archive-genesis message
        #message{content = {Props}} = ssb_feed:fetch_last_msg(Pid),
        ?assertEqual(~"archive", proplists:get_value(~"type", Props)),
        #message{content = ~"archived one"} = ssb_feed:fetch_msg(Pid, Key),
        ?assert(is_process_alive(Pid))
    end.

archive_manual_test({Pid, _, _}) ->
    fun() ->
        ok = ssb_feed:post_content(Pid, ~"x"),
        ok = ssb_feed:post_content(Pid, ~"y"),
        #message{id = LastBefore} = ssb_feed:fetch_last_msg(Pid),
        {ok, BlobId} = ssb_feed:archive(Pid),
        ?assert(blobs:has(BlobId) =:= true),
        #message{sequence = 3,
                 previous = LastBefore,
                 content  = {Props}} = ssb_feed:fetch_last_msg(Pid),
        ?assert(proplists:get_value(~"type",        Props) =:= ~"archive"),
        ?assert(proplists:get_value(~"to_sequence", Props) =:= 2)
    end.

%% The archive genesis must continue the chain, not restart it.
%%
%% It was published with previous = null, so a peer already holding
%% 1..LastSeq saw a chain break on it and stopped accepting the feed —
%% archiving a feed others replicated broke their copy.  The rule the
%% genesis has to satisfy is the one store_msg_checked/2 enforces for
%% every other message (see store_msg_checked_chain_test), so assert it
%% directly: sequence follows, and previous is the id of the message the
%% archive ends at.
archive_genesis_continues_chain_test({Pid, _, _}) ->
    fun() ->
        ok = ssb_feed:post_content(Pid, ~"one"),
        ok = ssb_feed:post_content(Pid, ~"two"),
        #message{id = PrevId, sequence = PrevSeq} = ssb_feed:fetch_last_msg(Pid),
        {ok, _BlobId} = ssb_feed:archive(Pid),
        #message{previous = GenesisPrev, sequence = GenesisSeq} =
            ssb_feed:fetch_last_msg(Pid),
        ?assertEqual(PrevId, GenesisPrev),
        ?assertEqual(PrevSeq + 1, GenesisSeq),
        ?assertNotEqual(null, GenesisPrev)
    end.

%% A floor taken from a REAL archive genesis, not a hand-built one: this is
%% what pins feed_floor against do_archive's actual content shape, so a
%% field rename on one side cannot pass unnoticed on the other.
floor_records_real_archive_genesis_test({Pid, FeedId, _}) ->
    fun() ->
        ok = ssb_feed:post_content(Pid, ~"one"),
        ok = ssb_feed:post_content(Pid, ~"two"),
        {ok, Blob} = ssb_feed:archive(Pid),
        #message{sequence = GenSeq, previous = GenPrev} =
            ssb_feed:fetch_last_msg(Pid),
        Verified = verified_copy(ssb_feed:fetch_last_msg(Pid)),

        ?assertEqual(ok, feed_floor:set(FeedId, Verified)),
        {ok, Floor} = feed_floor:get(FeedId),
        ?assertEqual(GenSeq,  maps:get(floor_seq, Floor)),
        ?assertEqual(GenPrev, maps:get(prev_id, Floor)),
        ?assertEqual(Blob,    maps:get(blob, Floor)),
        ?assertEqual(2,       maps:get(to_seq, Floor)),
        ?assert(is_integer(maps:get(size, Floor))),
        ?assertEqual(~"floored", maps:get(state, Floor))
    end.

%% A feed seeded at a floor accepts the archive genesis through the ORDINARY
%% chain check — no special case, no relaxed validation.  That is the whole
%% design: seeding {Seq-1, previous} makes the genesis an in-chain successor.
seed_floor_accepts_genesis_test({Pid, FeedId, _}) ->
    fun() ->
        Genesis = archive_genesis(FeedId, ~"%earlier=.sha256", 5),

        %% Empty feed: seq 5 chains onto a message we have never seen.
        ?assertEqual(skipped, ssb_feed:store_msg_checked(Pid, Genesis)),
        ?assertEqual(0, ssb_feed:current_seq(Pid)),

        ok = ssb_feed:seed_floor(Pid, Genesis),
        ?assertEqual(4, ssb_feed:current_seq(Pid)),

        %% Now it is simply the next message in the chain.
        ?assertEqual(stored, ssb_feed:store_msg_checked(Pid, Genesis)),
        ?assertEqual(5, ssb_feed:current_seq(Pid))
    end.

%% A floor is only ever adopted onto an empty feed.  Taking one over history
%% we already hold would discard validated messages; lowering one is what
%% fetching the archive is for, not this.
seed_floor_refuses_non_empty_test({Pid, FeedId, _}) ->
    fun() ->
        ok = ssb_feed:post_content(Pid, ~"held"),
        Genesis = archive_genesis(FeedId, ~"%earlier=.sha256", 5),
        ?assertMatch({error, {already_holding, 1}},
                     ssb_feed:seed_floor(Pid, Genesis))
    end.

%% A pre-Aug-2026 archive genesis (previous = null) cannot serve as a floor:
%% there is no predecessor to seed from and no seam to join the blob at.
seed_floor_refuses_null_previous_test({Pid, FeedId, _}) ->
    fun() ->
        Legacy = archive_genesis(FeedId, null, 11),
        ?assertEqual({error, no_previous}, ssb_feed:seed_floor(Pid, Legacy)),
        ?assertEqual(0, ssb_feed:current_seq(Pid))
    end.

%% Never take a floor from an unverified signature — the boundary is only
%% meaningful as the author's own statement about their own feed.
seed_floor_refuses_unverified_test({Pid, FeedId, _}) ->
    fun() ->
        Unverified = message:new_msg(~"%earlier=.sha256", 5,
                                     archive_content(), {FeedId, keys:priv_key()}),
        ?assertEqual({error, unverified}, ssb_feed:seed_floor(Pid, Unverified))
    end.

%% archive_boundary/1 answers with the newest genesis for a feed that has
%% archived, and `none` for one that has not — the first record of the live
%% log is the boundary, so no index is needed to serve it.
archive_boundary_test({Pid, _, _}) ->
    fun() ->
        ok = ssb_feed:post_content(Pid, ~"plain"),
        ?assertEqual(none, ssb_feed:archive_boundary(Pid)),
        {ok, _} = ssb_feed:archive(Pid),
        {ok, #message{content = {Props}} = Boundary} =
            ssb_feed:archive_boundary(Pid),
        ?assertEqual(~"archive", proplists:get_value(~"type", Props)),
        ?assertEqual(ssb_feed:fetch_last_msg(Pid), Boundary),

        %% A second archive moves the boundary forward.
        ok = ssb_feed:post_content(Pid, ~"after"),
        {ok, _} = ssb_feed:archive(Pid),
        {ok, #message{sequence = SecondSeq}} = ssb_feed:archive_boundary(Pid),
        ?assertEqual(ssb_feed:current_seq(Pid), SecondSeq)
    end.

%% A floor must survive a restart.  Forgetting it means advertising seq 0
%% and asking a peer for the entire history we deliberately declined —
%% which is the cost the floor exists to avoid.
floor_survives_restart_test({Pid, FeedId, _}) ->
    fun() ->
        Genesis = archive_genesis(FeedId, ~"%earlier=.sha256", 5),
        ok = ssb_feed:seed_floor(Pid, Genesis),
        unlink(Pid),
        gen_server:stop(Pid),

        {ok, Again} = ssb_feed:start_link(FeedId),
        try
            ?assertEqual(4, ssb_feed:current_seq(Again)),
            ?assertEqual(stored, ssb_feed:store_msg_checked(Again, Genesis))
        after
            unlink(Again), gen_server:stop(Again)
        end
    end.

%% A genuine genesis carries previous = null, and a feed whose very FIRST
%% message is typed "archive" therefore looks like a boundary while being
%% unusable as one: nothing to chain onto, and no seam to join a blob at.
%%
%% Two independent guards, and both are wanted.  feed_floor:set/2 refuses
%% it because a floor at seq 1 skips nothing and seeds last_msg to null;
%% archive_boundary/1 refuses to advertise it in the first place, so a peer
%% is never handed a boundary it can only discover is useless.
archive_typed_genesis_is_not_a_boundary_test({Pid, FeedId, _}) ->
    fun() ->
        Weird = verified_copy(message:new_msg(null, 1, archive_content(),
                                              {FeedId, keys:priv_key()})),
        ?assertEqual(stored, ssb_feed:store_msg_checked(Pid, Weird)),
        ?assertEqual(none, ssb_feed:archive_boundary(Pid)),
        ?assertEqual({error, {bad_sequence, 1}}, feed_floor:set(FeedId, Weird)),
        ?assertEqual(none, feed_floor:get(FeedId))
    end.

%% Archiving a feed with nothing in it must report an error, not badmatch on
%% the absent log and take the process down — a feed process is shared by
%% every caller, so one bad call would be an outage for that feed.
archive_empty_feed_is_safe_test({Pid, _, _}) ->
    fun() ->
        ?assertEqual({error, nothing_to_archive}, ssb_feed:archive(Pid)),
        ?assert(is_process_alive(Pid)),
        %% and the feed still works afterwards
        ok = ssb_feed:post_content(Pid, ~"still here"),
        ?assertMatch(#message{sequence = 1}, ssb_feed:fetch_last_msg(Pid))
    end.

%% What a peer is served from an archived feed: the live log only.
%%
%% foldl/3 reads log.offset and nothing else, and it is what BOTH EBT
%% (send_feed_msgs_after_ok/6) and createHistoryStream fold.  The archived
%% segments beside it are not served — feed_store:fold_full/3 exists but
%% has no callers.
%%
%% So archiving does not merely free the author's disk: it removes the
%% early history from what anyone can replicate.  A peer holding nothing
%% is sent the archive genesis first, which its chain check refuses,
%% because a feed that starts at seq 1 is the only thing store_msg_checked
%% accepts from empty.  Adopting a floor is what makes such a feed
%% replicable at all — see feed_floor and boundary_discovery.
archived_history_is_not_served_test({Pid, _, _}) ->
    fun() ->
        ok = ssb_feed:post_content(Pid, ~"one"),
        ok = ssb_feed:post_content(Pid, ~"two"),
        {ok, _} = ssb_feed:archive(Pid),
        ok = ssb_feed:post_content(Pid, ~"three"),
        Seqs = lists:sort(
                 ssb_feed:foldl(Pid,
                   fun(Data, Acc) ->
                       #message{sequence = S} = message:decode(Data, false),
                       [S | Acc]
                   end, [])),
        %% seq 3 is the archive genesis, 4 the post after it; 1 and 2 are
        %% in the segment and reachable only through the blob.
        ?assertEqual([3, 4], Seqs),
        %% they are still readable locally by id, via the segment
        ?assertNotEqual(not_found,
                        ssb_feed:fetch_msg(Pid, msg_id_at(Pid, 3)))
    end.

%% The guard, from the ARCHIVER's side.
%%
%% After archiving, our live log starts at the genesis.  The first message
%% we could send carries previous = id(genesis - 1), so only a peer already
%% holding that predecessor can chain it.  An existing follower can; a
%% newcomer asking from 0 cannot, and must be refused rather than sent
%% messages it will either reject or — worse, if it does not check the
%% chain — store and relay as though they were the feed.
archiver_refuses_below_its_live_log_test({Pid, _, _}) ->
    fun() ->
        ok = ssb_feed:post_content(Pid, ~"one"),
        ok = ssb_feed:post_content(Pid, ~"two"),
        {ok, _} = ssb_feed:archive(Pid),
        ok = ssb_feed:post_content(Pid, ~"three"),

        %% Serving off: this node declines to carry its own history, so the
        %% live log is all it will answer from.  (With serving ON — the
        %% default — the segments make it servable from 1 again; that is
        %% archived_history_is_servable_test.)
        ok = config:set_archive_serving(false),
        try
            %% the genesis is seq 3, so that is the lowest we will serve
            ?assertEqual(3, ssb_feed:lowest_seq(Pid)),

            %% a newcomer, and a follower stuck below the boundary
            ?assertEqual({false, 3}, ssb_feed:servable_from(Pid, 0)),
            ?assertEqual({false, 3}, ssb_feed:servable_from(Pid, 1)),

            %% a follower holding seq 2 chains onto the genesis, so serve it
            ?assertEqual(true, ssb_feed:servable_from(Pid, 2)),
            ?assertEqual(true, ssb_feed:servable_from(Pid, 3))
        after
            ok = config:set_archive_serving(true)
        end
    end.

%% The guard, from the FLOORED REPLICATOR's side — the case no amount of
%% segment-serving can fix, because we never held that history and have no
%% segments to decompress.  The floor is otherwise contagious: we would
%% advertise current_seq, which in EBT means "I hold 1..N".
floored_feed_refuses_below_its_floor_test({Pid, FeedId, _}) ->
    fun() ->
        Genesis = archive_genesis(FeedId, ~"%earlier=.sha256", 5),
        ok = ssb_feed:seed_floor(Pid, Genesis),

        %% nothing replicated yet: the live log is empty and the floor says
        %% the next thing we could hold is seq 5
        ?assertEqual(5, ssb_feed:lowest_seq(Pid)),
        ?assertEqual({false, 5}, ssb_feed:servable_from(Pid, 0)),
        ?assertEqual(true, ssb_feed:servable_from(Pid, 4)),

        %% and once the genesis itself lands, the answer is unchanged
        ?assertEqual(stored, ssb_feed:store_msg_checked(Pid, Genesis)),
        ?assertEqual(5, ssb_feed:lowest_seq(Pid)),
        ?assertEqual({false, 5}, ssb_feed:servable_from(Pid, 0)),
        ?assertEqual(true, ssb_feed:servable_from(Pid, 4))
    end.

%% The overwhelmingly common case must be unaffected: an ordinary feed
%% serves anyone from the beginning.
ordinary_feed_serves_from_one_test({Pid, _, _}) ->
    fun() ->
        ok = ssb_feed:post_content(Pid, ~"one"),
        ok = ssb_feed:post_content(Pid, ~"two"),
        ?assertEqual(1, ssb_feed:lowest_seq(Pid)),
        ?assertEqual(true, ssb_feed:servable_from(Pid, 0)),
        ?assertEqual(true, ssb_feed:servable_from(Pid, 1))
    end.

%% With archive serving on — the default — an archived feed is servable
%% from the beginning again: the segments are on disk and fold_feed/3 walks
%% them.  This is what makes archiving invisible to a client that knows
%% nothing about boundaries.
archived_history_is_servable_test({Pid, FeedId, _}) ->
    fun() ->
        ok = ssb_feed:post_content(Pid, ~"one"),
        ok = ssb_feed:post_content(Pid, ~"two"),
        {ok, _} = ssb_feed:archive(Pid),
        ok = ssb_feed:post_content(Pid, ~"three"),

        %% the live log starts at the genesis, but we hold 1 and 2 in a
        %% segment, so the lowest we can SERVE is 1 again
        ?assertEqual(1, ssb_feed:lowest_seq(Pid)),
        ?assertEqual(true, ssb_feed:servable_from(Pid, 0)),

        %% and a fold from the beginning really does produce them, in
        %% sequence order, rather than starting at the boundary
        Seqs = ssb_feed:fold_servable(FeedId, Pid, 0,
                 fun(Data, Acc) ->
                     #message{sequence = Sq} = message:decode(Data, false),
                     Acc ++ [Sq]
                 end, []),
        ?assertEqual([1, 2, 3, 4], Seqs),

        %% a caller already at the boundary takes the cheap path and gets
        %% only the live log
        Tail = ssb_feed:fold_servable(FeedId, Pid, 3,
                 fun(Data, Acc) ->
                     #message{sequence = Sq} = message:decode(Data, false),
                     Acc ++ [Sq]
                 end, []),
        ?assertEqual([3, 4], Tail)
    end.

%% A catch-up must not run inside the feed process: while a caller folds
%% (and, for real, sends to a peer that may be slow), the feed must stay
%% free to store and answer.  The fold function here calls the feed, which
%% raised calling_self back when the fold ran in the feed's own process.
fold_servable_runs_outside_the_feed_test({Pid, FeedId, _}) ->
    fun() ->
        ok = ssb_feed:post_content(Pid, ~"one"),
        ok = ssb_feed:post_content(Pid, ~"two"),
        Seqs = ssb_feed:fold_servable(FeedId, Pid, 0,
                 fun(Data, Acc) ->
                     #message{sequence = Sq} = message:decode(Data, false),
                     ?assertEqual(FeedId, ssb_feed:whoami(Pid)),
                     Acc ++ [Sq]
                 end, []),
        ?assertEqual([1, 2], Seqs),
        %% and a store made mid-fold lands, rather than waiting for it
        Mid = ssb_feed:fold_servable(FeedId, Pid, 0,
                fun(_Data, 0) -> ok = ssb_feed:post_content(Pid, ~"three"), 1;
                   (_Data, N) -> N + 1
                end, 0),
        ?assert(Mid >= 2),
        ?assertEqual(3, length(ssb_feed:fold_servable(FeedId, Pid, 0,
                                 fun(D, A) -> [D | A] end, [])))
    end.

%% Turning serving off puts the guard back: the node declines to carry its
%% own history rather than answering for it.  The segments are still on
%% disk — this is a policy, not a deletion — so it is reversible.
archive_serving_off_restores_the_guard_test({Pid, FeedId, _}) ->
    fun() ->
        ok = ssb_feed:post_content(Pid, ~"one"),
        {ok, _} = ssb_feed:archive(Pid),
        ok = ssb_feed:post_content(Pid, ~"two"),
        ?assertEqual(1, ssb_feed:lowest_seq(Pid)),

        ok = config:set_archive_serving(false),
        try
            ?assertEqual(2, ssb_feed:lowest_seq(Pid)),
            ?assertEqual({false, 2}, ssb_feed:servable_from(Pid, 0)),
            %% and the fold stops at the live log rather than the segment
            Seqs = ssb_feed:fold_servable(FeedId, Pid, 0,
                     fun(Data, Acc) ->
                         #message{sequence = Sq} = message:decode(Data, false),
                         Acc ++ [Sq]
                     end, []),
            ?assertEqual([2, 3], Seqs)
        after
            ok = config:set_archive_serving(true)
        end,
        ?assertEqual(1, ssb_feed:lowest_seq(Pid))
    end.

msg_id_at(Pid, Seq) ->
    hd([Id || Data <- ssb_feed:foldl(Pid, fun(D, A) -> [D | A] end, []),
              #message{id = Id, sequence = S} <- [message:decode(Data, false)],
              S =:= Seq]).

archive_content() ->
    {[{~"type",           ~"archive"},
      {~"archive",        ~"&abc=.sha256"},
      {~"from_sequence",  1},
      {~"to_sequence",    4},
      {~"size",           1234},
      {~"from_timestamp", 1000},
      {~"to_timestamp",   2000}]}.

%% An archive genesis as it would arrive from a peer: signed by the feed's
%% own author and decoded through the VERIFYING path, since a floor is only
%% ever taken from a checked signature.
archive_genesis(FeedId, Prev, Seq) ->
    verified_copy(message:new_msg(Prev, Seq, archive_content(),
                                  {FeedId, keys:priv_key()})).

verified_copy(#message{} = Msg) ->
    message:decode(message:encode(Msg), true).

%% The archive message must describe its archive well enough for a client
%% to offer "fetch the earlier history" WITH a price attached.  The
%% sequence range gives the message count; `size` gives the cost, and
%% without it a UI could only name the price by paying it first.
%%
%% Pinned against the real blob and the real messages rather than against
%% themselves: size is the stored blob's actual size, and the timestamps
%% are the ones on the first and last archived messages.
archive_reports_size_and_range_test({Pid, _, _}) ->
    fun() ->
        ok = ssb_feed:post_content(Pid, ~"first"),
        #message{timestamp = FirstTs} = ssb_feed:fetch_last_msg(Pid),
        ok = ssb_feed:post_content(Pid, ~"second"),
        #message{timestamp = LastTs} = ssb_feed:fetch_last_msg(Pid),
        {ok, BlobId} = ssb_feed:archive(Pid),

        #message{content = {Props}} = ssb_feed:fetch_last_msg(Pid),
        ?assertEqual(1, proplists:get_value(~"from_sequence", Props)),
        ?assertEqual(2, proplists:get_value(~"to_sequence",   Props)),
        ?assertEqual(FirstTs, proplists:get_value(~"from_timestamp", Props)),
        ?assertEqual(LastTs,  proplists:get_value(~"to_timestamp",   Props)),

        %% size is the blob a fetcher would actually pull, not an estimate
        {ok, Gz} = blobs:fetch(BlobId),
        ?assertEqual(byte_size(Gz), proplists:get_value(~"size", Props))
    end.

%% The seam: the archive blob's last message is the genesis's previous.
%%
%% This is what makes deferred validation sound.  A reader that skips
%% 1..N now and fetches the blob later can PROVE the blob is this feed's
%% own history by hashing its last record and comparing — rather than
%% only showing the blob to be internally consistent.  A null previous
%% threw that link away, so pin it.
archive_blob_joins_at_the_seam_test({Pid, _, _}) ->
    fun() ->
        ok = ssb_feed:post_content(Pid, ~"alpha"),
        ok = ssb_feed:post_content(Pid, ~"omega"),
        {ok, BlobId} = ssb_feed:archive(Pid),
        #message{previous = GenesisPrev} = ssb_feed:fetch_last_msg(Pid),
        {ok, Gz} = blobs:fetch(BlobId),
        LastInBlob = last_msg_id_in_segment(zlib:gunzip(Gz)),
        ?assertEqual(LastInBlob, GenesisPrev)
    end.

%% Walk a raw log segment and return the id of its final message.
%% Frame is write_msg/2's: <<Len:32, Msg:Len/binary, Len:32, Next:32>>.
%% Binding the trailing length to the same Len also checks the framing.
last_msg_id_in_segment(Bin) ->
    last_msg_id_in_segment(Bin, undefined).

last_msg_id_in_segment(<<>>, Acc) ->
    Acc;
last_msg_id_in_segment(<<Len:32, Raw:Len/binary, Len:32, _Next:32, Rest/binary>>,
                       _Acc) ->
    #message{id = Id} = message:decode(Raw, false),
    last_msg_id_in_segment(Rest, Id).

post_after_archive_test({Pid, _, _}) ->
    fun() ->
        ok = ssb_feed:post_content(Pid, ~"before"),
        {ok, _} = ssb_feed:archive(Pid),
        #message{id = GenesisId, sequence = GenesisSeq} = ssb_feed:fetch_last_msg(Pid),
        ok = ssb_feed:post_content(Pid, ~"after"),
        #message{previous = GenesisId, sequence = AfterSeq} = ssb_feed:fetch_last_msg(Pid),
        ?assert(AfterSeq =:= GenesisSeq + 1)
    end.

%% A run of chain-broken messages is logged once and counted, and the
%% count is cleared when the feed resumes.  The rejections must still all
%% be REJECTED — suppressing the log must not suppress the check.
chain_break_is_counted_then_cleared_test({Pid, FeedId, _}) ->
    fun() ->
        Priv = keys:priv_key(),
        Post = fun(Prev, Seq, T) ->
                   message:new_msg(Prev, Seq,
                                   {[{~"type", ~"post"}, {~"text", T}]},
                                   {FeedId, Priv})
               end,
        Gen = Post(null, 1, ~"g"),
        ?assertEqual(stored, ssb_feed:store_msg_checked(Pid, Gen)),
        ?assertEqual(undefined, feed_chain_break(Pid)),
        %% a peer whose clock has run ahead: seqs 5..9, none of which link
        Bogus = <<"%", (binary:copy(~"A", 43))/binary, "=.sha256">>,
        [?assertEqual(skipped,
                      ssb_feed:store_msg_checked(Pid, Post(Bogus, S, ~"ahead")))
         || S <- lists:seq(5, 9)],
        %% one stall, five rejections counted against it
        ?assertEqual({5, 5}, feed_chain_break(Pid)),
        %% the feed is untouched by any of them
        ?assertMatch(#message{sequence = 1}, ssb_feed:fetch_last_msg(Pid)),
        %% the real successor still lands, and clears the stall
        ?assertEqual(stored,
                     ssb_feed:store_msg_checked(Pid, Post(Gen#message.id, 2, ~"two"))),
        ?assertEqual(undefined, feed_chain_break(Pid)),
        ?assertMatch(#message{sequence = 2}, ssb_feed:fetch_last_msg(Pid))
    end.

feed_chain_break(Pid) ->
    element(#state.chain_break, sys:get_state(Pid)).

feed_bad_sig(Pid) ->
    element(#state.bad_sig, sys:get_state(Pid)).

%% Default mode is measure, not enforce: a message whose signature did
%% not verify is COUNTED and logged but still stored.  That is the whole
%% point of the first phase — find out whether a real corpus produces any
%% failures before anything starts being refused.
bad_signature_warns_but_stores_test({Pid, FeedId, _}) ->
    fun() ->
        ?assertEqual(false, config:require_valid_sigs()),
        Priv = keys:priv_key(),
        Good = message:new_msg(null, 1,
                               {[{~"type", ~"post"}, {~"text", ~"g"}]},
                               {FeedId, Priv}),
        %% new_msg leaves validated unset — an ingest path that never
        %% verified.  Distinct from a signature that failed, and reported
        %% as such, but still not something store_msg_checked may trust.
        ?assertEqual(undefined, Good#message.validated),
        ?assertEqual(stored, ssb_feed:store_msg_checked(Pid, Good)),
        ?assertMatch({1, 1}, feed_bad_sig(Pid)),
        %% stored despite the warning
        ?assertMatch(#message{sequence = 1}, ssb_feed:fetch_last_msg(Pid)),
        %% and further ones are counted, not re-logged
        Two = message:new_msg(Good#message.id, 2,
                              {[{~"type", ~"post"}, {~"text", ~"h"}]},
                              {FeedId, Priv}),
        ?assertEqual(stored, ssb_feed:store_msg_checked(Pid, Two)),
        ?assertMatch({1, 2}, feed_bad_sig(Pid)),
        %% a verified message passes straight through and is not counted
        Three = (message:new_msg(Two#message.id, 3,
                                 {[{~"type", ~"post"}, {~"text", ~"i"}]},
                                 {FeedId, Priv}))#message{validated = true},
        ?assertEqual(stored, ssb_feed:store_msg_checked(Pid, Three)),
        ?assertMatch({1, 2}, feed_bad_sig(Pid))
    end.

%% With {require_valid_sigs, true} the same message is refused, and the
%% feed is left untouched.
bad_signature_rejected_when_enforcing_test({Pid, FeedId, _}) ->
    fun() ->
        ok = config:set_require_valid_sigs(true),
        try
            ?assert(config:require_valid_sigs()),
            Msg = message:new_msg(null, 1,
                                  {[{~"type", ~"post"}, {~"text", ~"nope"}]},
                                  {FeedId, keys:priv_key()}),
            ?assertEqual(skipped, ssb_feed:store_msg_checked(Pid, Msg)),
            ?assertEqual(no_file, ssb_feed:fetch_last_msg(Pid)),
            %% a verified one still lands
            Ok = Msg#message{validated = true},
            ?assertEqual(stored, ssb_feed:store_msg_checked(Pid, Ok)),
            ?assertMatch(#message{sequence = 1}, ssb_feed:fetch_last_msg(Pid))
        after
            ok = config:set_require_valid_sigs(false)
        end
    end.

feed_bad_format(Pid) ->
    element(#state.bad_format, sys:get_state(Pid)).

%% A genuine, verified message whose content type is one character too
%% short for ssb-validate.
short_type_msg(Prev, Seq, FeedId) ->
    (message:new_msg(Prev, Seq, {[{~"type", ~"ab"}]},
                     {FeedId, keys:priv_key()}))#message{validated = true}.

%% Format rules start in measure mode, as signatures did: a malformed but
%% correctly signed message is counted, logged once, and still stored.
bad_format_warns_but_stores_test({Pid, FeedId, _}) ->
    fun() ->
        ?assertEqual(false, config:require_valid_format()),
        One = short_type_msg(null, 1, FeedId),
        ?assertEqual(stored, ssb_feed:store_msg_checked(Pid, One)),
        ?assertMatch({1, 1}, feed_bad_format(Pid)),
        ?assertEqual(undefined, feed_bad_sig(Pid)),
        Two = short_type_msg(One#message.id, 2, FeedId),
        ?assertEqual(stored, ssb_feed:store_msg_checked(Pid, Two)),
        ?assertMatch({1, 2}, feed_bad_format(Pid)),
        %% a well-formed one is not counted
        Three = (message:new_msg(Two#message.id, 3, {[{~"type", ~"post"}]},
                                 {FeedId, keys:priv_key()}))#message{validated = true},
        ?assertEqual(stored, ssb_feed:store_msg_checked(Pid, Three)),
        ?assertMatch({1, 2}, feed_bad_format(Pid))
    end.

%% With {require_valid_format, true} it is refused and the feed untouched.
bad_format_rejected_when_enforcing_test({Pid, FeedId, _}) ->
    fun() ->
        ok = config:set_require_valid_format(true),
        try
            Bad = short_type_msg(null, 1, FeedId),
            ?assertEqual(skipped, ssb_feed:store_msg_checked(Pid, Bad)),
            ?assertEqual(no_file, ssb_feed:fetch_last_msg(Pid)),
            Good = (message:new_msg(null, 1, {[{~"type", ~"post"}]},
                                    {FeedId, keys:priv_key()}))#message{validated = true},
            ?assertEqual(stored, ssb_feed:store_msg_checked(Pid, Good)),
            ?assertMatch(#message{sequence = 1}, ssb_feed:fetch_last_msg(Pid))
        after
            ok = config:set_require_valid_format(false)
        end
    end.

%% A restarted feed has an empty index; the first fetch indexes the whole
%% live log in one pass, so every message becomes readable by id — not
%% just the one that was asked for.
cold_fetch_indexes_whole_live_log_test({Pid, FeedId, _}) ->
    fun() ->
        ok = ssb_feed:post_content(Pid, ~"cold one"),
        #message{id = K1} = ssb_feed:fetch_last_msg(Pid),
        ok = ssb_feed:post_content(Pid, ~"cold two"),
        #message{id = K2} = ssb_feed:fetch_last_msg(Pid),
        ok = ssb_feed:post_content(Pid, ~"cold three"),
        #message{id = K3} = ssb_feed:fetch_last_msg(Pid),
        %% restart: the index is volatile, so it starts empty
        ok = gen_server:stop(Pid),
        {ok, Pid2} = ssb_feed:start_link(FeedId),
        %% asking for the FIRST message indexes the whole log
        ?assertMatch(#message{content = ~"cold one"},
                     ssb_feed:fetch_msg(Pid2, K1)),
        ?assertMatch(#message{content = ~"cold two"},
                     ssb_feed:fetch_msg(Pid2, K2)),
        ?assertMatch(#message{content = ~"cold three"},
                     ssb_feed:fetch_msg(Pid2, K3)),
        ?assertEqual(not_found,
                     ssb_feed:fetch_msg(Pid2, ~"%nope.sha256")),
        ok = gen_server:stop(Pid2)
    end.

%% An indexed offset that no longer addresses its message — the live log
%% rewritten under us, as truncate_feed.escript does — must not produce a
%% wrong answer or a crash.  read_at/3 verifies the key of whatever it
%% finds, so the mismatch is detected and the index rebuilt.
live_index_survives_stale_offset_test({Pid, FeedId, _}) ->
    fun() ->
        ok = ssb_feed:post_content(Pid, ~"first"),
        #message{id = K1} = ssb_feed:fetch_last_msg(Pid),
        ok = ssb_feed:post_content(Pid, ~"second"),
        #message{id = K2} = ssb_feed:fetch_last_msg(Pid),
        %% index both
        ?assertMatch(#message{content = ~"first"},  ssb_feed:fetch_msg(Pid, K1)),
        ?assertMatch(#message{content = ~"second"}, ssb_feed:fetch_msg(Pid, K2)),
        %% rewrite the log with the two records swapped: every indexed
        %% offset now points at the wrong message
        ok = swap_first_two_frames(?b2l(feed_file(FeedId))),
        ?assertMatch(#message{content = ~"first"},  ssb_feed:fetch_msg(Pid, K1)),
        ?assertMatch(#message{content = ~"second"}, ssb_feed:fetch_msg(Pid, K2)),
        ?assert(is_process_alive(Pid))
    end.

swap_first_two_frames(Path) ->
    {ok, Bin} = file:read_file(Path),
    <<L1:32, M1:L1/binary, L1:32, N1:32, Rest/binary>> = Bin,
    <<L2:32, M2:L2/binary, L2:32, N2:32, Tail/binary>> = Rest,
    F1 = <<L1:32, M1/binary, L1:32, N1:32>>,
    F2 = <<L2:32, M2/binary, L2:32, N2:32>>,
    file:write_file(Path, <<F2/binary, F1/binary, Tail/binary>>).

%% Archiving writes a .hint beside the .gz, listing every message in the
%% segment with the offset it starts at in the uncompressed frames.
archive_writes_hint_test({Pid, FeedId, _}) ->
    fun() ->
        ok = ssb_feed:post_content(Pid, ~"hinted one"),
        #message{id = K1} = ssb_feed:fetch_last_msg(Pid),
        ok = ssb_feed:post_content(Pid, ~"hinted two"),
        #message{id = K2} = ssb_feed:fetch_last_msg(Pid),
        {ok, _} = ssb_feed:archive(Pid),
        [Gz]  = archive_paths(FeedId),
        Hint  = feed_store:hint_file(Gz),
        ?assert(filelib:is_file(Hint)),
        {ok, Index} = feed_store:read_hint(Gz),
        ?assertEqual([K1, K2], [Id || {Id, _Seq, _Off, _Len} <- Index]),
        ?assertEqual([1, 2],   [S  || {_Id, S, _Off, _Len} <- Index]),
        %% the hinted offsets really do address those records
        ?assertMatch(#message{content = ~"hinted one"},
                     ssb_feed:fetch_msg(Pid, K1)),
        ?assertMatch(#message{content = ~"hinted two"},
                     ssb_feed:fetch_msg(Pid, K2))
    end.

%% A segment archived before hints existed has none; the first lookup
%% rebuilds it from the segment and writes it for next time.
missing_hint_rebuilt_test({Pid, FeedId, _}) ->
    fun() ->
        ok = ssb_feed:post_content(Pid, ~"pre-hint era"),
        #message{id = Key} = ssb_feed:fetch_last_msg(Pid),
        {ok, _} = ssb_feed:archive(Pid),
        [Gz] = archive_paths(FeedId),
        Hint = feed_store:hint_file(Gz),
        ok = file:delete(Hint),
        ?assertNot(filelib:is_file(Hint)),
        ?assertMatch(#message{content = ~"pre-hint era"},
                     ssb_feed:fetch_msg(Pid, Key)),
        ?assert(filelib:is_file(Hint))          %% healed itself
    end.

%% A corrupt hint must not make a message we hold look missing: it is
%% treated as absent and rebuilt.
corrupt_hint_tolerated_test({Pid, FeedId, _}) ->
    fun() ->
        ok = ssb_feed:post_content(Pid, ~"survives a bad hint"),
        #message{id = Key} = ssb_feed:fetch_last_msg(Pid),
        {ok, _} = ssb_feed:archive(Pid),
        [Gz] = archive_paths(FeedId),
        Hint = feed_store:hint_file(Gz),
        ok = file:write_file(Hint, <<"not a term at all">>),
        ?assertMatch(#message{content = ~"survives a bad hint"},
                     ssb_feed:fetch_msg(Pid, Key)),
        %% rebuilt over the garbage
        ?assertMatch({ok, [{Key, 1, _, _}]}, feed_store:read_hint(Gz))
    end.

%% Full paths of a feed's archived segments.
archive_paths(FeedId) ->
    Dir = filename:dirname(?b2l(feed_file(FeedId))),
    lists:sort(filelib:wildcard(filename:join(Dir, "log.offset.*.gz"))).

archive_files(FeedId) ->
    Dir = filename:dirname(?b2l(feed_file(FeedId))),
    lists:sort([filename:basename(F)
                || F <- filelib:wildcard(filename:join(Dir, "log.offset.*.gz"))]).

%% The second archive's range comes from its content (its first record
%% is the previous archive-genesis message), not from a tracked counter.
second_archive_naming_test({Pid, FeedId, _}) ->
    fun() ->
        ok = ssb_feed:post_content(Pid, ~"x"),          %% 1
        ok = ssb_feed:post_content(Pid, ~"y"),          %% 2
        {ok, _} = ssb_feed:archive(Pid),                %% genesis = 3
        ok = ssb_feed:post_content(Pid, ~"z"),          %% 4
        {ok, _} = ssb_feed:archive(Pid),                %% genesis = 5
        ?assertEqual(["log.offset.1-2.gz", "log.offset.3-4.gz"],
                     archive_files(FeedId))
    end.

%% A restart between archives must not reset the range bookkeeping
%% (the old segment_start guess produced a second archive named 1-N).
restart_then_archive_naming_test({Pid, FeedId, _}) ->
    fun() ->
        ok = ssb_feed:post_content(Pid, ~"a"),          %% 1
        {ok, _} = ssb_feed:archive(Pid),                %% genesis = 2
        ok = ssb_feed:post_content(Pid, ~"b"),          %% 3
        ok = gen_server:stop(Pid),
        {ok, Pid2} = ssb_feed:start_link(FeedId),
        ok = ssb_feed:post_content(Pid2, ~"c"),         %% 4
        {ok, _} = ssb_feed:archive(Pid2),               %% genesis = 5
        ?assertEqual(["log.offset.1-1.gz", "log.offset.2-4.gz"],
                     archive_files(FeedId)),
        ok = gen_server:stop(Pid2)
    end.

%% Crash window in do_archive: old live log deleted, genesis not yet
%% stored.  Recovery must take last_seq from the archives' content, not
%% restart the feed at sequence 0 and re-store duplicates.
crash_window_recovery_test({Pid, FeedId, _}) ->
    fun() ->
        ok = ssb_feed:post_content(Pid, ~"one"),        %% 1
        ok = ssb_feed:post_content(Pid, ~"two"),        %% 2
        #message{id = LastId} = ssb_feed:fetch_last_msg(Pid),
        {ok, _} = ssb_feed:archive(Pid),                %% genesis = 3
        %% simulate the crash: live log (holding only the genesis) gone
        ok = gen_server:stop(Pid),
        ok = file:delete(?b2l(feed_file(FeedId))),
        {ok, Pid2} = ssb_feed:start_link(FeedId),
        %% recovered from archive content: next post continues the chain
        ok = ssb_feed:post_content(Pid2, ~"three"),
        #message{sequence = 3, previous = Prev} = ssb_feed:fetch_last_msg(Pid2),
        ?assertEqual(LastId, Prev),
        ok = gen_server:stop(Pid2)
    end.

-endif.
