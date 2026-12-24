%% SPDX-License-Identifier: GPL-2.0-only
%%
%% Copyright (C) 2023 Charles Moid
-module(utils).
-include_lib("ssb/include/ssb.hrl").

-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").
-endif.

-type input() :: tuple() | binary().

-export([create_key_pair/0,
         base_64/1,
         display_pub/1,
         decode_id/1,
         encode_rec/1,
         concat/1,
         incr/1,
         combine/2,
         send_data/4,
         send_data_checked/4,
         send_timeout_opts/0,
         load_term/1,
         fold_log_file/3,
         feed_dir/1,
         find_or_create_feed_pid/1,
         check_id/1,
         strip_suffix/2,
         log/1,
         ping_req/1,
         whoami_req/1,
         error_msg/2,
         nat_decode/1,
         size/1]).

-doc "Calculate the size of an input, suggested by elp".
-spec size(input()) -> non_neg_integer().
size(Input) when is_tuple(Input) ->
    erlang:tuple_size(Input);
size(Input) when is_binary(Input) ->
    erlang:byte_size(Input).

nat_decode(Msg) ->
    {Json, _, _} = json:decode(Msg,[], #{object_finish =>
                              fun(Acc,OldAcc) ->
                                      {{lists:reverse(Acc)}, OldAcc} end}),
    Json.


create_key_pair() ->
    {Pub, Priv} = shs:create_long_pair(),
    {?l2b(base_64(Pub)), ?l2b(base_64(Priv))}.

base_64(Binary) ->
    binary_to_list(base64:encode(Binary)).

display_pub(PubKey) ->
    ?l2b("@" ++ ?b2l(PubKey) ++ ".ed25519").

decode_id(<<"@",RemId/binary>>) ->
    RawId = strip_suffix(RemId, ~".ed25519"),
    decode_id1(RawId);

decode_id(<<"%",RemId/binary>>) ->
    RawId = strip_suffix(RemId, ~".sha256"),
    decode_id1(RawId);

decode_id(<<"&",RemId/binary>>) ->
    RawId = strip_suffix(RemId, ~".sha256"),
    decode_id1(RawId).

-spec decode_id1(binary()) -> binary().
decode_id1(RawId) ->
    integer_to_binary(binary:decode_unsigned(base64:decode(RawId)),16).

%% Strip an SSB sigil suffix (".ed25519", ".sha256", ".sig.ed25519") off a
%% reference, leaving the bare base64 body.
%%
%% binary:replace/3 rather than the older hd(string:replace(...)) idiom:
%% string:replace/3 returns [unicode:chardata()], so the hd/1 is really
%% "the part before the first match" and the result is chardata, not a
%% binary — which then has to be re-converted before base64:decode or an
%% iolist can take it.  Every reference here is already a binary, so
%% binary:replace/3 says what is meant and stays in one type.
-spec strip_suffix(binary(), binary()) -> binary().
strip_suffix(Bin, Suffix) when is_binary(Bin), is_binary(Suffix) ->
    binary:replace(Bin, Suffix, ~"").

concat(ListOfBins) ->
    iolist_to_binary(ListOfBins).

%% Increment a box-stream nonce, preserving its width. binary:encode_unsigned/1
%% strips leading zero bytes, so a nonce whose high-order byte became 0x00 would
%% shrink below 24 bytes and make the next secretbox call crash with badarg.
%% Keep the original byte width and wrap at 2^(Size*8), matching SSB's
%% big-endian nonce semantics (all-0xFF wraps back to 0).
incr(Nonce) ->
    Size = byte_size(Nonce),
    <<(binary:decode_unsigned(Nonce) + 1):Size/big-integer-unit:8>>.

combine(nil, Bin) ->
    Bin;

combine(Bin1, Bin2) ->
    Bin1Len = utils:size(Bin1),
    <<Bin1:Bin1Len/binary, Bin2/binary>>.

%% Send and discard the outcome.  Most callers have nothing useful to do
%% about a failed write: the socket error arrives separately as tcp_closed
%% or tcp_error and tears the connection down anyway.
send_data(Data, Socket, Nonce, SecretBoxKey) ->
    {_, NewNonce} = send_data_checked(Data, Socket, Nonce, SecretBoxKey),
    NewNonce.

%% As send_data/4, but reports whether the write reached the socket, for the
%% caller that is sending precisely in order to find out (see ssb_peer's
%% anti-entropy clock, which is this connection's liveness probe).
%%
%% The nonce is returned either way: box-stream nonces advance per box, not
%% per successful write, so a caller that keeps going after a failed send
%% must still keep its nonce in step.
%%
%% Tunnel transport: inner-box the data, then hand the ciphertext to the
%% room-facing peer as one muxrpc frame (it applies the outer box-stream).
%% The room only ever relays this opaque inner ciphertext.  That hand-off is
%% to another process, so the outcome is not knowable here and this answers
%% ok; the room-facing peer reports its own socket errors.
send_data_checked(Data, {tunnel, OwnerPid, ReqNo}, Nonce, SecretBoxKey) ->
    {EncBox, NewNonce} =
        boxstream:box(Data, Nonce, SecretBoxKey),

    ssb_peer:send_frame(OwnerPid, ReqNo, EncBox),

    {ok, NewNonce};

%% Local socket: muxrpc frames go out as they are.  There is no
%% box-stream and so no nonce; it is passed back untouched.
send_data_checked(Data, {plain, Socket}, Nonce, _SecretBoxKey) ->
    {gen_tcp:send(Socket, Data), Nonce};

send_data_checked(Data, Socket, Nonce, SecretBoxKey) ->

    {EncBox, NewNonce} =
        boxstream:box(Data, Nonce, SecretBoxKey),

    {gen_tcp:send(Socket, EncBox), NewNonce}.

%% Socket options that bound how long a send may wait on a peer that has
%% stopped reading: a frozen phone, a dropped Wi-Fi link, a process wedged
%% on the far side.  Without them gen_tcp:send waits for as long as the
%% kernel keeps the connection, holding whatever process is sending — and
%% EBT catch-up sends from inside a feed's own process (ebt:send_from/7),
%% so a silent peer stalls that feed for everyone.  After the timeout the
%% socket is closed, so the connection's owner sees tcp_closed and goes.
%%
%% ranch already applies 30 s and close to accepted sockets by default;
%% the listener passes these explicitly so both directions share one
%% setting (app env send_timeout_ms).
send_timeout_opts() ->
    [{send_timeout, application:get_env(ssb, send_timeout_ms, 30000)},
     {send_timeout_close, true}].

%% Specific to the SSB feed format, each message is prefixed with a 4 byte length
%% field and followed by the same length field. This enables on to check that a message
%% was correctly read.
load_term(IoDev) ->
    case file:read(IoDev, 4) of
        {ok, <<TermLenInt:32/integer>>} ->
            case file:read(IoDev, TermLenInt) of
                {ok, TermData} when byte_size(TermData) == TermLenInt ->
                    check_data(IoDev, TermData, TermLenInt);
                %% Short read: a torn final record (we no longer fsync each
                %% write, so a record can be partially flushed). Stop cleanly.
                {ok, _Partial} ->
                    {error, truncated};
                eof ->
                    {error, truncated};
                {error, Reason} ->
                    {error, Reason}
            end;
        %% Fewer than 4 bytes left: a torn length prefix — treat as end.
        {ok, _Partial} ->
            {error, truncated};
        eof ->
            {error, eof};
        {error, Reason} ->
            {error, Reason}
    end.

check_data(IoDev, Data, Len) ->
    %% The term length is repeated after the term as an integrity check.
    %% file:read returns the bare atom `eof` (not {error,eof}) at end of file;
    %% a torn record with no trailing length must end the fold, not crash.
    case file:read(IoDev, 4) of
        {ok, <<Len:32/integer>>} ->
            {ok, Data};
        {ok, <<_:32/integer>>} ->
            {error, data_size_no_match};
        {ok, _Partial} ->
            {error, truncated};
        eof ->
            {error, truncated};
        {error, Reason} ->
            {error, Reason}
    end.

%% Fold over every message frame in an offset log file (the global log.offset
%% or any per-feed log.offset).  Fun(MsgBinary, Acc) -> NewAcc.
%% Returns Acc unchanged if the file does not exist.
%%
%% Opened raw with read-ahead: the fold reads in the process that opened
%% the file, and a frame is three small reads, which through a non-raw
%% file's io server were three message round trips per message.
fold_log_file(Fun, Acc, FilePath) ->
    case file:open(FilePath, [read, binary, raw, {read_ahead, 65536}]) of
        {ok, IoDev} ->
            fold_log_loop(Fun, Acc, IoDev);
        {error, enoent} ->
            Acc;
        {error, _} ->
            Acc
    end.

fold_log_loop(Fun, Acc, IoDev) ->
    case load_term(IoDev) of
        {ok, Data} ->
            file:read(IoDev, 4),          %% skip NextOffset field
            fold_log_loop(Fun, Fun(Data, Acc), IoDev);
        {error, _} ->
            file:close(IoDev),
            Acc
    end.

%% On-disk directory holding a feed's log.offset, profile, contacts and
%% references files.  Takes the display id (@...=.ed25519); raises on a
%% malformed id (see decode_id/1).
feed_dir(FeedId) ->
    DecodeId = decode_id(FeedId),
    Location = config:feed_loc(),
    <<Dir:2/binary, RestAuth/binary>> = DecodeId,
    <<Location/binary, Dir/binary, "/", RestAuth/binary>>.

%% A feed that already has a process was checked when it started, so the
%% registry is asked first and check_id/1 runs only on a miss.  It is called
%% for every feed in every clock, and the base64 round trip in check_id/1
%% was a quarter of a clock build on the pub (Dec 24: ~6 ms of ~20 ms for
%% 1046 feeds).
find_or_create_feed_pid(Id) ->
    case ssb_feed_sup:lookup(Id) of
        undefined ->
            case check_id(Id) of
                bad -> bad;
                ok  -> ssb_feed_sup:find_or_start(Id)
            end;
        Pid ->
            Pid
    end.

encode_rec(Record) ->
    iolist_to_binary(message:ssb_encoder(Record, fun message:ssb_encoder/3, [])).

%% A feed id must be `@`, the canonical base64 of a 32-byte key, then
%% `.ed25519`, and nothing else: a looser check would let a peer start
%% feed processes (and directories) for ids that are not real feeds, or
%% for a second spelling of a real one.
check_id(Id) ->
    case msg_format:decode_sigil(Id, ~"@", ~".ed25519", 32) of
        {ok, _} -> ok;
        error   -> ?LOG_DEBUG("Bad author ~p ~n", [Id]), bad
    end.

ping_req(ReqNo) ->
    Flags = rpc_processor:create_flags(1,0,2),
    Body = encode_rec({[{~"name",[~"gossip",~"ping"]},
                          {~"args",[{[{~"timeout", 300000}]}]},
                          {~"type",~"duplex"}]}),
    Header = rpc_processor:create_header(Flags, utils:size(Body), ReqNo),
    utils:combine(Header, Body).

whoami_req(ReqNo) ->
    Flags = rpc_processor:create_flags(1,0,2),
    Body = encode_rec({[{~"name",[?whoami]},
                          {~"args",[]},
                          {~"type",~"sync"}]}),
    Header = rpc_processor:create_header(Flags, utils:size(Body), ReqNo),
    utils:combine(Header, Body).

error_msg(Name, Mess) ->
    encode_rec({[{~"name", Name},
                 {~"message", Mess},
                 {~"stack", ~"_"}
                 ]}).

log({Socket, Data}) ->
    ?LOG_DEBUG("received a tcp packet of size: ~p ~n on socket ~p ~n",
           [utils:size(Data), Socket]);

log(Info) ->
    ?LOG_DEBUG("received random info message ~p ~n",
           [Info]).

-ifdef(TEST).

%% A peer that stops reading: with send_timeout_opts/0 the send gives up
%% with timeout and closes the socket, instead of waiting indefinitely.
send_timeout_on_silent_peer_test() ->
    application:set_env(ssb, send_timeout_ms, 200),
    try
        {ok, L} = gen_tcp:listen(0, [binary, {active, false}, {reuseaddr, true},
                                     {recbuf, 4096}]),
        {ok, Port} = inet:port(L),
        %% Accepts, then never reads.
        Holder = spawn_link(fun() -> {ok, _S} = gen_tcp:accept(L),
                                     receive stop -> ok end end),
        {ok, C} = gen_tcp:connect("127.0.0.1", Port,
                                  [binary, {active, false}, {sndbuf, 4096}
                                   | send_timeout_opts()], 2000),
        Chunk = binary:copy(<<0>>, 65536),
        T0 = erlang:monotonic_time(millisecond),
        Fill = fun Loop(0) -> stuck;
                   Loop(N) -> case gen_tcp:send(C, Chunk) of
                                  ok -> Loop(N - 1);
                                  Err -> Err
                              end
               end,
        ?assertEqual({error, timeout}, Fill(2000)),
        ?assert(erlang:monotonic_time(millisecond) - T0 < 10000),
        %% send_timeout_close: the socket is gone, not left half-written.
        %% (closed on Linux; macOS answers enotconn.)
        ?assertMatch({error, R} when R =:= closed; R =:= enotconn,
                     gen_tcp:send(C, <<"x">>)),
        Holder ! stop,
        gen_tcp:close(L)
    after
        application:unset_env(ssb, send_timeout_ms)
    end.

combine_test() ->
    ~"foo" = combine(nil, ~"foo"),
    ~"foobar" = combine(~"foo",~"bar").

%% fold_log_file must return the complete records and stop cleanly when the
%% file ends in a torn record (possible now that writes are not fsync'd),
%% rather than crashing on the bare `eof` from file:read.
fold_log_truncated_test() ->
    File = "test/fold_torn.offset",
    Rec  = fun(M) -> L = byte_size(M), <<L:32, M/binary, L:32, 0:32>> end,
    Torn = fun(M) -> L = byte_size(M), <<L:32, M/binary>> end,  %% no trailing len
    ok = file:write_file(File, <<(Rec(~"one"))/binary,
                                 (Rec(~"two"))/binary,
                                 (Torn(~"three"))/binary>>),
    Got = fold_log_file(fun(D, Acc) -> [D | Acc] end, [], File),
    ?assertEqual([~"one", ~"two"], lists:reverse(Got)),
    file:delete(File).

create_pid_test() ->
    config:start_link("test/ssb.cfg"),
    keys:start_link(),
    ssb_feed_sup:start_link(),
    {Pub, _Priv} = create_key_pair(),
    FeedId1 = display_pub(Pub),
    Pid1 = find_or_create_feed_pid(FeedId1),
    ?assert(is_pid(Pid1)),
    {Pub2, _Priv2} = create_key_pair(),
    FeedId2 = display_pub(Pub2),
    Pid2 = find_or_create_feed_pid(FeedId2),
    ?assert(is_pid(Pid2)),
    ?assert(Pid1 =/= Pid2).

create_pid_kill_test() ->
    config:start_link("test/ssb.cfg"),
    keys:start_link(),
    ssb_feed_sup:start_link(),
    {Pub, _Priv} = create_key_pair(),
    FeedId1 = display_pub(Pub),
    Pid1 = find_or_create_feed_pid(FeedId1),
    exit(Pid1, kill),
    timer:sleep(50),
    Pid2 = find_or_create_feed_pid(FeedId1),
    %% After a crash the supervisor restarts the feed; we get a fresh pid.
    ?assert(is_pid(Pid2)),
    ?assert(Pid1 =/= Pid2).

simple_blob_decode_test() ->
    Coded = <<"&ybENuaMAdmfjmwR852FNDsj3biaMl5P4HF/jJj7OtQQ=.sha256">>,
    {ok, Cwd} = file:get_cwd(),
    F = Cwd ++ "/testdata/" ++ "b10db9a3007667e39b047ce7614d0ec8f76e268c9793f81c5fe3263eceb504",
    {ok, Blob} = file:read_file(F),
    CompCoded = list_to_binary("&" ++
                         utils:base_64(crypto:hash(sha256, Blob))
                     ++
                         ".sha256"),
    ?assert(CompCoded == Coded).

%% incr/1 preserves the nonce width even when the result has leading zero
%% bytes — regression test for the 23-byte-nonce secretbox badarg crash.
incr_preserves_width_test() ->
    %% leading high-order byte is zero: must stay 24 bytes, not shrink to 23
    LeadingZero = <<0, 1, (binary:copy(<<0>>, 22))/binary>>,
    24 = byte_size(LeadingZero),
    Bumped = utils:incr(LeadingZero),
    ?assertEqual(24, byte_size(Bumped)),
    ?assertEqual(<<0, 1, 0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,1>>, Bumped).

%% a plain low value increments correctly and keeps its width.
incr_basic_test() ->
    Nonce = <<0:184, 41>>,
    24 = byte_size(Nonce),
    ?assertEqual(<<0:184, 42>>, utils:incr(Nonce)).

%% all-0xFF wraps back to zero rather than growing to 25 bytes.
incr_wraps_at_max_test() ->
    MaxNonce = binary:copy(<<255>>, 24),
    Bumped = utils:incr(MaxNonce),
    ?assertEqual(24, byte_size(Bumped)),
    ?assertEqual(<<0:192>>, Bumped).

%% incrementing is width-agnostic (works for any size binary).
incr_arbitrary_width_test() ->
    ?assertEqual(<<1>>, utils:incr(<<0>>)),
    ?assertEqual(<<0>>, utils:incr(<<255>>)),
    ?assertEqual(<<1, 0>>, utils:incr(<<0, 255>>)).

check_id_test_() ->
    Key  = crypto:strong_rand_bytes(32),
    Good = iolist_to_binary(["@", base64:encode(Key), ".ed25519"]),
    Short = iolist_to_binary(["@", base64:encode(binary:part(Key, 0, 31)),
                              ".ed25519"]),
    [?_assertEqual(ok,  check_id(Good)),
     ?_assertEqual(bad, check_id(<<Good/binary, "junk">>)),
     ?_assertEqual(bad, check_id(Short)),
     ?_assertEqual(bad, check_id(binary:replace(Good, ~"=", ~""))),
     ?_assertEqual(bad, check_id(binary:replace(Good, ~".ed25519", ~".sha256"))),
     ?_assertEqual(bad, check_id(<<"%", (binary:part(Good, 1, byte_size(Good) - 1))/binary>>)),
     ?_assertEqual(bad, check_id(~"@.ed25519")),
     ?_assertEqual(bad, check_id(null))].

-endif.
