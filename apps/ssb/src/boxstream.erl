%% SPDX-License-Identifier: GPL-2.0-only
%%
%% Copyright (C) 2023 Charles Moid
-module(boxstream).

-include_lib("ssb/include/ssb.hrl").

-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").
-endif.

-compile({no_auto_import,[size/1]}).
-import(utils, [combine/2,
                incr/1,
                size/1]).

-export([box/3,
         unbox/3]).

%% SSB box-stream packets carry at most 4096 bytes of body, and the 2-byte
%% length field below cannot even represent 65536. Split larger payloads into
%% successive boxes (threading the nonce) so callers may hand us a frame of any
%% size — notably blob chunks, which previously overflowed the length field to 0
%% and desynced the peer's stream.
-define(MAX_BOX_BODY, 4096).

box(?BOX_END, Nonce, SecretBoxKey) ->
    EndMsgBox = ssb_crypto:secretbox(?BOX_END,
                                Nonce,
                                SecretBoxKey),
    {EndMsgBox, incr(Nonce)};

box(Data, Nonce, SecretBoxKey) when byte_size(Data) > ?MAX_BOX_BODY ->
    <<Chunk:?MAX_BOX_BODY/binary, Rest/binary>> = Data,
    {Box1, Nonce1} = box(Chunk, Nonce,  SecretBoxKey),
    {Box2, Nonce2} = box(Rest,  Nonce1, SecretBoxKey),
    {combine(Box1, Box2), Nonce2};

box(Data, Nonce, SecretBoxKey) ->

    DataSizBin = size(Data),

    EndMsgBox = ssb_crypto:secretbox(Data,
                                incr(Nonce),
                                SecretBoxKey),

    <<BodyAuthTag:16/binary,Body/binary>> = EndMsgBox,

    Header = <<DataSizBin:2/big-integer-unit:8,
               BodyAuthTag:16/binary>>,

    EncHeader =
        ssb_crypto:secretbox(Header,Nonce,SecretBoxKey),

    {combine(EncHeader, Body),
     incr(incr(Nonce))}.

%% return complete, partial or error; no need for returning done.
%% Complete with ?BOX_END indicates done.
%%
%% {error, Why, Nonce, DataProc} means the stream cannot go on: a header
%% or body that fails authentication (tampered with, or not from the
%% peer), or a header that is not one.  The caller must close the
%% connection.  A failed body used to come back as the plaintext
%% <<"bad">> (shs:open_box/3's failure value), which went on into the
%% RPC parser as if the peer had sent it.
unbox(_SecretBoxKey, Nonce, DataProc) when byte_size(DataProc) < 34 ->
    {partial, <<>>, Nonce, DataProc};

unbox(SecretBoxKey, Nonce, DataProc) ->

    <<Header:34/binary,RestData/binary>> = DataProc,

    case ssb_crypto:secretbox_open(Header, Nonce, SecretBoxKey) of
        {ok, ?BOX_END} ->
            {complete, ?BOX_END, Nonce, <<>>};
        {ok, <<LenInt:16/big-unsigned-integer, Rest:16/binary>>} ->
            %% A length of 0 is an empty body, and complete: it used to
            %% count as "not enough bytes yet", for ever, so the
            %% connection stopped reading while its buffer grew.
            case LenInt =< size(RestData) of
                true ->
                    <<Body:LenInt/binary, RemBytes/binary>> = RestData,
                    case ssb_crypto:secretbox_open(<<Rest:16/binary, Body/binary>>,
                                                   incr(Nonce),
                                                   SecretBoxKey) of
                        {ok, Msg} ->
                            {complete, Msg, incr(incr(Nonce)), RemBytes};
                        {error, _} ->
                            {error, bad_body, Nonce, DataProc}
                    end;
                false ->
                    {partial, <<>>, Nonce, DataProc}
            end;
        {ok, _} ->
            {error, bad_header, Nonce, DataProc};
        {error, _} ->
            {error, bad_header, Nonce, DataProc}
    end.

-ifdef(TEST).

test_key()   -> crypto:strong_rand_bytes(32).
test_nonce() -> crypto:strong_rand_bytes(24).

%% box then unbox returns the original data, and both advance the nonce by 2.
box_unbox_roundtrip_test() ->
    Key   = test_key(),
    Nonce = test_nonce(),
    Data  = ~"hello boxstream",
    {Boxed, NewNonce} = box(Data, Nonce, Key),
    {complete, Data, NewNonce, <<>>} = unbox(Key, Nonce, Boxed).

%% boxing BOX_END produces a 34-byte frame; unboxing it signals end-of-stream.
box_end_test() ->
    Key   = test_key(),
    Nonce = test_nonce(),
    {Boxed, _} = box(?BOX_END, Nonce, Key),
    ?assert(byte_size(Boxed) =:= 34),
    {complete, ?BOX_END, Nonce, <<>>} = unbox(Key, Nonce, Boxed).

%% fewer than 34 bytes is always partial — not enough to decode the header.
partial_too_short_test() ->
    Key   = test_key(),
    Nonce = test_nonce(),
    Short = <<1, 2, 3>>,
    {partial, <<>>, Nonce, Short} = unbox(Key, Nonce, Short).

%% exactly the 34-byte header with no body bytes is also partial.
partial_header_only_test() ->
    Key   = test_key(),
    Nonce = test_nonce(),
    Data  = ~"some payload",
    {Boxed, _} = box(Data, Nonce, Key),
    <<Header:34/binary, _Body/binary>> = Boxed,
    {partial, <<>>, Nonce, Header} = unbox(Key, Nonce, Header).

%% An empty body is a complete box (34 bytes, header only), not partial
%% for ever; whatever follows it is left for the next unbox.
empty_body_is_complete_test() ->
    Key   = test_key(),
    Nonce = test_nonce(),
    {Empty, N1} = box(<<>>, Nonce, Key),
    ?assertEqual(34, byte_size(Empty)),
    {Next, N2} = box(~"after", N1, Key),
    ?assertEqual({complete, <<>>, N1, Next}, unbox(Key, Nonce, <<Empty/binary, Next/binary>>)),
    ?assertEqual({complete, ~"after", N2, <<>>}, unbox(Key, N1, Next)).

%% A body that fails authentication ends the stream with an error; it
%% used to come back as the plaintext <<"bad">>.
tampered_body_is_an_error_test() ->
    Key   = test_key(),
    Nonce = test_nonce(),
    {Boxed, _} = box(~"hello boxstream", Nonce, Key),
    <<Header:34/binary, B0, Body/binary>> = Boxed,
    Tampered = <<Header/binary, (B0 bxor 1), Body/binary>>,
    ?assertEqual({error, bad_body, Nonce, Tampered}, unbox(Key, Nonce, Tampered)).

%% So does a header boxed with another key (or tampered with).
wrong_key_header_is_an_error_test() ->
    Nonce = test_nonce(),
    {Boxed, _} = box(~"hello boxstream", Nonce, test_key()),
    ?assertMatch({error, bad_header, Nonce, _}, unbox(test_key(), Nonce, Boxed)).

%% two frames concatenated: unbox the first, then unbox the remainder.
multi_chunk_test() ->
    Key    = test_key(),
    Nonce  = test_nonce(),
    Data1  = ~"first chunk",
    Data2  = ~"second chunk",
    {Boxed1, Nonce1} = box(Data1, Nonce,  Key),
    {Boxed2, Nonce2} = box(Data2, Nonce1, Key),
    Combined = <<Boxed1/binary, Boxed2/binary>>,
    {complete, Data1, Nonce1, Rem}  = unbox(Key, Nonce,  Combined),
    {complete, Data2, Nonce2, <<>>} = unbox(Key, Nonce1, Rem).

%% A payload larger than 4096 bytes is split into successive <=4096-byte
%% boxes; unboxing them in turn reassembles the original and the nonce
%% advances by 2 per box.  Guards against the 2-byte length-field overflow
%% that silently truncated large blob chunks to length 0.
large_payload_chunking_test() ->
    Key    = test_key(),
    Nonce  = test_nonce(),
    Data   = crypto:strong_rand_bytes(10000),       %% 4096 + 4096 + 1808
    {Boxed, EndNonce} = box(Data, Nonce, Key),
    ?assert(EndNonce =:= incr(incr(incr(incr(incr(incr(Nonce))))))),  %% 3 boxes
    Reassembled = unbox_all(Key, Nonce, Boxed, <<>>),
    ?assert(Reassembled =:= Data).

unbox_all(_Key, _Nonce, <<>>, Acc) -> Acc;
unbox_all(Key, Nonce, Boxed, Acc) ->
    {complete, Chunk, NextNonce, Rem} = unbox(Key, Nonce, Boxed),
    unbox_all(Key, NextNonce, Rem, <<Acc/binary, Chunk/binary>>).

%% nonce advances by 2 for regular data, by 1 for BOX_END.
nonce_advance_test() ->
    Key   = test_key(),
    Nonce = test_nonce(),
    {_, AfterData}   = box(~"x", Nonce, Key),
    {_, AfterBoxEnd} = box(?BOX_END, Nonce, Key),
    ?assert(AfterData    =:= incr(incr(Nonce))),
    ?assert(AfterBoxEnd  =:= incr(Nonce)).

-endif.
