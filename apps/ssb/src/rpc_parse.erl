%% SPDX-License-Identifier: GPL-2.0-only
%%
%% Copyright (C) 2023 Charles Moid
-module(rpc_parse).

-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").
-import(rpc_processor, [create_flags/3,
                        create_header/3]).

-endif.



-include_lib("ssb/include/ssb.hrl").

%% API
-export([parse/1, max_body/0]).

%% The largest RPC body we will buffer.  The size in a frame's header is
%% the peer's claim, up to 4 GB, and a partial frame is kept until that
%% many bytes arrive; without a limit one connection can hold any amount
%% of memory.  Real frames are far smaller: a message is at most 8192
%% bytes, blobs travel in 64 KB chunks, and JS peers stream them the
%% same way.  8 MB leaves room for a whole 5 MB blob in one frame, the
%% most an implementation that sends blobs unchunked could need, and for
%% large one-shot JSON replies.
-define(MAX_RPC_BODY, 8 * 1024 * 1024).

%%%===================================================================
%%% API
%%%===================================================================
parse(Msg) when byte_size(Msg) < 9 ->
    {partial, nil, Msg};

parse(Msg) ->
    <<Header:9/binary,
      Rest/binary>> = Msg,
    IsEnd = Header == ?RPC_END,
    case IsEnd of
        true ->
            {complete, ?RPC_END, Rest};
        false ->
            parseRest(Header, Rest, Msg)
    end.

%% private funs

max_body() -> ?MAX_RPC_BODY.

%% Checked as soon as the header is here, before waiting for any body.
parseRest(Header, Rest, OrigData) ->
    case body_size(Header) of
        BodySize when BodySize > ?MAX_RPC_BODY ->
            {error, {frame_too_large, BodySize}};
        BodySize ->
            extract_body(BodySize, Header, Rest, OrigData)
    end.

extract_body(BodySize, Header, Rest, _OrigData) when BodySize =< byte_size(Rest) ->
    <<Body:BodySize/binary,
      RestRest/binary>> = Rest,
    {complete, {Header, Body}, RestRest};

extract_body(_BodySize, _Header, _Rest, OrigData) ->
    {partial, nil, OrigData}.

body_size(Header) ->
    <<_Flags:1/binary,
      BodySize:4/big-unsigned-integer-unit:8,
      _ReqNo:4/big-signed-integer-unit:8>> = Header,
    BodySize.

-ifdef(TEST).
simple_test() ->
    Flags = create_flags(1,0,2),
    Header = create_header(Flags, 0, 1),
    ?assert(parse(utils:combine(Header, <<>>)) ==
                {complete,{<<10,0,0,0,0,0,0,0,1>>,<<>>},<<>>}).

no_body_test() ->
    Flags = create_flags(1,0,2),
    Header = create_header(Flags, 6, 1),
    ?assert(parse(utils:combine(Header, ~"true")) ==
                {partial,nil,utils:combine(Header, ~"true")}).

no_header_test() ->
    Header = <<10,0,0,0,0,0,0,0>>,
    ?assert(parse(Header) ==
                {partial,nil,Header}).

full_test() ->
    Flags = create_flags(1,0,2),
    Header = create_header(Flags, 4, 1),
    ?assert(parse(utils:combine(Header, ~"true")) ==
                {complete,{<<10,0,0,0,4,0,0,0,1>>,~"true"},<<>>}).

not_enough_test() ->
    Flags = create_flags(1,0,2),
    Header = create_header(Flags, 12, 1),
    ?assert(parse(utils:combine(Header, ~"trueorfalse")) ==
                {partial,nil,utils:combine(Header, ~"trueorfalse")}).

%% An announced body over the limit is refused from the header alone,
%% without waiting for (or buffering) any of it.
frame_too_large_test() ->
    Flags = create_flags(1,0,2),
    Max = max_body(),
    ?assertMatch({partial, nil, _},
                 parse(create_header(Flags, Max, 1))),
    ?assertEqual({error, {frame_too_large, Max + 1}},
                 parse(create_header(Flags, Max + 1, 1))),
    ?assertEqual({error, {frame_too_large, 16#FFFFFFFF}},
                 parse(create_header(Flags, 16#FFFFFFFF, 1))).

over_test() ->
    Flags = create_flags(1,0,2),
    Header = create_header(Flags, 4, 1),
    ?assert(parse(utils:combine(Header, ~"trueorfalse")) ==
                {complete,{<<10,0,0,0,4,0,0,0,1>>,~"true"},~"orfalse"}).

-endif.
