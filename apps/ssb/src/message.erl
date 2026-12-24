%% SPDX-License-Identifier: GPL-2.0-only
%%
%% Copyright (C) 2023 Charles Moid
-module(message).
-include_lib("ssb/include/ssb.hrl").

-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").
-endif.

%% API
-export([decode/2,
         decode_value/2,
         from_value/2,
         encode/1,
         encode_value/1,
         encode_value_decrypted/2,
         encode_decrypted/2,
         ssb_encoder/3,
         is_null_ref/1,
         new_msg/4,
         value_length/1]).


%% Every spelling of "no reference" that reaches us: `null` from JSON,
%% `nil` from the decoder's use_nil mode, `undefined` from an unset record
%% field.  A genesis message's `previous` is the usual subject.
%%
%% It lives here, beside the decoding that produces those spellings, rather
%% than in any one of its callers — ssb_feed compares refs with it, and
%% feed_floor asks it of an archive genesis before taking a floor.  Two
%% copies of the list would drift the moment a fourth spelling appears.
is_null_ref(null)      -> true;
is_null_ref(nil)       -> true;
is_null_ref(undefined) -> true;
is_null_ref(_)         -> false.

new_msg(Previous, Sequence, Content, {PubKey, PrivKey}) ->
    Timestamp = current_time(),
    Hash = ~"sha256",
    NewMsg = #message{previous = Previous,
                      author = PubKey,
                      sequence = Sequence,
                      timestamp = Timestamp,
                      hash = Hash,
                      content = Content,
                      received = Timestamp},
    EncNewMsg = ssb_encoder({canonical_sign_props(NewMsg)},
                            fun ssb_encoder/3,
                            [pretty, use_nil]),
    Sig = ssb_crypto:sign_detached(EncNewMsg,
                              base64:decode(PrivKey)),
    EncSig = ?l2b(utils:base_64(Sig) ++ ".sig.ed25519"),
    %% Now add the sig to original msg
    add_sig(NewMsg, EncSig).

encode(#message{id = Key, received = Received, swapped = Swapped} = Msg) ->
    MsgProps = msg_to_proplist(Msg),
    EncMsg = build_props(MsgProps, Swapped),

    iolist_to_binary(ssb_encoder({[{~"key", Key},
                                   {~"value", {EncMsg}},
                                   {~"timestamp", Received}]}, fun ssb_encoder/3, [use_nil])).

%% Just the signed message value ({previous, author, sequence, content,
%% signature, ...}), without the {key, value, timestamp} envelope — the
%% shape ssb-db `get` returns.
encode_value(#message{swapped = Swapped} = Msg) ->
    EncMsg = build_props(msg_to_proplist(Msg), Swapped),
    iolist_to_binary(ssb_encoder({EncMsg}, fun ssb_encoder/3, [use_nil])).

%% Like encode_value/1 for a decrypted private message: the boxed content
%% string is replaced by the given decrypted content object (EJSON) and a
%% `private: true` marker is added, matching ssb-db get({private:true}).
encode_value_decrypted(#message{} = Msg, ContentObj) ->
    iolist_to_binary(ssb_encoder({value_decrypted(Msg, ContentObj)},
                                 fun ssb_encoder/3, [use_nil])).

%% Like encode/1 (the {key, value, timestamp} envelope) but with the
%% boxed content replaced by the decrypted object and a private marker —
%% the shape a feed rollup returns for a private message.
encode_decrypted(#message{id = Key, received = Received} = Msg, ContentObj) ->
    iolist_to_binary(
      ssb_encoder({[{~"key", Key},
                    {~"value", {value_decrypted(Msg, ContentObj)}},
                    {~"timestamp", Received}]}, fun ssb_encoder/3, [use_nil])).

value_decrypted(#message{swapped = Swapped} = Msg, ContentObj) ->
    Base = build_props(msg_to_proplist(Msg), Swapped),
    lists:keyreplace(~"content", 1, Base, {~"content", ContentObj})
        ++ [{~"private", true}].

%% Decode a value-only JSON binary (as sent by EBT / createHistoryStream keys:false).
%% The message ID is computed by hashing the canonical (pretty) JSON, matching
%% the same form used when the message was originally signed and stored.
decode_value(ValueJson, CheckValid) ->
    {ValueProps} = utils:nat_decode(ValueJson),
    from_value(ValueProps, CheckValid).

%% decode_value/2 for a value that is already decoded — the `value` of a
%% {"key","value","timestamp"} record from outside our store (an import
%% bundle).  The id is DERIVED here, never taken from the record's `key`:
%% decode/2 trusts the stored envelope because we wrote it, and an
%% imported one has earned no such trust.
from_value(ValueProps, CheckValid) ->
    IsSwapped = is_swapped(ValueProps),
    %% SSB ids are the SHA256 of the pretty-printed canonical form (JS
    %% JSON.stringify(v, null, 2)), not of the compact JSON EBT peers
    %% send.  Checking the signature encodes the same form without the
    %% signature, and the id's form is made from that (see verify/2), so
    %% a received message is encoded once, not twice.
    {IsValid, CanonJson} =
        case verify(CheckValid, ValueProps) of
            {V, undefined} ->
                {V, iolist_to_binary(ssb_encoder({ValueProps}, fun ssb_encoder/3,
                                                 [pretty, use_nil]))};
            {_, _} = Both ->
                Both
        end,
    Id        = compute_id(CanonJson),
    #message{id        = Id,
             previous  = ?pgv(~"previous",  ValueProps),
             author    = ?pgv(~"author",    ValueProps),
             sequence  = ?pgv(~"sequence",  ValueProps),
             timestamp = ?pgv(~"timestamp", ValueProps),
             hash      = ?pgv(~"hash",      ValueProps),
             content   = ?pgv(~"content",   ValueProps),
             signature = ?pgv(~"signature", ValueProps),
             %% Arriving now, so now IS the arrival time.  This used to be
             %% integer_to_binary/1 — see received_num/2.
             received  = current_time(),
             validated = IsValid,
             swapped   = IsSwapped}.

decode(Msg, CheckValid) ->
    {DecDataProps} = utils:nat_decode(Msg),
    Key = ?pgv(~"key", DecDataProps),
    {ValueProps} = ?pgv(~"value", DecDataProps),
    IsSwapped = is_swapped(ValueProps),
    IsValid = validate(CheckValid, ValueProps),
    #message{id = Key,
             previous = ?pgv(~"previous", ValueProps),
             author = ?pgv(~"author", ValueProps),
             sequence = ?pgv(~"sequence", ValueProps),
             timestamp = ?pgv(~"timestamp", ValueProps),
             hash = ?pgv(~"hash", ValueProps),
             content = ?pgv(~"content", ValueProps),
             signature = ?pgv(~"signature", ValueProps),
             received = received_num(?pgv(~"timestamp", DecDataProps),
                                     ?pgv(~"timestamp", ValueProps)),
             validated = IsValid,
             swapped = IsSwapped}.

%% #message.received has ONE shape: a NUMBER of milliseconds.
%%
%% It did not used to.  Three paths wrote three types — new_msg/4 an
%% integer, decode_value/2 a BINARY (integer_to_binary/1), and decode/2
%% whatever the stored envelope held, which across this store is an
%% integer, a float or nothing at all.  Erlang does not coerce, but
%% neither does it complain: comparison is total across types, so a mixed
%% set sorts by term order — every number, then atoms, then binaries —
%% rather than by time, and silently, since `<` on a binary and an
%% integer is simply true.  Sorting a thread by arrival was therefore
%% sorting by type.
%%
%% A NUMBER, not an integer, and the difference matters.  The floats are
%% not sloppiness: flume wrote a fractional part to order messages that
%% arrived within the same millisecond, so 1525368113120.001 precedes
%% .003 precedes .005.  180 of the 245 messages in testdata/ carry one.
%% Truncating to whole milliseconds would throw that ordering away and
%% collapse those into ties — losing exactly the information this field
%% exists to provide.  Integers and floats compare correctly against each
%% other in Erlang, so both are left as they are and only the shapes that
%% cannot be compared are converted.
%%
%% Leaving numbers untouched also keeps encode(decode(X)) == X byte-exact
%% for every message in testdata/, which roundtrip_test/0 asserts.
%%
%% Normalising here rather than at each read site is safe precisely
%% because `received` is NOT signed (see canonical_sign_props/1): it is
%% envelope metadata, so rewriting it cannot disturb a message id or a
%% signature.  The asserted `timestamp` inside `value` IS signed and must
%% keep whatever shape it was signed with.
%%
%% Doing it in decode/2 also repairs the messages already on disk, which
%% an ingest-only fix would leave broken — their stored bytes keep the
%% odd shape, but no caller ever sees it.
received_num(Received, AssertedFallback) ->
    case to_num(Received) of
        undefined ->
            %% No arrival time recorded.  "When the author says they wrote
            %% it" approximates it far better than 0, which would sort
            %% every such message to the front of the thread.  This is the
            %% same fallback get-timestamp.js makes client-side.
            case to_num(AssertedFallback) of
                undefined -> 0;
                Num       -> Num
            end;
        Num ->
            Num
    end.

to_num(N) when is_number(N) -> N;
to_num(B) when is_binary(B) ->
    try binary_to_integer(B)
    catch _:_ ->
            try binary_to_float(B)
            catch _:_ -> undefined
            end
    end;
to_num(_) -> undefined.

%% A value with fewer than two keys is not swapped (it is not a valid
%% message either; validate/2 says so).  lists:nth/2 used to raise on it.
is_swapped([_, {Key, _Value} | _]) -> Key == ~"sequence";
is_swapped(_)                      -> false.

build_props(Props, Swapped) ->
    [{~"previous", ?pgv(~"previous", Props)}] ++
        check_swapped(Props, Swapped) ++
        [{~"timestamp", ?pgv(~"timestamp", Props)},
         {~"hash", ?pgv(~"hash", Props)},
         {~"content", ?pgv(~"content", Props)},
         {~"signature", ?pgv(~"signature", Props)}].

check_swapped(Props, Swapped) ->
    Seq = {~"sequence", ?pgv(~"sequence", Props)},
    Auth = {~"author", ?pgv(~"author", Props)},
    if Swapped ->
            [Seq, Auth];
       true ->
            [Auth, Seq]
    end.

%% `not_checked` rather than `false` when validation was not requested.
%%
%% These are completely different facts — "this signature is wrong" and
%% "nobody looked" — and collapsing them into `false` is why the
%% validated field sat unread for so long: no consumer could act on it
%% without also rejecting every message it had decoded cheaply.
validate(CheckValid, MsgProps) ->
    element(1, verify(CheckValid, MsgProps)).

%% validate/2, plus the canonical form with the signature (what the id is
%% hashed over) when the check got far enough to build it, else
%% `undefined`.
verify(false, _MsgProps) ->
    {not_checked, undefined};
verify(true, MsgProps) ->
    try
        key_order(MsgProps) orelse throw(bad_key_order),

        %% Strict decoding of both: see msg_format:decode_sigil/4 for why
        %% a lenient one (it used to be strip_suffix + base64:decode) let
        %% a signature with junk appended verify under a second id.
        {ok, AuthorPk} = sigil(?pgv(~"author", MsgProps), ~"@", ~".ed25519",
                               32, bad_author),
        {ok, SigDec} = sigil(?pgv(~"signature", MsgProps), ~"", ~".sig.ed25519",
                             64, bad_signature_encoding),

        %% key_order/1 put the signature last: sign over the rest.
        Unsigned = iolist_to_binary(ssb_encoder({lists:droplast(MsgProps)},
                                                fun ssb_encoder/3,
                                                [pretty, use_nil])),
        Valid = ssb_crypto:sign_verify_detached(SigDec, Unsigned, AuthorPk),
        {Valid, with_signature(Unsigned, ?pgv(~"signature", MsgProps))}
    catch
        Class:Reason when Class =:= error; Class =:= throw ->
            ?LOG_INFO("Unable to validate due to: ~p ~n",
                  [Reason]),
            {false, undefined}
    end.

%% The pretty form of a value from the pretty form of the same value
%% without its last key, the signature.  Both are `{`, the pairs one per
%% line, then `\n}`; the signed form just has one more pair.  The pair is
%% encoded by ssb_encoder/3 itself, in a one-key object at the same depth,
%% so its bytes are exactly what encoding the whole value would give
%% (testdata_is_valid_and_well_formed_test/0 checks the ids).
with_signature(Unsigned, Sig) ->
    BodyLen = byte_size(Unsigned) - 2,
    <<Body:BodyLen/binary, "\n}">> = Unsigned,
    <<"{", SigPair/binary>> =
        iolist_to_binary(ssb_encoder({[{~"signature", Sig}]}, fun ssb_encoder/3,
                                     [pretty, use_nil])),
    <<Body/binary, ",", SigPair/binary>>.

sigil(Ref, Prefix, Suffix, Size, Why) ->
    case msg_format:decode_sigil(Ref, Prefix, Suffix, Size) of
        {ok, _} = Ok -> Ok;
        error        -> throw(Why)
    end.

%% A classic message has exactly these seven keys, in one of exactly two
%% orders (the second is legacy, and is what #message.swapped records).
%%
%% Checked with the signature rather than with the other format rules
%% because store/2 re-encodes a message in canonical order from the
%% #message{} fields: a value signed over any other order, or carrying an
%% extra key, would be stored as bytes its author never signed, under an
%% id no other peer computes.  It cannot be kept faithfully, so it is not
%% a signature erlbutt can vouch for.
key_order(Props) ->
    Keys = [K || {K, _} <- Props],
    Keys =:= [~"previous", ~"author", ~"sequence", ~"timestamp", ~"hash",
              ~"content", ~"signature"]
        orelse
    Keys =:= [~"previous", ~"sequence", ~"author", ~"timestamp", ~"hash",
              ~"content", ~"signature"].

add_sig(NewMsg, EncSig) ->
    CanonProps = canonical_sign_props(NewMsg) ++ [{~"signature", EncSig}],
    MsgId = compute_id(ssb_encoder({CanonProps}, fun ssb_encoder/3, [pretty, use_nil])),
    NewMsg#message{id = MsgId,
                   signature = EncSig}.

msg_to_proplist(Msg) ->
    Fields = record_info(fields, message),
    FieldsBinary = lists:map(fun(A) when is_atom(A) ->
                                     atom_to_binary(A, utf8) end,
                             Fields),
    MsgList = tuple_to_list(Msg),
    MsgTail = case MsgList of
                  [_|Tail] -> Tail;
                  [] -> []
              end,
    lists:zip(FieldsBinary, MsgTail).

%% Only the 6 fields that SSB signs over — no id, received, validated, swapped.
canonical_sign_props(#message{previous  = Prev,  author    = Auth,
                               sequence  = Seq,   timestamp = TS,
                               hash      = Hash,  content   = Content}) ->
    [{~"previous",  Prev},
     {~"author",    Auth},
     {~"sequence",  Seq},
     {~"timestamp", TS},
     {~"hash",      Hash},
     {~"content",   Content}].

%% The length the network's size limit is measured in: ssb-validate's
%% JSON.stringify(value, null, 2).length, in UTF-16 code units — which is
%% exactly the byte count of the latin1 form the id is hashed over.
value_length(#message{signature = Sig} = Msg) ->
    Props = canonical_sign_props(Msg) ++ [{~"signature", Sig}],
    byte_size(ssb_hash_bytes(ssb_encoder({Props}, fun ssb_encoder/3,
                                         [pretty, use_nil]))).

compute_id(CanonJson) ->
    ?l2b("%" ++
        utils:base_64(crypto:hash(sha256, ssb_hash_bytes(CanonJson)))
        ++
        ".sha256").

%% SSB message IDs are the SHA256 of the canonical JSON hashed the way
%% ssb-keys does it: Buffer.from(jsonString, 'binary'), i.e. every UTF-16
%% code unit reduced to its low byte (latin1) — NOT the UTF-8 encoding.
%% For ASCII the two are identical, so existing ids are unchanged; for
%% non-ASCII (e.g. the U+202F narrow no-break space macOS puts in
%% screenshot filenames) they differ, and we must match ssb-keys so that
%% cross-client references (votes, backlinks, replies) to a non-ASCII
%% message resolve to the same id.  Signing stays UTF-8 (ssb-keys signs
%% over Buffer.from(json) with no encoding); only the id hash is latin1.
%%
%% For pure ASCII the bytes are already the answer.  That is 94% of
%% messages (30,153 from the local store, Dec 24), and skips the round trip
%% through a codepoint list: 15 us a message down to 2.5.
ssb_hash_bytes(CanonJson) ->
    case is_ascii(CanonJson) of
        true  -> CanonJson;
        false -> << <<B>> || CP <- unicode:characters_to_list(CanonJson, utf8),
                             B  <- utf16_low_bytes(CP) >>
    end.

is_ascii(<<C, Rest/binary>>) when C < 16#80 -> is_ascii(Rest);
is_ascii(<<>>)                              -> true;
is_ascii(_)                                 -> false.

%% ssb-keys' 'binary' encoding of one codepoint: a BMP code unit contributes
%% its low byte; an astral codepoint becomes a UTF-16 surrogate pair, each
%% surrogate contributing its low byte.
utf16_low_bytes(CP) when CP =< 16#FFFF ->
    [CP band 16#FF];
utf16_low_bytes(CP) ->
    C  = CP - 16#10000,
    Hi = 16#D800 bor (C bsr 10),
    Lo = 16#DC00 bor (C band 16#3FF),
    [Hi band 16#FF, Lo band 16#FF].

current_time() ->
    erlang:system_time(millisecond).

%% A float as JavaScript's Number::toString writes it (ECMA-262 6.1.6.1.20),
%% which is what JSON.stringify uses.  Both pick the shortest digits that
%% round-trip, so only the layout differs.  With the digits D (K of them,
%% no leading or trailing zeros) and the value 0.D x 10^N:
%%
%%   K =< N =< 21   D then N-K zeros            1e20   -> 100000000000000000000
%%   0 <  N =< 21   D with a point after N      123.45
%%  -6 <  N =< 0    0. then -N zeros then D     1e-6   -> 0.000001
%%   otherwise      d[.ddd]e+X / e-X, X = N-1   1e21   -> 1e+21
%%
%% -0 is written 0.  NaN and infinities have no JSON form and never come
%% out of a decoder.
js_float(F) when F == 0 ->
    ~"0";
js_float(F) when F < 0 ->
    [$- | js_float(-F)];
js_float(F) ->
    {Digits, N} = js_digits(float_to_list(F, [short])),
    K = length(Digits),
    if
        K =< N, N =< 21 ->
            Digits ++ lists:duplicate(N - K, $0);
        0 < N, N =< 21 ->
            {I, Fr} = lists:split(N, Digits),
            I ++ [$. | Fr];
        -6 < N, N =< 0 ->
            "0." ++ lists:duplicate(-N, $0) ++ Digits;
        true ->
            Sign = if N - 1 >= 0 -> $+; true -> $- end,
            Mant = case Digits of
                       [D]       -> [D];
                       [D | Ds]  -> [D, $. | Ds]
                   end,
            Mant ++ [$e, Sign | integer_to_list(abs(N - 1))]
    end.

%% Shortest digits and decimal-point position from float_to_list/2's
%% [short] output, which is "I.F" or "I.FeX".
js_digits(S) ->
    {Mant, Exp} = case string:split(S, "e") of
                      [M, E] -> {M, list_to_integer(E)};
                      [M]    -> {M, 0}
                  end,
    {Int, Frac} = case string:split(Mant, ".") of
                      [I, Fr] -> {I, Fr};
                      [I]     -> {I, ""}
                  end,
    strip_zeros(Int ++ Frac, length(Int) + Exp).

strip_zeros([$0 | Ds], N) when Ds =/= [] -> strip_zeros(Ds, N - 1);
strip_zeros(Ds, N) ->
    {lists:reverse(drop_zeros(lists:reverse(Ds))), N}.

drop_zeros([$0 | Ds]) when Ds =/= [] -> drop_zeros(Ds);
drop_zeros(Ds) -> Ds.

ssb_encoder(Val, Encoder, Options) ->
    ssb_encoder1(Val, Encoder, Options, 0).

ssb_encoder1([], _Encoder, _Options, _Ind) ->
    [~"[]"];

ssb_encoder1([_|_] = V, Encoder, Options, Ind) when is_list(V) ->
    Pretty = lists:member(pretty, Options),
    Array = lists:map(fun(Elem) ->
                              if Pretty ->
                                      [~"\n", string:copies("  ", Ind + 1),
                                 ssb_encoder1(Elem, Encoder, Options, Ind + 1),
                                 ~","];
                                 true ->
                                      [ssb_encoder1(Elem, Encoder, Options, Ind + 1),
                                       ~","]
                              end
                      end, V),
    ArrayNoLast = lists:droplast(Array),
    FixElem = lists:droplast(lists:last(Array)),
    if Pretty ->
            [~"[", ArrayNoLast ++ [FixElem], ~"\n", string:copies("  ", Ind), ~"]"];
       true ->
            [~"[", ArrayNoLast ++ [FixElem], ~"]"]
    end;

ssb_encoder1({[]}, _Encoder, _Options, _Ind) ->
    [~"{}"];

    ssb_encoder1({KeyValList}, Encoder, Options, Ind) ->
        Pretty = lists:member(pretty, Options),
        case KeyValList of
            [] ->
                [~"{}"];
            _ ->
                Obj = lists:map(fun({_, _} = Val) -> ssb_encoder1(Val, Encoder, Options, Ind + 1) end,
                                KeyValList),
                LastElem = lists:last(Obj),
                ObjNoLast = lists:droplast(Obj),
                FixElem = lists:droplast(LastElem),
                if Pretty ->
                        [~"{", ObjNoLast ++ [FixElem], ~"\n", string:copies("  ", Ind), ~"}"];
                   true ->
                        [~"{", ObjNoLast ++ [FixElem], ~"}"]
                end
        end;

ssb_encoder1({Key, Val}, Encoder, Options, Ind) ->
    Pretty = lists:member(pretty, Options),
    if Pretty ->
            [~"\n", string:copies("  ", Ind), ssb_encoder1(Key, Encoder, Options, Ind), <<": ">>, ssb_encoder1(Val, Encoder, Options, Ind), <<",">>];
       true ->
            [ssb_encoder1(Key, Encoder, Options, Ind), ~":", ssb_encoder1(Val, Encoder, Options, Ind), <<",">>]
    end;

%% Strings are encoded here rather than by OTP's json module, which escapes
%% control characters with UPPERCASE hex (\u001A) where JavaScript's
%% JSON.stringify uses lowercase (\u001a).  Both are valid JSON and both
%% decode to the same string — but SSB signs and hashes the bytes of the
%% canonical encoding, so one byte of case difference makes a genuine
%% message fail its own signature check and hash to the wrong id.
%%
%% Exactly nine codepoints in the BMP differ: the control characters whose
%% escape contains a hex letter — U+000B, U+000E, U+000F, and U+001A
%% through U+001F.  Everything else agrees, non-ASCII is not escaped by
%% either, and astral characters pass through as UTF-8 on both sides.
ssb_encoder1(Bin, Encoder, _Options, _Ind) when is_binary(Bin) ->
    encode_string(Bin, Encoder);

%% Floats likewise: OTP's json writes Erlang's shortest form
%% (9.691449834862513e76, 1.0e21, 1.0e-6) where JSON.stringify writes
%% 9.691449834862513e+76, 1e+21, 0.000001.  A genuine 2017 post carrying
%% two such numbers failed its signature check on the pub for exactly
%% this reason, and stalled its feed.
ssb_encoder1(F, _Encoder, _Options, _Ind) when is_float(F) ->
    js_float(F);

ssb_encoder1(Other, Encoder, Options, _Ind) ->
    GoodAtom = is_atom(Other) andalso ((Other == null)
                                       orelse
                                       (Other == true)
                                       orelse
                                       (Other == false)),
    UseNil = lists:member(use_nil, Options) andalso (Other == nil),
    if UseNil ->
            json:encode_value(null, Encoder);
       true ->
            if is_atom(Other) andalso (not GoodAtom) ->
                    encode_string(atom_to_binary(Other), Encoder);
               true ->
                    json:encode_value(Other, Encoder)
            end
    end.

%% Invalid UTF-8 is handed back to json:encode_value so it raises exactly
%% the error it always did.  That symmetry is load-bearing: encode and
%% decode reject the same bytes, which is what makes a stored message that
%% cannot be re-encoded unreachable rather than silently corrupt.
encode_string(Bin, Encoder) ->
    case unicode:characters_to_binary(Bin, utf8, utf8) of
        Valid when is_binary(Valid) -> [$", escape(Valid, <<>>), $"];
        _NotUtf8                    -> json:encode_value(Bin, Encoder)
    end.

%% Byte-wise is correct here precisely because non-ASCII is never escaped:
%% every byte of a multi-byte UTF-8 sequence is >= 16#80 and falls to the
%% last clause untouched.
escape(<<>>, Acc) ->
    Acc;
escape(<<$", Rest/binary>>, Acc)  -> escape(Rest, <<Acc/binary, "\\\"">>);
escape(<<$\\, Rest/binary>>, Acc) -> escape(Rest, <<Acc/binary, "\\\\">>);
escape(<<8,  Rest/binary>>, Acc)  -> escape(Rest, <<Acc/binary, "\\b">>);
escape(<<9,  Rest/binary>>, Acc)  -> escape(Rest, <<Acc/binary, "\\t">>);
escape(<<10, Rest/binary>>, Acc)  -> escape(Rest, <<Acc/binary, "\\n">>);
escape(<<12, Rest/binary>>, Acc)  -> escape(Rest, <<Acc/binary, "\\f">>);
escape(<<13, Rest/binary>>, Acc)  -> escape(Rest, <<Acc/binary, "\\r">>);
escape(<<C,  Rest/binary>>, Acc) when C < 16#20 ->
    escape(Rest, <<Acc/binary, "\\u00", (hex(C bsr 4)), (hex(C band 15))>>);
escape(<<C,  Rest/binary>>, Acc) ->
    escape(Rest, <<Acc/binary, C>>).

hex(N) when N < 10 -> $0 + N;
hex(N)             -> $a + N - 10.


-ifdef(TEST).

%% Expected strings are JSON.stringify's (checked against node over 200k
%% random doubles when this was written).
js_float_test_() ->
    Enc = fun(F) -> iolist_to_binary(ssb_encoder(F, fun ssb_encoder/3, [])) end,
    [?_assertEqual(Js, Enc(F)) || {F, Js} <-
        [{9.691449834862513e76,    ~"9.691449834862513e+76"},
         {1.0e21,                  ~"1e+21"},
         {1.0e20,                  ~"100000000000000000000"},
         {1.2345678901234568e20,   ~"123456789012345680000"},
         {123.45,                  ~"123.45"},
         {1.5,                     ~"1.5"},
         {0.1,                     ~"0.1"},
         {1.0e-6,                  ~"0.000001"},
         {1.0e-7,                  ~"1e-7"},
         {-3.25e-9,                ~"-3.25e-9"},
         {5.0e-324,                ~"5e-324"},
         {1.7976931348623157e308,  ~"1.7976931348623157e+308"},
         {-0.0,                    ~"0"},
         {1525368113120.001,       ~"1525368113120.001"}]].

%% A genuine post (seq 1557 of @TXKFQehl…, May 2017) that the pub
%% rejected because its content holds two floats with exponents.
float_exponent_signature_test() ->
    Value = <<"{\"previous\":\"%gbem82xZNVHbOM2pyOlxymsAfstdMFfGSoawWQtObX8=.sha256\","
              "\"author\":\"@TXKFQehlyoSn8UJAIVP/k2BjFINC591MlBC2e2d24mA=.ed25519\","
              "\"sequence\":1557,\"timestamp\":1495245157893,\"hash\":\"sha256\","
              "\"content\":{\"type\":\"post\",\"transactionHash\":9.691449834862513e+76,"
              "\"address\":7.073631810716965e+46,\"event\":\"ActionAdded\","
              "\"text\":\"{\\\"actionID\\\":\\\"1\\\",\\\"amount\\\":\\\"0\\\","
              "\\\"description\\\":\\\"Bind Ethereum events to Secure Scuttlebutt posts\\\"}}\"},"
              "\"signature\":\"/Qvm9ozEfl0Thyvs+mnwhLDReZ8xeKXA3hSXOxm53SFkLEnnJ+IF0l7LSqc56Y3vl8FwarJ6k0PGmcU3U8FMAw==.sig.ed25519\"}">>,
    ?assertEqual(true, (decode_value(Value, true))#message.validated).

is_swapped_test() ->
    ?assert(is_swapped([{~"previous", null}, {~"sequence", 1}])),
    ?assertNot(is_swapped([{~"previous", null}, {~"author", ~"@a"}])),
    ?assertNot(is_swapped([{~"previous", null}])),
    ?assertNot(is_swapped([])).

roundtrip_test() ->
    {ok, Cwd} = file:get_cwd(),
    Ints = lists:seq(1,235),
    Fun = fun(N) ->
                  F = Cwd ++ "/testdata/" ++ io_lib:format("~5..0w",[N]) ++ ".full",
                  {ok, FilBin} = file:read_file(F),
                  encode(decode(FilBin, true)) == FilBin
          end,

    Results = lists:map(Fun, Ints),
    ?assert(lists:all(fun(B) when is_boolean(B) ->
                    B end, Results)).

ssb_test() ->
    O1 = {[{~"key1",~"val1"},{~"key2", [{[{~"skey1", ~"sval1"}]},{[{~"skey12", ~"sval2"}]}]}]},
    BO1 = iolist_to_binary(ssb_encoder(O1, fun ssb_encoder/3, [use_nil])),
    ?assert(O1 == utils:nat_decode(BO1)).

bad_msg_test() ->
    {ok, Cwd} = file:get_cwd(),
    F = Cwd ++ "/testdata/" ++ "bad.full",
    {ok, FilBin} = file:read_file(F),
    ?assert(FilBin == encode(decode(FilBin, true))).

%% Control characters escape with LOWERCASE hex, as JSON.stringify does.
%%
%% OTP's json module uppercases them, and for the nine codepoints whose
%% escape contains a hex letter that is a one-byte difference in the
%% canonical form SSB signs and hashes over.  Every other control
%% character escapes to digits only, or to a short form, and agrees.
control_char_escaping_test() ->
    Enc = fun(CP) ->
                  iolist_to_binary(
                    ssb_encoder(unicode:characters_to_binary([CP], utf8),
                                fun ssb_encoder/3, [use_nil]))
          end,
    %% the nine that used to differ
    [?assertEqual(Expect, Enc(CP))
     || {CP, Expect} <- [{16#0B, ~"\"\\u000b\""}, {16#0E, ~"\"\\u000e\""},
                         {16#0F, ~"\"\\u000f\""}, {16#1A, ~"\"\\u001a\""},
                         {16#1B, ~"\"\\u001b\""}, {16#1C, ~"\"\\u001c\""},
                         {16#1D, ~"\"\\u001d\""}, {16#1E, ~"\"\\u001e\""},
                         {16#1F, ~"\"\\u001f\""}]],
    %% short forms and the digit-only escapes are unchanged
    [?assertEqual(Expect, Enc(CP))
     || {CP, Expect} <- [{16#08, ~"\"\\b\""}, {16#09, ~"\"\\t\""},
                         {16#0A, ~"\"\\n\""}, {16#0C, ~"\"\\f\""},
                         {16#0D, ~"\"\\r\""}, {16#00, ~"\"\\u0000\""},
                         {16#01, ~"\"\\u0001\""}, {16#19, ~"\"\\u0019\""}]],
    %% quote and backslash, and non-ASCII left alone (never \u-escaped)
    ?assertEqual(~"\"\\\"\"", Enc($")),
    ?assertEqual(~"\"\\\\\"", Enc($\\)),
    ?assertEqual(~"\"\x{202F}\"", Enc(16#202F)),
    ?assertEqual(~"\"\x{1F600}\"", Enc(16#1F600)).

%% Three real messages from feed @2h32wN… that erlbutt rejected in
%% production: genuine messages whose `vote.expression` (278, 287) or post
%% text (320) contains U+001A.  erlbutt re-encoded it as \u001A, so the
%% signature it checked was one byte from the one the author signed, and
%% the id it computed was not the id every other client had.
%%
%% Rejection wedged the feed: 278 failed, the tail stopped at 277, and the
%% peer re-offered it every few seconds for as long as the node ran.  Both
%% halves are asserted here — a fix that verified the signature but still
%% hashed the wrong id would leave the message unreachable by its own name.
control_char_real_messages_test() ->
    {ok, Cwd} = file:get_cwd(),
    Cases = [{278, ~"%/nDGVqr3W8CpA8OMxjapL5I5N1HV5KO61QoQq5s3vUY=.sha256"},
             {287, ~"%EcCR+i/sjab0OK0+yGJWp6q1hxs7UpaujJ0ELbIQXBE=.sha256"},
             {320, ~"%nX5A/A6DuSRPRlx0Q5yjWnZ68YHnaH6p4lWqhW6m6CY=.sha256"}],
    [begin
         F = Cwd ++ "/testdata/ctrl_" ++ integer_to_list(Seq) ++ ".value",
         {ok, Json} = file:read_file(F),
         Msg = decode_value(Json, true),
         ?assertEqual(Seq, Msg#message.sequence),
         ?assertEqual(true, Msg#message.validated),
         ?assertEqual(Id, Msg#message.id)
     end || {Seq, Id} <- Cases].

%% A real post (feed @ASFlv8..., seq 11) authored in a JS client whose
%% screenshot-filename mention contains U+202F (NARROW NO-BREAK SPACE, the
%% char macOS puts before "PM").  ssb-keys hashes the message id as latin1,
%% so U+202F contributes only its low byte (0x2F); erlbutt formerly hashed
%% UTF-8 and computed the wrong id (%qlb9...), which broke the vote/backlink
%% that referenced this post from other clients.  The canonical id is the
%% latin1 hash: %EWthyy...
non_ascii_message_id_test() ->
    NNBSP = <<16#202F/utf8>>,
    Name  = <<"Screenshot 2026-07-12 at 4.39.17", NNBSP/binary, "PM.png">>,
    Blob  = <<"&T0i/vYmhT1PNlqQIhj9DRsRbBmzfU+Onp7RaWhC31vg=.sha256">>,
    Value = iolist_to_binary(
        ["{\"previous\":\"%7Y5SyM7lLMciLPjjarhxlmR2SXNpN2JLXuU8RbRZsAk=.sha256\",",
         "\"author\":\"@ASFlv8MHXcuHeRMruDnUPZwMkFTx+t1fYvoP7xWkXRo=.ed25519\",",
         "\"sequence\":11,\"timestamp\":1784020809354,\"hash\":\"sha256\",",
         "\"content\":{\"type\":\"post\",",
         "\"root\":\"%KKkY5A/UZxg1o+ANFVJLaK9jmYTci2H42pvlVYmGNv0=.sha256\",",
         "\"branch\":\"%eN//hfJI0HwX/3p4dgTXPyGSBOeJpcrG6NUcZUpF9lo=.sha256\",",
         "\"reply\":{",
         "\"%KKkY5A/UZxg1o+ANFVJLaK9jmYTci2H42pvlVYmGNv0=.sha256\":",
         "\"@ASFlv8MHXcuHeRMruDnUPZwMkFTx+t1fYvoP7xWkXRo=.ed25519\",",
         "\"%eN//hfJI0HwX/3p4dgTXPyGSBOeJpcrG6NUcZUpF9lo=.sha256\":",
         "\"@PerULA9DgxWbudMHzEv9RuUmasdGwTUcRJSVGZAKt+Q=.ed25519\"},",
         "\"channel\":null,\"recps\":null,",
         "\"text\":\"once we can do attachments :)\\n\\n![", Name, "](", Blob, ")\\n\",",
         "\"mentions\":[{\"link\":\"", Blob, "\",\"name\":\"", Name,
         "\",\"type\":\"image/png\",\"size\":438087}]},",
         "\"signature\":\"jkEQX5BlyEJsEOjb9mudFghtRfmrIqmayrgkLpImV7ov1YnRQcrkEARhLRSRwcG1Lmx1X",
         "+p1k7/cqY3T2CV2Cg==.sig.ed25519\"}"]),
    #message{id = Id} = decode_value(Value, false),
    ?assertEqual(<<"%EWthyyv7gnqzXKx0PFjwuEaui1StcwVoQpo9fR1T8ak=.sha256">>, Id).



%% #message.received must come out of decode/2 as integer milliseconds
%% whatever the stored envelope held, because it is a sort key and Erlang
%% compares across types without complaining.
received_num_normalises_every_shape_test() ->
    ?assertEqual(1787796169351, received_num(1787796169351, 1)),
    ?assertEqual(1787796169351, received_num(~"1787796169351", 1)),
    %% absent falls back to the asserted timestamp, not to 0
    ?assertEqual(4242, received_num(undefined, 4242)),
    ?assertEqual(4242, received_num(null, 4242)),
    ?assertEqual(4242, received_num(~"junk", 4242)),
    %% only when BOTH are unusable is it 0
    ?assertEqual(0, received_num(undefined, undefined)),
    %% and the fallback itself is coerced
    ?assertEqual(1787580763554, received_num(undefined, ~"1787580763554")).

%% flume put a fractional part on the arrival time to order messages that
%% landed in the same millisecond.  Truncating would tie them, so floats
%% pass through untouched and still compare against integers.
subsecond_ordering_is_preserved_test() ->
    ?assertEqual(1525368113120.001, received_num(1525368113120.001, 1)),
    ?assertEqual(1525368113120.005, received_num(~"1525368113120.005", 1)),
    ?assert(received_num(1525368113120.001, 1) < received_num(1525368113120.003, 1)),
    %% and a float still orders correctly against a whole-millisecond integer
    ?assert(received_num(1525368113120, 1) < received_num(1525368113120.001, 1)),
    ?assert(received_num(1525368113120.005, 1) < received_num(1525368113121, 1)).

%% Normalising received must not disturb the id or the signature: it is
%% envelope metadata, outside the six fields SSB signs over.
received_is_not_signed_test() ->
    Signed = canonical_sign_props(#message{previous = null, author = ~"@a",
                                           sequence = 1, timestamp = 99,
                                           hash = ~"sha256", content = {[]},
                                           received = 12345}),
    ?assertEqual([~"previous", ~"author", ~"sequence", ~"timestamp",
                  ~"hash", ~"content"],
                 [K || {K, _} <- Signed]),
    ?assertNot(lists:keymember(~"received", 1, Signed)).

%% Every real message in testdata/ — go-ssb's corpus, legacy orderings and
%% all — verifies and is well-formed.  The guard against the strict rules
%% above rejecting something genuine: a false rejection wedges a feed.
testdata_is_valid_and_well_formed_test() ->
    {ok, Cwd} = file:get_cwd(),
    [begin
         F = Cwd ++ "/testdata/" ++ io_lib:format("~5..0w", [N]) ++ ".full",
         {ok, Bin} = file:read_file(F),
         {Props} = utils:nat_decode(Bin),
         {Value} = ?pgv(~"value", Props),
         Msg = from_value(Value, true),
         ?assertEqual({N, true}, {N, Msg#message.validated}),
         ?assertEqual({N, ?pgv(~"key", Props)}, {N, Msg#message.id}),
         ?assertEqual({N, ok}, {N, msg_format:check(Msg)})
     end || N <- lists:seq(1, 235)].

%% The id's form made from the signed form is byte for byte the full
%% encoding, nested and non-ASCII content included, in both key orders.
with_signature_matches_full_encoding_test() ->
    Content = {[{~"type", ~"post"},
                {~"text", ~"caf\x{E9} \x{1F600} \"q\" \n tab\t"},
                {~"mentions", [{[{~"link", ~"@x"}, {~"name", null}]}, [], {[]}]}]},
    Sig = ~"c2ln.sig.ed25519",
    Enc = fun(P) -> iolist_to_binary(ssb_encoder({P}, fun ssb_encoder/3,
                                                 [pretty, use_nil])) end,
    [begin
         Unsigned = Enc(Order),
         ?assertEqual(Enc(Order ++ [{~"signature", Sig}]),
                      with_signature(Unsigned, Sig))
     end || Order <- [[{~"previous", null}, {~"author", ~"@a"}, {~"sequence", 1},
                       {~"timestamp", 1}, {~"hash", ~"sha256"}, {~"content", Content}],
                      [{~"previous", null}, {~"sequence", 1}, {~"author", ~"@a"},
                       {~"timestamp", 1.5}, {~"hash", ~"sha256"}, {~"content", Content}]]].

ascii_fast_path_test() ->
    ?assertEqual(~"plain", ssb_hash_bytes(~"plain")),
    %% U+00E9 is one code unit, low byte E9; U+1F600 a surrogate pair
    %% D83D DE00, low bytes 3D 00.
    ?assertEqual(<<"caf", 16#E9, 16#3D, 16#00>>,
                 ssb_hash_bytes(~"caf\x{E9}\x{1F600}")).

%% Value proplist signed as given, with a throwaway key.
signed_value(Mutate) ->
    #{public := Pub, secret := Priv} = ssb_crypto:sign_keypair(),
    Author = iolist_to_binary(["@", base64:encode(Pub), ".ed25519"]),
    Props = Mutate([{~"previous",  null},
                    {~"author",    Author},
                    {~"sequence",  1},
                    {~"timestamp", 1700000000000},
                    {~"hash",      ~"sha256"},
                    {~"content",   {[{~"type", ~"post"}, {~"text", ~"hi"}]}}]),
    Enc = iolist_to_binary(ssb_encoder({Props}, fun ssb_encoder/3, [pretty, use_nil])),
    {Props, ssb_crypto:sign_detached(Enc, Priv)}.

with_sig(Props, SigText) ->
    Props ++ [{~"signature", SigText}].

sig_text(Sig) ->
    iolist_to_binary([base64:encode(Sig), ".sig.ed25519"]).

valid(Value) ->
    (from_value(Value, true))#message.validated.

same(Props) -> Props.

signature_encoding_test_() ->
    {Props, Sig} = signed_value(fun same/1),
    Text = sig_text(Sig),
    %% flip the lowest bit of the last base64 digit before the "==": those
    %% four bits are padding, so the decoded bytes are unchanged
    [Body, _] = binary:split(Text, ~"=="),
    Last = binary:last(Body),
    Alphabet = ~"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/",
    {Idx, 1} = binary:match(Alphabet, <<Last>>),
    NonCanon = <<(binary:part(Body, 0, byte_size(Body) - 1))/binary,
                 (binary:at(Alphabet, Idx bor 1)), "==.sig.ed25519">>,
    [?_assertEqual(true, valid(with_sig(Props, Text))),
     %% libsodium verifies the first 64 bytes and ignores the rest, so
     %% this used to pass — under a different message id
     ?_assert(ssb_crypto:sign_verify_detached(
                <<Sig/binary, (crypto:strong_rand_bytes(24))/binary>>,
                ssb_encoder({Props}, fun ssb_encoder/3, [pretty, use_nil]),
                element(2, msg_format:decode_sigil(?pgv(~"author", Props),
                                                   ~"@", ~".ed25519", 32)))),
     ?_assertEqual(false, valid(with_sig(Props, sig_text(
                                  <<Sig/binary, (crypto:strong_rand_bytes(24))/binary>>)))),
     ?_assertEqual(false, valid(with_sig(Props, sig_text(binary:part(Sig, 0, 63))))),
     ?_assertNotEqual(Text, NonCanon),
     ?_assertEqual(false, valid(with_sig(Props, NonCanon))),
     ?_assertEqual(false, valid(with_sig(Props, base64:encode(Sig)))),
     ?_assertEqual(false, valid(with_sig(Props, <<(base64:encode(Sig))/binary, ".sig.ed25519x">>))),
     ?_assertEqual(false, valid(with_sig(Props, null))),
     ?_assertEqual(false, valid(Props))].

author_encoding_test_() ->
    Swap = fun(F) -> fun(Ps) -> lists:keyreplace(~"author", 1, Ps,
                                                 {~"author", F(?pgv(~"author", Ps))})
                     end end,
    Case = fun(Mutate) -> {P, S} = signed_value(Mutate), valid(with_sig(P, sig_text(S))) end,
    [?_assertEqual(true,  Case(Swap(fun(A) -> A end))),
     %% signed over the mutated author, so only the decoding can object
     ?_assertEqual(false, Case(Swap(fun(A) -> utils:strip_suffix(A, ~".ed25519") end))),
     ?_assertEqual(false, Case(Swap(fun(A) -> <<A/binary, "x">> end))),
     ?_assertEqual(false, Case(Swap(fun(<<"@", A/binary>>) -> A end))),
     ?_assertEqual(false, Case(Swap(fun(_) -> 42 end))),
     ?_assertEqual(false, Case(Swap(fun(_) ->
                                       iolist_to_binary(["@", base64:encode(
                                                                crypto:strong_rand_bytes(31)),
                                                         ".ed25519"])
                                    end)))].

key_order_test_() ->
    Case = fun(Mutate) -> {P, S} = signed_value(Mutate), valid(with_sig(P, sig_text(S))) end,
    Move = fun(K, Pos) -> fun(Ps) ->
                                  {value, KV, Rest} = lists:keytake(K, 1, Ps),
                                  {A, B} = lists:split(Pos, Rest),
                                  A ++ [KV] ++ B
                          end end,
    [%% the legacy order, sequence before author, is allowed
     ?_assertEqual(true,  Case(Move(~"sequence", 1))),
     ?_assertEqual(false, Case(Move(~"timestamp", 0))),
     ?_assertEqual(false, Case(Move(~"content", 4))),
     ?_assertEqual(false, Case(fun(Ps) -> lists:keydelete(~"hash", 1, Ps) end)),
     ?_assertEqual(false, Case(fun(Ps) -> Ps ++ [{~"extra", 1}] end)),
     %% a tampered value no longer matches its signature
     ?_assertEqual(false, begin
                              {P, S} = signed_value(fun same/1),
                              valid(with_sig(lists:keyreplace(~"timestamp", 1, P,
                                                              {~"timestamp", 1}),
                                             sig_text(S)))
                          end)].

-endif.
