%%% Keep the exact bytes of a message that failed its signature check.
%%%
%%% A rejected message is never stored, so once it is gone there is no way
%%% to tell a forgery from a genuine message that erlbutt's canonical
%%% re-encoding gets wrong — and the second is the failure
%%% require_valid_sigs exists to catch, since it stalls a real feed for
%%% good.  The ssb_feed log line says WHICH message; this keeps WHAT the
%%% peer sent, so it can be run back through message:verify/2 offline.
%%%
%%% Files are <data dir>/rejected/<feed>-<seq>.json, the value JSON as it
%%% arrived (the bytes EBT delivered, before any decoding).  The feed id
%%% is made filesystem-safe by base64url-ing it.  One file per message:
%%% peers resend a rejected message on every round, and the first copy is
%%% as good as any.  At most ?MAX_FILES, so a peer replaying junk cannot
%%% fill the disk; delete them once looked at.
-module(rejected_msgs).

-include_lib("kernel/include/logger.hrl").
-include_lib("ssb/include/ssb.hrl").

-export([keep/2, keep/3, dir/0]).

-define(MAX_FILES, 100).

%% A string, not a binary: config's repo_loc is a binary, and
%% filelib:wildcard/1 has no clause for one.
dir() ->
    filename:join(unicode:characters_to_list(config:ssb_repo_loc()),
                  "rejected").

%% Never raises: this runs on the ingest path, for a message we have
%% already decided to drop, and a failure here must not change that.
keep(Msg, Body) ->
    try keep(dir(), Msg, Body)
    catch Class:Reason ->
        ?LOG_WARNING("could not keep a rejected message: ~p:~p~n",
                     [Class, Reason]),
        skipped
    end.

keep(Dir0, #message{author = Author, sequence = Seq}, Body)
  when is_binary(Author), is_integer(Seq) ->
    Dir = unicode:characters_to_list(Dir0),
    File = filename:join(Dir, file_name(Author, Seq)),
    case filelib:is_regular(File) of
        true ->
            exists;
        false ->
            case length(filelib:wildcard(filename:join(Dir, "*.json"))) of
                N when N >= ?MAX_FILES ->
                    full;
                _ ->
                    ok = filelib:ensure_dir(File),
                    ok = file:write_file(File, Body),
                    ?LOG_ERROR("kept the rejected message ~s seq ~p as ~s "
                               "for offline checking~n", [Author, Seq, File]),
                    {kept, File}
            end
    end;
keep(_Dir, _Msg, _Body) ->
    skipped.

file_name(Author, Seq) ->
    Safe = binary:replace(binary:replace(Author, ~"/", ~"_", [global]),
                          ~"+", ~"-", [global]),
    io_lib:format("~s-~b.json", [Safe, Seq]).

-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").

scratch() ->
    D = filename:join(["/tmp", "rejected_msgs_test",
                       integer_to_list(erlang:unique_integer([positive]))]),
    ok = filelib:ensure_dir(filename:join(D, "x")),
    D.

msg(Seq) ->
    #message{author = ~"@ab/c+d=.ed25519", sequence = Seq}.

keeps_exact_bytes_once_test() ->
    D = scratch(),
    Body = crypto:strong_rand_bytes(64),
    {kept, F} = keep(D, msg(7), Body),
    ?assertEqual("@ab_c-d=.ed25519-7.json", filename:basename(F)),
    ?assertEqual({ok, Body}, file:read_file(F)),
    %% a resend keeps the first copy
    ?assertEqual(exists, keep(D, msg(7), ~"other")),
    ?assertEqual({ok, Body}, file:read_file(F)).

%% The data dir comes from config as a binary; the first version of this
%% passed its string-only tests and failed on every real rejection.
binary_dir_test() ->
    D = list_to_binary(scratch()),
    ?assertMatch({kept, _}, keep(D, msg(1), ~"{}")),
    ?assertEqual(exists, keep(D, msg(1), ~"{}")).

capped_test() ->
    D = scratch(),
    [{kept, _} = keep(D, msg(S), ~"{}") || S <- lists:seq(1, ?MAX_FILES)],
    ?assertEqual(full, keep(D, msg(?MAX_FILES + 1), ~"{}")).

undecodable_is_skipped_test() ->
    ?assertEqual(skipped, keep(scratch(), #message{}, ~"{}")).

-endif.
