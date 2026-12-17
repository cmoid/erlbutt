-module(rpc_behavior).

%% Answers the new send nonce, or {continue, NewNonce, Cont} when the work
%% is not finished: the connection passes Cont back to continue_data/2
%% once it has handled whatever else has arrived (see ebt:handle_clock/5).
-callback handle_data(ReqNo :: integer(), Body :: binary(), Conn :: term()) ->
    NewNonce :: binary() | {continue, NewNonce :: binary(), Cont :: term()}.

-callback continue_data(Cont :: term(), Conn :: term()) ->
    NewNonce :: binary() | {continue, NewNonce :: binary(), Cont :: term()}.

-optional_callbacks([continue_data/2]).
