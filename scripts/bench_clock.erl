%% Clock-building benchmark.  Paste the whole expression into the node's
%% shell (sbutt-console on the pub).  Read-only: it builds clocks and asks
%% feeds for their sequence, and sends nothing to any peer.  The same text
%% runs before and after a change, so the numbers compare.
(fun() ->
  Ms = fun(Us) -> round(Us / 100) / 10 end,
  Stat = fun(F, N) ->
      F(),
      Ts = lists:sort([element(1, timer:tc(F)) || _ <- lists:seq(1, N)]),
      #{median_ms => Ms(lists:nth(N div 2 + 1, Ts)),
        min_ms => Ms(hd(Ts)), max_ms => Ms(lists:last(Ts))}
  end,
  Feeds = [F || {F} <- ets:tab2list(ebt_repl_set)],
  {Clock} = ebt:full_clock(),
  Seqs = [{F, element(3, ebt_vc:decode_clock_int(V))} || {F, V} <- Clock],
  Pids = [P || F <- Feeds, P <- [utils:find_or_create_feed_pid(F)], is_pid(P)],
  Par = fun(K) -> fun() ->
      Self = self(),
      Ps = [spawn(fun() -> ebt:full_clock(), Self ! {done, self()} end)
            || _ <- lists:seq(1, K)],
      [receive {done, P} -> ok end || P <- Ps], ok end end,
  Queues = [Q || P <- Pids,
                 {message_queue_len, Q} <- [erlang:process_info(P, message_queue_len)]],
  Result =
    [{repl_set_feeds, length(Feeds)},
     {clock_entries, length(Clock)},
     {feed_procs, length(Pids)},
     {feed_queue_max, lists:max([0 | Queues])},
     {full_clock, Stat(fun() -> ebt:full_clock() end, 20)},
     {full_clock_x4_parallel, Stat(Par(4), 10)},
     {check_id_all, Stat(fun() -> [utils:check_id(F) || F <- Feeds] end, 20)},
     {find_or_start_all,
      Stat(fun() -> [ssb_feed_sup:find_or_start(F) || F <- Feeds] end, 20)},
     {current_seq_all, Stat(fun() -> [ssb_feed:current_seq(P) || P <- Pids] end, 20)},
     %% One pass, each feed timed on its own: a feed busy storing makes a
     %% clock wait on it (the call has no timeout), and the tail shows it.
     {current_seq_per_feed_us,
      begin
          Each = lists:sort([element(1, timer:tc(ssb_feed, current_seq, [P]))
                             || P <- Pids]),
          L = length(Each),
          #{p50 => lists:nth(max(1, L div 2), Each),
            p99 => lists:nth(max(1, (L * 99) div 100), Each),
            max => lists:last(Each)}
      end},
     {uptodate_incoming_clock,
      Stat(fun() -> [ebt:replicate_feed(F) andalso
                         ssb_feed:current_seq(utils:find_or_create_feed_pid(F)) > S
                     || {F, S} <- Seqs] end, 20)},
     {run_queue, erlang:statistics(run_queue)}],
  Result
end)().
