%%% The repositories' processes: git_repo, its registry, and the network hook,
%%% which this module implements.
-module(git_repo_tests).
-include_lib("eunit/include/eunit.hrl").

-behaviour(git_network).
-export([available/0, await/0]).

%% Nothing listens on port 1: "failed to connect".
-define(UNREACHABLE, "http://127.0.0.1:1/none.git").

all_test_() ->
  {foreach, fun setup/0, fun cleanup/1,
   [{atom_to_list(F), {timeout, 60, F1}}
    || {F, F1} <- tests()]}.

tests() ->
  [{local_operations,            fun local_operations/0},
   {one_process_per_path,        fun one_process_per_path/0},
   {errors,                      fun errors/0},
   {clone_fetch_pull_push,       fun clone_fetch_pull_push/0},
   {refused_push,                fun refused_push/0},
   {failed_clone,                fun failed_clone/0},
   {clone_into_an_open_path,     fun clone_into_an_open_path/0},
   {progress_before_result,      fun progress_before_result/0},
   {network_does_not_block,      fun network_does_not_block/0},
   {run_refuses_network,         fun run_refuses_network/0},
   {not_ready_while_cloning,     fun not_ready_while_cloning/0},
   {killed_operation,            fun killed_operation/0},
   {unreachable,                 fun unreachable/0},
   {on_hold_then_run,            fun on_hold_then_run/0},
   {on_hold_then_failed,         fun on_hold_then_failed/0},
   {on_hold_without_end,         fun on_hold_without_end/0},
   {close_on_hold,               fun close_on_hold/0}].

setup() ->
  file:del_dir_r(dir()),
  ok = filelib:ensure_path(dir()),
  {ok, _} = application:ensure_all_started(egit).

cleanup(_) ->
  [git_repo:close(P) || {_, P, _, _} <- supervisor:which_children(git_repo_sup)],
  application:unset_env(egit, network),
  persistent_term:erase({?MODULE, available}),
  persistent_term:erase({?MODULE, test}),
  file:del_dir_r(dir()),
  %% The run's directory, when git_test has nothing left in it.
  file:del_dir(filename:dirname(dir())).

%%------------------------------------------------------------------------------
%% Local operations
%%------------------------------------------------------------------------------

local_operations() ->
  {ok, R} = git_repo:init(path("work"), []),
  configure(R),
  ?assertEqual(list_to_binary(path("work")), git_repo:path(R)),
  Sha = commit_file(R, "a.txt"),
  ?assertEqual({ok, #{}}, git_repo:status(R)),
  ?assertEqual({ok, [Sha]}, git_repo:run(R, rev_list, [["HEAD"], []])),
  ?assertEqual({ok, {ok, nil}}, git_repo:commit(R, "nothing")),
  ?assertMatch({ok, #{branch := _}}, git_repo:status(R, [branch])),

  %% From any process.
  Self = self(),
  spawn_link(fun() -> Self ! {status, git_repo:status(R)} end),
  ?assertEqual({ok, #{}}, receive {status, S} -> S after 5000 -> timeout end),

  ?assertEqual(ok, git_repo:close(R)),
  ?assertNot(is_process_alive(R)),
  ?assertEqual(ok, git_repo:close(R)).

one_process_per_path() ->
  {ok, R} = git_repo:init(path("work"), []),
  ?assertEqual({ok, R}, git_repo:open(path("work"))),
  ?assertEqual({ok, R}, git_repo:open(list_to_binary(path("work")))),
  {ok, Other} = git_repo:init(path("other"), [bare]),
  ?assertNotEqual(R, Other),
  %% Closed or killed, its path is free at once.
  ok = git_repo:close(R),
  {ok, R1} = git_repo:open(path("work")),
  ?assertNotEqual(R, R1),
  exit(R1, kill),
  wait_dead(R1),
  {ok, R2} = git_repo:open(path("work")),
  ?assertMatch({ok, _}, git_repo:status(R2)),
  ?assertEqual({ok, R2}, git_repo:open(path("work"))).

errors() ->
  {error, {git, Msg}} = git_repo:open(path("none")),
  ?assertNotEqual(nomatch, binary:match(Msg, <<"Failed to open git repo">>)),
  {ok, R} = git_repo:init(path("work"), []),
  %% What the function returns is the result, an error too; what it raises is not.
  ?assertMatch({ok, {error, _}}, git_repo:run(R, rev_parse, ["nope"])),
  ?assertMatch({error, {git, _}}, git_repo:run(R, rev_parse, [not_a_rev])),
  ?assertEqual({error, {git, undef}}, git_repo:run(R, no_such_function)),
  ?assert(is_process_alive(R)).

%%------------------------------------------------------------------------------
%% Network operations
%%------------------------------------------------------------------------------

clone_fetch_pull_push() ->
  {Origin, R} = origin_and_clone(),
  Sha = head(Origin),
  ?assertEqual({ok, [Sha]}, git_repo:run(R, rev_list, [["HEAD"], []])),

  %% The repository's handle sees what another handle fetched.
  Sha1 = commit_file(Origin, "b.txt"),
  ok = git_repo:fetch(R),
  ?assertEqual(ok, result(R, fetch)),
  ?assertEqual({ok, {ok, Sha1}}, git_repo:run(R, rev_parse, ["origin/main"])),
  ?assertMatch({ok, #{data := _}}, git_repo:run(R, cat_file, ["origin/main:b.txt"])),

  %% pull fetches, and does not merge.
  Sha2 = commit_file(Origin, "c.txt"),
  ok = git_repo:pull(R, "origin"),
  ?assertEqual(ok, result(R, pull)),
  ?assertEqual({ok, {ok, Sha2}}, git_repo:run(R, rev_parse, ["origin/main"])),
  ?assertEqual(Sha, head(R)),
  ?assertEqual({ok, {ok, fast_forward}}, git_repo:run(R, merge, [Sha2])),
  ?assertEqual(Sha2, head(R)),

  %% In the order they were asked for.
  Sha3 = commit_file(R, "d.txt"),
  {ok, ok} = git_repo:run(R, remote_add, ["bare", list_to_binary(bare())]),
  ok = git_repo:push(R, "bare", ["refs/heads/main:refs/heads/topic"]),
  ok = git_repo:fetch(R),
  ok = git_repo:push(R, "bare", ["refs/heads/main:refs/heads/topic2"], #{}),
  ?assertEqual([{push, ok}, {fetch, ok}, {push, ok}], [next(R) || _ <- [1, 2, 3]]),
  {ok, Bare} = git_repo:open(path("bare.git")),
  ?assertEqual({ok, {ok, Sha3}}, git_repo:run(Bare, rev_parse, ["topic2"])),

  ok = git_repo:fetch(R, "nowhere"),
  ?assertMatch({error, {git, _}}, result(R, fetch)).

%% Over HTTP: libgit2's local transport runs no server hook.
refused_push() ->
  {Dir, Url, Server} = git_test:http_repo("git_repo_push_rejected"),
  try
    {ok, R} = git_repo:clone(Url, path("clone")),
    ?assertEqual(ok, result(R, clone)),
    git_test:hook(Dir, "pre-receive", "echo 'pushes are frozen'\nexit 1\n"),
    configure(R),
    commit_file(R, "b.txt"),
    ok = git_repo:push(R, "origin", ["refs/heads/main:refs/heads/main"]),
    ?assertEqual({error, {rejected, [{<<"refs/heads/main">>, <<"pre-receive hook declined">>}],
                                    [<<"pushes are frozen">>]}},
                 result(R, push))
  after
    git_http_server:stop(Server),
    file:del_dir_r(filename:dirname(Dir))
  end.

failed_clone() ->
  {ok, R} = git_repo:clone("file://" ++ path("none"), path("clone")),
  Ref = monitor(process, R),
  ?assertMatch({error, {git, _}}, result(R, clone)),
  ?assertEqual(normal, receive {'DOWN', Ref, _, _, Why} -> Why after 5000 -> timeout end).

clone_into_an_open_path() ->
  {_, R} = origin_and_clone(),
  ?assertEqual({error, already_open}, git_repo:clone("file://" ++ path("origin"), path("clone"))),
  ?assertMatch({ok, _}, git_repo:status(R)).

progress_before_result() ->
  {Origin, R} = origin_and_clone(),
  Ref = make_ref(),
  [begin
     commit_file(Origin, "f" ++ integer_to_list(N)),
     ok = git_repo:fetch(R, "origin", #{progress => {self(), Ref}}),
     %% The mailbox, in order: the result is last.
     ?assertEqual(ok, result(R, fetch)),
     Seen = progress(Ref),
     ?assertNotEqual([], Seen),
     ?assertMatch(#{done := T, total := T}, lists:last(Seen)),
     receive {egit_progress, Ref, _, _} -> ?assert(false) after 20 -> ok end
   end || N <- lists:seq(1, 10)].

network_does_not_block() ->
  {_, R} = origin_and_clone(),
  with_silent_server(fun(Url) ->
    {ok, ok} = git_repo:run(R, remote_set_url, ["origin", Url]),
    ok = git_repo:fetch(R),
    receive {egit, R, _} = E -> ?assertEqual(none, E) after 300 -> ok end,
    {Time, Status} = timer:tc(fun() -> git_repo:status(R) end, millisecond),
    ?assertEqual({ok, #{}}, Status),
    _ = commit_file(R, "local.txt"),
    ?assert(Time < 1000),
    %% Closed at once, whatever libgit2 is waiting for.
    {Close, ok} = timer:tc(fun() -> git_repo:close(R) end, millisecond),
    ?assert(Close < 1000),
    ?assertNot(is_process_alive(R))
  end).

%% They would block the repository's process: run/4 does not run them.
run_refuses_network() ->
  {_, R} = origin_and_clone(),
  with_silent_server(fun(Url) ->
    {ok, ok} = git_repo:run(R, remote_set_url, ["origin", Url]),
    [?assertEqual({error, network_operation}, git_repo:run(R, Fun, Args))
     || {Fun, Args} <- [{fetch, []}, {fetch, [<<"origin">>]}, {pull, [<<"origin">>]},
                        {push, [<<"origin">>, []]}, {clone, [path("other")]}]],
    ?assertEqual({error, network_operation}, git_repo:run(R, fetch)),
    ?assertEqual({ok, #{}}, git_repo:status(R))
  end).

not_ready_while_cloning() ->
  with_silent_server(fun(Url) ->
    {ok, R} = git_repo:clone(Url, path("clone")),
    ?assertEqual({error, not_ready}, git_repo:status(R)),
    ok = git_repo:fetch(R),
    ?assertEqual({error, not_ready}, result(R, fetch))
  end).

killed_operation() ->
  {_, R} = origin_and_clone(),
  Url = "file://" ++ path("origin"),
  with_silent_server(fun(Silent) ->
    {ok, ok} = git_repo:run(R, remote_set_url, ["origin", Silent]),
    ok = git_repo:fetch(R),
    timer:sleep(100),
    {ok, ok} = git_repo:run(R, remote_set_url, ["origin", Url]),
    ok = git_repo:fetch(R),
    {links, Links} = process_info(R, links),
    [Worker] = [P || P <- Links, P =/= whereis(git_repo_sup)],
    exit(Worker, kill),
    %% Reported, and the next one runs.
    ?assertEqual({error, {git, killed}}, result(R, fetch)),
    ?assertEqual(ok, result(R, fetch))
  end).

%%------------------------------------------------------------------------------
%% The network hook
%%------------------------------------------------------------------------------

available() -> persistent_term:get({?MODULE, available}, true).

await() ->
  persistent_term:get({?MODULE, test}) ! {await, self()},
  receive {await, Result} -> Result end.

set_available(Available) ->
  application:set_env(egit, network, ?MODULE),
  persistent_term:put({?MODULE, test}, self()),
  persistent_term:put({?MODULE, available}, Available).

awaiting() ->
  receive {await, Pid} -> Pid after 5000 -> error(not_awaiting) end.

unreachable() ->
  {_, R} = origin_and_clone(),
  {ok, ok} = git_repo:run(R, remote_set_url, ["origin", ?UNREACHABLE]),
  %% Without a module, then with one that says the network is available.
  ok = git_repo:fetch(R),
  ?assertMatch({error, {network, _}}, result(R, fetch)),
  set_available(true),
  ok = git_repo:fetch(R),
  ?assertMatch({error, {network, _}}, result(R, fetch)).

on_hold_then_run() ->
  {_, R} = origin_and_clone(),
  {ok, ok} = git_repo:run(R, remote_set_url, ["origin", ?UNREACHABLE]),
  set_available(false),
  ok = git_repo:fetch(R),
  ok = git_repo:pull(R),
  ?assertEqual([{fetch, deferred}, {pull, deferred}], lists:sort([next(R), next(R)])),
  Waiting = awaiting(),
  %% Asked for while on hold: told at once. Local operations still run.
  ok = git_repo:push(R, "origin", ["refs/heads/main:refs/heads/topic"]),
  ?assertEqual({push, deferred}, next(R)),
  ?assertMatch({ok, _}, git_repo:status(R)),

  %% Back, but not for long: on hold again, and nobody is told twice.
  Waiting ! {await, ok},
  Waiting = awaiting(),
  receive {egit, R, _} = E -> ?assertEqual(none, E) after 100 -> ok end,

  {ok, ok} = git_repo:run(R, remote_set_url, ["origin", bare()]),
  set_available(true),
  Waiting ! {await, ok},
  ?assertEqual([{fetch, ok}, {pull, ok}, {push, ok}], [next(R) || _ <- [1, 2, 3]]).

on_hold_then_failed() ->
  {_, R} = origin_and_clone(),
  {ok, ok} = git_repo:run(R, remote_set_url, ["origin", ?UNREACHABLE]),
  set_available(false),
  ok = git_repo:fetch(R),
  ?assertEqual({fetch, deferred}, next(R)),
  Waiting = awaiting(),
  set_available(true),
  Waiting ! {await, ok},
  ?assertMatch({error, {network, _}}, result(R, fetch)),
  %% No longer on hold.
  ok = git_repo:fetch(R),
  ?assertMatch({error, {network, _}}, result(R, fetch)).

on_hold_without_end() ->
  {_, R} = origin_and_clone(),
  {ok, ok} = git_repo:run(R, remote_set_url, ["origin", ?UNREACHABLE]),
  set_available(false),
  ok = git_repo:fetch(R),
  ?assertEqual({fetch, deferred}, next(R)),
  awaiting() ! {await, {error, unknown}},
  ?assertMatch({error, {network, _}}, result(R, fetch)).

close_on_hold() ->
  set_available(false),
  {ok, R} = git_repo:clone(?UNREACHABLE, path("clone")),
  ?assertEqual({clone, deferred}, next(R)),
  Waiting = awaiting(),
  ok = git_repo:close(R),
  wait_dead(Waiting),
  receive {egit, R, _} = E -> ?assertEqual(none, E) after 100 -> ok end.

%%------------------------------------------------------------------------------
%% Helpers
%%------------------------------------------------------------------------------

%% In this run's own directory: two runs at once don't share it.
dir() -> git_test:tmp_path("git_repo").

path(Name) -> filename:join(dir(), Name).

configure(R) ->
  {ok, ok} = git_repo:run(R, config_set, ["user.name", "egit"]),
  {ok, ok} = git_repo:run(R, config_set, ["user.email", "egit@example.com"]).

commit_file(R, Name) ->
  ok = file:write_file(filename:join(git_repo:path(R), Name), Name),
  {ok, _} = git_repo:add(R, Name),
  {ok, {ok, Sha}} = git_repo:commit(R, "add " ++ Name),
  Sha.

head(R) ->
  {ok, {ok, Sha}} = git_repo:run(R, rev_parse, ["HEAD"]),
  Sha.

%% A repository with a commit on main, and its clone.
origin_and_clone() ->
  os:cmd("git init -q " ++ path("origin")
         ++ " && git -C " ++ path("origin") ++ " symbolic-ref HEAD refs/heads/main"),
  {ok, Origin} = git_repo:open(path("origin")),
  configure(Origin),
  commit_file(Origin, "a.txt"),
  {ok, R} = git_repo:clone("file://" ++ path("origin"), path("clone")),
  ?assertEqual(ok, result(R, clone)),
  configure(R),
  {Origin, R}.

%% The URL of a bare copy of origin: libgit2 pushes to no other local repository.
bare() ->
  os:cmd("git clone -q --bare " ++ path("origin") ++ " " ++ path("bare.git")),
  "file://" ++ path("bare.git").

next(R) ->
  receive {egit, R, Event} -> Event after 10000 -> error({no_event, process_info(self(), messages)}) end.

result(R, Op) ->
  {Op, Result} = next(R),
  Result.

%% The progress messages already received.
progress(Ref) ->
  receive {egit_progress, Ref, fetch, Counts} -> [Counts | progress(Ref)]
  after 0 -> []
  end.

%% A server that accepts connections and never answers.
with_silent_server(Fun) ->
  {ok, L}    = gen_tcp:listen(0, [{ip, {127,0,0,1}}]),
  {ok, Port} = inet:port(L),
  try Fun("http://127.0.0.1:" ++ integer_to_list(Port) ++ "/silent.git")
  after gen_tcp:close(L)
  end.

wait_dead(Pid) ->
  Ref = monitor(process, Pid),
  receive {'DOWN', Ref, _, _, _} -> ok after 5000 -> error({alive, Pid}) end.
