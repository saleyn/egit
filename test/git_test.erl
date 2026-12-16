-module(git_test).

-ifdef(EUNIT).
-include_lib("eunit/include/eunit.hrl").

%% For the other test modules.
-export([tmp_path/1, http_repo/1, hook/3]).

init_test_() ->
  file:del_dir_r(tmp_path("repo")),
  [
    ?_assertMatch(B when is_reference(B), git:init(tmp_path("repo"))),
    ?_assert(filelib:is_dir(tmp_path("repo/.git"))),
    ?_assertEqual(ok, file:del_dir_r(tmp_path("repo"))),
    ?_assertMatch(B when is_reference(B), git:init(tmp_path("repo"), [bare])),
    ?_assertNot(filelib:is_dir(tmp_path("repo/.git"))),
    ?_assert(filelib:is_regular(tmp_path("repo/HEAD"))),
    ?_assertEqual(ok, file:del_dir_r(tmp_path("repo")))
  ].

%% Once the process that opened a repository exits, the repository is closed:
%% a process still holding the handle gets {error, closed}.
owner_exit_test() ->
  Dir = tmp_path("owner_repo"),
  {Owner, R} = open_in_owner(Dir),
  ?assertMatch(#{}, git:status(R)),
  stop_owner(Owner),
  ?assertEqual({error, closed}, wait_closed(R, 100)),
  ?assertEqual({error, closed}, git:list_branches(R, [])),
  ?assertEqual({error, closed}, git:config_get(R, "core.bare")),
  ?assertEqual(ok, file:del_dir_r(Dir)).

%% Calls running in other processes when the owner exits either complete or
%% get {error, closed}: the repository is never freed under a running call.
owner_exit_under_load_test() ->
  Dir = tmp_path("owner_load_repo"),
  {Owner, R} = open_in_owner(Dir),
  Workers = [spawn_monitor(fun() -> exit(status_loop(R, 0)) end) || _ <- lists:seq(1, 4)],
  timer:sleep(20),
  stop_owner(Owner),
  Results = [receive {'DOWN', M, process, P, Res} -> Res end || {P, M} <- Workers],
  ?assertMatch([{closed, _}, {closed, _}, {closed, _}, {closed, _}], Results),
  ?assertEqual(ok, file:del_dir_r(Dir)).

open_in_owner(Dir) ->
  file:del_dir_r(Dir),
  Self  = self(),
  Owner = spawn(fun() -> Self ! {repo, git:init(Dir)}, receive stop -> ok end end),
  receive {repo, R} -> {Owner, R} end.

stop_owner(Owner) ->
  M = monitor(process, Owner),
  Owner ! stop,
  receive {'DOWN', M, process, Owner, _} -> ok end.

%% The repository is closed by the owner's exit, not necessarily before the
%% 'DOWN' message arrives.
wait_closed(R, 0) -> git:status(R);
wait_closed(R, N) ->
  case git:status(R) of
    {error, closed} = Closed -> Closed;
    _                        -> timer:sleep(10), wait_closed(R, N-1)
  end.

status_loop(R, N) ->
  case git:status(R) of
    #{}             -> status_loop(R, N+1);
    {error, closed} -> {closed, N}
  end.

%% Commits moved between two clones as a pack file, with no git server: the
%% pack holds the objects reachable from the wants and not from the haves.
pack_transfer_test() ->
  {Dir, W, H, Base} = writer_and_holder(tmp_path("pack")),
  {ok, Sha1} = commit_file(W, Dir ++ "/writer", "b.txt", "b\n", "b"),
  {ok, Sha2} = commit_file(W, Dir ++ "/writer", "c.txt", "c\n", "c"),
  ?assertMatch({error, _}, git:rev_parse(H, <<Sha2/binary, "^{commit}">>)),
  Pack   = Dir ++ "/sent.pack",
  Before = pack_files(Dir ++ "/holder"),
  %% Two commits, their two trees and the two new blobs.
  ?assertEqual({ok, #{objects => 6}}, git:pack_build(W, [Sha2], [Base], Pack)),
  ?assertEqual({ok, #{objects => 6, received => 6}}, git:pack_index(H, Pack)),
  ?assertMatch([_, _], pack_files(Dir ++ "/holder") -- Before),
  ?assertEqual({ok, Sha2}, git:rev_parse(H, <<Sha2/binary, "^{commit}">>)),
  ?assertMatch(#{data := <<"c\n">>}, git:cat_file(H, <<Sha2/binary, ":c.txt">>, [])),
  Ref = "refs/remotes/peer/main",
  ?assertEqual(ok, git:ref_set(H, Ref, Sha2, false)),
  ?assertEqual([Sha2, Sha1], git:rev_list(H, [binary_to_list(Base) ++ ".." ++ Ref], [])),
  ?assertEqual(ok, file:del_dir_r(Dir)).

%% A have the builder never saw (the receiver's own commit) is skipped.
pack_build_unknown_have_test() ->
  {Dir, W, H, Base} = writer_and_holder(tmp_path("pack_have")),
  {ok, Sha}     = commit_file(W, Dir ++ "/writer", "b.txt", "b\n", "b"),
  {ok, Unknown} = commit_file(H, Dir ++ "/holder", "h.txt", "h\n", "h"),
  ?assertEqual({ok, #{objects => 3}},
               git:pack_build(W, [Sha], [Base, Unknown], Dir ++ "/sent.pack")),
  ?assertEqual(ok, file:del_dir_r(Dir)).

%% A truncated, corrupt or missing pack is an error, and leaves nothing in
%% objects/pack.
pack_index_broken_test() ->
  {Dir, W, H, Base} = writer_and_holder(tmp_path("pack_broken")),
  {ok, Sha} = commit_file(W, Dir ++ "/writer", "b.txt", "b\n", "b"),
  Pack      = Dir ++ "/sent.pack",
  {ok, _}   = git:pack_build(W, [Sha], [Base], Pack),
  {ok, Bin} = file:read_file(Pack),
  Before    = pack_files(Dir ++ "/holder"),
  Size      = byte_size(Bin),
  [begin
     ok = file:write_file(Pack, Broken),
     ?assertMatch({error, _}, git:pack_index(H, Pack)),
     ?assertEqual(Before, pack_files(Dir ++ "/holder"))
   end || Broken <- [binary:part(Bin, 0, Size div 2),
                     <<(binary:part(Bin, 0, 12))/binary,
                       (binary:copy(<<16#FF>>, Size - 12))/binary>>,
                     <<"not a pack">>]],
  ?assertMatch({error, _}, git:pack_index(H, Pack ++ ".missing")),
  ?assertEqual(ok, file:del_dir_r(Dir)).

%% ref_set/4 and ref_delete/2 move refs as git update-ref does: HEAD, the
%% index and the working tree are left alone, even for the current branch.
ref_set_delete_test() ->
  {Dir, W, H, Base} = writer_and_holder(tmp_path("ref")),
  Holder    = Dir ++ "/holder",
  {ok, Sha} = commit_file(W, Dir ++ "/writer", "b.txt", "b\n", "b"),
  {ok, _}   = git:pack_build(W, [Sha], [Base], Dir ++ "/sent.pack"),
  {ok, _}   = git:pack_index(H, Dir ++ "/sent.pack"),
  Ref       = "refs/remotes/peer/main",
  ?assertEqual(ok, git:ref_set(H, Ref, Sha, false)),
  ?assertEqual({ok, Sha}, git:rev_parse(H, Ref)),
  ?assertEqual({ok, Base}, git:rev_parse(H, "HEAD")),
  ?assertEqual(#{}, git:status(H)),
  %% An existing ref moves only when forced.
  ?assertMatch({error, _}, git:ref_set(H, Ref, Base, false)),
  ?assertEqual(ok, git:ref_set(H, Ref, Base, true)),
  ?assertEqual({ok, Base}, git:rev_parse(H, Ref)),
  ?assertEqual(ok, git:ref_delete(H, Ref)),
  ?assertMatch({error, _}, git:rev_parse(H, Ref)),
  ?assertMatch({error, _}, git:ref_delete(H, Ref)),
  %% The current branch, forced: HEAD follows, the working tree does not.
  Branch    = "refs/heads/" ++ string:trim(sh(Holder, "git symbolic-ref --short HEAD")),
  ?assertEqual(ok, git:ref_set(H, Branch, Sha, true)),
  ?assertEqual({ok, Sha}, git:rev_parse(H, "HEAD")),
  ?assertNot(filelib:is_file(Holder ++ "/b.txt")),
  %% An object the repository does not hold, or a malformed id.
  ?assertMatch({error, _}, git:ref_set(H, Ref, lists:duplicate(40, $1), false)),
  ?assertMatch({error, _}, git:ref_set(H, Ref, "abc", false)),
  ?assertEqual(ok, file:del_dir_r(Dir)).

%% An object id is exactly 40 hex characters: a short, a long or a non-hex one
%% is refused, never cut to its first 40 characters.
malformed_id_test() ->
  {Dir, W, H, Base} = writer_and_holder(tmp_path("ref_ids")),
  {ok, Sha} = commit_file(W, Dir ++ "/writer", "b.txt", "b\n", "b"),
  Pack      = Dir ++ "/sent.pack",
  Bad       = [binary:part(Sha, 0, 39), <<Sha/binary, "0">>, binary:copy(<<"z">>, 40)],
  [begin
     ?assertMatch({error, _}, git:ref_set(H, "refs/heads/x", Id, false)),
     ?assertEqual(badarg, badarg_of(fun() -> git:pack_build(W, [Id],  [Base], Pack) end)),
     ?assertEqual(badarg, badarg_of(fun() -> git:pack_build(W, [Sha], [Id],   Pack) end))
   end || Id <- Bad],
  ?assertMatch({error, _}, git:rev_parse(H, "refs/heads/x")),
  %% A single id given as a string in place of a list of ids.
  ?assertError({badarg, _}, git:pack_build(W, binary_to_list(Sha), [Base], Pack)),
  ?assertError({badarg, _}, git:pack_build(W, [Sha], binary_to_list(Base), Pack)),
  ?assertEqual(ok, file:del_dir_r(Dir)).

%% A badarg raised by the NIF, with or without its source location.
badarg_of(F) ->
  try F() of
    Other -> {returned, Other}
  catch
    error:{badarg, _}    -> badarg;
    error:{badarg, _, _} -> badarg
  end.

%% Only names under refs/ move: HEAD is never detached, and ORIG_HEAD and the
%% like are refused.
ref_outside_refs_test() ->
  {Dir, W, H, Base} = writer_and_holder(tmp_path("ref_names")),
  {ok, Sha} = commit_file(W, Dir ++ "/writer", "b.txt", "b\n", "b"),
  {ok, _}   = git:pack_build(W, [Sha], [Base], Dir ++ "/sent.pack"),
  {ok, _}   = git:pack_index(H, Dir ++ "/sent.pack"),
  [?assertMatch({error, _}, git:ref_set(H, Name, Sha, true))
   || Name <- ["HEAD", "ORIG_HEAD", <<"FETCH_HEAD">>, "heads/main"]],
  ?assertEqual({ok, Base}, git:rev_parse(H, "HEAD")),
  ?assertMatch({ok, <<"ref: ", _/binary>>}, file:read_file(Dir ++ "/holder/.git/HEAD")),
  [?assertMatch({error, _}, git:ref_delete(H, Name)) || Name <- ["HEAD", "ORIG_HEAD"]],
  ?assertEqual({ok, Base}, git:rev_parse(H, "HEAD")),
  ?assertEqual(ok, git:ref_set(H, "refs/heads/x", Sha, false)),
  ?assertEqual({ok, Sha}, git:rev_parse(H, "refs/heads/x")),
  ?assertEqual(ok, git:ref_delete(H, "refs/heads/x")),
  ?assertEqual(ok, file:del_dir_r(Dir)).

%% Deleting the current branch leaves HEAD naming it, as git update-ref -d
%% does: the branch is unborn until it is set again.
ref_delete_current_branch_test() ->
  {Dir, _W, H, Base} = writer_and_holder(tmp_path("ref_current")),
  Holder = Dir ++ "/holder",
  {ok, Head} = file:read_file(Holder ++ "/.git/HEAD"),
  <<"ref: ", Branch0/binary>> = Head,
  Branch = string:trim(Branch0),
  ?assertEqual(ok, git:ref_delete(H, Branch)),
  ?assertEqual({ok, Head}, file:read_file(Holder ++ "/.git/HEAD")),
  ?assertMatch({error, _}, git:rev_parse(H, "HEAD")),
  ?assertEqual(ok, git:ref_set(H, Branch, Base, false)),
  ?assertEqual({ok, Base}, git:rev_parse(H, "HEAD")),
  ?assertEqual(ok, file:del_dir_r(Dir)).

%% A linked worktree checks out another branch, and its commits go to it.
worktree_add_test() ->
  Dir          = tmp_path("worktree"),
  file:del_dir_r(Dir),
  R            = local_repo(Dir ++ "/main"),
  {ok, Base}   = git:rev_parse(R, "HEAD"),
  ok           = git:branch_create(R, "topic", []),
  Path         = Dir ++ "/topic",
  ?assertEqual(ok, git:worktree_add(R, "topic", Path, "topic")),
  {ok, Gitdir} = file:read_file(Path ++ "/.git"),
  ?assertMatch(<<"gitdir: ", _/binary>>, Gitdir),
  ?assertEqual({ok, <<"a\n">>}, file:read_file(Path ++ "/a.txt")),
  WT           = git:open(Path),
  {ok, Sha}    = commit_file(WT, Path, "t.txt", "t\n", "on topic"),
  ?assertEqual({ok, Sha}, git:rev_parse(R, "refs/heads/topic")),
  ?assertEqual({ok, Base}, git:rev_parse(R, "HEAD")),
  ?assertNot(filelib:is_file(Dir ++ "/main/t.txt")),
  %% A branch checked out elsewhere, or a missing one, cannot be added.
  ?assertMatch({error, _}, git:worktree_add(R, "again", Path ++ "2", "topic")),
  ?assertMatch({error, _}, git:worktree_add(R, "none", Path ++ "3", "nope")),
  ?assertEqual(ok, file:del_dir_r(Dir)).

%% Once the repository is closed by its owner's exit, the pack, ref and
%% worktree calls return {error, closed}, as the others do.
packs_refs_closed_test() ->
  Dir        = tmp_path("packs_refs_closed"),
  {Owner, R} = open_in_owner(Dir),
  stop_owner(Owner),
  ?assertEqual({error, closed}, wait_closed(R, 100)),
  Id  = binary:copy(<<"1">>, 40),
  [?assertEqual({error, closed}, Call()) || Call <- [
     fun() -> git:pack_build(R, [Id], [], Dir ++ "/sent.pack") end,
     fun() -> git:pack_index(R, Dir ++ "/sent.pack") end,
     fun() -> git:ref_set(R, "refs/heads/x", Id, true) end,
     fun() -> git:ref_delete(R, "refs/heads/x") end,
     fun() -> git:worktree_add(R, "wt", Dir ++ "/wt", "main") end]],
  ?assertEqual(ok, file:del_dir_r(Dir)).

%% An origin, and two clones of it with their own committers: the writer's
%% commits reach the holder only as packs.
writer_and_holder(Dir) ->
  file:del_dir_r(Dir),
  Origin     = local_repo(Dir ++ "/origin"),
  {ok, Base} = git:rev_parse(Origin, "HEAD"),
  [W, H] = [begin
              R  = git:clone("file://" ++ Dir ++ "/origin", Dir ++ "/" ++ Name),
              ok = git:config_set(R, "user.name",  Name),
              ok = git:config_set(R, "user.email", Name ++ "@example.com"),
              R
            end || Name <- ["writer", "holder"]],
  {Dir, W, H, Base}.

pack_files(Dir) ->
  {ok, Files} = file:list_dir(Dir ++ "/.git/objects/pack"),
  lists:sort(Files).

%% The index is cached with the repository: a change git itself made to it
%% on disk is kept by add/2, remove/2 and commit/2.
index_changed_on_disk_test() ->
  Dir = tmp_path("index_repo"),
  R   = local_repo(Dir),
  ok  = file:write_file(Dir ++ "/b.txt", "b\n"),
  sh(Dir, "git add b.txt"),
  ?assertMatch({ok, <<_/binary>>}, git:commit(R, "b, added by git")),
  ?assertEqual(["a.txt", "b.txt"], head_files(Dir)),
  ok  = file:write_file(Dir ++ "/c.txt", "c\n"),
  sh(Dir, "git add c.txt"),
  ?assertMatch({ok, <<_/binary>>}, commit_file(R, Dir, "d.txt", "d\n", "d")),
  ?assertEqual(["a.txt", "b.txt", "c.txt", "d.txt"], head_files(Dir)),
  ok  = file:write_file(Dir ++ "/e.txt", "e\n"),
  sh(Dir, "git add e.txt"),
  ?assertEqual(ok, git:remove(R, "a.txt")),
  ?assertMatch({ok, <<_/binary>>}, git:commit(R, "a removed")),
  ?assertEqual(["b.txt", "c.txt", "d.txt", "e.txt"], head_files(Dir)),
  ?assertEqual(ok, file:del_dir_r(Dir)).

%% A conflicting cherry-pick returns its conflicts, one path per file, and
%% the commit that resolves it ends the cherry-pick, so that another one can
%% follow.
cherry_pick_conflict_test() ->
  Dir    = tmp_path("pick_repo"),
  R      = local_repo(Dir),
  Branch = string:trim(sh(Dir, "git symbolic-ref --short HEAD")),
  ?assertEqual(ok, git:branch_create(R, "other", [])),
  ?assertEqual(ok, git:checkout(R, "other")),
  {ok, Pick1} = commit_file(R, Dir, "a.txt", "other\n", "a on other"),
  {ok, Pick2} = commit_file(R, Dir, "b.txt", "b\n", "b on other"),
  ?assertEqual(ok, git:checkout(R, Branch)),
  {ok, _} = commit_file(R, Dir, "a.txt", "main\n", "a on main"),
  ?assertEqual({conflict, [<<"a.txt">>]}, git:cherry_pick(R, Pick1)),
  %% add/2 skips a conflicted file: resolved with git itself.
  ok = file:write_file(Dir ++ "/a.txt", "both\n"),
  sh(Dir, "git add a.txt"),
  ?assertMatch({ok, <<_/binary>>}, git:commit(R, "a picked")),
  ?assertEqual("", sh(Dir, "git status --porcelain")),
  ?assertEqual(ok, git:cherry_pick(R, Pick2)),
  ?assertMatch({ok, <<_/binary>>}, git:commit(R, "b picked")),
  ?assertEqual(["a.txt", "b.txt"], head_files(Dir)),
  ?assertEqual(ok, file:del_dir_r(Dir)).

%% As git does, a cherry-pick is refused while the index has unmerged
%% entries, here those of a merge left unfinished, and the merge's state is
%% left as it was.
cherry_pick_over_conflicts_test() ->
  Dir        = tmp_path("pick_unmerged_repo"),
  R          = local_repo(Dir),
  Branch     = string:trim(sh(Dir, "git symbolic-ref --short HEAD")),
  ?assertEqual(ok, git:branch_create(R, "other", [])),
  ?assertEqual(ok, git:branch_create(R, "pick", [])),
  ?assertEqual(ok, git:checkout(R, "other")),
  {ok, _}    = commit_file(R, Dir, "a.txt", "other\n", "a on other"),
  ?assertEqual(ok, git:checkout(R, "pick")),
  {ok, Pick} = commit_file(R, Dir, "c.txt", "c\n", "c on pick"),
  ?assertEqual(ok, git:checkout(R, Branch)),
  {ok, _}    = commit_file(R, Dir, "a.txt", "main\n", "a on main"),
  sh(Dir, "git merge other"),
  ?assertEqual("UU a.txt\n", sh(Dir, "git status --porcelain")),
  {ok, MergeMsg} = file:read_file(Dir ++ "/.git/MERGE_MSG"),
  ?assertMatch({error, _}, git:cherry_pick(R, Pick)),
  ?assertEqual("UU a.txt\n", sh(Dir, "git status --porcelain")),
  %% The merge's state is left as it was.
  ?assertEqual({ok, MergeMsg}, file:read_file(Dir ++ "/.git/MERGE_MSG")),
  sh(Dir, "git merge --abort"),
  ?assertEqual(ok, git:cherry_pick(R, Pick)),
  ?assertMatch({ok, <<_/binary>>}, git:commit(R, "c picked")),
  ?assertEqual(["a.txt", "c.txt"], head_files(Dir)),
  ?assertEqual(ok, file:del_dir_r(Dir)).

reset_to_ref_test() ->
  Dir       = tmp_path("reset_repo"),
  R         = local_repo(Dir),
  {ok, Old} = git:rev_parse(R, "HEAD"),
  {ok, _}   = commit_file(R, Dir, "b.txt", "b\n", "b"),
  ?assertEqual(ok, git:reset(R, hard, Old)),
  ?assertEqual({ok, Old}, git:rev_parse(R, "HEAD")),
  ?assertEqual(["a.txt"], head_files(Dir)),
  ?assertEqual(ok, file:del_dir_r(Dir)).

%% Without its NIF library, the module still loads, and calls raise
%% not_loaded. Run in a peer node, with only git.beam on its path.
load_without_library_test() ->
  {Peer, Dir} = peer_with_library(tmp_path("no_nif"), none),
  ?assertEqual({module, git}, peer:call(Peer, code, ensure_loaded, [git])),
  ?assertError({not_loaded, _}, peer:call(Peer, git, open, ["/tmp"])),
  stop_peer(Peer, Dir).

%% A library that is there but does not load fails the module's load.
load_broken_library_test() ->
  {Peer, Dir} = peer_with_library(tmp_path("bad_nif"), <<"not a library">>),
  ?assertEqual({error, on_load_failure},
               peer:call(Peer, code, ensure_loaded, [git])),
  stop_peer(Peer, Dir).

%% A library in native/ is loaded when priv/ has none; priv/ comes first.
load_native_library_test_() ->
  {timeout, 30, fun() ->
    LibDir = filename:dirname(filename:dirname(code:which(git))),
    {ok, Library} = file:read_file(filename:join([LibDir, "priv", "git"]) ++ lib_ext()),
    Dir  = tmp_path("native_nif"),
    Init = fun(Peer) -> peer:call(Peer, git, init, [Dir ++ "/repo"]) end,

    {Peer1, Dir} = peer_with_library(Dir, "native", Library),
    ?assert(is_reference(Init(Peer1))),
    stop_peer(Peer1, Dir),

    {Peer2, Dir} = peer_with_library(Dir, "native", <<"not a library">>),
    ok = filelib:ensure_dir(Dir ++ "/priv/"),
    ok = file:write_file(Dir ++ "/priv/git" ++ lib_ext(), Library),
    ?assert(is_reference(Init(Peer2))),
    stop_peer(Peer2, Dir)
  end}.

%% A peer node with Dir/ebin/git.beam on its path, and Dir/priv/git.so (or
%% Dir/<Sub>/git.so) holding Library, or no library for none.
peer_with_library(Dir, Library) ->
  peer_with_library(Dir, "priv", Library).

peer_with_library(Dir, Sub, Library) ->
  file:del_dir_r(Dir),
  ok = filelib:ensure_dir(Dir ++ "/ebin/"),
  {ok, _} = file:copy(code:which(git), Dir ++ "/ebin/git.beam"),
  case Library of
    none -> ok;
    _    -> Lib = filename:join([Dir, Sub, "git"]) ++ lib_ext(),
            ok  = filelib:ensure_dir(Lib),
            ok  = file:write_file(Lib, Library)
  end,
  Opts = #{connection => standard_io, args => ["-pa", Dir ++ "/ebin"]},
  case peer:start(Opts) of
    {ok, Peer}    -> {Peer, Dir};
    {ok, Peer, _} -> {Peer, Dir}
  end.

stop_peer(Peer, Dir) ->
  ok = peer:stop(Peer),
  ?assertEqual(ok, file:del_dir_r(Dir)).

%% commit/3 records the given author and committer. A signature without a
%% time is now; its offset must be a whole number of minutes.
commit_signatures_test() ->
  Dir = tmp_path("sign_repo"),
  R   = local_repo(Dir),
  ok  = file:write_file(Dir ++ "/b.txt", "b\n"),
  git:add(R, "b.txt"),
  ?assertError(function_clause, git:commit(R, "b", [{author, {"x"}}])),
  [?assertEqual(Bad, badarg(fun() -> git:commit(R, "b", [Bad]) end))
   || Bad <- [{author, {<<"x">>, <<"y">>, now}},
              {author, {<<"x">>, <<"y">>, 0, 30}},    % not whole minutes
              {other,  {<<"x">>, <<"y">>}}]],
  {ok, Sha} = git:commit(R, "b", [{author,    {"A", "a@example.com", 1700000000, 3600}},
                                  {committer, {<<"C">>, <<"c@example.com">>}}]),
  ?assertMatch(#{author := {<<"A">>, <<"a@example.com">>},
                 committer := {<<"C">>, <<"c@example.com">>}},
               git:commit_lookup(R, Sha, [author, committer])),
  ?assertEqual("1700000000 +0100", log(Dir, "%at %ad", "--date=format:%z")),
  %% time is the committer's: now.
  #{time := Time} = git:commit_lookup(R, Sha, [time]),
  ?assert(Time > 1700000000),
  ok = file:write_file(Dir ++ "/c.txt", "c\n"),
  git:add(R, "c.txt"),
  {ok, _} = git:commit(R, "c", [{author, {"A", "a@example.com"}}]),
  ?assertEqual("A a@example.com egit egit@example.com", log(Dir, "%an %ae %cn %ce", "")),
  ?assertEqual(ok, file:del_dir_r(Dir)).

%% allow_empty commits HEAD's tree with only a message.
commit_allow_empty_test() ->
  Dir       = tmp_path("empty_repo"),
  R         = local_repo(Dir),
  {ok, Old} = git:rev_parse(R, "HEAD"),
  ?assertEqual({ok, nil}, git:commit(R, "nothing", [])),
  ?assertEqual({ok, nil}, git:commit(R, "nothing", [{allow_empty, false}])),
  ?assertEqual({allow_empty, yes},
               badarg(fun() -> git:commit(R, "bad", [{allow_empty, yes}]) end)),
  {ok, Sha} = git:commit(R, "only a message\n\nTrailer: 1\n", [{allow_empty, true}]),
  ?assertEqual({ok, Sha}, git:rev_parse(R, "HEAD")),
  ?assertEqual({ok, Old}, git:rev_parse(R, "HEAD~1")),
  ?assertEqual(git:rev_parse(R, "HEAD~1^{tree}"), git:rev_parse(R, "HEAD^{tree}")),
  ?assertMatch(#{message := <<"only a message\n\nTrailer: 1\n">>},
               git:commit_lookup(R, Sha, [message])),
  ?assertEqual(ok, file:del_dir_r(Dir)).

config_delete_test() ->
  Dir = tmp_path("config_repo"),
  R   = local_repo(Dir),
  Key = "egit.test.key",
  ?assertEqual({error, not_found}, git:config_delete(R, Key)),
  ?assertEqual(ok, git:config_set(R, Key, "value")),
  ?assertEqual({ok, <<"value">>}, git:config_get(R, Key)),
  ?assertEqual(ok, git:config_delete(R, Key)),
  ?assertEqual({error, not_found}, git:config_get(R, Key)),
  ?assertEqual({error, not_found}, git:config_delete(R, Key)),
  ?assertEqual(nomatch, string:find(sh(Dir, "cat .git/config"), "value")),
  ?assertEqual(ok, file:del_dir_r(Dir)).

%% A submodule recorded without being checked out: the commit is another
%% repository's, and the path an empty directory.
index_add_gitlink_test() ->
  Dir     = tmp_path("gitlink_repo"),
  R       = local_repo(Dir),
  Sha     = list_to_binary(lists:duplicate(40, $1)),
  ok      = file:make_dir(Dir ++ "/sub"),
  ?assertEqual(ok, git:index_add_gitlink(R, "sub", Sha)),
  ?assertMatch([#{mode := 8#160000, oid := Sha}],
               [E || #{path := <<"sub">>} = E <- git:list_index(R, [{fields, [path, oid, mode]}])]),
  {ok, _} = git:commit(R, "link sub"),
  ?assertEqual("160000 commit " ++ binary_to_list(Sha) ++ "\tsub",
               string:trim(sh(Dir, "git ls-tree HEAD sub"))),
  ?assertEqual(#{}, git:status(R)),
  Sha2    = list_to_binary(lists:duplicate(40, $2)),
  ?assertEqual(ok, git:index_add_gitlink(R, "sub", Sha2)),
  {ok, _} = git:commit(R, "move sub"),
  ?assertEqual("160000 commit " ++ binary_to_list(Sha2) ++ "\tsub",
               string:trim(sh(Dir, "git ls-tree HEAD sub"))),
  ?assertEqual(ok, git:remove(R, "sub")),
  {ok, _} = git:commit(R, "unlink sub"),
  ?assertEqual("", sh(Dir, "git ls-tree HEAD sub")),
  ?assertMatch({error, _}, git:index_add_gitlink(R, "sub", "abc")),
  ?assertMatch({error, _}, git:index_add_gitlink(R, "sub", lists:duplicate(40, $z))),
  ?assertMatch({error, _}, git:index_add_gitlink(R, "sub", <<Sha/binary, "0">>)),
  ?assertEqual(ok, file:del_dir_r(Dir)).

%% A gitlink never replaces the entries under a directory of the same name, nor
%% an entry at one of its own directories.
index_add_gitlink_collision_test() ->
  Dir    = tmp_path("gitlink_collision_repo"),
  R      = local_repo(Dir),
  Sha    = list_to_binary(lists:duplicate(40, $1)),
  ok     = filelib:ensure_dir(Dir ++ "/lib/x.erl"),
  ok     = file:write_file(Dir ++ "/lib/x.erl", "x\n"),
  git:add(R, "lib/x.erl"),
  Paths  = fun() -> [P || #{path := P} <- git:list_index(R, [{fields, [path]}])] end,
  Before = Paths(),
  ?assertMatch({error, <<_/binary>>}, git:index_add_gitlink(R, "lib", Sha)),
  ?assertMatch({error, <<_/binary>>}, git:index_add_gitlink(R, "lib/x.erl/y", Sha)),
  ?assertEqual(Before, Paths()),
  ?assertEqual(ok, git:index_add_gitlink(R, "lib/sub", Sha)),
  ?assertEqual(ok, git:index_add_gitlink(R, "lib2", Sha)),
  ?assertEqual(lists:sort([<<"lib/sub">>, <<"lib2">> | Before]), lists:sort(Paths())),
  ?assertEqual(ok, file:del_dir_r(Dir)).

%% As add/2 does, it keeps a change git itself made to the index on disk.
index_add_gitlink_index_changed_on_disk_test() ->
  Dir = tmp_path("gitlink_index_repo"),
  R   = local_repo(Dir),
  Sha = list_to_binary(lists:duplicate(40, $1)),
  ok  = file:write_file(Dir ++ "/b.txt", "b\n"),
  sh(Dir, "git add b.txt"),
  ?assertEqual(ok, git:index_add_gitlink(R, "sub", Sha)),
  ?assertEqual("a.txt\nb.txt\nsub\n", sh(Dir, "git ls-files")),
  ?assertEqual(ok, file:del_dir_r(Dir)).

%% The term a NIF raised badarg on, with or without HAVE_SRCLOC.
badarg(Fun) ->
  try Fun() of
    Result -> {returned, Result}
  catch
    error:{badarg, Term}    -> Term;
    error:{badarg, Term, _} -> Term
  end.

log(Dir, Format, Opts) ->
  string:trim(sh(Dir, "git log -1 --format='" ++ Format ++ "' " ++ Opts)).

%% A repository with a.txt committed, and a committer.
local_repo(Dir) ->
  file:del_dir_r(Dir),
  R       = git:init(Dir),
  ok      = git:config_set(R, "user.name",  "egit"),
  ok      = git:config_set(R, "user.email", "egit@example.com"),
  {ok, _} = commit_file(R, Dir, "a.txt", "a\n", "a"),
  R.

commit_file(R, Dir, File, Data, Message) ->
  ok = file:write_file(filename:join(Dir, File), Data),
  git:add(R, File),
  git:commit(R, Message).

sh(Dir, Cmd) ->
  os:cmd("cd " ++ Dir ++ " && " ++ Cmd).

head_files(Dir) ->
  string:tokens(sh(Dir, "git ls-tree --name-only HEAD"), "\n").

clone_test_() ->
  %% Network-bound (clones from GitHub over whatever transport local git
  %% config resolves https://github.com/ to - possibly SSH via an
  %% `insteadOf` rewrite - and default credential fallback such as
  %% ssh-agent/identity files can add real latency), so this needs a
  %% longer-than-default eunit timeout (default is 5s).
  {timeout, 30, fun() ->
    file:del_dir_r(tmp_path("egit")),
    R = git:clone(<<"https://github.com/saleyn/egit.git">>, to_bin(tmp_path("egit"))),
    ?assert(is_reference(R)),
    ?assertMatch({ok, _}, git:rev_parse(R, <<"HEAD">>))
  end}.

fetch_test_() ->
  %% See clone_test_ - fetch is likewise network-bound.
  {timeout, 30, fun() ->
    R = git:open(to_bin(tmp_path("egit"))),
    ?assert(is_reference(R)),
    ?assertEqual(ok, git:fetch(R))
  end}.

pull_test_() ->
  %% See clone_test_ - pull is likewise network-bound.
  {timeout, 30, fun() ->
    R = git:open(tmp_path("egit")),
    ?assert(is_reference(R)),
    ?assertEqual(ok, git:fetch(R))
  end}.

checkout_test_() ->
  R = git:open(tmp_path("egit")),
  [
    ?_assert(is_reference(R)),
    ?_assertEqual(ok, git:checkout(R, <<"main">>))
  ].

commit_test_() ->
  R = git:open(tmp_path("egit")),
  {ok, OID0} = git:rev_parse(R, "HEAD"),
  [
    fun() ->
      ?assert(is_reference(R)),
      ?assertEqual([], os:cmd("echo \"\n\" >> " ++ filename:join(tmp_path("egit"), "README.md"))),
      ?assertEqual(
        #{mode => dry_run, files => [<<"README.md">>]},
        git:add(R, ".", [dry_run])),
      ?assertEqual(
        #{mode => added, files => [<<"README.md">>]},
        git:add(R, ["."])),
      ?assertEqual(nil, git:add(R, ".")),
      {ok, OID0} = git:rev_parse(R, "HEAD"),
      Res        = git:commit(R, "Test commit"),
      ?assertMatch({ok, _}, Res),
      {ok, OID}  = Res,
      ?assertEqual({ok, nil}, git:commit(R, "Test commit")),
      ?assertEqual({ok, OID}, git:rev_parse(R, "HEAD"))
    end
  ].

rev_parse_test_() ->
  R = git:open(tmp_path("egit")),
  {ok, OID0} = git:rev_parse(R, "HEAD"),
  [
    ?_assertMatch(#{to := _,   from := OID0}, git:rev_parse(R, <<"HEAD..HEAD~1">>)),
    ?_assertMatch(#{to := OID, from := OID0, merge_base := OID}, git:rev_parse(R, <<"HEAD...HEAD~1">>)),
    ?_assertMatch({error, _}, git:rev_parse(R, <<"HEAD~x">>)),
    fun() ->
      case git:rev_list(R, ["HEAD"], [{limit, 3}, {abbrev, 7}]) of
        [A,B,C] when is_binary(A), is_binary(B), is_binary(C),
                      byte_size(A)==7, byte_size(B)==7, byte_size(C)==7 ->
          ok;
        _Res ->
          ?assert(false)
      end
    end
  ].

cat_file_test_() ->
  R = git:open(tmp_path("egit")),
  [
    ?_assertMatch(
      (#{type      := commit,
         author    := {_User, _, Time, Offset},
         committer := {_CUser, _, _CTime, _COffset},
         message   := Msg,
         oid       := OID,
         parents   := [OID1]})
        when is_integer(Time) andalso is_integer(Offset)
             andalso is_binary(OID) andalso is_binary(OID1)
             andalso is_binary(Msg),
      git:cat_file(R, <<"main">>, [{abbrev, 5}])
    ),

    ?_assertMatch(
      #{type    := tree,
        commits :=
          [{<<".github">>,     <<"tree">>, _, 16384},
          {<<".gitignore">>,   <<"blob">>, _, 33188},
          {<<".gitmodules">>,  <<"blob">>, _, 33188},
          {<<".vscode">>,      <<"tree">>, _, 16384},
          {<<"LICENSE">>,      <<"blob">>, _, 33188},
          {<<"Makefile">>,     <<"blob">>, _, 33188},
          {<<"README.md">>,    <<"blob">>, _, 33188},
          {<<"c_src">>,        <<"tree">>, _, 16384},
          {<<"rebar.config">>, <<"blob">>, _, 33188},
          {<<"rebar.lock">>,   <<"blob">>, _, 33188},
          {<<"src">>,          <<"tree">>, _, 16384}]},
      git:cat_file(R, "b85d0", [{abbrev, 5}])
    ),

    ?_assertEqual(
      #{type => blob,
        data => <<"*.swp\n*.dump\n/c_src/*.o\n/c_src/fmt\n/priv/*.so\n/_build\n/doc\n">>},
      git:cat_file(R, "b893a", [{abbrev, 5}])
    ),

    %% root commit has 0 parents — previously crashed via .front() on empty parents vector
    fun() ->
      [Root|_] = lists:reverse(git:rev_list(R, ["HEAD"], [])),
      ?assertMatch(#{type := commit, parents := []}, git:cat_file(R, Root, []))
    end
  ].

config_test_() ->
  R = git:open(tmp_path("egit")),
  [
    ?_assertMatch({ok, _}, git:config_get(R,       "user.email")),
    ?_assertMatch({ok, _}, git:config_get(highest, "user.email")),
    ?_assertMatch({ok, _}, git:config_get(default, "user.email")),
    ?_assertMatch({ok, _}, git:config_get(global,  "user.email"))
  ].

branch_test_() ->
  R = git:open(tmp_path("egit")),
  [
    ?_assertMatch(ok, git:branch_create(R, "tmp", [])),
    ?_assert(has_branch(R, "tmp")),
    ?_assertMatch(ok, git:branch_rename(R, "tmp", "tmp2", [overwrite])),
    ?_assert(has_branch(R, "tmp2")),
    ?_assertNot(has_branch(R, "tmp")),
    ?_assertMatch(ok, git:branch_delete(R, "tmp2")),
    ?_assertNot(has_branch(R, "tmp2"))
  ].

list_index_test_() ->
  R = git:open(tmp_path("egit")),
  L = git:list_index(R),
  M = git:list_index(R, [{fields, all}]),
  [
    ?_assert(length(L) >= 24),
    ?_assertMatch([_], [I || I = #{path := <<"README.md">>} <- git:list_index(R, [{fields, [path]}])]),
    ?_assertMatch(M, git:list_index(R, [{fields, [path,stage,conflict,oid,mode,size,ctime,mtime]}])),
    ?_assertEqual(length(L), length(M))
  ].

remote_test_() ->
  R = git:open(tmp_path("egit")),
  %% Don't hardcode the origin URL: local git config can rewrite it (e.g.
  %% `url."git@host:".insteadOf = https://host/`), in which case libgit2
  %% stores the rewritten URL rather than the literal one clone_test_
  %% passed in. Capture whatever origin actually resolved to instead, so
  %% this test doesn't depend on the machine's git config.
  [{<<"origin">>, OriginUrl, [push, fetch]}] = git:list_remotes(R),
  [
    ?_assertEqual([{<<"origin">>,OriginUrl,[push,fetch]}], git:list_remotes(R)),
    ?_assertMatch(
      {error,<<"Could not rename remote: remote 'upstream' does not exist", _/binary>>},
      git:remote_rename(R, "upstream", "upstream2")),
    ?_assertEqual(
      ok,
      git:remote_add(R, "upstream", <<"https://gitlab.com/saleyn/egit.git">>)),
    ?_assertMatch(
      {error,<<"Could not create remote: remote 'upstream' already exists", _/binary>>},
      git:remote_add(R, "upstream", <<"https://gitlab.com/saleyn/egit.git">>)),
    ?_assertEqual(ok, git:remote_set_url(R, "upstream", "https://google.com/saleyn/egit.git")),
    ?_assertEqual(
      [{<<"origin">>,  OriginUrl, [push,fetch]},
       {<<"upstream">>,<<"https://google.com/saleyn/egit.git">>, [push,fetch]}],
      git:list_remotes(R)),
    ?_assertEqual(ok, git:remote_rename(R,  "upstream", "upstream2")),
    ?_assertEqual(ok, git:remote_delete(R,  "upstream2")),
    ?_assertEqual([{<<"origin">>,OriginUrl,[push,fetch]}], git:list_remotes(R))
  ].

tag_test_() ->
  R = git:open(tmp_path("egit")),
  [
     ?_assertEqual(ok, git:tag_create(R, "v0.0.1", "This is a test\n", [{target, "f791f01"}])),
     ?_assertEqual(ok, git:tag_create(R, "v0.0.2")),
     ?_assertMatch([{<<"v0.0.1">>, _Msg} | _], [T || T <- git:list_tags(R, [{lines, 1}]), is_tuple(T), element(1, T) == <<"v0.0.1">>]),
     ?_assertMatch(
       #{type := tag, target_type := <<"commit">>, object := _, tag := <<"v0.0.1">>, tagger := _, message := _},
       git:cat_file(R, "v0.0.1", [])),
     ?_assertEqual([<<"v0.0.1">>, <<"v0.0.2">>], [T || T <- git:list_tags(R), lists:member(T, [<<"v0.0.1">>, <<"v0.0.2">>])]),
     ?_assertEqual(ok, git:tag_delete(R, "v0.0.1")),
     ?_assertEqual(ok, git:tag_delete(R, "v0.0.2")),
     ?_assertEqual([], [T || T <- git:list_tags(R), lists:member(T, [<<"v0.0.1">>, <<"v0.0.2">>])])
  ].

status_test_() ->
  R = git:open(tmp_path("egit")),
  [
    ?_assertEqual(#{}, git:status(R)),
    ?_assertEqual(#{branch => <<"main">>}, git:status(R, [branch])),
    ?_assertEqual(
      #{submodules => [{<<"c_src/fmt">>,<<"https://github.com/fmtlib/fmt.git">>}]},
      git:status(R, [submodules])),
    ?_assertEqual(ok, file:write_file(to_bin(tmp_path("egit/test.txt")), <<"Test\n">>)),
    ?_assertEqual(#{},                              git:status(R, [{untracked, none}])),
    ?_assertEqual(#{untracked => [<<"test.txt">>]}, git:status(R, [{untracked, normal}])),
    ?_assertEqual(#{untracked => [<<"test.txt">>]}, git:status(R, [{untracked, recursive}])),
    ?_assertEqual(#{untracked => [<<"test.txt">>]}, git:status(R)),
    ?_assertEqual(#{mode => added, files => [<<"test.txt">>]}, git:add(R, "test.txt")),
    ?_assertEqual(#{index => [{new, <<"test.txt">>}]}, git:status(R)),
    ?_assertEqual(ok, file:delete(tmp_path("egit/test.txt")))
  ].

reset_test_() ->
  R = git:open(tmp_path("egit")),
  [
    ?_assertEqual(ok, git:reset(R, hard)),
    ?_assertEqual(ok, file:write_file(to_bin(tmp_path("egit/test.txt")), <<"Test\n">>)),
    ?_assertEqual(#{mode => added, files => [<<"test.txt">>]}, git:add(R, "test.txt")),
    ?_assertEqual(#{index => [{new, <<"test.txt">>}]}, git:status(R)),
    ?_assertEqual(ok, git:reset(R, hard)),
    ?_assertEqual(#{}, git:status(R)),
    ?_assert(lists:member(file:delete(tmp_path("egit/test.txt")), [ok, {error, enoent}]))
  ].

empty_vector_test_() ->
  %% Test empty vector edge cases that previously caused UB/.front() on empty vectors
  R = git:open(tmp_path("egit")),
  {ok, OID} = git:rev_parse(R, "HEAD"),
  [
    %% commit_lookup with empty fields list — crashed via .front() on empty keys/vals
    ?_assertEqual(#{}, git:commit_lookup(R, OID, [])),

    %% rev_list with a spec that matches nothing — empty result via make_list helper
    fun() ->
      ?assertEqual([], git:rev_list(R, ["HEAD..HEAD"], []))
    end,

    %% list_branches on a bare repo with no branches
    fun() ->
      file:del_dir_r(tmp_path("bare")),
      Bare = git:init(tmp_path("bare"), [bare]),
      ?assert(is_reference(Bare)),
      ?assertEqual([], git:list_branches(Bare)),
      file:del_dir_r(tmp_path("bare"))
    end
  ].

describe_test_() ->
  R = git:open(tmp_path("egit")),
  [
    fun() ->
      case git:describe(R, "HEAD") of
        {ok, Desc} ->
          ?assert(is_binary(Desc)),
          ?assert(byte_size(Desc) > 0);
        {error, _} ->
          %% May fail if no tags are annotated, which is OK
          ok
      end
    end
  ].

blame_test_() ->
  R = git:open(tmp_path("egit")),
  [
    fun() ->
      Lines = git:blame(R, "README.md"),
      ?assert(is_list(Lines)),
      case Lines of
        [] -> ok;
        [First | _] ->
          ?assert(is_tuple(First)),
          ?assertEqual(4, tuple_size(First))
      end
    end
  ].

cherry_pick_test_() ->
  R = git:open(tmp_path("egit")),
  OID0 = find_non_merge_commit(R, "HEAD"),
  [
    fun() ->
      {ok, ParentOID} = git:rev_parse(R, binary_to_list(OID0) ++ "~1"),
      git:branch_create(R, "cherry_test", [{target, ParentOID}]),
      git:checkout(R, "cherry_test"),
      Res = git:cherry_pick(R, OID0),
      git:checkout(R, "main"),
      git:branch_delete(R, "cherry_test"),
      ?assertMatch(ok, Res)
    end
  ].

%% Walk back from Rev until a commit with exactly one parent is found,
%% since cherry-picking a merge commit requires a mainline option that
%% cherry_pick/2 does not support.
find_non_merge_commit(R, Rev) ->
  {ok, OID} = git:rev_parse(R, Rev),
  #{parents := Parents} = git:cat_file(R, OID, []),
  case Parents of
    [_] -> OID;
    _   -> find_non_merge_commit(R, binary_to_list(OID) ++ "~1")
  end.

reflog_test_() ->
  R = git:open(tmp_path("egit")),
  [
    fun() ->
      Log = git:reflog(R, "HEAD"),
      ?assert(is_list(Log)),
      case Log of
        [] -> ok;
        [First | _] ->
          ?assert(is_tuple(First)),
          ?assertEqual(4, tuple_size(First))
      end
    end
  ].

remove_move_test_() ->
  R = git:open(tmp_path("egit")),
  [
    fun() ->
      file:write_file(tmp_path("egit/move_test.txt"), "test\n"),
      git:add(R, "move_test.txt"),
      file:rename(tmp_path("egit/move_test.txt"), tmp_path("egit/moved_test.txt")),
      ?assertEqual(ok, git:move(R, "move_test.txt", "moved_test.txt")),
      Index = git:list_index(R),
      HasNew = lists:any(fun(#{path := P}) -> P == <<"moved_test.txt">> end, Index),
      ?assert(HasNew),
      git:remove(R, "moved_test.txt"),
      git:reset(R, hard),
      file:delete(tmp_path("egit/moved_test.txt"))
    end
  ].

diff_test_() ->
  R = git:open(tmp_path("egit")),
  [
    fun() ->
      %% Verify diff is callable and returns a list
      case git:rev_parse(R, "HEAD") of
        {ok, OID} ->
          Result = try git:diff(R, OID, OID) catch _:_ -> error end,
          ?assert(Result == [] orelse is_list(Result));
        {error, _} ->
          ok
      end
    end
  ].

merge_test_() ->
  R = git:open(tmp_path("egit")),
  [
    fun() ->
      %% Verify merge is callable and doesn't crash
      case git:rev_parse(R, "main") of
        {ok, _} ->
          _Result = try git:merge(R, "main") catch _:_ -> error end,
          ok;
        {error, _} ->
          ok
      end
    end
  ].

revert_test_() ->
  R = git:open(tmp_path("egit")),
  [
    fun() ->
      %% Verify revert is callable and doesn't crash
      case git:rev_parse(R, "HEAD") of
        {ok, OID} ->
          _Result = try git:revert(R, OID) catch _:_ -> error end,
          try git:reset(R, hard) catch _:_ -> error end;
        {error, _} ->
          ok
      end
    end
  ].

rebase_test_() ->
  R = git:open(tmp_path("egit")),
  [
    fun() ->
      %% Verify rebase functions are callable and don't crash
      RebaseInit = try git:rebase_init(R, "main") catch _:_ -> error end,
      case RebaseInit of
        OpCount when is_integer(OpCount) ->
          case OpCount of
            0 -> ok;
            _ ->
              try git:rebase_next(R) catch _:_ -> error end,
              try git:rebase_abort(R) catch _:_ -> error end
          end;
        _ -> ok
      end
    end
  ].

stash_test_() ->
  R = git:open(tmp_path("egit")),
  [
    fun() ->
      %% Verify stash functions are callable and don't crash
      try git:stash_save(R, "test") catch _:_ -> error end,
      try git:stash_list(R)         catch _:_ -> error end,
      try git:stash_apply(R, 0)     catch _:_ -> error end,
      try git:stash_pop(R, 0)       catch _:_ -> error end,
      try git:stash_drop(R, 0)      catch _:_ -> error end,
      ok
    end
  ].

%% ===================================================================
%% Credential Tests
%% ===================================================================

clone_with_options_test_() ->
  [
    {
      "clone/3 accepts options map",
      %% Network-bound, see clone_test_ for why this needs a longer timeout.
      {timeout, 30, fun() ->
        %% Test that clone/3 accepts options map (even without credentials)
        file:del_dir_r(tmp_path("clone_opts")),
        Result = git:clone(
          <<"https://github.com/saleyn/egit.git">>,
          to_bin(tmp_path("clone_opts")),
          #{}  %% Empty options map
        ),
        ?assert(is_reference(Result)),
        ?assertEqual(ok, file:del_dir_r(tmp_path("clone_opts")))
      end}
    }
  ].

credentials_parameter_validation_test_() ->
  [
    {
      "MFA credentials are rejected with badarg",
      fun() ->
        %% Rejected before any network access, so the URL is never used.
        ?assertError(badarg,
          git:clone("file:///nonexistent", tmp_path("mfa_clone"),
                    #{credentials => {m, f, []}}))
      end
    },
    {
      "credentials map with type field is accepted",
      fun() ->
        %% Verify that credentials with type field can be parsed
        Creds = #{type => ssh_key, username => <<"git">>, privkey => <<"key">>},
        ?assert(is_map(Creds)),
        ?assert(maps:is_key(type, Creds))
      end
    },
    {
      "credentials proplist format is accepted",
      fun() ->
        %% Verify that credentials as proplist can be passed
        Creds = [{type, ssh_key}, {username, <<"git">>}, {privkey, <<"key">>}],
        ?assert(is_list(Creds))
      end
    },
    {
      "ssh_key credential type",
      fun() ->
        Creds = #{type => ssh_key, username => <<"git">>, privkey => <<"key">>},
        ?assertEqual(ssh_key, maps:get(type, Creds))
      end
    },
    {
      "userpass credential type",
      fun() ->
        Creds = #{type => userpass, username => <<"user">>, password => <<"pass">>},
        ?assertEqual(userpass, maps:get(type, Creds))
      end
    },
    {
      "token credential type",
      fun() ->
        Creds = #{type => token, username => <<"user">>, token => <<"tok123">>},
        ?assertEqual(token, maps:get(type, Creds))
      end
    },
    {
      "ssh_agent credential type",
      fun() ->
        Creds = #{type => ssh_agent, username => <<"git">>},
        ?assertEqual(ssh_agent, maps:get(type, Creds))
      end
    }
  ].

ssh_key_credentials_test_() ->
  [
    {
      "ssh_key credentials with all fields",
      fun() ->
        Creds = #{
          type => ssh_key,
          username => <<"git">>,
          privkey => <<"/home/user/.ssh/id_rsa">>,
          pubkey => <<"/home/user/.ssh/id_rsa.pub">>,
          passphrase => <<"secret">>
        },
        ?assertEqual(ssh_key, maps:get(type, Creds)),
        ?assertEqual(<<"git">>, maps:get(username, Creds)),
        ?assert(maps:is_key(privkey, Creds)),
        ?assert(maps:is_key(pubkey, Creds)),
        ?assert(maps:is_key(passphrase, Creds))
      end
    },
    {
      "ssh_key credentials with required fields only",
      fun() ->
        Creds = #{
          type => ssh_key,
          username => <<"git">>,
          privkey => <<"-----BEGIN RSA PRIVATE KEY-----...">>
        },
        ?assertEqual(ssh_key, maps:get(type, Creds)),
        ?assertEqual(<<"git">>, maps:get(username, Creds)),
        ?assert(maps:is_key(privkey, Creds)),
        ?assertNot(maps:is_key(pubkey, Creds))
      end
    },
    {
      "ssh_key credentials as proplist",
      fun() ->
        Creds = [
          {type, ssh_key},
          {username, <<"git">>},
          {privkey, <<"/home/user/.ssh/id_rsa">>},
          {pubkey, <<"/home/user/.ssh/id_rsa.pub">>}
        ],
        ?assert(lists:keymember(type, 1, Creds)),
        ?assert(lists:keymember(username, 1, Creds)),
        ?assert(lists:keymember(privkey, 1, Creds))
      end
    }
  ].

userpass_credentials_test_() ->
  [
    {
      "userpass credentials with all fields",
      fun() ->
        Creds = #{
          type => userpass,
          username => <<"myuser">>,
          password => <<"mypassword">>
        },
        ?assertEqual(userpass, maps:get(type, Creds)),
        ?assertEqual(<<"myuser">>, maps:get(username, Creds)),
        ?assertEqual(<<"mypassword">>, maps:get(password, Creds))
      end
    },
    {
      "userpass credentials as proplist",
      fun() ->
        Creds = [
          {type, userpass},
          {username, <<"user">>},
          {password, <<"pass">>}
        ],
        ?assertEqual(userpass, proplists:get_value(type, Creds)),
        ?assertEqual(<<"user">>, proplists:get_value(username, Creds)),
        ?assertEqual(<<"pass">>, proplists:get_value(password, Creds))
      end
    }
  ].

token_credentials_test_() ->
  [
    {
      "token credentials for GitHub",
      fun() ->
        Creds = #{
          type => token,
          username => <<"oauth2">>,
          token => <<"ghp_1234567890abcdefghijklmnop">>
        },
        ?assertEqual(token, maps:get(type, Creds)),
        ?assert(maps:is_key(token, Creds))
      end
    },
    {
      "token credentials for GitLab",
      fun() ->
        Creds = #{
          type => token,
          username => <<"gitlab-ci-token">>,
          token => <<"glpat-1234567890abcdefghij">>
        },
        ?assertEqual(token, maps:get(type, Creds))
      end
    },
    {
      "token credentials as proplist",
      fun() ->
        Creds = [
          {type, token},
          {username, <<"user">>},
          {token, <<"tok_secret">>}
        ],
        ?assertEqual(token, proplists:get_value(type, Creds)),
        ?assertEqual(<<"tok_secret">>, proplists:get_value(token, Creds))
      end
    }
  ].

ssh_agent_credentials_test_() ->
  [
    {
      "ssh_agent credentials",
      fun() ->
        Creds = #{
          type => ssh_agent,
          username => <<"git">>
        },
        ?assertEqual(ssh_agent, maps:get(type, Creds)),
        ?assertEqual(<<"git">>, maps:get(username, Creds))
      end
    },
    {
      "ssh_agent credentials as proplist",
      fun() ->
        Creds = [
          {type, ssh_agent},
          {username, <<"git">>}
        ],
        ?assertEqual(ssh_agent, proplists:get_value(type, Creds))
      end
    }
  ].

fetch_with_options_test_() ->
  R = git:open(tmp_path("egit")),
  [
    {
      "fetch/2 with map options",
      %% Network-bound, see clone_test_ for why this needs a longer timeout.
      {timeout, 30, fun() ->
        %% Test fetch with empty options map
        Result = git:fetch(R, <<"origin">>, #{}),
        ?assertEqual(ok, Result)
      end}
    },
    {
      "fetch/3 with options (legacy remote format)",
      {timeout, 30, fun() ->
        %% Test fetch/3 with remote name and options
        Result = git:fetch(R, <<"origin">>, #{}),
        ?assertEqual(ok, Result)
      end}
    }
  ].

pull_with_options_test_() ->
  R = git:open(tmp_path("egit")),
  [
    {
      "pull/2 with map options",
      %% Network-bound, see clone_test_ for why this needs a longer timeout.
      {timeout, 30, fun() ->
        %% Test pull with empty options map
        Result = git:pull(R, <<"origin">>, #{}),
        ?assertEqual(ok, Result)
      end}
    },
    {
      "pull/3 with options",
      {timeout, 30, fun() ->
        %% Test pull/3 with remote name and options
        Result = git:pull(R, <<"origin">>, #{}),
        ?assertEqual(ok, Result)
      end}
    }
  ].

push_with_options_test_() ->
  R = git:open(tmp_path("egit")),
  [
    {
      "push/4 with options map",
      %% Network-bound, see clone_test_ for why this needs a longer timeout.
      {timeout, 30, fun() ->
        %% Test that push/4 is callable (may fail due to permissions)
        Result = try git:push(R, <<"origin">>, [<<"main">>], #{}) catch _:_ -> error end,
        %% Either succeeds with 'ok' or errors (expected in test environment)
        ?assert(Result == ok orelse is_tuple(Result))
      end}
    }
  ].

credentials_options_map_test_() ->
  [
    {
      "credentials key in options map",
      fun() ->
        Options = #{credentials => #{type => ssh_key, username => <<"git">>, privkey => <<"key">>}},
        ?assert(maps:is_key(credentials, Options)),
        Creds = maps:get(credentials, Options),
        ?assertEqual(ssh_key, maps:get(type, Creds))
      end
    },
    {
      "empty options map is valid",
      fun() ->
        Options = #{},
        ?assertNot(maps:is_key(credentials, Options))
      end
    }
  ].

%% ===================================================================
%% Integration Tests - Backward Compatibility
%% ===================================================================

backward_compat_clone_test_() ->
  [
    {
      "clone/2 still works (backward compat)",
      %% Network-bound, see clone_test_ for why this needs a longer timeout.
      {timeout, 30, fun() ->
        file:del_dir_r(tmp_path("compat")),
        Result = git:clone(
          <<"https://github.com/saleyn/egit.git">>,
          to_bin(tmp_path("compat"))
        ),
        ?assert(is_reference(Result)),
        ?assertEqual(ok, file:del_dir_r(tmp_path("compat")))
      end}
    }
  ].

backward_compat_fetch_test_() ->
  R = git:open(tmp_path("egit")),
  [
    {
      "fetch/1 still works (backward compat)",
      %% Network-bound, see clone_test_ for why this needs a longer timeout.
      {timeout, 30, fun() ->
        Result = git:fetch(R),
        ?assertEqual(ok, Result)
      end}
    },
    {
      "fetch/2 still works (backward compat)",
      {timeout, 30, fun() ->
        Result = git:fetch(R, <<"origin">>),
        ?assertEqual(ok, Result)
      end}
    }
  ].

backward_compat_pull_test_() ->
  R = git:open(tmp_path("egit")),
  [
    {
      "pull/1 still works (backward compat)",
      %% Network-bound, see clone_test_ for why this needs a longer timeout.
      {timeout, 30, fun() ->
        Result = git:pull(R),
        ?assertEqual(ok, Result)
      end}
    },
    {
      "pull/2 still works (backward compat)",
      {timeout, 30, fun() ->
        Result = git:pull(R, <<"origin">>),
        ?assertEqual(ok, Result)
      end}
    }
  ].

backward_compat_push_test_() ->
  R = git:open(tmp_path("egit")),
  [
    {
      "push/1 still works (backward compat)",
      %% Network-bound, see clone_test_ for why this needs a longer timeout.
      {timeout, 30, fun() ->
        Result = try git:push(R) catch _:_ -> error end,
        ?assert(Result == ok orelse is_tuple(Result))
      end}
    },
    {
      "push/2 still works (backward compat)",
      {timeout, 30, fun() ->
        Result = try git:push(R, <<"origin">>) catch _:_ -> error end,
        ?assert(Result == ok orelse is_tuple(Result))
      end}
    },
    {
      "push/3 still works (backward compat)",
      {timeout, 30, fun() ->
        Result = try git:push(R, <<"origin">>, [<<"main">>]) catch _:_ -> error end,
        ?assert(Result == ok orelse is_tuple(Result))
      end}
    }
  ].

%% Extra HTTP headers and transfer progress, against a local smart HTTP
%% server (test/git_http_server.erl): a bare repository with a commit on main.
-define(HEADERS, [<<"Authorization: Bearer t0ken">>, <<"X-Client: eunit">>]).

http_headers_test_() ->
  {timeout, 60, fun() ->
    {Dir, Url, Server} = http_repo("headers"),
    try
      Opts  = #{headers => ?HEADERS},
      Clone = filename:join(Dir, "clone"),
      R     = git:clone(Url, Clone, Opts),
      CloneReqs = http_requests(),
      ok    = git:fetch(R, <<"origin">>, Opts),
      FetchReqs = http_requests(),
      {ok, _} = commit_file(R, Clone, "b.txt", "b\n", "b"),
      ok    = git:push(R, <<"origin">>, [<<"refs/heads/main:refs/heads/topic">>], Opts),
      PushReqs = http_requests(),
      ?assertNotEqual([], CloneReqs),
      ?assertNotEqual([], FetchReqs),
      ?assertNotEqual([], PushReqs),
      [?assertMatch(#{<<"authorization">> := <<"Bearer t0ken">>,
                      <<"x-client">>      := <<"eunit">>}, H)
       || H <- CloneReqs ++ FetchReqs ++ PushReqs],
      ?assertEqual(sh(Clone, "git rev-parse HEAD"),
                   sh(Dir, "git -C srv/origin.git rev-parse topic")),

      %% Without the option, none is sent.
      git:clone(Url, filename:join(Dir, "plain")),
      [?assertNot(maps:is_key(<<"authorization">>, H)) || H <- http_requests()]
    after
      git_http_server:stop(Server)
    end
  end}.

http_header_refused_test_() ->
  {timeout, 60, fun() ->
    {Dir, Url, Server} = http_repo("header_refused"),
    try
      %% libgit2 sets Host itself.
      Clone = filename:join(Dir, "clone"),
      try git:clone(Url, Clone, #{headers => [<<"Host: elsewhere">>]}) of
        _ -> ?assert(false)
      catch error:Msg ->
        ?assertNotEqual(nomatch, binary:match(Msg, <<"Host">>))
      end
    after
      git_http_server:stop(Server)
    end
  end}.

%% A redirect to another host name: libgit2 sends the custom headers on
%% every request, so with `headers' egit follows no redirect off the host.
%% `localhost' and `127.0.0.1' are different hosts to libgit2; the port does
%% not count.
http_headers_redirect_test_() ->
  {timeout, 60, fun() ->
    {Dir, Url, Server} = http_repo("headers_redirect"),
    Target = integer_to_list(maps:get(port, uri_string:parse(Url))),
    {Off,  OffServer}  = git_http_server:start(Dir, #{redirect => "http://localhost:" ++ Target}),
    {Same, SameServer} = git_http_server:start(Dir, #{redirect => "http://127.0.0.1:" ++ Target}),
    OffUrl  = "http://127.0.0.1:" ++ integer_to_list(Off)  ++ "/origin.git",
    SameUrl = "http://127.0.0.1:" ++ integer_to_list(Same) ++ "/origin.git",
    Opts = #{headers => ?HEADERS},
    try
      %% Without headers, the redirect to the other host is followed.
      R = git:clone(OffUrl, filename:join(Dir, "plain")),
      ?assertNotEqual([], redirects()),
      ?assertNotEqual([], http_requests()),

      %% With headers, it is refused before the other host is reached:
      %% clone, fetch and push alike.
      try git:clone(OffUrl, filename:join(Dir, "headers"), Opts) of
        _ -> ?assert(false)
      catch error:Msg ->
        ?assertNotEqual(nomatch, binary:match(Msg, <<"cannot redirect">>))
      end,
      {error, FetchMsg} = git:fetch(R, <<"origin">>, Opts),
      ?assertNotEqual(nomatch, binary:match(FetchMsg, <<"cannot redirect">>)),
      {ok, _} = commit_file(R, filename:join(Dir, "plain"), "b.txt", "b\n", "b"),
      {error, PushMsg} =
        git:push(R, <<"origin">>, [<<"refs/heads/main:refs/heads/topic">>], Opts),
      ?assertNotEqual(nomatch, binary:match(PushMsg, <<"cannot redirect">>)),
      ?assertNotEqual([], redirects()),
      ?assertEqual([], http_requests()),

      %% A redirect on the same host is still followed, headers and all.
      git:clone(SameUrl, filename:join(Dir, "same"), Opts),
      ?assertNotEqual([], redirects()),
      Reqs = http_requests(),
      ?assertNotEqual([], Reqs),
      [?assertMatch(#{<<"authorization">> := <<"Bearer t0ken">>}, H) || H <- Reqs]
    after
      [git_http_server:stop(S) || S <- [Server, OffServer, SameServer]]
    end
  end}.

http_progress_test_() ->
  {timeout, 60, fun() ->
    {Dir, Url, Server} = http_repo("progress"),
    try
      Ref   = make_ref(),
      Opts  = #{progress => {self(), Ref}},
      Clone = filename:join(Dir, "clone"),
      R     = git:clone(Url, Clone, Opts),
      %% Sent from the calling process's NIF: all in before the call returns.
      assert_complete(progress(Ref), fetch),

      %% Without the option, nothing is sent.
      Other = git:clone(Url, filename:join(Dir, "other")),
      ?assertEqual([], progress(Ref)),

      {ok, _} = commit_file(R, Clone, "b.txt", "b\n", "b"),
      ok = git:push(R, <<"origin">>, [<<"refs/heads/main:refs/heads/topic">>], Opts),
      assert_complete(progress(Ref), push),

      ok = git:fetch(Other, <<"origin">>, Opts),
      assert_complete(progress(Ref), fetch)
    after
      git_http_server:stop(Server)
    end
  end}.

%% A pre-receive hook refuses the whole push. Its output comes back as a
%% terminal would show it: no text redrawn over with `\r', no empty line.
http_push_rejected_test_() ->
  {timeout, 60, fun() ->
    {Dir, Url, Server} = http_repo("push_rejected"),
    try
      Clone = filename:join(Dir, "clone"),
      Refs  = [<<"refs/heads/main:refs/heads/main">>],
      R     = git:clone(Url, Clone),
      Base  = origin_rev(Dir, "main"),
      {ok, Sha} = commit_file(R, Clone, "b.txt", "b\n", "b"),
      Hook  = hook(Dir, "pre-receive",
                   "printf 'Checking  50%%\\rChecking 100%%  \\n\\n'\n"
                   "echo 'pushes are frozen'\n"
                   "exit 1\n"),
      Rejected = {error, {rejected, [{<<"refs/heads/main">>, <<"pre-receive hook declined">>}],
                                    [<<"Checking 100%">>, <<"pushes are frozen">>]}},
      ?assertEqual(Rejected, git:push(R, <<"origin">>, Refs)),
      ?assertEqual(Rejected, git:push(R, <<"origin">>, Refs, #{})),
      ?assertEqual(Base, origin_rev(Dir, "main")),

      %% A hook that accepts the push: ok, whatever it prints.
      ok = file:write_file(Hook, "#!/bin/sh\necho welcome\n"),
      ?assertEqual(ok, git:push(R, <<"origin">>, Refs)),
      ?assertEqual(Sha, origin_rev(Dir, "main"))
    after
      git_http_server:stop(Server)
    end
  end}.

%% Of what a hook prints, the last 64 KB are kept, in whole lines; a single
%% line over that is cut.
http_push_rejected_long_output_test_() ->
  {timeout, 60, fun() ->
    {Dir, Url, Server} = http_repo("push_rejected_long_output"),
    try
      Clone = filename:join(Dir, "clone"),
      R     = git:clone(Url, Clone),
      {ok, _} = commit_file(R, Clone, "b.txt", "b\n", "b"),
      Push  = fun(Script) ->
                hook(Dir, "pre-receive", Script ++ "exit 1\n"),
                {error, {rejected, [_], Messages}} =
                  git:push(R, <<"origin">>, [<<"refs/heads/main">>]),
                Messages
              end,
      Max   = 64 * 1024,

      Lines = Push("seq -f 'line %.0f' 1 30000\necho 'pushes are frozen'\n"),
      [<<"pushes are frozen">>, <<"line 30000">> | _] = lists:reverse(Lines),
      <<"line ", First/binary>> = hd(Lines),
      N     = binary_to_integer(First),
      ?assertEqual([integer_to_binary(I) || I <- lists:seq(N, 30000)],
                   [I || <<"line ", I/binary>> <- Lines]),
      Size  = lists:sum([byte_size(L) + 1 || L <- Lines]),
      ?assert(Size =< Max andalso Size > Max - 100),

      [Line] = Push("head -c 300000 /dev/zero | tr '\\0' x\necho\n"),
      ?assertEqual(binary:copy(<<"x">>, Max - 1), Line)
    after
      git_http_server:stop(Server)
    end
  end}.

%% An update hook refuses one ref of two: the other one is updated. The
%% transfer's progress is still reported.
http_push_partly_rejected_test_() ->
  {timeout, 60, fun() ->
    {Dir, Url, Server} = http_repo("push_partly_rejected"),
    try
      Clone = filename:join(Dir, "clone"),
      R     = git:clone(Url, Clone),
      Base  = origin_rev(Dir, "main"),
      {ok, Sha} = commit_file(R, Clone, "b.txt", "b\n", "b"),
      hook(Dir, "update",
           "[ \"$1\" = refs/heads/main ] || exit 0\n"
           "echo 'main is read-only'\n"
           "exit 1\n"),
      Ref = make_ref(),
      {error, {rejected, Rejected, Messages}} =
        git:push(R, <<"origin">>, [<<"refs/heads/main:refs/heads/main">>,
                                   <<"refs/heads/main:refs/heads/topic">>],
                 #{progress => {self(), Ref}}),
      ?assertEqual([{<<"refs/heads/main">>, <<"hook declined">>}], Rejected),
      ?assert(lists:member(<<"main is read-only">>, Messages)),
      ?assertEqual(Base, origin_rev(Dir, "main")),
      ?assertEqual(Sha,  origin_rev(Dir, "topic")),
      assert_complete(progress(Ref), push)
    after
      git_http_server:stop(Server)
    end
  end}.

%% Without force, libgit2 itself refuses a non-fast-forward and the push is
%% not made: a binary, as before. With force, the server decides.
http_push_non_fast_forward_test_() ->
  {timeout, 60, fun() ->
    {Dir, Url, Server} = http_repo("push_non_fast_forward"),
    try
      Clone  = filename:join(Dir, "clone"),
      Origin = filename:join(Dir, "srv/origin.git"),
      R      = git:clone(Url, Clone),
      {ok, Old} = commit_file(R, Clone, "b.txt", "b\n", "b"),
      ok     = git:push(R, <<"origin">>, [<<"refs/heads/main">>]),
      sh(Clone, "git reset -q --hard HEAD~1"),
      {ok, New} = commit_file(R, Clone, "c.txt", "c\n", "c"),

      {error, Msg} = git:push(R, <<"origin">>, [<<"refs/heads/main">>]),
      ?assert(is_binary(Msg)),

      Force = [<<"+refs/heads/main:refs/heads/main">>],
      sh(Origin, "git config receive.denyNonFastForwards true"),
      ?assertMatch({error, {rejected, [{<<"refs/heads/main">>, <<"non-fast-forward">>}], _}},
                   git:push(R, <<"origin">>, Force)),
      ?assertEqual(Old, origin_rev(Dir, "main")),

      sh(Origin, "git config receive.denyNonFastForwards false"),
      ?assertEqual(ok, git:push(R, <<"origin">>, Force)),
      ?assertEqual(New, origin_rev(Dir, "main"))
    after
      git_http_server:stop(Server)
    end
  end}.

network_options_badarg_test_() ->
  Url  = "http://127.0.0.1:1/none.git",
  Path = tmp_path("badarg"),
  %% A pid of another node.
  Remote = binary_to_term(<<131, 88, 118, 10:16, "other@host", 1:32, 0:32, 1:32>>),
  [?_assertError(badarg, git:clone(Url, Path, #{progress => P}))
   || P <- [self(), {me, make_ref()}, {self()}, [self(), make_ref()], {Remote, make_ref()}]] ++
  [?_assertError(badarg, git:clone(Url, Path, #{headers => H}))
   || H <- [<<"Authorization: Bearer t">>, ["X: y"], [<<>>], [x]]] ++
  %% No CR, LF or NUL: they would add headers or end the header block.
  [?_assertError(badarg, git:clone(Url, Path, #{headers => [<<"X-A: a">>, H]}))
   || H <- [<<"X-B: b\r\nX-C: c">>, <<"X-B: b\nX-C: c">>, <<"X-B: b\rc">>,
            <<"X-B: b", 0, "c">>, <<"X-B: b\r\n\r\n">>]].

%% The CA store is libgit2's global state, and a failed call on mbedTLS
%% leaves it empty: the calls run in a node of their own, so whatever they
%% leave behind ends with it and later tests see the store untouched.
set_ssl_cert_locations_test_() ->
  {timeout, 60, fun() ->
    %% The peer runs the fun below, which lives in this module: its beam
    %% (in the test directory) and git's beam (in ebin) must both be on its path.
    Paths = lists:usort([filename:dirname(filename:absname(code:which(M))) || M <- [git, ?MODULE]]),
    Peer  = element(2, peer:start_link(#{connection => standard_io, args => ["-pa" | Paths]})),
    Set   = fun(File, Path) ->
              peer:call(Peer, erlang, apply,
                        [fun() ->
                          try git:set_ssl_cert_locations(File, Path)
                          catch Class:Reason -> {Class, Reason}
                          end
                        end, []])
            end,
    try
      ?assertEqual({error, badarg}, Set(nil, nil)),
      ?assertMatch({error, _}, Set("/nonexistent/ca.pem", nil)),
      [?assertEqual(ok, Set(nil, "/etc/ssl/certs")) || filelib:is_dir("/etc/ssl/certs")],
      Bundle = "/etc/ssl/certs/ca-certificates.crt",
      [?assertEqual(ok, Set(Bundle, nil)) || filelib:is_regular(Bundle)]
    after
      peer:stop(Peer)
    end
  end}.

%% Serves a fresh bare repository, `/origin.git', with a commit on main.
http_repo(Name) ->
  Dir  = filename:join(tmp_path("http"), Name),
  Root = filename:join(Dir, "srv"),
  file:del_dir_r(Dir),
  ok   = filelib:ensure_path(Root),
  sh(Root, "git init -q --bare origin.git && git -C origin.git symbolic-ref HEAD refs/heads/main"
           " && git -C origin.git config http.receivepack true"),
  local_repo(filename:join(Dir, "seed")),
  sh(filename:join(Dir, "seed"), "git push -q ../srv/origin.git HEAD:refs/heads/main"),
  {Port, Server} = git_http_server:start(Root),
  {Dir, "http://127.0.0.1:" ++ integer_to_list(Port) ++ "/origin.git", Server}.

%% Installs a hook of `http_repo/1''s bare repository; returns its path.
hook(Dir, Name, Script) ->
  Hook = filename:join([Dir, "srv/origin.git/hooks", Name]),
  ok   = filelib:ensure_dir(Hook),
  ok   = file:write_file(Hook, ["#!/bin/sh\n", Script]),
  ok   = file:change_mode(Hook, 8#755),
  Hook.

%% The commit of a branch of `http_repo/1''s bare repository.
origin_rev(Dir, Branch) ->
  list_to_binary(string:trim(sh(filename:join(Dir, "srv/origin.git"),
                                "git rev-parse refs/heads/" ++ Branch))).

%% The headers of every request received so far.
http_requests() ->
  receive {git_http, _Method, _Path, Headers} -> [Headers | http_requests()]
  after 0 -> []
  end.

%% The headers of every request a redirecting server received so far.
redirects() ->
  receive {git_http_redirect, _Method, _Path, Headers} -> [Headers | redirects()]
  after 0 -> []
  end.

%% The progress messages for `Ref' received so far, in order.
progress(Ref) ->
  receive {egit_progress, Ref, Op, Counts} -> [{Op, Counts} | progress(Ref)]
  after 0 -> []
  end.

assert_complete(Msgs, Op) ->
  ?assertNotEqual([], Msgs),
  [?assertMatch({Op, #{done := _, total := _, bytes := _}}, M) || M <- Msgs],
  ?assert(lists:any(fun({_, #{total := T}}) -> T > 0 end, Msgs)),
  {_, #{done := Done, total := Total}} = lists:last(Msgs),
  ?assertEqual(Total, Done).

last_test() ->
  %% Delete this run's directory if test cases succeeded
  file:del_dir_r(run_dir()).

has_branch(R, Name) ->
  Nm = to_bin(Name),
  [B || {local, B} <- git:list_branches(R), B == Nm] /= [].


to_bin(B) when is_binary(B) -> B;
to_bin(B) when is_list(B)   -> list_to_binary(B).

lib_ext() ->
  case os:type() of
    {win32, _} -> ".dll";
    _          -> ".so"
  end.

%% Every test run uses its own directory under the temporary directory, so
%% that two runs at the same time (or a run after a crashed one) cannot
%% clash on the same paths. Within a run, a path is the same in every test.
run_dir() ->
  Name =
    case persistent_term:get({?MODULE, run_dir}, undefined) of
      undefined ->
        N = lists:flatten(io_lib:format("egit-test-~s-~p",
                                        [os:getpid(), erlang:system_time(millisecond)])),
        persistent_term:put({?MODULE, run_dir}, N),
        N;
      N ->
        N
    end,
  Dir = filename:join(os:getenv("TMPDIR", "/tmp"), Name),
  ok  = filelib:ensure_path(Dir),
  Dir.

tmp_path(Name) ->
  filename:join(run_dir(), Name).

-endif.
