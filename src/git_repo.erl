-module(git_repo).
-moduledoc """
Git repositories, one process each.

A repository opened with `m:git` is a handle that belongs to the process that
opened it, and that must not be used by two processes at once. Here each
repository is a process that owns its handle, so that any process can use the
repository, and none waits for the network.

```erlang
{ok, Repo} = git_repo:clone("https://github.com/saleyn/egit.git", "/tmp/egit"),
receive {egit, Repo, {clone, ok}} -> ok end,
{ok, Status} = git_repo:status(Repo),
ok = git_repo:fetch(Repo),
receive {egit, Repo, {fetch, Result}} -> Result end.
```

A path has one process: opening it again returns the same one, until
`close/1`.

## Local operations

`status/1,2`, `add/2`, `commit/2`, and any other function of `m:git` with
`run/2,3,4`, except the network ones. They run in the repository's process, one at a time, and return
`{ok, Result}`, `Result` being what the function of `m:git` returns, or
`{error, Reason}` if it raises.

## Network operations

`clone/2,3`, `fetch/1,2,3`, `pull/1,2,3` and `push/1,2,3,4` return at once. The
result is sent to the calling process, as `t:event/0`:

```erlang
{egit, Repo, {clone | fetch | pull | push, ok | deferred | {error, Reason}}}
```

Each runs in a process of its own, with its own handle on the repository: local
operations don't wait for it. A repository's network operations run one at a
time, in the order they were asked for.

While the repository is being cloned, they are not queued: `fetch`, `pull` and
`push` send `{error, not_ready}` at once. Wait for the clone's result before
asking for them.

`deferred` is only sent when the application has a `m:git_network` module, and
it says that the network is not available: the operation is on hold, with those
asked for after it, and its result will be sent later.

With the `progress` option (see `git:clone/3`), all the progress messages of an
operation arrive before its result, if they are sent to the same process.

## Errors

`t:reason/0` tells a failure that is worth a retry from one that is not:

- `{network, Message}`: the host could not be resolved or reached.
- `{certificate, Message}`: its certificate was refused.
- `{rejected, Refs, Messages}`: the server refused a push, wholly or in part
  (see `git:push/4`).
- `{git, Term}`: anything else, with libgit2's message or the error raised.
- `nif_not_loaded`: egit's library is not there.
- `not_ready`: the repository is still being cloned.
- `network_operation`: `run/2,3,4` was given `clone`, `fetch`, `pull` or `push`,
  which have their own functions here.
- `already_open`: the path to clone into has a process already.
""".
-behaviour(gen_server).

-export([open/1, init/2, clone/2, clone/3, close/1, path/1]).
-export([fetch/1, fetch/2, fetch/3, pull/1, pull/2, pull/3]).
-export([push/1, push/2, push/3, push/4]).
-export([status/1, status/2, add/2, commit/2, run/2, run/3, run/4]).
-export([start_link/1]).
-export([init/1, handle_call/3, handle_cast/2, handle_info/2]).

-export_type([repo/0, path/0, network_op/0, reason/0, event/0]).

-doc "A repository's process.".
-type repo() :: pid().
-type path() :: binary() | string().
-type network_op() :: clone | fetch | pull | push.
-type reason() ::
        nif_not_loaded
      | not_ready
      | network_operation
      | already_open
      | {network, binary()}
      | {certificate, binary()}
      | git:push_rejection()
      | {git, term()}.
-doc "What the process that asked for a network operation receives.".
-type event() :: {egit, repo(), {network_op(), ok | deferred | {error, reason()}}}.

-define(CALL_TIMEOUT, 15_000).

%% A network operation, for the process that asked for it. `deferred': it has
%% been told that the operation is on hold.
-record(op, {
  name             :: network_op(),
  args             :: list(),
  reply_to         :: pid(),
  deferred = false :: boolean()
}).

-record(state, {
  path                :: binary(),
  %% undefined while the repository is being cloned
  handle              :: undefined | git:repository(),
  %% The running network operation and its process; `reported' once the process
  %% has taken charge of sending the result.
  worker              :: undefined | {pid(), #op{} | reported},
  %% The running operation waits for the network.
  on_hold = false     :: boolean(),
  queue = queue:new() :: queue:queue(#op{})
}).

%%------------------------------------------------------------------------------
%% Repositories
%%------------------------------------------------------------------------------

-doc "Open an existing repository.".
-spec open(path()) -> {ok, repo()} | {error, reason()}.
open(Path) ->
  start({open, full_path(Path)}).

-doc "Create a repository. See `git:init/2` for the options.".
-spec init(path(), [bare]) -> {ok, repo()} | {error, reason()}.
init(Path, Opts) when is_list(Opts) ->
  start({init, full_path(Path), Opts}).

-doc #{equiv => clone(Url, Path, #{})}.
-spec clone(binary() | string(), path()) -> {ok, repo()} | {error, reason()}.
clone(Url, Path) ->
  clone(Url, Path, #{}).

-doc """
Clone a repository. See `git:clone/3` for the options.

Returns at once. The calling process receives `{egit, Repo, {clone, Result}}`;
until then, local operations return `{error, not_ready}`. The repository's
process stops if the clone fails.
""".
-spec clone(binary() | string(), path(), map()) -> {ok, repo()} | {error, reason()}.
clone(Url, Path, Opts) when is_map(Opts) ->
  start({clone, full_path(Path), Url, Opts, self()}).

-doc """
Stop the repository's process. Closing it twice is not an error.

The results of its network operations that are not done are not sent. libgit2
cannot be interrupted: a transfer under way goes on in the background until it
ends, without anything waiting for it.
""".
-spec close(repo()) -> ok.
close(Repo) when is_pid(Repo) ->
  _ = supervisor:terminate_child(git_repo_sup, Repo),
  ok.

-doc "The repository's absolute path.".
-spec path(repo()) -> binary().
path(Repo) ->
  gen_server:call(Repo, path, ?CALL_TIMEOUT).

%%------------------------------------------------------------------------------
%% Network operations
%%------------------------------------------------------------------------------

-doc #{equiv => fetch(Repo, <<"origin">>)}.
-spec fetch(repo()) -> ok.
fetch(Repo) -> fetch(Repo, <<"origin">>).

-doc #{equiv => fetch(Repo, Remote, #{})}.
-spec fetch(repo(), binary() | string()) -> ok.
fetch(Repo, Remote) -> fetch(Repo, Remote, #{}).

-doc "Fetch from a remote, as `git:fetch/3`. Sends `{egit, Repo, {fetch, Result}}`.".
-spec fetch(repo(), binary() | string(), map()) -> ok.
fetch(Repo, Remote, Opts) when is_map(Opts) ->
  network(Repo, fetch, [Remote, Opts]).

-doc #{equiv => pull(Repo, <<"origin">>)}.
-spec pull(repo()) -> ok.
pull(Repo) -> pull(Repo, <<"origin">>).

-doc #{equiv => pull(Repo, Remote, #{})}.
-spec pull(repo(), binary() | string()) -> ok.
pull(Repo, Remote) -> pull(Repo, Remote, #{}).

-doc """
Fetch from a remote, as `git:pull/3`, which does not merge: `git:merge/2` does,
with `run/3`, given the fetched commit's id. Sends `{egit, Repo, {pull, Result}}`.
""".
-spec pull(repo(), binary() | string(), map()) -> ok.
pull(Repo, Remote, Opts) when is_map(Opts) ->
  network(Repo, pull, [Remote, Opts]).

-doc #{equiv => push(Repo, <<"origin">>)}.
-spec push(repo()) -> ok.
push(Repo) -> push(Repo, <<"origin">>).

-doc #{equiv => push(Repo, Remote, [])}.
-spec push(repo(), binary() | string()) -> ok.
push(Repo, Remote) -> push(Repo, Remote, []).

-doc #{equiv => push(Repo, Remote, Refs, #{})}.
-spec push(repo(), binary() | string(), [binary() | string()]) -> ok.
push(Repo, Remote, Refs) -> push(Repo, Remote, Refs, #{}).

-doc """
Push refs to a remote, as `git:push/4`. Sends `{egit, Repo, {push, Result}}`.

The refs are read when the push runs: a commit made right after this call may
be pushed with them.
""".
-spec push(repo(), binary() | string(), [binary() | string()], map()) -> ok.
push(Repo, Remote, Refs, Opts) when is_list(Refs), is_map(Opts) ->
  network(Repo, push, [Remote, Refs, Opts]).

%%------------------------------------------------------------------------------
%% Local operations
%%------------------------------------------------------------------------------

-doc "The repository's status. See `git:status/1`.".
-spec status(repo()) -> {ok, map()} | {error, reason()}.
status(Repo) -> run(Repo, status).

-doc "The repository's status. See `git:status/2` for the options.".
-spec status(repo(), git:status_opts()) -> {ok, map()} | {error, reason()}.
status(Repo, Opts) -> run(Repo, status, [Opts]).

-doc "Stage a path, a list of paths or patterns. See `git:add/2`.".
-spec add(repo(), binary() | string() | [binary() | string()]) ->
        {ok, term()} | {error, reason()}.
add(Repo, Paths) -> run(Repo, add, [Paths]).

-doc """
Commit the index. The result is that of `git:commit/2`: `{ok, {ok, Id}}`, or
`{ok, {ok, nil}}` when there is nothing to commit.
""".
-spec commit(repo(), binary() | string()) -> {ok, term()} | {error, reason()}.
commit(Repo, Message) -> run(Repo, commit, [Message]).

-doc #{equiv => run(Repo, Fun, [])}.
-spec run(repo(), atom()) -> {ok, term()} | {error, reason()}.
run(Repo, Fun) -> run(Repo, Fun, []).

-doc #{equiv => run(Repo, Fun, Args, 15000)}.
-spec run(repo(), atom(), list()) -> {ok, term()} | {error, reason()}.
run(Repo, Fun, Args) -> run(Repo, Fun, Args, ?CALL_TIMEOUT).

-doc """
Run `git:Fun(Handle, Args...)` in the repository's process: any function of
`m:git` whose first argument is the repository, except the network ones.

`clone`, `fetch`, `pull` and `push` would block the repository's process for the
whole transfer: they return `{error, network_operation}`, and nothing runs. Use
`clone/3`, `fetch/3`, `pull/3` and `push/4`.

Returns `{ok, Result}`, whatever `Result` is (it may itself be an
`{error, Reason}`), or `{error, Reason}` if the function raises. Exits after
`Timeout` milliseconds, as `gen_server:call/3` does.
""".
-spec run(repo(), atom(), list(), timeout()) -> {ok, term()} | {error, reason()}.
run(_Repo, Fun, Args, _Timeout)
  when is_list(Args), (Fun =:= clone orelse Fun =:= fetch orelse
                       Fun =:= pull  orelse Fun =:= push) ->
  {error, network_operation};
run(Repo, Fun, Args, Timeout) when is_atom(Fun), is_list(Args) ->
  gen_server:call(Repo, {run, Fun, Args}, Timeout).

%%------------------------------------------------------------------------------
%% The repository's process
%%------------------------------------------------------------------------------

start(Args) ->
  maybe
    {ok, _}    ?= application:ensure_all_started(egit),
    {ok, Repo} ?= supervisor:start_child(git_repo_sup, [Args]),
    {ok, Repo}
  else
    {error, {already_started, _}} when element(1, Args) =:= clone -> {error, already_open};
    {error, {already_started, Pid}} -> {ok, Pid};
    {error, {shutdown, Reason}}     -> {error, Reason};
    {error, Reason}                 -> {error, {git, Reason}}
  end.

-doc false.
start_link(Args) ->
  gen_server:start_link({via, git_repo_reg, element(2, Args)}, ?MODULE, Args, []).

-doc false.
init(Args) ->
  %% The exit of an operation's process is a message. The other way round, the
  %% link stops that process with this one.
  process_flag(trap_exit, true),
  init_repo(Args).

init_repo({open, Path}) ->
  init_handle(Path, fun() -> git:open(Path) end);
init_repo({init, Path, Opts}) ->
  init_handle(Path, fun() -> git:init(Path, Opts) end);
init_repo({clone, Path, Url, Opts, ReplyTo}) ->
  Op = #op{name = clone, args = [Url, Path, Opts], reply_to = ReplyTo},
  {ok, start_next(#state{path = Path, queue = queue:from_list([Op])})}.

init_handle(Path, Open) ->
  case attempt(Open) of
    {ok, Handle}    -> {ok, #state{path = Path, handle = Handle}};
    %% shutdown: a refused open is not a crash to log.
    {error, Reason} -> {stop, {shutdown, Reason}}
  end.

-doc false.
handle_call(path, _From, State) ->
  {reply, State#state.path, State};
handle_call({run, _Fun, _Args}, _From, #state{handle = undefined} = State) ->
  {reply, {error, not_ready}, State};
handle_call({run, Fun, Args}, _From, #state{handle = Handle} = State) ->
  {reply, attempt(fun() -> apply(git, Fun, [Handle | Args]) end), State};

%% An operation's process has its result. It gets back the one to send: only
%% once a cloned repository can be used is the clone reported.
handle_call({done, Result}, {Pid, _}, #state{worker = {Pid, #op{name = Name}}} = State) ->
  State1 = State#state{worker = {Pid, reported}},
  case {Name, Result} of
    {clone, ok} ->
      Path = State#state.path,
      case attempt(fun() -> git:open(Path) end) of
        {ok, Handle}       -> {reply, ok, State1#state{handle = Handle}};
        {error, _} = Error -> {stop, normal, Error, State1}
      end;
    {clone, {error, _}} ->
      {stop, normal, Result, State1};
    _ ->
      {reply, Result, State1}
  end.

-doc false.
handle_cast(#op{} = Op, #state{handle = undefined} = State) ->
  report(Op, {error, not_ready}),
  {noreply, State};
handle_cast(#op{} = Op, #state{queue = Queue, on_hold = OnHold} = State) ->
  Op1 = case OnHold of
          true  -> defer(Op);
          false -> Op
        end,
  {noreply, start_next(State#state{queue = queue:in(Op1, Queue)})}.

-doc false.
handle_info({on_hold, Pid}, #state{worker = {Pid, _}} = State) ->
  %% Those waiting for their turn have to know too.
  Queue = queue:from_list([defer(Op) || Op <- queue:to_list(State#state.queue)]),
  {noreply, State#state{on_hold = true, queue = Queue}};
handle_info({resumed, Pid}, #state{worker = {Pid, _}} = State) ->
  {noreply, State#state{on_hold = false}};
handle_info({'EXIT', Pid, Reason}, #state{worker = {Pid, Op}} = State) ->
  State1 = State#state{worker = undefined, on_hold = false},
  case Op of
    reported ->
      {noreply, start_next(State1)};
    #op{name = Name} ->
      %% Killed: it reports everything else itself.
      report(Op, {error, {git, Reason}}),
      case Name of
        clone -> {stop, normal, State1};
        _     -> {noreply, start_next(State1)}
      end
  end;
handle_info(_Msg, State) ->
  {noreply, State}.

%%------------------------------------------------------------------------------
%% Network operations, each in its process
%%------------------------------------------------------------------------------

network(Repo, Name, Args) ->
  gen_server:cast(Repo, #op{name = Name, args = Args, reply_to = self()}).

start_next(#state{worker = undefined, queue = Queue, path = Path} = State) ->
  case queue:out(Queue) of
    {{value, Op}, Queue1} ->
      Repo = self(),
      Pid  = spawn_link(fun() -> worker(Repo, Path, Op) end),
      State#state{worker = {Pid, Op}, queue = Queue1};
    {empty, _} ->
      State
  end;
start_next(State) ->
  State.

worker(Repo, Path, Op) ->
  case run_op(Path, Op) of
    {error, {network, _}} = Error ->
      case attempt(fun git_network:available/0) of
        {ok, false} -> hold(Repo, Path, Op, Error);
        _           -> done(Repo, Op, Error)
      end;
    Result ->
      done(Repo, Op, Result)
  end.

hold(Repo, Path, Op, Error) ->
  Op1 = defer(Repo, Op),
  Repo ! {on_hold, self()},
  case attempt(fun git_network:await/0) of
    {ok, ok} ->
      Repo ! {resumed, self()},
      worker(Repo, Path, Op1);
    _ ->
      done(Repo, Op1, Error)
  end.

%% The result is sent from here, not from the repository's process: that is
%% what puts it after the progress messages, sent from here too.
done(Repo, Op, Result) ->
  report(Repo, Op, gen_server:call(Repo, {done, Result}, infinity)).

%% The handle is this process's own. A clone's is dropped with it, and the
%% repository's process opens another one.
run_op(_Path, #op{name = clone, args = Args}) ->
  case attempt(fun() -> apply(git, clone, Args) end) of
    {ok, _Handle}      -> ok;
    {error, _} = Error -> Error
  end;
run_op(Path, #op{name = Name, args = Args}) ->
  case attempt(fun() -> apply(git, Name, [git:open(Path) | Args]) end) of
    {ok, ok}                                 -> ok;
    {ok, {error, Msg}} when is_binary(Msg)   -> {error, classify(Msg)};
    {ok, {error, {rejected, _, _} = Reason}} -> {error, Reason};
    {ok, {error, Reason}}                    -> {error, {git, Reason}};
    {error, _} = Error                       -> Error
  end.

%% The caller is told once, however many times the operation is put on hold.
defer(Op) -> defer(self(), Op).

defer(_Repo, #op{deferred = true} = Op) ->
  Op;
defer(Repo, Op) ->
  report(Repo, Op, deferred),
  Op#op{deferred = true}.

report(Op, Result) -> report(self(), Op, Result).

report(Repo, #op{name = Name, reply_to = ReplyTo}, Result) ->
  ReplyTo ! {egit, Repo, {Name, Result}},
  ok.

%%------------------------------------------------------------------------------
%% Helpers
%%------------------------------------------------------------------------------

full_path(Path) ->
  unicode:characters_to_binary(filename:absname(Path)).

-spec attempt(fun(() -> Result)) -> {ok, Result} | {error, reason()}.
attempt(Fun) ->
  try
    {ok, Fun()}
  catch
    error:{not_loaded, _}             -> {error, nif_not_loaded};
    error:Msg when is_binary(Msg)     -> {error, classify(Msg)};
    _:Reason                          -> {error, {git, Reason}}
  end.

%% libgit2 has no error code for these: its messages tell.
classify(Msg) ->
  Has = fun(Patterns) -> binary:match(Msg, Patterns) =/= nomatch end,
  case Has([<<"failed to resolve address">>, <<"failed to connect">>]) of
    true  -> {network, Msg};
    false ->
      case Has([<<"SSL certificate">>]) of
        true  -> {certificate, Msg};
        false -> {git, Msg}
      end
  end.
