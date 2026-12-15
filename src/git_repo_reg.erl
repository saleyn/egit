-module(git_repo_reg).
-moduledoc false.
%% The names of the repositories' processes, by path: a `via' registry, so that
%% a path has one process. A name goes with its process.
-behaviour(gen_server).

-export([start_link/0]).
-export([register_name/2, unregister_name/1, whereis_name/1, send/2]).
-export([init/1, handle_call/3, handle_cast/2, handle_info/2]).

start_link() ->
  gen_server:start_link({local, ?MODULE}, ?MODULE, [], []).

register_name(Path, Pid) ->
  gen_server:call(?MODULE, {register, Path, Pid}, infinity).

unregister_name(Path) ->
  gen_server:call(?MODULE, {unregister, Path}, infinity).

whereis_name(Path) ->
  case ets:lookup(?MODULE, Path) of
    [{_, Pid}] ->
      %% Its 'DOWN' may not have been handled yet.
      case is_process_alive(Pid) of
        true  -> Pid;
        false -> undefined
      end;
    [] ->
      undefined
  end.

send(Path, Msg) ->
  case whereis_name(Path) of
    undefined -> exit({badarg, {Path, Msg}});
    Pid       -> Pid ! Msg, Pid
  end.

init([]) ->
  ?MODULE = ets:new(?MODULE, [named_table, protected, {read_concurrency, true}]),
  {ok, #{}}.

handle_call({register, Path, Pid}, _From, Refs) ->
  case whereis_name(Path) of
    undefined ->
      true = ets:insert(?MODULE, {Path, Pid}),
      {reply, yes, Refs#{monitor(process, Pid) => Path}};
    _Other ->
      {reply, no, Refs}
  end;
handle_call({unregister, Path}, _From, Refs) ->
  true = ets:delete(?MODULE, Path),
  {reply, ok, Refs}.

handle_cast(_Msg, Refs) ->
  {noreply, Refs}.

handle_info({'DOWN', Ref, process, Pid, _Reason}, Refs) ->
  case maps:take(Ref, Refs) of
    {Path, Refs1} ->
      %% Not the process registered since under the same path.
      true = ets:delete_object(?MODULE, {Path, Pid}),
      {noreply, Refs1};
    error ->
      {noreply, Refs}
  end;
handle_info(_Msg, Refs) ->
  {noreply, Refs}.
