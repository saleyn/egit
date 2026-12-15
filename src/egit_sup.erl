-module(egit_sup).
-moduledoc false.
%% egit_sup: the repositories' registry, then git_repo_sup, the supervisor of
%% the repositories' processes. The processes are named through the registry:
%% if it restarts, so do they.
-behaviour(supervisor).

-export([start_link/0, start_repo_sup/0]).
-export([init/1]).

start_link() ->
  supervisor:start_link({local, ?MODULE}, ?MODULE, top).

start_repo_sup() ->
  supervisor:start_link({local, git_repo_sup}, ?MODULE, repos).

init(top) ->
  {ok, {#{strategy => rest_for_one},
        [#{id => git_repo_reg, start => {git_repo_reg, start_link, []}},
         #{id => git_repo_sup, start => {?MODULE, start_repo_sup, []}, type => supervisor}]}};
init(repos) ->
  {ok, {#{strategy => simple_one_for_one},
        [#{id => git_repo, start => {git_repo, start_link, []}, restart => temporary}]}}.
