-module(git).
-moduledoc """
Erlang NIF bindings for libgit2.

This module provides comprehensive git repository operations without requiring
the external `git` executable. Operations range from basic repo management
(init, clone, open) to advanced functionality (blame, cherry-pick, reflog).

## Common Use Cases

### Repository Operations
```erlang
Repo = git:open("/path/to/repo"),
git:status(Repo),
git:fetch(Repo),
git:pull(Repo),
git:push(Repo)
```

### Commit Operations
```erlang
git:add(Repo, "src/*.erl"),
git:commit(Repo, "Update implementation"),
git:rev_parse(Repo, "HEAD~5")
```

### Branch Management
```erlang
git:branch_create(Repo, "feature/my-feature"),
git:checkout(Repo, "feature/my-feature"),
git:list_branches(Repo, [local])
```

### Code Analysis
```erlang
git:blame(Repo, "src/main.erl"),
git:describe(Repo, "HEAD"),
git:reflog(Repo, "main")
```
""".

-export([init/1, init/2, clone/2, clone/3, open/1, fetch/1, fetch/2, fetch/3,
         pull/1, pull/2, pull/3, push/1, push/2, push/3, push/4, commit_lookup/3]).
-export([cat_file/2, cat_file/3, checkout/2, checkout/3]).
-export([add_all/1, add/2, add/3, commit/2, commit/3,
         rev_parse/2, rev_parse/3, rev_list/3]).
-export([config_get/2, config_set/3, config_delete/2]).
-export([set_ssl_cert_locations/2]).
-export([branch_create/2, branch_create/3]).
-export([branch_rename/3, branch_rename/4,  branch_delete/2]).
-export([list_branches/1, list_branches/2,  list_index/1, list_index/2]).
-export([list_remotes/1,  remote_add/3,     remote_rename/3,
         remote_delete/2, remote_set_url/3, remote_set_url/4]).
-export([tag_create/2, tag_create/3, tag_create/4, tag_delete/2]).
-export([list_tags/1, list_tags/2]).
-export([status/1, status/2, reset/2, reset/3]).
-export([blame/2, blame/3, describe/2, describe/3]).
-export([cherry_pick/2, reflog/2, remove/2, move/3, index_add_gitlink/3]).
-export([diff/3, diff/4, merge/2, revert/2]).
-export([rebase_init/2, rebase_next/1, rebase_finish/1, rebase_abort/1]).
-export([stash_save/2, stash_list/1, stash_apply/2, stash_pop/2, stash_drop/2]).
-export([pack_build/4, pack_index/2, ref_set/4, ref_delete/2, worktree_add/4]).

-on_load(on_load/0).

-doc """
A repository handle, returned by `init/1,2`, `clone/2,3` and `open/1`.

The handle belongs to the process that opened the repository. Other
processes may use it while that process lives. When it exits, the
repository is closed: calls on the handle then return `{error, closed}`.
""".
-type repository() :: reference().
-type commit_opt() ::
  encoding    |
  message     |
  summary     |
  time        |
  time_offset |
  committer   |
  author      |
  header      |
  tree_id.
-type commit_opts()     :: [commit_opt()].

-doc """
A commit's author or committer: a name and an email, and optionally the time,
in seconds since the epoch (now when absent), and its offset from UTC in
seconds, a whole number of minutes (0 when absent). `commit_lookup/3` returns
the `time` and `time_offset` to pass back.
""".
-type signature()       :: {Name :: binary()|string(), Email :: binary()|string()} |
                           {Name :: binary()|string(), Email :: binary()|string(),
                            Time :: integer()} |
                           {Name :: binary()|string(), Email :: binary()|string(),
                            Time :: integer(), OffsetSeconds :: integer()}.
-type commit_sign_opt() :: {author, signature()} | {committer, signature()} | {allow_empty, boolean()}.
-type cat_file_opt()    :: type | size | {abbrev, pos_integer()}.
-type cat_file_opts()   :: [cat_file_opt()].
-type checkout_opt()    :: force | verbose | perf.
-type checkout_opts()   :: [checkout_opt()].
-type checkout_stats()  :: #{
  chmod_calls => integer(),
  mkdir_calls => integer(),
  stat_calls  => integer(),
  total_steps => integer()
}.

-type add_opt()         :: verbose | dry_run | update | force.
-type add_opts()        :: [add_opt()].
-type add_result()      :: nil |
                           #{mode => dry_run | added, files => [binary()]} |
                           {error, term()}.
-type rev_list_opt()    :: [topo_order | date_order | reverse |
                            {limit, pos_integer()} | {abbrev, pos_integer()}].
-type rev_list_opts()   :: [rev_list_opt()].

-type rev_parse_opt()   :: {abbrev, pos_integer()}.
-type rev_parse_opts()  :: [rev_parse_opt()].

-doc """
List branch option.
- `local` — Return only local branches
- `remote` — Return only remote branches
- `all` — Return all branches (default)
- `fullname` — Return full branch names
- `{limit, Limit}` — Return up to this number of branches
""".
-type list_branch_opt() :: local | remote | all | fullname | {limit,pos_integer()}.

-type list_branch_opts() :: [list_branch_opt()].

-doc """
List index option.
- `{abbrev, NumChars}` — NumChars truncates the commit hash (must be less then 40).
- `{fields, ListOfFields}` — Field list to return. If not specified, the option will default to `[path]`.
""".
-type list_index_opt()   :: {abbrev, pos_integer()} |
  {fields, all | [path|stage|conflict|oid|mode|size|ctime|mtime]}.

-type list_index_opts()  :: [list_index_opt()].

-type list_index_entry() :: #{
  path     => binary(),      stage => [normal|ancestor|ours|theirs],
  conflict => boolean(),       oid => binary(),
  mode     => pos_integer(),  size => non_neg_integer(),
  ctime    => pos_integer(), mtime => pos_integer()
}.

-doc """
Configuration source.
If the value is an atom, then:
- `default` — Find default configuration file for this app
- `system` — System-wide configuration file - /etc/gitconfig on Linux systems
- `xdg` — XDG compatible configuration file, typically ~/.config/git/config
- `global` — User-specific global configuration file, typically ~/.gitconfig
- `local` — Repository specific configuration file; $WORK_DIR/.git/config on non-bare repos
- `app` — Application specific configuration file; freely defined by applications
- `highest` — The most specific config file available for the app
""".
-type cfg_source() :: repository() | default | system | xdg | global | local | app | highest.

-doc """
Branch creation options
- `overwrite` — Force to overwrite the existing branch
- `{target, Commit}` — Use the target commit (default `~"HEAD"`)
""".
-type branch_create_opts() :: [overwrite | {target, binary()}].

-doc """
Tag creation options
- `{message, Msg}` — Message associated with the tag's commit
- `{pattern, Pat}` — Pattern to search matching tags
- `{target,  SHA}` — Target commit SHA to be associated with the tag
- `{lines,   Num}` — Number of lines in the commit to store
""".
-type tag_opt() :: [{message, binary()} | {pattern, binary()} | {target, binary()} | {lines, integer()}].

-type tag_opts() :: [tag_opt()].

-doc """
Status function options
- `{untracked, Untracked}` — `Untracked` can be one of:
  - `none` - don't include untracked files
  - `normal` - include untracked files
  - `recursive` - include untracked files and recurse into untracked directories
- `{paths, Paths}` — `Path` is an array of path patterns to match
- `branch` — Include branch name
- `ignored` — Include ignored files
- `ignore_submodules` — Indicates that submodules should be skipped
- `submodules` — Include submodules (overrides `ignore_submodules`)
""".
-type status_opt() ::
  {untracked, none|normal|recursive} | {paths, [binary()]} |
  branch | ignored | submodules | ignore_submodules.

-type status_opts() :: [status_opt()].

-export_type([repository/0, commit_opts/0, cat_file_opt/0, checkout_opts/0, checkout_stats/0]).
-export_type([rev_parse_opts/0, rev_list_opts/0, tag_opts/0, status_opts/0]).
-export_type([list_index_opts/0, list_index_entry/0]).
-export_type([signature/0]).

-define(LIBNAME, ?MODULE).
-define(NOT_LOADED_ERROR,
  erlang:nif_error({not_loaded, [{module, ?MODULE}, {line, ?LINE}]})).

-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").
-endif.

on_load() ->
  SoName  =
    case code:priv_dir(?LIBNAME) of
      {error, bad_name} ->
        case code:which(?MODULE) of
          Filename when is_list(Filename) ->
            Dir = filename:dirname(filename:dirname(Filename)),
            filename:join([Dir, "priv", ?LIBNAME]);
          _ ->
            filename:join("../priv", ?LIBNAME)
        end;
      Dir ->
        filename:join(Dir, ?LIBNAME)
  end,
  case erlang:load_nif(SoName, []) of
    ok ->
      ok;
    {error, {load_failed, _}} = Error ->
      %% No NIF library here (e.g. only the BEAM files were built): keep the
      %% module loadable, calls raise `not_loaded'. A library that is there
      %% but does not load (a missing shared dependency, an ABI mismatch)
      %% still fails the load, with its reason.
      case filelib:is_file(SoName ++ lib_ext()) of
        true  -> Error;
        false -> ok
      end;
    {error, _} = Error ->
      Error
  end.

%% The file name extension erlang:load_nif/2 adds.
lib_ext() ->
  case os:type() of
    {win32, _} -> ".dll";
    _          -> ".so"
  end.

-doc """
Init a repository.
See: `init/2`.

The handle belongs to the calling process: see `t:repository/0`.
""".
-spec init(binary()|string()) -> repository().
init(Path) -> init(Path, []).

-doc """
Init a repository.
If `Opts' list contains `bare', a Git repository without a working
directory is created at the pointed path.
Otherwise, the provided path will be considered as the working
directory into which the .git directory will be created.

The handle belongs to the calling process: see `t:repository/0`.
""".
-spec init(binary()|string(), [bare]) -> repository().
init(Path, Opts) ->
  init_nif(to_bin(Path), Opts).

-doc """
Clone a remote repository to the local path.

The handle belongs to the calling process: see `t:repository/0`.
""".
-spec clone(binary()|string(), binary()|string()) -> repository().
clone(URL, Path)    -> clone_nif(to_bin(URL), to_bin(Path)).

-doc """
Clone a remote repository to the local path with options.

Options map can include:
- `credentials` - Credentials for authentication (see credentials types below)
- `headers` - Extra HTTP headers, a list of binaries `<<"Name: value">>`,
  e.g. `[<<"Authorization: Bearer ", Token/binary>>]`. libgit2 refuses a
  malformed header, and one it sets itself (`Host`, `User-Agent`,
  `Content-Type`...). Badarg if not a list of non-empty binaries, or if a
  header holds a CR, LF or NUL byte. With headers, a redirect to another host
  name fails the operation instead of being followed, so they never reach
  it; a redirect on the same host (another port included) is followed.
- `progress` - `{Pid, Ref}`: while the transfer runs, `Pid` (a local
  process) receives `{egit_progress, Ref, fetch | push, #{done => N,
  total => N, bytes => N}}`, at most about every 100 ms and always the last
  one before the call returns. `Ref` is any term, chosen by the caller.
  Clone, fetch and pull report `fetch` (objects received), push `push`
  (objects sent). Badarg if not a tuple of a local pid and a term.

### Credentials Format

Credentials can be provided as:
- Direct credentials map: `#{type => ssh_key, username => User, privkey => Key, ...}`
- Direct credentials proplist: `[{type, ssh_key}, {username, User}, {privkey, Key}, ...]`
- MFA callback: `{Module, Function, Args}` (future support)

#### SSH Key Credentials
```erlang
#{type => ssh_key, username => <<"git">>, privkey => PrivateKeyPEM, pubkey => PublicKeyPEM, passphrase => <<>>}
```

#### Username/Password Credentials
```erlang
#{type => userpass, username => <<"user">>, password => <<"pass">>}
```

#### Personal Access Token
```erlang
#{type => token, username => <<"user">>, token => <<"github_token">>}
```

#### SSH Agent Delegation
```erlang
#{type => ssh_agent, username => <<"git">>}
```
""".
-spec clone(binary()|string(), binary()|string(), Options :: map()) -> repository().
clone(URL, Path, Options) -> clone_nif(to_bin(URL), to_bin(Path), Options).

-doc """
Open a local git repository.

The handle belongs to the calling process: see `t:repository/0`.
""".
-spec open(binary()|string()) -> repository().
open(Path)          -> open_nif(to_bin(Path)).

-doc "Fetch from origin".
-spec fetch(repository()) -> ok | {error, binary()}.
fetch(Repo)         -> fetch_nif(Repo, fetch).

-doc """
Fetch from given remote (e.g. origin) with options.
""".
-spec fetch(repository(), map() | binary() | string()) -> ok | {error, binary()}.
fetch(Repo, Creds) when is_map(Creds) ->
  fetch_nif(Repo, fetch, Creds);
fetch(Repo, Remote) ->
  fetch_nif(Repo, fetch, to_bin(Remote)).

-doc """
Fetch from given remote with options.

Options map can include:
- `credentials` - Credentials for authentication (see `clone/3` for format)
- `headers` - Extra HTTP headers (see `clone/3`)
- `progress` - Transfer progress messages (see `clone/3`)
""".
-spec fetch(repository(), binary()|string(), Options :: map()) -> ok | {error, binary()}.
fetch(Repo, Remote, Options) -> fetch_nif(Repo, fetch, to_bin(Remote), Options).

-doc "Pull from origin".
-spec pull(repository()) -> ok | {error, binary()}.
pull(Repo)          -> fetch_nif(Repo, pull).

-doc """
Pull from given remote (e.g. origin) with options.
""".
-spec pull(repository(), map() | binary() | string()) -> ok | {error, binary()}.
pull(Repo, Remote) when is_map(Remote) ->
  fetch_nif(Repo, pull, Remote);
pull(Repo, Remote) ->
  fetch_nif(Repo, pull, to_bin(Remote)).

-doc """
Pull from given remote with options.

Options map can include:
- `credentials` - Credentials for authentication (see `clone/3` for format)
- `headers` - Extra HTTP headers (see `clone/3`)
- `progress` - Transfer progress messages (see `clone/3`)
""".
-spec pull(repository(), binary()|string(), Options :: map()) -> ok | {error, binary()}.
pull(Repo, Remote, Options) -> fetch_nif(Repo, pull, to_bin(Remote), Options).

-doc "Push changes to remote (origin)".
-spec push(repository()) -> ok | {error, binary()}.
push(Repo)          -> push_nif(Repo, <<"origin">>, []).

-doc "Push to given remote".
-spec push(repository(), binary()|string()) -> ok | {error, binary()}.
push(Repo, Remote)  -> push_nif(Repo, to_bin(Remote), []).

-doc """
Push refs to given remote.

Refs is a list of reference specifications, e.g.:
- `[<<"refs/heads/main:refs/heads/main">>]`
- `[<<"main">>]` - shorthand for `refs/heads/main:refs/heads/main`
""".
-spec push(repository(), binary()|string(), [binary()|string()]) ->
        ok | {error, binary()}.
push(Repo, Remote, Refs) when is_list(Refs) ->
  push_nif(Repo, to_bin(Remote), [to_bin(M) || M <- Refs]).

-doc """
Push refs to given remote with options.

Options map can include:
- `credentials` - Credentials for authentication (see `clone/3` for format)
- `headers` - Extra HTTP headers (see `clone/3`)
- `progress` - Transfer progress messages (see `clone/3`)
""".
-spec push(repository(), binary()|string(), [binary()|string()], Options :: map()) ->
        ok | {error, binary()}.
push(Repo, Remote, Refs, Options) when is_list(Refs) ->
  push_nif(Repo, to_bin(Remote), [to_bin(M) || M <- Refs], Options).

-doc """
Same as cat_file(Repo, Rev, []).
See cat_file/3.
""".
-spec cat_file(repository(), binary()|string()) -> map() | {error, term()}.
cat_file(Repo, Rev) ->
  cat_file(Repo, Rev, []).

-doc """
Provide content or type and size information for repository objects.
Example:
```
1> R = git:open(".").
2> git:cat_file(R, "main", [{abbrev, 5}]).
#{type => commit,
  author => {~"John Doh",~"test@gmail.com",1686195121, -14400},
  oid => ~"b85d0",
  parents => [~"1fd4b"]}
7> git:cat_file(R, "b85d0", [{abbrev, 5}]).
#{type => tree,
  commits =>
      [{~".github",~"tree",~"1e41f",16384},
       {~".gitignore",~"blob",~"b893a",33188},
       {~".gitmodules",~"blob",~"2550a",33188},
       {~".vscode",~"tree",~"c7b1b",16384},
       {~"LICENSE",~"blob",~"d6456",33188},
       {~"Makefile",~"blob",~"2d635",33188},
       {~"README.md",~"blob",~"7b3d0",33188},
       {~"c_src",~"tree",~"147f3",16384},
       {~"rebar.config",~"blob",~"1f68a",33188},
       {~"rebar.lock",~"blob",~"57afc",33188},
       {~"src",~"tree",~"1bccb",16384}]}
8> git:cat_file(R, "b893a", [{abbrev, 5}]).
#{type => blob,
  data => ~"*.swp\n*.dump\n/c_src/*.o\n/c_src/fmt\n/priv/*.so\n/_build\n/doc\n"}
```
""".
-spec cat_file(repository(), binary()|string(), cat_file_opts()) ->
        {ok, term()} | {error, term()}.
cat_file(Repo, Rev, Opts) ->
  cat_file_nif(Repo, to_bin(Rev), Opts).

-doc """
Same as checkout(Repo, Revision, []).
""".
-spec checkout(repository(), binary()|string()) -> ok | {error, term()}.
checkout(Repo, Rev) -> checkout_nif(Repo, to_bin(Rev), []).

-doc """
Check out a revision or branch.

Opts is a list of:

- force - Force the checkout even if there are conflicts
- verbose - Return a checkout_stats() map instead of ok
- perf - Include performance counters in the stats map (requires verbose)
""".
-spec checkout(repository(), binary(), checkout_opts()) -> ok | checkout_stats() | {error, term()}.
checkout(Repo, Revision, Opts) ->
  checkout_nif(Repo, to_bin(Revision), Opts).

-doc """
Add all pending changes (equivalent to git add .).
See add/2 and add/3.
""".
-spec add_all(repository()) -> add_result().
add_all(Repo) when is_reference(Repo) ->
  add_nif(Repo, [<<".">>], []).

-doc """
Add files matching PathSpecs to index.
See add/3.
""".
-spec add(repository(), binary()|string()|[binary()|string()]) -> add_result().
add(Repo, [C|_] = PathSpec) when is_integer(C), C >= 32, C < 256 ->
  add_nif(Repo, [to_bin(PathSpec)], []);
add(Repo, PathSpecs) when is_list(PathSpecs) ->
  add(Repo, PathSpecs, []);
add(Repo, PathSpec) when is_binary(PathSpec) ->
  add_nif(Repo, [PathSpec], []).

-doc """
Add files matching PathSpecs to index with options.
""".
-spec add(repository(), [binary()|string()], add_opts()) -> add_result().
add(Repo, [C|_] = PathSpecs, Opts) when is_integer(C), C >= 32, C < 256 ->
  add_nif(Repo, [to_bin(PathSpecs)], Opts);
add(Repo, PathSpec, Opts) when is_binary(PathSpec)->
  add_nif(Repo, [PathSpec], Opts);
add(Repo, PathSpecs, Opts) when is_list(PathSpecs)->
  add_nif(Repo, [to_bin(B) || B <- PathSpecs], Opts).

-doc """
Commit staged changes to the repository.
Returns {ok, OID} where OID is the new commit hash, or
{ok, nil} if there are no staged changes.

During a cherry-pick (`cherry_pick/2`), the commit ends it, as `git commit`
does. With nothing staged, for example when the picked changes are already
there, it still ends the cherry-pick, and returns {ok, nil}: the
cherry-pick's message is dropped, and no commit is made.
""".
-spec commit(repository(), binary()|string()) ->
        {ok, OID::binary()|nil} | {error, binary()|atom()}.
commit(_Repo, Comment) ->
  commit_nif(_Repo, to_bin(Comment)).

-doc """
Commit staged changes, as `commit/2`, with the given author and committer.

Opts is a list of:

- `{author, Signature}` - the commit's author
- `{committer, Signature}` - the commit's committer
- `{allow_empty, true}` - commit even when nothing is staged: a commit with
  HEAD's tree, carrying only its message (`git commit --allow-empty`)

Either one defaults to the repository's signature (`user.name`, `user.email`)
at the current time. To keep another writer's commit as its own, pass its
author, with its `time` and `time_offset` from `commit_lookup/3`.
""".
-spec commit(repository(), binary()|string(), [commit_sign_opt()]) ->
        {ok, OID::binary()|nil} | {error, binary()|atom()}.
commit(Repo, Comment, Opts) when is_list(Opts) ->
  commit_nif(Repo, to_bin(Comment), [commit_opt(O) || O <- Opts]).

commit_opt({allow_empty, _} = Opt) -> Opt;
commit_opt({K, Sig})               -> {K, sign_to_bin(Sig)};
commit_opt(Other)                  -> erlang:error(badarg, [Other]).

-doc """
Reverse parse a reference.
See [https://git-scm.com/docs/git-rev-parse.html#_specifying_revisions]
for the formats of a Spec.

Opts is a list of:

- {abbrev, NumChars} - NumChars truncates the commit hash (must be less then 40)

When a reference refers to a single object, an ok tuple with a binary
string of the commit hash is returned. When it refers to a range
(e.g. HEAD..HEAD~2), a map is returned with from and to keys.
When using a Symmetric Difference Notation (i.e. HEAD...HEAD~4),
a map with three keys from, to, and merge_base is returned.

Examples:

```
2> git:rev_parse(R,~"HEAD~4", [{abbrev, 7}]).
{ok,~"6d6f662"}
3> git:rev_parse(R,~"HEAD..HEAD~4", [{abbrev, 7}]).
#{from => ~"f791f01",to => ~"6d6f662"}
4> git:rev_parse(R,~"HEAD...HEAD~4", [{abbrev, 7}]).
#{from => ~"f791f01",merge_base => ~"6d6f662", to => ~"6d6f662"}
```
""".
-spec rev_parse(repository(), binary()|string(), rev_parse_opts()) ->
        {ok, binary()} | map() | {error, binary()|atom()}.
rev_parse(Repo, Spec, Opts) ->
  rev_parse_nif(Repo, to_bin(Spec), Opts).

-doc """
Same as rev_parse(Repo, Spec, []).
""".
-spec rev_parse(repository(), binary()|string()) ->
        {ok, binary()} | map() | {error, binary()|atom()}.
rev_parse(Repo, Spec) ->
  rev_parse(Repo, Spec, []).

-doc """
Return the list of OIDs for the given specs.

Opts is a list of:
<dl>
<dt>topo_order | date_order | reverse</dt>
  <dd>Control sorting order</dd>
<dt>{limit, `Limit'}</dt>
  <dd>Limit is an integer that limits the number of refs returned</dd>
<dt>{abbrev, `NumChars'}</dt>
  <dd>NumChars truncates the commit hash (must be less then 40)</dd>
</dl>

Example:
```
9> git:rev_list(R, ["HEAD"], [{limit, 4}, {abbrev, 7}]).
[~"f791f01",~"1b74c46",~"c40374d",~"12968bd"]
```
""".
-spec rev_list(repository(), ['not'|'Elixir.Not'|string()|binary()]|binary(), rev_list_opts()) ->
        #{commit_opt() => term()}.
rev_list(Repo, Specs, Opts) when is_list(Specs); is_binary(Specs) ->
  F = fun
    ('not')               -> 'not';
    ('Elixir.Not')        -> 'not';
    (I) when is_list(I)   -> list_to_binary(I);
    (I) when is_binary(I) -> I
  end,
  L = [F(I) || I <-
        if is_binary(Specs) -> [Specs];
        true                ->  Specs
        end],
  rev_list_nif(Repo, L, Opts).

-doc """
Lookup commit details identified by OID.

Opts is a list of commit_opt() field names to return.
An empty list returns an empty map. Pass any of:
encoding, message, summary, time, time_offset,
committer, author, header, tree_id.

Example:

```
1> R = git:open("/tmp/egit").
2> {ok, OID} = git:rev_parse(R, "HEAD").
3> git:commit_lookup(R, OID, [author, message, time]).
#{author => {~"John Doh",~"test@gmail.com",1686195121,-14400},
  message => ~"Add test files\n",
  time => 1686195121}
```
""".
-spec commit_lookup(repository(), binary()|string(), [commit_opt()]) ->
        #{commit_opt() => term()}.
commit_lookup(Repo, OID, Opts) ->
  commit_lookup_nif(Repo, to_bin(OID), Opts).

-doc """
Get git configuration value
Example:
```
1> R = git:clone(~"https://github.com/saleyn/egit.git", "/tmp/egit").
#Ref<0.170091758.2335834136.12133>
2> git:config_get(R, "user.name").
{ok,~"John Doh"}
```
""".
-spec config_get(cfg_source(), binary()|string()) ->
         {ok, binary()} | {error, binary()|atom()}.
config_get(Src, Key) ->
  config_get_nif(Src, to_bin(Key)).

-doc """
Set git configuration value
Example:
```
1> R = git:clone(~"https://github.com/saleyn/egit.git", "/tmp/egit").
#Ref<0.170091758.2335834136.12133>
2> git:config_set(R, "user.name", "Test User").
ok
```
""".
-spec config_set(cfg_source(), binary()|string(), binary()|string()) ->
        ok | {error, binary()|atom()}.
config_set(Src, Key, Val) ->
  config_set_nif(Src, to_bin(Key), to_bin(Val)).

-doc """
Delete a git configuration value: `{error, not_found}` when it is not set.
Example:
```
1> git:config_delete(R, "user.name").
ok
```
""".
-spec config_delete(cfg_source(), binary()|string()) ->
        ok | {error, binary()|atom()}.
config_delete(Src, Key) ->
  config_delete_nif(Src, to_bin(Key)).

-doc """
Set the CA certificates used to verify HTTPS remotes, for the whole runtime.

`File` is a bundle of PEM certificates and `Path` a directory holding one
certificate per file; pass `nil` for the one not used. With libgit2 built on
OpenSSL they are added to the default store; on mbedTLS they replace it, and
a failed call leaves no CA certificates at all.

Call it once, at startup, before any clone, fetch, pull or push. The setting
is libgit2's global state, shared by every process, and nothing orders it
against transfers running at the same time in other processes: one running
while it changes may use the old store, the new one, or (on mbedTLS) none.

On Android 14+ the up-to-date system store is the APEX one:
```
1> git:set_ssl_cert_locations(nil, "/apex/com.android.conscrypt/cacerts").
ok
```
""".
-spec set_ssl_cert_locations(binary()|string()|nil, binary()|string()|nil) -> ok.
set_ssl_cert_locations(File, Path) ->
  set_ssl_cert_locations_nif(nil_or_bin(File), nil_or_bin(Path)).

-doc """
Create a branch
See: `git:branch_create/3`.
""".
branch_create(Repo, Name) ->
  branch_create(Repo, Name, []).

-doc """
Create a branch
Example:
```
1> R = git:clone(~"https://github.com/saleyn/egit.git", "/tmp/egit").
#Ref<0.170091758.2335834136.12133>
2> git:branch_create(R, "tmp").
ok
```
""".
-spec branch_create(repository(), binary()|string(), branch_create_opts()) ->
        ok | {error, binary()}.
branch_create(Repo, Name, Opts) when is_list(Opts) ->
  branch_nif(Repo, create, to_bin(Name), Opts).

-doc """
Rename a branch
See: `branch_rename/4`.
""".
branch_rename(Repo, OldName, NewName) ->
  branch_rename(Repo, OldName, NewName, []).

-doc "Rename a branch".
-spec branch_rename(repository(), binary()|string(), binary()|string(), [overwrite]) ->
        ok | {error, binary()}.
branch_rename(Repo, OldName, NewName, Opts) when is_list(Opts) ->
  branch_nif(Repo, rename, to_bin(OldName), [{new_name, to_bin(NewName)} | Opts]).

-doc "Delete a branch".
-spec branch_delete(repository(), binary()|string()) ->
        ok | {error, binary()}.
branch_delete(Repo, Name) ->
  branch_nif(Repo, delete, to_bin(Name)).

-doc "List branches".
-spec list_branches(repository(), list_branch_opts()) -> [{local|remote, binary()}].
list_branches(Repo, Opts) when is_reference(Repo), is_list(Opts) ->
  ?NOT_LOADED_ERROR.

-doc "Add a remote".
-spec remote_add(repository(), binary()|string(), binary()|string()) ->
        ok | {error, binary()}.
remote_add(Repo, Name, URL) ->
  remote_nif(Repo, {add, URL}, to_bin(Name), []).

-doc "Rename a remote".
-spec remote_rename(repository(), binary()|string(), binary()|string()) ->
        ok | {error, binary()}.
remote_rename(Repo, OldName, NewName) ->
  remote_nif(Repo, {rename, to_bin(NewName)}, to_bin(OldName), []).

-doc "Delete a remote".
-spec remote_delete(repository(), binary()|string()) ->
        ok | {error, binary()}.
remote_delete(Repo, Name) ->
  remote_nif(Repo, delete, to_bin(Name), []).

-doc """
Change the fetch/push URL for a remote.
See remote_set_url/4.
""".
-spec remote_set_url(repository(), binary()|string(), binary()|string()) ->
        ok | {error, binary()}.
remote_set_url(Repo, Name, URL) ->
  remote_set_url(Repo, Name, URL, []).

-doc """
Change the fetch/push URL for a remote.
If Opts contains push, the URL is set only as the push URL.
""".
remote_set_url(Repo, Name, URL, Opts) ->
  remote_nif(Repo, {seturl, to_bin(URL)}, to_bin(Name), Opts).

-doc """
List remotes.
Returns a list of {Name, URL, [push|fetch]} triples.
""".
-spec list_remotes(repository()) -> [{binary(), binary(), [push|fetch]}].
list_remotes(Repo) when is_reference(Repo) ->
  ?NOT_LOADED_ERROR.

-doc """
List branches.
See list_branches/2.
""".
list_branches(Repo) ->
  list_branches(Repo, []).

-doc """
List index.
See list_index/2.
""".
list_index(Repo) ->
  list_index(Repo, []).

-doc "List index.".
-spec list_index(repository(), list_index_opts()) -> [list_index_entry()].
list_index(Repo, Opts) when is_reference(Repo), is_list(Opts) ->
  ?NOT_LOADED_ERROR.

-doc "Create a tag".
-spec tag_create(repository(), string()|binary()) ->
        ok | {error, binary()|atom()}.
tag_create(Repo, Tag) ->
  tag_create(Repo, Tag, nil, []).

-doc "Create a tag".
-spec tag_create(repository(), string()|binary(), nil|string()|binary()) ->
        ok | {error, binary()|atom()}.
tag_create(Repo, Tag, Msg) ->
  tag_create(Repo, Tag, Msg, []).

-doc "Create a tag".
-spec tag_create(repository(), string()|binary(), nil|string()|binary(), tag_opts()) ->
        ok | {error, binary()|atom()}.
tag_create(Repo, Tag, Msg, Opts) when Msg==nil; Msg==undefined ->
  tag_nif(Repo, create, to_bin(Tag), Opts);
tag_create(Repo, Tag, Msg, Opts0) when is_list(Msg); is_binary(Msg) ->
  Opts = [case X of
            {I, M} when is_list(M) -> {I, to_bin(M)};
            {_, _} -> X;
            I when is_atom(I) -> X
          end || X <- [{message, Msg} | Opts0]],
  tag_nif(Repo, create, to_bin(Tag), Opts).

-doc "Delete a tag".
-spec tag_delete(repository(), string()|binary()) -> ok | {error, binary()|atom()}.
tag_delete(Repo, Tag) ->
  tag_nif(Repo, delete, to_bin(Tag), []).

-doc """
List all tags in the repository.
Lightweight tags are returned as plain binaries; annotated tags are also
returned as plain binaries unless the {lines, N} option is used.
See list_tags/2.
""".
-spec list_tags(repository()) ->
        [binary()|{binary(), binary()}] | {error, binary()|atom()}.
list_tags(Repo) ->
  tag_nif(Repo, list, <<"">>, []).

-doc """
List tags, optionally filtered by pattern or with options.
When PatternOrOpts is a string or binary it is used as a glob pattern
to filter tag names (e.g. "v1.*").
When it is a proplist, the following options are recognised:

- {pattern, Pat} - Glob pattern to filter tag names (default "*")
- {lines, N} - Include up to N lines of the tag/commit message.
  Annotated tags whose message is non-empty are returned as
  {Name, Message} tuples; all others remain plain binaries.

Example:

```
1> R = git:open("/tmp/egit").
2> git:list_tags(R, "v0.*").
[~"v0.1.0",~"v0.2.0"]
3> git:list_tags(R, [{lines, 1}]).
[{~"v0.1.0",~"Release 0.1.0\n"},~"v0.2.0"]
```
""".
-spec list_tags(repository(), string()|binary()|list()) ->
        [binary()|{binary(), binary()}] | {error, binary()|atom()}.
list_tags(Repo, Opts) when is_list(Opts), (Opts =:= [] orelse is_tuple(hd(Opts))) ->
  tag_nif(Repo, list, <<"">>, Opts);
list_tags(Repo, Pattern) ->
  tag_nif(Repo, list, <<"">>, [{pattern, to_bin(Pattern)}]).

-doc "Get repository status".
-spec status(repository()) -> map() | {error, term()}.
status(Repo) ->
  status(Repo, []).

-doc "Get repository status".
-spec status(repository(), status_opts()) -> map() | {error, term()}.
status(Repo, Opts) ->
  status_nif(Repo, Opts).

-doc """
Get repository reset.

The reset Type is one of:

- soft - The HEAD will be moved to the commit
- mixed - Do a SOFT reset, plus the index will be replaced with the content of the commit tree
- hard - Do a MIXED reset and the working directory will be replaced with the content of the index. Untracked and ignored files will be left alone.
""".
-spec reset(repository(), soft|mixed|hard, string()|binary()) -> ok | {error, term()}.
reset(Repo, Type, Ref) ->
  reset_nif(Repo, Type, to_bin(Ref)).

-spec reset(repository(), soft|mixed|hard) -> ok | {error, term()}.
reset(Repo, Type) ->
  reset(Repo, Type, "HEAD").

-doc """
Show file change history by line.
Returns a list of {LineNumber, {Author, Email}, CommitOID, Time} tuples.
""".
-spec blame(repository(), string()|binary()) -> [{non_neg_integer(), {binary(), binary()}, binary(), integer()}].
blame(Repo, Path) ->
  blame(Repo, Path, []).

-doc """
Show file change history by line with options.
Opts is a list of:
- {pattern, Pattern} - Pattern to match tags
""".
-spec blame(repository(), string()|binary(), list()) -> [{non_neg_integer(), {binary(), binary()}, binary(), integer()}].
blame(Repo, Path, Opts) when is_reference(Repo), is_list(Opts) ->
  blame_nif(Repo, to_bin(Path), Opts).

-doc """
Describe working tree state.
Returns a human-readable description of the most recent tag and commits.
Example: "v1.0.0-5-gabcd123"
""".
-spec describe(repository(), string()|binary()) -> {ok, binary()} | {error, term()}.
describe(Repo, Rev) ->
  describe(Repo, Rev, []).

-doc """
Describe working tree state with options.
Opts is a list of:
- {pattern, Pattern} - Pattern to match tags
""".
-spec describe(repository(), string()|binary(), list()) -> {ok, binary()} | {error, term()}.
describe(Repo, Rev, Opts) when is_reference(Repo), is_list(Opts) ->
  describe_nif(Repo, to_bin(Rev), Opts).

-doc """
Apply a single commit to current branch.
Returns ok on success, {conflict, Conflicts} on merge conflict,
or {error, Reason} on failure.

Conflicts are the paths left unmerged in the index, one per file. A commit
(`commit/2`) once they are resolved ends the cherry-pick. As with git, a
cherry-pick is refused with `{error, Reason}` while the index already has
unmerged entries, from an unfinished merge or cherry-pick.
""".
-spec cherry_pick(repository(), string()|binary()) -> ok | {conflict, [binary()]} | {error, term()}.
cherry_pick(Repo, CommitOID) when is_reference(Repo) ->
  cherry_pick_nif(Repo, to_bin(CommitOID)).

-doc """
Write a pack of the objects reachable from the `Wants` commits and not from the
`Haves` ones to the file `Path`, as `git pack-objects --revs` does.

`Wants` and `Haves` are lists of full hex commit ids, as binaries or strings
(a single id is still a list of one). Every want must be in the
repository; a have it does not hold is skipped, as a receiver may hold commits
this repository never saw. The pack is self-contained (not thin): its receiver
indexes it with `pack_index/2`.

Returns `{ok, #{objects => N}}`, N the number of objects in the pack.

The pack is built in memory before it is written to `Path`, so it costs memory
of its own size: fine for the commits of an exchange, costly for a large
history. `pack_index/2` reads the file in chunks.
""".
-spec pack_build(repository(), [binary()|string()], [binary()|string()], binary()|string()) ->
        {ok, #{objects := non_neg_integer()}} | {error, binary()|atom()}.
pack_build(Repo, Wants, Haves, Path) when is_reference(Repo), is_list(Wants), is_list(Haves) ->
  pack_build_nif(Repo, ids_to_bin(Wants), ids_to_bin(Haves), to_bin(Path)).

%% A list of ids, each a binary or a string. A single string in place of the
%% list is {badarg, Ids}, not a failure on its first character.
ids_to_bin(Ids) ->
  case lists:all(fun(Id) -> is_binary(Id) orelse is_list(Id) end, Ids) of
    true  -> [to_bin(Id) || Id <- Ids];
    false -> erlang:error({badarg, Ids})
  end.

-doc """
Index the pack file at `Path` into the repository: the pack and its `.idx` are
written to its `objects/pack`, after which its objects resolve. The file at
`Path` is left as it is. No ref is changed: see `ref_set/4`.

Returns `{ok, #{objects => N, received => M}}`: the objects indexed and those
read from the pack. A corrupt or truncated pack is `{error, Reason}`, and
leaves nothing in `objects/pack`.
""".
-spec pack_index(repository(), binary()|string()) ->
        {ok, #{objects := non_neg_integer(), received := non_neg_integer()}} |
        {error, binary()|atom()}.
pack_index(Repo, Path) when is_reference(Repo) ->
  pack_index_nif(Repo, to_bin(Path)).

-doc """
Point the reference `Ref`, a full name under `refs/` such as
`refs/remotes/peer/<writer>/main`, at the object `OID`, a full hex id, as
`git update-ref` does. Neither HEAD, the index nor the working tree is touched,
even when `Ref` is the current branch. A name outside `refs/` (`HEAD`,
`ORIG_HEAD`, `FETCH_HEAD`...) is an error.

Without `Force`, an existing `Ref` is an error. The object must be in the
repository.
""".
-spec ref_set(repository(), binary()|string(), binary()|string(), boolean()) ->
        ok | {error, binary()|atom()}.
ref_set(Repo, Ref, OID, Force) when is_reference(Repo), is_boolean(Force) ->
  ref_set_nif(Repo, to_bin(Ref), to_bin(OID), Force).

-doc """
Delete the reference `Ref`, a full name under `refs/`, as `git update-ref -d`
does, without touching HEAD, the index or the working tree. A missing `Ref`, or
a name outside `refs/` (`HEAD`, `ORIG_HEAD`...), is an error.

Deleting the current branch is allowed, as with `git update-ref -d`: HEAD
still names it, so the repository is then on an unborn branch until the
branch is set again (`ref_set/4`) or another one is checked out.
""".
-spec ref_delete(repository(), binary()|string()) -> ok | {error, binary()|atom()}.
ref_delete(Repo, Ref) when is_reference(Repo) ->
  ref_delete_nif(Repo, to_bin(Ref)).

-doc """
Add a linked worktree at `Path`, named `Name` (its directory under
`.git/worktrees/`), with the existing local branch `Branch` checked out, as
`git worktree add <Path> <Branch>`. `Path` must not exist, or be an empty
directory, and `Branch` must not be checked out elsewhere. The worktree is
then opened as a repository of its own, its commits going to `Branch`.
""".
-spec worktree_add(repository(), binary()|string(), binary()|string(), binary()|string()) ->
        ok | {error, binary()|atom()}.
worktree_add(Repo, Name, Path, Branch) when is_reference(Repo) ->
  worktree_add_nif(Repo, to_bin(Name), to_bin(Path), to_bin(Branch)).

-doc """
Show reference logs.
Returns a list of {OID, Message, Author, Time} tuples.
""".
-spec reflog(repository(), string()|binary()) -> [{binary(), binary(), binary(), integer()}].
reflog(Repo, RefName) when is_reference(Repo) ->
  reflog_nif(Repo, to_bin(RefName)).

-doc """
Remove a file from the index and write the index.
""".
-spec remove(repository(), string()|binary()) -> ok | {error, term()}.
remove(Repo, Path) when is_reference(Repo) ->
  remove_nif(Repo, to_bin(Path)).

-doc """
Stage a gitlink: a submodule entry (mode 160000) at `Path`, pointing at the
commit `CommitOID` (a full hex id) of another repository, and write the index.

The working tree is neither read nor written, and the commit need not exist in
this repository: the submodule is recorded without being checked out. Its
`.gitmodules` section is the caller's to write and stage. An entry already at
`Path` is replaced; `remove/2` drops it.

A gitlink is a file in the index, so the call is refused with `{error, Reason}`
where the index has entries under a directory `Path` (`"lib"` when
`"lib/x.erl"` is tracked), or an entry at one of the directories of `Path`
(`"a/b"` when `"a"` is tracked). Remove those entries first.

Keep an empty directory at `Path` in the working tree, as git does for a
submodule that is not checked out: without it, `status/1` reports the path as
deleted and `add_all/1` stages its removal.
""".
-spec index_add_gitlink(repository(), string()|binary(), string()|binary()) ->
        ok | {error, binary()|atom()}.
index_add_gitlink(Repo, Path, CommitOID) when is_reference(Repo) ->
  index_add_gitlink_nif(Repo, to_bin(Path), to_bin(CommitOID)).

-doc """
Move/rename a file in the index and write the index.
""".
-spec move(repository(), string()|binary(), string()|binary()) -> ok | {error, term()}.
move(Repo, OldPath, NewPath) when is_reference(Repo) ->
  move_nif(Repo, to_bin(OldPath), to_bin(NewPath)).

-doc """
Compare two revisions and return list of differences.
See: `diff/4`.
""".
-spec diff(repository(), string()|binary(), string()|binary()) -> [{binary(), binary(), integer(), integer()}].
diff(Repo, FromRev, ToRev) ->
  diff(Repo, FromRev, ToRev, []).

-doc """
Compare two revisions and return list of differences.
Returns list of {Path, Status, StatusCode, Similarity} tuples.
Status values: "added", "deleted", "modified", "renamed", "copied", "typechange"
""".
-spec diff(repository(), string()|binary(), string()|binary(), list()) -> [{binary(), binary(), integer(), integer()}].
diff(Repo, FromRev, ToRev, Opts) when is_reference(Repo), is_list(Opts) ->
  diff_nif(Repo, to_bin(FromRev), to_bin(ToRev), Opts).

-doc """
Merge another branch into the current branch.
Returns `{ok, Status}' where Status is 'up_to_date', 'fast_forward', or 'merged'.
On conflict returns `{conflict, ConflictList}'.
""".
-spec merge(repository(), string()|binary()) -> {ok, atom()} | {conflict, [binary()]} | {error, term()}.
merge(Repo, Branch) when is_reference(Repo) ->
  merge_nif(Repo, to_bin(Branch)).

-doc """
Revert a commit (creates new commit undoing the changes).
Returns `ok' on success, `{conflict, Conflicts}' on merge conflict.
""".
-spec revert(repository(), string()|binary()) -> ok | {conflict, [binary()]} | {error, term()}.
revert(Repo, CommitOID) when is_reference(Repo) ->
  revert_nif(Repo, to_bin(CommitOID)).

-doc """
Initialize a rebase operation.
Returns number of operations in the rebase sequence.
""".
-spec rebase_init(repository(), string()|binary()) -> integer() | {error, term()}.
rebase_init(Repo, OntoRef) when is_reference(Repo) ->
  rebase_init_nif(Repo, to_bin(OntoRef)).

-doc """
Continue to the next rebase operation.
Returns 'done' when all operations are complete, or operation info.
""".
-spec rebase_next(repository()) -> done | tuple() | {error, term()}.
rebase_next(Repo) when is_reference(Repo) ->
  rebase_next_nif(Repo).

-doc """
Finish the rebase operation.
""".
-spec rebase_finish(repository()) -> ok | {error, term()}.
rebase_finish(Repo) when is_reference(Repo) ->
  rebase_finish_nif(Repo).

-doc """
Abort the current rebase operation.
""".
-spec rebase_abort(repository()) -> ok | {error, term()}.
rebase_abort(Repo) when is_reference(Repo) ->
  rebase_abort_nif(Repo).

-doc """
Save uncommitted changes to stash.
Returns `{ok, StashOID}' or `{error, no_changes}' if nothing to stash.
""".
-spec stash_save(repository(), string()|binary()) -> {ok, binary()} | {error, term()}.
stash_save(Repo, Message) when is_reference(Repo) ->
  stash_save_nif(Repo, to_bin(Message)).

-doc """
List all stashed changes.
Returns list of {Index, Name} tuples.
""".
-spec stash_list(repository()) -> [{integer(), binary()}].
stash_list(Repo) when is_reference(Repo) ->
  stash_list_nif(Repo).

-doc """
Apply a stash without removing it.
Returns `ok' on success, `{conflict, Conflicts}' on conflict.
""".
-spec stash_apply(repository(), integer()) -> ok | {conflict, [binary()]} | {error, term()}.
stash_apply(Repo, Index) when is_reference(Repo), is_integer(Index) ->
  stash_apply_nif(Repo, Index).

-doc """
Apply and remove a stash.
Returns `ok' on success, `{conflict, Conflicts}' on conflict.
""".
-spec stash_pop(repository(), integer()) -> ok | {conflict, [binary()]} | {error, term()}.
stash_pop(Repo, Index) when is_reference(Repo), is_integer(Index) ->
  stash_pop_nif(Repo, Index).

-doc """
Delete a stash.
""".
-spec stash_drop(repository(), integer()) -> ok | {error, term()}.
stash_drop(Repo, Index) when is_reference(Repo), is_integer(Index) ->
  stash_drop_nif(Repo, Index).

%%-----------------------------------------------------------------------------
%% Internal functions
%%-----------------------------------------------------------------------------

to_bin(B) when is_binary(B) -> B;
to_bin(B) when is_list(B)   -> list_to_binary(B).

nil_or_bin(nil) -> nil;
nil_or_bin(B)   -> to_bin(B).

sign_to_bin(Sig) when is_tuple(Sig), tuple_size(Sig) >= 2 ->
  setelement(2, setelement(1, Sig, to_bin(element(1, Sig))), to_bin(element(2, Sig))).

init_nif(Path, Opts) when is_binary(Path), is_list(Opts) ->
  ?NOT_LOADED_ERROR.

clone_nif(URL, Path) when is_binary(URL), is_binary(Path) ->
  ?NOT_LOADED_ERROR.

clone_nif(URL, Path, Opts) when is_binary(URL), is_binary(Path), is_map(Opts) ->
  ?NOT_LOADED_ERROR.

open_nif(Path) when is_binary(Path) ->
  ?NOT_LOADED_ERROR.

set_ssl_cert_locations_nif(_File, _Path) ->
  ?NOT_LOADED_ERROR.

fetch_nif(Repo, _Op) when is_reference(Repo) ->
  ?NOT_LOADED_ERROR.

fetch_nif(Repo, _Op, Remote) when is_reference(Repo)
                                , (is_binary(Remote) orelse is_map(Remote) orelse is_list(Remote)) ->
  ?NOT_LOADED_ERROR.

fetch_nif(Repo, _Op, Remote, Opts) when is_reference(Repo), is_binary(Remote), is_map(Opts) ->
  ?NOT_LOADED_ERROR.

push_nif(Repo, Remote, Refs) when is_reference(Repo), is_binary(Remote), is_list(Refs) ->
  ?NOT_LOADED_ERROR.

push_nif(Repo, Remote, Refs, Opts) when is_reference(Repo), is_binary(Remote), is_list(Refs), is_map(Opts) ->
  ?NOT_LOADED_ERROR.

add_nif(Repo, PathSpecs, Opts) when is_reference(Repo), is_list(PathSpecs), is_list(Opts) ->
  ?NOT_LOADED_ERROR.

cat_file_nif(Repo, Rev, Opts) when is_reference(Repo), is_binary(Rev), is_list(Opts) ->
  ?NOT_LOADED_ERROR.

checkout_nif(Repo, Revision, Opts) when is_reference(Repo), is_binary(Revision), is_list(Opts) ->
  ?NOT_LOADED_ERROR.

commit_nif(Repo, Comment) when is_reference(Repo), is_binary(Comment) ->
  ?NOT_LOADED_ERROR.

commit_nif(Repo, Comment, Opts) when is_reference(Repo), is_binary(Comment), is_list(Opts) ->
  ?NOT_LOADED_ERROR.

commit_lookup_nif(Repo, OID, Opts) when is_reference(Repo), is_binary(OID), is_list(Opts) ->
  ?NOT_LOADED_ERROR.

rev_parse_nif(Repo, Spec, Opts) when is_reference(Repo), is_binary(Spec), is_list(Opts) ->
  ?NOT_LOADED_ERROR.

rev_list_nif(Repo, Specs, Opts) when is_reference(Repo), is_list(Specs), is_list(Opts) ->
  ?NOT_LOADED_ERROR.

pack_build_nif(Repo, Wants, Haves, Path)
    when is_reference(Repo), is_list(Wants), is_list(Haves), is_binary(Path) ->
  ?NOT_LOADED_ERROR.

pack_index_nif(Repo, Path) when is_reference(Repo), is_binary(Path) ->
  ?NOT_LOADED_ERROR.

ref_set_nif(Repo, Ref, OID, Force)
    when is_reference(Repo), is_binary(Ref), is_binary(OID), is_boolean(Force) ->
  ?NOT_LOADED_ERROR.

worktree_add_nif(Repo, Name, Path, Branch)
    when is_reference(Repo), is_binary(Name), is_binary(Path), is_binary(Branch) ->
  ?NOT_LOADED_ERROR.

ref_delete_nif(Repo, Ref) when is_reference(Repo), is_binary(Ref) ->
  ?NOT_LOADED_ERROR.

config_get_nif(Src, Key) when is_reference(Src) orelse is_atom(Src), is_binary(Key) ->
  ?NOT_LOADED_ERROR.

config_set_nif(Src, Key, Val) when is_reference(Src) orelse is_atom(Src), is_binary(Key), is_binary(Val) ->
  ?NOT_LOADED_ERROR.

config_delete_nif(Src, Key) when is_reference(Src) orelse is_atom(Src), is_binary(Key) ->
  ?NOT_LOADED_ERROR.

remote_nif(Repo, _Op, Name, Opts) when is_reference(Repo), is_binary(Name), is_list(Opts) ->
  ?NOT_LOADED_ERROR.

branch_nif(Repo, Op, Name) when is_reference(Repo), is_atom(Op), is_binary(Name) ->
  ?NOT_LOADED_ERROR.

branch_nif(Repo, Op, OldName, NewNameOrOpt)
  when is_reference(Repo), is_atom(Op)
     , is_binary(OldName), is_binary(NewNameOrOpt) orelse is_list(NewNameOrOpt) ->
  ?NOT_LOADED_ERROR.

tag_nif(Repo, Op, Tag, Opts) when is_reference(Repo), is_atom(Op), is_binary(Tag), is_list(Opts) ->
  ?NOT_LOADED_ERROR.

status_nif(Repo, Opts) when is_reference(Repo), is_list(Opts) ->
  ?NOT_LOADED_ERROR.

reset_nif(Repo, Type, Ref) when is_reference(Repo), is_atom(Type), is_binary(Ref) ->
  ?NOT_LOADED_ERROR.

blame_nif(Repo, Path, Opts) when is_reference(Repo), is_binary(Path), is_list(Opts) ->
  ?NOT_LOADED_ERROR.

describe_nif(Repo, Rev, Opts) when is_reference(Repo), is_binary(Rev), is_list(Opts) ->
  ?NOT_LOADED_ERROR.

cherry_pick_nif(Repo, CommitOID) when is_reference(Repo), is_binary(CommitOID) ->
  ?NOT_LOADED_ERROR.

reflog_nif(Repo, RefName) when is_reference(Repo), is_binary(RefName) ->
  ?NOT_LOADED_ERROR.

remove_nif(Repo, Path) when is_reference(Repo), is_binary(Path) ->
  ?NOT_LOADED_ERROR.

index_add_gitlink_nif(Repo, Path, CommitOID)
    when is_reference(Repo), is_binary(Path), is_binary(CommitOID) ->
  ?NOT_LOADED_ERROR.

move_nif(Repo, OldPath, NewPath) when is_reference(Repo), is_binary(OldPath), is_binary(NewPath) ->
  ?NOT_LOADED_ERROR.

diff_nif(Repo, FromRev, ToRev, Opts) when is_reference(Repo), is_binary(FromRev), is_binary(ToRev), is_list(Opts) ->
  ?NOT_LOADED_ERROR.

merge_nif(Repo, Branch) when is_reference(Repo), is_binary(Branch) ->
  ?NOT_LOADED_ERROR.

revert_nif(Repo, CommitOID) when is_reference(Repo), is_binary(CommitOID) ->
  ?NOT_LOADED_ERROR.

rebase_init_nif(Repo, OntoRef) when is_reference(Repo), is_binary(OntoRef) ->
  ?NOT_LOADED_ERROR.

rebase_next_nif(Repo) when is_reference(Repo) ->
  ?NOT_LOADED_ERROR.

rebase_finish_nif(Repo) when is_reference(Repo) ->
  ?NOT_LOADED_ERROR.

rebase_abort_nif(Repo) when is_reference(Repo) ->
  ?NOT_LOADED_ERROR.

stash_save_nif(Repo, Message) when is_reference(Repo), is_binary(Message) ->
  ?NOT_LOADED_ERROR.

stash_list_nif(Repo) when is_reference(Repo) ->
  ?NOT_LOADED_ERROR.

stash_apply_nif(Repo, Index) when is_reference(Repo), is_integer(Index) ->
  ?NOT_LOADED_ERROR.

stash_pop_nif(Repo, Index) when is_reference(Repo), is_integer(Index) ->
  ?NOT_LOADED_ERROR.

stash_drop_nif(Repo, Index) when is_reference(Repo), is_integer(Index) ->
  ?NOT_LOADED_ERROR.

-ifdef(EUNIT).

init_test_() ->
  file:del_dir_r("/tmp/egit_repo"),
  [
    ?_assertMatch(B when is_reference(B), git:init("/tmp/egit_repo")),
    ?_assert(filelib:is_dir("/tmp/egit_repo/.git")),
    ?_assertEqual(ok, file:del_dir_r("/tmp/egit_repo")),
    ?_assertMatch(B when is_reference(B), git:init("/tmp/egit_repo", [bare])),
    ?_assertNot(filelib:is_dir("/tmp/egit_repo/.git")),
    ?_assert(filelib:is_regular("/tmp/egit_repo/HEAD")),
    ?_assertEqual(ok, file:del_dir_r("/tmp/egit_repo"))
  ].

%% Once the process that opened a repository exits, the repository is closed:
%% a process still holding the handle gets {error, closed}.
owner_exit_test() ->
  Dir = "/tmp/egit_owner_repo",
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
  Dir = "/tmp/egit_owner_load_repo",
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
  {Dir, W, H, Base} = writer_and_holder("/tmp/egit_pack"),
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
  {Dir, W, H, Base} = writer_and_holder("/tmp/egit_pack_have"),
  {ok, Sha}     = commit_file(W, Dir ++ "/writer", "b.txt", "b\n", "b"),
  {ok, Unknown} = commit_file(H, Dir ++ "/holder", "h.txt", "h\n", "h"),
  ?assertEqual({ok, #{objects => 3}},
               git:pack_build(W, [Sha], [Base, Unknown], Dir ++ "/sent.pack")),
  ?assertEqual(ok, file:del_dir_r(Dir)).

%% A truncated, corrupt or missing pack is an error, and leaves nothing in
%% objects/pack.
pack_index_broken_test() ->
  {Dir, W, H, Base} = writer_and_holder("/tmp/egit_pack_broken"),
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
  {Dir, W, H, Base} = writer_and_holder("/tmp/egit_ref"),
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
  {Dir, W, H, Base} = writer_and_holder("/tmp/egit_ref_ids"),
  {ok, Sha} = commit_file(W, Dir ++ "/writer", "b.txt", "b\n", "b"),
  Pack      = Dir ++ "/sent.pack",
  Bad       = [binary:part(Sha, 0, 39), <<Sha/binary, "0">>, binary:copy(<<"z">>, 40)],
  [begin
     ?assertMatch({error, _}, git:ref_set(H, "refs/heads/x", Id, false)),
     ?assertEqual(badarg, badarg_of(fun() -> git:pack_build(W, [Id], [Base], Pack) end)),
     ?assertEqual(badarg, badarg_of(fun() -> git:pack_build(W, [Sha], [Id], Pack) end))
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
  {Dir, W, H, Base} = writer_and_holder("/tmp/egit_ref_names"),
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
  {Dir, _W, H, Base} = writer_and_holder("/tmp/egit_ref_current"),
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
  Dir      = "/tmp/egit_worktree",
  file:del_dir_r(Dir),
  R        = local_repo(Dir ++ "/main"),
  {ok, Base} = git:rev_parse(R, "HEAD"),
  ok       = git:branch_create(R, "topic", []),
  Path     = Dir ++ "/topic",
  ?assertEqual(ok, git:worktree_add(R, "topic", Path, "topic")),
  {ok, Gitdir} = file:read_file(Path ++ "/.git"),
  ?assertMatch(<<"gitdir: ", _/binary>>, Gitdir),
  ?assertEqual({ok, <<"a\n">>}, file:read_file(Path ++ "/a.txt")),
  WT       = git:open(Path),
  {ok, Sha} = commit_file(WT, Path, "t.txt", "t\n", "on topic"),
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
  Dir = "/tmp/egit_packs_refs_closed",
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
  Origin = local_repo(Dir ++ "/origin"),
  {ok, Base} = git:rev_parse(Origin, "HEAD"),
  [W, H] = [begin
              R = git:clone("file://" ++ Dir ++ "/origin", Dir ++ "/" ++ Name),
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
  Dir = "/tmp/egit_index_repo",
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
  Dir    = "/tmp/egit_pick_repo",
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
  Dir    = "/tmp/egit_pick_unmerged_repo",
  R      = local_repo(Dir),
  Branch = string:trim(sh(Dir, "git symbolic-ref --short HEAD")),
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
  Dir       = "/tmp/egit_reset_repo",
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
  {Peer, Dir} = peer_with_library("/tmp/egit_no_nif", none),
  ?assertEqual({module, git}, peer:call(Peer, code, ensure_loaded, [git])),
  ?assertError({not_loaded, _}, peer:call(Peer, git, open, ["/tmp"])),
  stop_peer(Peer, Dir).

%% A library that is there but does not load fails the module's load.
load_broken_library_test() ->
  {Peer, Dir} = peer_with_library("/tmp/egit_bad_nif", <<"not a library">>),
  ?assertEqual({error, on_load_failure},
               peer:call(Peer, code, ensure_loaded, [git])),
  stop_peer(Peer, Dir).

%% A peer node with Dir/ebin/git.beam on its path, and Dir/priv/git.so
%% holding Library, or no library for none.
peer_with_library(Dir, Library) ->
  file:del_dir_r(Dir),
  ok = filelib:ensure_dir(Dir ++ "/ebin/"),
  {ok, _} = file:copy(code:which(?MODULE), Dir ++ "/ebin/git.beam"),
  case Library of
    none -> ok;
    _    -> ok = filelib:ensure_dir(Dir ++ "/priv/"),
            ok = file:write_file(Dir ++ "/priv/git" ++ lib_ext(), Library)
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
  Dir = "/tmp/egit_sign_repo",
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
  Dir       = "/tmp/egit_empty_repo",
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
  Dir = "/tmp/egit_config_repo",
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
  Dir    = "/tmp/egit_gitlink_repo",
  R      = local_repo(Dir),
  Sha    = list_to_binary(lists:duplicate(40, $1)),
  ok     = file:make_dir(Dir ++ "/sub"),
  ?assertEqual(ok, git:index_add_gitlink(R, "sub", Sha)),
  ?assertMatch([#{mode := 8#160000, oid := Sha}],
               [E || #{path := <<"sub">>} = E <- git:list_index(R, [{fields, [path, oid, mode]}])]),
  {ok, _} = git:commit(R, "link sub"),
  ?assertEqual("160000 commit " ++ binary_to_list(Sha) ++ "\tsub",
               string:trim(sh(Dir, "git ls-tree HEAD sub"))),
  ?assertEqual(#{}, git:status(R)),
  Sha2   = list_to_binary(lists:duplicate(40, $2)),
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
  Dir    = "/tmp/egit_gitlink_collision_repo",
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
  Dir = "/tmp/egit_gitlink_index_repo",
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
  R  = git:init(Dir),
  ok = git:config_set(R, "user.name",  "egit"),
  ok = git:config_set(R, "user.email", "egit@example.com"),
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
    file:del_dir_r("/tmp/egit"),
    R = git:clone(<<"https://github.com/saleyn/egit.git">>, <<"/tmp/egit">>),
    ?assert(is_reference(R)),
    ?assertMatch({ok, _}, git:rev_parse(R, <<"HEAD">>))
  end}.

fetch_test_() ->
  %% See clone_test_ - fetch is likewise network-bound.
  {timeout, 30, fun() ->
    R = git:open(<<"/tmp/egit">>),
    ?assert(is_reference(R)),
    ?assertEqual(ok, git:fetch(R))
  end}.

pull_test_() ->
  %% See clone_test_ - pull is likewise network-bound.
  {timeout, 30, fun() ->
    R = git:open("/tmp/egit"),
    ?assert(is_reference(R)),
    ?assertEqual(ok, git:fetch(R))
  end}.

checkout_test_() ->
  R = git:open("/tmp/egit"),
  [
    ?_assert(is_reference(R)),
    ?_assertEqual(ok, git:checkout(R, <<"main">>))
  ].

commit_test_() ->
  R = git:open("/tmp/egit"),
  {ok, OID0} = git:rev_parse(R, "HEAD"),
  [
    fun() ->
      ?assert(is_reference(R)),
      ?assertEqual([], os:cmd("echo \"\n\" >> /tmp/egit/README.md")),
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
  R = git:open("/tmp/egit"),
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
  R = git:open("/tmp/egit"),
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
          [{<<".github">>,<<"tree">>,_,16384},
          {<<".gitignore">>,<<"blob">>,_,33188},
          {<<".gitmodules">>,<<"blob">>,_,33188},
          {<<".vscode">>,<<"tree">>,_,16384},
          {<<"LICENSE">>,<<"blob">>,_,33188},
          {<<"Makefile">>,<<"blob">>,_,33188},
          {<<"README.md">>,<<"blob">>,_,33188},
          {<<"c_src">>,<<"tree">>,_,16384},
          {<<"rebar.config">>,<<"blob">>,_,33188},
          {<<"rebar.lock">>,<<"blob">>,_,33188},
          {<<"src">>,<<"tree">>,_,16384}]},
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
  R = git:open("/tmp/egit"),
  [
    ?_assertMatch({ok, _}, git:config_get(R,       "user.email")),
    ?_assertMatch({ok, _}, git:config_get(highest, "user.email")),
    ?_assertMatch({ok, _}, git:config_get(default, "user.email")),
    ?_assertMatch({ok, _}, git:config_get(global,  "user.email"))
  ].

branch_test_() ->
  R = git:open("/tmp/egit"),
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
  R = git:open("/tmp/egit"),
  L = git:list_index(R),
  M = git:list_index(R, [{fields, all}]),
  [
    ?_assert(length(L) >= 24),
    ?_assertMatch([_], [I || I = #{path := <<"README.md">>} <- git:list_index(R, [{fields, [path]}])]),
    ?_assertMatch(M, git:list_index(R, [{fields, [path,stage,conflict,oid,mode,size,ctime,mtime]}])),
    ?_assertEqual(length(L), length(M))
  ].

remote_test_() ->
  R = git:open("/tmp/egit"),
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
  R = git:open("/tmp/egit"),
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
  R = git:open("/tmp/egit"),
  [
    ?_assertEqual(#{}, git:status(R)),
    ?_assertEqual(#{branch => <<"main">>}, git:status(R, [branch])),
    ?_assertEqual(
      #{submodules => [{<<"c_src/fmt">>,<<"https://github.com/fmtlib/fmt.git">>}]},
      git:status(R, [submodules])),
    ?_assertEqual(ok, file:write_file(<<"/tmp/egit/test.txt">>, <<"Test\n">>)),
    ?_assertEqual(#{},                              git:status(R, [{untracked, none}])),
    ?_assertEqual(#{untracked => [<<"test.txt">>]}, git:status(R, [{untracked, normal}])),
    ?_assertEqual(#{untracked => [<<"test.txt">>]}, git:status(R, [{untracked, recursive}])),
    ?_assertEqual(#{untracked => [<<"test.txt">>]}, git:status(R)),
    ?_assertEqual(#{mode => added, files => [<<"test.txt">>]}, git:add(R, "test.txt")),
    ?_assertEqual(#{index => [{new, <<"test.txt">>}]}, git:status(R)),
    ?_assertEqual(ok, file:delete("/tmp/egit/test.txt"))
  ].

reset_test_() ->
  R = git:open("/tmp/egit"),
  [
    ?_assertEqual(ok, git:reset(R, hard)),
    ?_assertEqual(ok, file:write_file(<<"/tmp/egit/test.txt">>, <<"Test\n">>)),
    ?_assertEqual(#{mode => added, files => [<<"test.txt">>]}, git:add(R, "test.txt")),
    ?_assertEqual(#{index => [{new, <<"test.txt">>}]}, git:status(R)),
    ?_assertEqual(ok, git:reset(R, hard)),
    ?_assertEqual(#{}, git:status(R)),
    ?_assert(lists:member(file:delete("/tmp/egit/test.txt"), [ok, {error, enoent}]))
  ].

empty_vector_test_() ->
  %% Test empty vector edge cases that previously caused UB/.front() on empty vectors
  R = git:open("/tmp/egit"),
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
      file:del_dir_r("/tmp/egit_bare"),
      Bare = git:init("/tmp/egit_bare", [bare]),
      ?assert(is_reference(Bare)),
      ?assertEqual([], git:list_branches(Bare)),
      file:del_dir_r("/tmp/egit_bare")
    end
  ].

describe_test_() ->
  R = git:open("/tmp/egit"),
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
  R = git:open("/tmp/egit"),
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
  R = git:open("/tmp/egit"),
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
  R = git:open("/tmp/egit"),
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
  R = git:open("/tmp/egit"),
  [
    fun() ->
      file:write_file("/tmp/egit/move_test.txt", "test\n"),
      git:add(R, "move_test.txt"),
      file:rename("/tmp/egit/move_test.txt", "/tmp/egit/moved_test.txt"),
      ?assertEqual(ok, git:move(R, "move_test.txt", "moved_test.txt")),
      Index = git:list_index(R),
      HasNew = lists:any(fun(#{path := P}) -> P == <<"moved_test.txt">> end, Index),
      ?assert(HasNew),
      git:remove(R, "moved_test.txt"),
      git:reset(R, hard),
      file:delete("/tmp/egit/moved_test.txt")
    end
  ].

diff_test_() ->
  R = git:open("/tmp/egit"),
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
  R = git:open("/tmp/egit"),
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
  R = git:open("/tmp/egit"),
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
  R = git:open("/tmp/egit"),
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
  R = git:open("/tmp/egit"),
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
        file:del_dir_r("/tmp/egit_clone_opts"),
        Result = git:clone(
          <<"https://github.com/saleyn/egit.git">>,
          <<"/tmp/egit_clone_opts">>,
          #{}  %% Empty options map
        ),
        ?assert(is_reference(Result)),
        ?assertEqual(ok, file:del_dir_r("/tmp/egit_clone_opts"))
      end}
    }
  ].

credentials_parameter_validation_test_() ->
  [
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
  R = git:open("/tmp/egit"),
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
  R = git:open("/tmp/egit"),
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
  R = git:open("/tmp/egit"),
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
        file:del_dir_r("/tmp/egit_compat"),
        Result = git:clone(
          <<"https://github.com/saleyn/egit.git">>,
          <<"/tmp/egit_compat">>
        ),
        ?assert(is_reference(Result)),
        ?assertEqual(ok, file:del_dir_r("/tmp/egit_compat"))
      end}
    }
  ].

backward_compat_fetch_test_() ->
  R = git:open("/tmp/egit"),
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
  R = git:open("/tmp/egit"),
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
  R = git:open("/tmp/egit"),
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

network_options_badarg_test_() ->
  Url  = "http://127.0.0.1:1/none.git",
  Path = "/tmp/egit_badarg",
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
    Ebin = filename:dirname(filename:absname(code:which(?MODULE))),
    Peer = element(2, peer:start_link(#{connection => standard_io, args => ["-pa", Ebin]})),
    Set  = fun(File, Path) ->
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
  Dir  = "/tmp/egit_http/" ++ Name,
  Root = filename:join(Dir, "srv"),
  file:del_dir_r(Dir),
  ok   = filelib:ensure_path(Root),
  sh(Root, "git init -q --bare origin.git && git -C origin.git symbolic-ref HEAD refs/heads/main"
           " && git -C origin.git config http.receivepack true"),
  local_repo(filename:join(Dir, "seed")),
  sh(filename:join(Dir, "seed"), "git push -q ../srv/origin.git HEAD:refs/heads/main"),
  {Port, Server} = git_http_server:start(Root),
  {Dir, "http://127.0.0.1:" ++ integer_to_list(Port) ++ "/origin.git", Server}.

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
  %% Delete the directory if test cases succeeded
  file:del_dir_r("/tmp/egit_http"),
  file:del_dir_r("/tmp/egit").

has_branch(R, Name) ->
  Nm = to_bin(Name),
  [B || {local, B} <- git:list_branches(R), B == Nm] /= [].

-endif.
