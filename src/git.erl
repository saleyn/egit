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
-doc """
A push the server refused: each refused ref with the server's reason, and the
lines the server sent (what `git push` shows as `remote:`).
""".
-type push_rejection() :: {rejected, [{Ref :: binary(), Reason :: binary()}],
                                     Messages :: [binary()]}.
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
-export_type([signature/0, push_rejection/0]).

-define(LIBNAME, ?MODULE).
-define(NOT_LOADED_ERROR,
  erlang:nif_error({not_loaded, [{module, ?MODULE}, {line, ?LINE}]})).


on_load() ->
  SoName = so_name(),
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

%% The NIF library, without its extension: in priv/, or in native/ beside it
%% when only that one is there (a Mix test build with `host_nif: :test').
so_name() ->
  Priv =
    case code:priv_dir(?LIBNAME) of
      {error, bad_name} ->
        case code:which(?MODULE) of
          Filename when is_list(Filename) ->
            filename:join(filename:dirname(filename:dirname(Filename)), "priv");
          _ ->
            "../priv"
        end;
      Dir ->
        Dir
    end,
  Native = filename:join(filename:dirname(Priv), "native"),
  Found  = [D || D <- [Priv, Native],
                 filelib:is_file(filename:join(D, ?LIBNAME) ++ lib_ext())],
  filename:join(hd(Found ++ [Priv]), ?LIBNAME).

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
- MFA callback `{Module, Function, Args}`: not supported yet, passing one raises `badarg`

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
-spec push(repository()) -> ok | {error, binary() | push_rejection()}.
push(Repo)          -> push_nif(Repo, <<"origin">>, []).

-doc "Push to given remote".
-spec push(repository(), binary()|string()) -> ok | {error, binary() | push_rejection()}.
push(Repo, Remote)  -> push_nif(Repo, to_bin(Remote), []).

-doc """
Push refs to given remote.

Refs is a list of reference specifications, e.g.:
- `[<<"refs/heads/main:refs/heads/main">>]`
- `[<<"main">>]` - shorthand for `refs/heads/main:refs/heads/main`
""".
-spec push(repository(), binary()|string(), [binary()|string()]) ->
        ok | {error, binary() | push_rejection()}.
push(Repo, Remote, Refs) when is_list(Refs) ->
  push_nif(Repo, to_bin(Remote), [to_bin(M) || M <- Refs]).

-doc """
Push refs to given remote with options.

A push the server refuses, wholly or in part, returns
`{error, {rejected, Refs, Messages}}`: `Refs` the refused refs with the
server's reason, `[{<<"refs/heads/main">>, <<"pre-receive hook declined">>}]`,
and `Messages` the lines the server sent the client (what `git push` shows
as `remote:`, a hook's explanation for instance), the last 64 KB of them.
libgit2 itself only fails when the push could not be made.

Options map can include:
- `credentials` - Credentials for authentication (see `clone/3` for format)
- `headers` - Extra HTTP headers (see `clone/3`)
- `progress` - Transfer progress messages (see `clone/3`)
""".
-spec push(repository(), binary()|string(), [binary()|string()], Options :: map()) ->
        ok | {error, binary() | push_rejection()}.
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
-spec branch_create(repository(), binary()|string()) ->
        ok | {error, binary()}.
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
-spec branch_rename(repository(), binary()|string(), binary()|string()) ->
        ok | {error, binary()}.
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
-spec remote_set_url(repository(), binary()|string(), binary()|string(), [push]) ->
        ok | {error, binary()}.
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
-spec list_branches(repository()) -> [{local|remote, binary()}].
list_branches(Repo) ->
  list_branches(Repo, []).

-doc """
List index.
See list_index/2.
""".
-spec list_index(repository()) -> [list_index_entry()].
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
