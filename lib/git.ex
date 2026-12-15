defmodule Git do
  @moduledoc """
  Git repositories, one process each: `:git_repo` for Elixir.

      {:ok, repo} = Git.clone("https://github.com/saleyn/egit.git", "/tmp/egit")
      receive do: ({:egit, ^repo, {:clone, :ok}} -> :ok)

      {:ok, status} = Git.status(repo)
      {:ok, {:ok, sha}} = Git.run(repo, :rev_parse, ["HEAD"])

  Local operations (`status/2`, `add/2`, `commit/2`, and any other function of
  `:git` with `run/4`, except the network ones) return `{:ok, result}` or
  `{:error, reason}`.

  Network operations (`clone/3`, `fetch/3`, `pull/3`, `push/4`) return at once,
  and the calling process receives the result, in a `GenServer` or a LiveView
  for instance:

      def handle_info({:egit, repo, {:fetch, :ok}}, state), do: ...
      def handle_info({:egit, repo, {:fetch, {:error, reason}}}, state), do: ...

  The functions are those of `:git_repo`, whose documentation has the details:
  what runs where, the `t:reason/0`s, and `:deferred`, which an application with
  a `:git_network` module can receive too:

      config :egit, network: MyApp.Network
  """

  @type repo :: :git_repo.repo()
  @type reason :: :git_repo.reason()
  @type event :: :git_repo.event()

  @doc "Opens an existing repository."
  @spec open(Path.t()) :: {:ok, repo()} | {:error, reason()}
  def open(path), do: :git_repo.open(to_path(path))

  @doc "Creates a repository, a bare one with `[:bare]`."
  @spec init(Path.t(), [:bare]) :: {:ok, repo()} | {:error, reason()}
  def init(path, opts \\ []), do: :git_repo.init(to_path(path), opts)

  @doc """
  Clones a repository. The caller receives `{:egit, repo, {:clone, result}}`.

  See `:git.clone/3` for the options.
  """
  @spec clone(String.t(), Path.t(), map()) :: {:ok, repo()} | {:error, reason()}
  def clone(url, path, opts \\ %{}), do: :git_repo.clone(url, to_path(path), opts)

  @doc "Stops the repository's process."
  @spec close(repo()) :: :ok
  defdelegate close(repo), to: :git_repo

  @doc "The repository's absolute path."
  @spec path(repo()) :: Path.t()
  defdelegate path(repo), to: :git_repo

  @doc "Fetches from a remote. The caller receives `{:egit, repo, {:fetch, result}}`."
  @spec fetch(repo(), String.t(), map()) :: :ok
  def fetch(repo, remote \\ "origin", opts \\ %{}), do: :git_repo.fetch(repo, remote, opts)

  @doc """
  Fetches from a remote, as `:git.pull/3`, which does not merge. The caller
  receives `{:egit, repo, {:pull, result}}`.
  """
  @spec pull(repo(), String.t(), map()) :: :ok
  def pull(repo, remote \\ "origin", opts \\ %{}), do: :git_repo.pull(repo, remote, opts)

  @doc "Pushes refs to a remote. The caller receives `{:egit, repo, {:push, result}}`."
  @spec push(repo(), String.t(), [String.t()], map()) :: :ok
  def push(repo, remote \\ "origin", refs \\ [], opts \\ %{}),
    do: :git_repo.push(repo, remote, refs, opts)

  @doc "The repository's status. See `:git.status/2` for the options."
  @spec status(repo(), list()) :: {:ok, map()} | {:error, reason()}
  def status(repo, opts \\ []), do: :git_repo.status(repo, opts)

  @doc "Stages a path, or a list of paths or patterns."
  @spec add(repo(), String.t() | [String.t()]) :: {:ok, term()} | {:error, reason()}
  defdelegate add(repo, paths), to: :git_repo

  @doc "Commits the index: `{:ok, {:ok, id}}`, or `{:ok, {:ok, nil}}` with nothing to commit."
  @spec commit(repo(), String.t()) :: {:ok, term()} | {:error, reason()}
  defdelegate commit(repo, message), to: :git_repo

  @doc """
  Runs `:git.fun(handle, args...)` in the repository's process.

  The result is `{:ok, result}`, whatever `result` is, or `{:error, reason}` if
  the function raises. `:clone`, `:fetch`, `:pull` and `:push` are refused with
  `{:error, :network_operation}`: use the functions of this module.
  """
  @spec run(repo(), atom(), list(), timeout()) :: {:ok, term()} | {:error, reason()}
  def run(repo, fun, args \\ [], timeout \\ 15_000), do: :git_repo.run(repo, fun, args, timeout)

  # Path.t() is chardata, which may hold binaries in a list.
  defp to_path(path), do: IO.chardata_to_string(path)
end
