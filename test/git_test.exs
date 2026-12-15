defmodule GitTest do
  # The behaviour is tested in git_repo_tests.erl: here, the Elixir functions
  # and their defaults.
  use ExUnit.Case, async: true

  @moduletag :tmp_dir

  defp commit_file(repo, name) do
    File.write!(Path.join(Git.path(repo), name), name)
    {:ok, _} = Git.add(repo, name)
    {:ok, {:ok, sha}} = Git.commit(repo, "add #{name}")
    sha
  end

  defp origin(dir) do
    {:ok, repo} = Git.init(Path.join(dir, "origin"))
    {:ok, :ok} = Git.run(repo, :config_set, ["user.name", "egit"])
    {:ok, :ok} = Git.run(repo, :config_set, ["user.email", "egit@example.com"])
    commit_file(repo, "a.txt")
    repo
  end

  test "local operations", %{tmp_dir: dir} do
    repo = origin(dir)
    assert Git.path(repo) == Path.join(dir, "origin")
    assert {:ok, ^repo} = Git.open([dir, "/origin"])
    assert Git.status(repo) == {:ok, %{}}
    assert {:ok, %{branch: _}} = Git.status(repo, [:branch])
    assert {:ok, [_sha]} = Git.run(repo, :rev_list, [["HEAD"], []])
    assert Git.close(repo) == :ok
    refute Process.alive?(repo)
    assert {:error, {:git, message}} = Git.open(Path.join(dir, "none"))
    assert message =~ "Failed to open git repo"
  end

  test "network operations", %{tmp_dir: dir} do
    origin = origin(dir)
    {:ok, bare} = Git.init(Path.join(dir, "bare.git"), [:bare])

    {:ok, repo} = Git.clone("file://" <> Git.path(origin), Path.join(dir, "clone"))
    assert_receive {:egit, ^repo, {:clone, :ok}}, 10_000

    sha = commit_file(origin, "b.txt")
    :ok = Git.fetch(repo)
    assert_receive {:egit, ^repo, {:fetch, :ok}}, 10_000
    :ok = Git.pull(repo)
    assert_receive {:egit, ^repo, {:pull, :ok}}, 10_000
    {:ok, [branch]} = Git.run(repo, :list_branches, [[:local]]) |> names()
    assert {:ok, {:ok, ^sha}} = Git.run(repo, :rev_parse, ["origin/" <> branch])

    {:ok, :ok} = Git.run(repo, :remote_add, ["bare", "file://" <> Git.path(bare)])
    ref = "refs/heads/" <> branch
    :ok = Git.push(repo, "bare", [ref])
    assert_receive {:egit, ^repo, {:push, :ok}}, 10_000
    assert {:ok, {:ok, _}} = Git.run(bare, :rev_parse, [ref])

    :ok = Git.push(repo)
    assert_receive {:egit, ^repo, {:push, _}}, 10_000
  end

  defp names({:ok, branches}), do: {:ok, for({:local, name} <- branches, do: name)}

  test "a failed clone", %{tmp_dir: dir} do
    {:ok, repo} = Git.clone("file://" <> Path.join(dir, "none"), Path.join(dir, "clone"))
    assert_receive {:egit, ^repo, {:clone, {:error, {:git, _}}}}, 10_000
  end
end
