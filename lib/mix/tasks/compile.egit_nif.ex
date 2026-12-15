defmodule Mix.Tasks.Compile.EgitNif do
  @shortdoc "Builds egit's NIF for the host"
  @moduledoc """
  Builds the NIF for the host with `c_src/Makefile`, against the system libgit2
  (found with `pkg-config`), as rebar3's `pre_hooks` do.

  The application's configuration says whether, and where:

      config :egit, host_nif: true | :test | false

    * `true`, the default, builds into `priv/`, in every environment: what
      rebar3 builds.
    * `:test` builds in the test build only (`_build/test`), into
      `_build/test/lib/egit/native/`. It is for an application that ships to
      another target than the host, and needs the host's NIF for its tests
      only. `_build/<env>/lib/egit/priv` is a link to the dependency's own
      `priv/`, so a library there is shared by every environment, and packed by
      any tool that bundles `priv/` for the target.
    * `false` never builds: a cross build, or a system that runs without the
      NIF. `git` still loads, and its functions raise `not_loaded`.

  The `EGIT_HOST_NIF` environment variable (`1`, `test` or `0`) overrides the
  configuration when it is set.

  A change of the setting applies the next time egit is compiled
  (`mix deps.compile egit --force`). It does not remove a library built before.
  """
  use Mix.Task.Compiler

  @impl Mix.Task.Compiler
  def run(_args) do
    case output_dir(host_nif()) do
      nil -> {:noop, []}
      dir -> build(dir)
    end
  end

  @impl Mix.Task.Compiler
  def clean do
    File.rm(Path.join(priv_dir(), "git.so"))
    File.rm_rf!(native_dir())
    File.rm_rf!(obj_dir())
    :ok
  end

  defp host_nif do
    case System.get_env("EGIT_HOST_NIF") do
      unset when unset in [nil, ""] -> Application.get_env(:egit, :host_nif, true)
      "1" -> true
      "test" -> :test
      "0" -> false
      other -> Mix.raise("EGIT_HOST_NIF must be 1, test or 0, got: #{inspect(other)}")
    end
  end

  defp output_dir(true), do: priv_dir()

  # Mix compiles a dependency in :prod whatever the application's environment:
  # the build path tells, not Mix.env/0.
  defp output_dir(:test) do
    if Path.basename(Mix.Project.build_path()) == "test", do: native_dir()
  end

  defp output_dir(false), do: nil

  defp output_dir(other) do
    Mix.raise("config :egit, host_nif: must be true, :test or false, got: #{inspect(other)}")
  end

  defp build(dir) do
    System.find_executable("make") || Mix.raise("egit: make is needed to build the NIF")
    so = Path.join(dir, "git.so")
    before = mtime(so)
    File.mkdir_p!(dir)

    {output, status} =
      System.cmd("make", ["-s", "-C", "c_src"],
        env: [{"SO_OUTPUT", so}, {"OBJ_DIR", obj_dir()}],
        stderr_to_stdout: true
      )

    if status != 0 do
      Mix.shell().error(output)
      Mix.raise("egit: building the NIF failed (make exited with #{status})")
    end

    # Links priv/ into _build when this build has just created it.
    Mix.Project.build_structure()
    {if(mtime(so) == before, do: :noop, else: :ok), []}
  end

  defp mtime(path) do
    case File.stat(path) do
      {:ok, %{mtime: mtime}} -> mtime
      {:error, _} -> nil
    end
  end

  defp priv_dir, do: Path.join(File.cwd!(), "priv")
  defp native_dir, do: Path.join(Mix.Project.app_path(), "native")
  defp obj_dir, do: Path.join(Mix.Project.app_path(), "obj")
end
