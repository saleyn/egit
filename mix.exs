defmodule Egit.MixProject do
  use Mix.Project

  # The Mix build. rebar.config stays the reference build: the version and the
  # description are read from src/egit.app.src, and the NIF is built from
  # c_src/Makefile, as rebar3 does (lib/mix/tasks/compile.egit_nif.ex).
  @app_src "src/egit.app.src"

  def project do
    [
      app: :egit,
      version: to_string(app_src(:vsn)),
      description: to_string(app_src(:description)),
      # The -doc attributes of src/ need OTP 27, hence Elixir 1.17.
      elixir: "~> 1.17",
      compilers: Mix.compilers() ++ [:egit_nif],
      deps: []
    ]
  end

  def application do
    [description: app_src(:description), extra_applications: [:logger]]
  end

  defp app_src(key) do
    {:ok, [{:application, :egit, props}]} = :file.consult(@app_src)
    Keyword.fetch!(props, key)
  end
end
