defmodule Aoc2026.MixProject do
  use Mix.Project

  def project do
    [
      app: :aoc_2026,
      version: "0.1.0",
      elixir: "~> 1.15",
      start_permanent: Mix.env() == :prod,
      elixirc_paths: elixirc_paths(Mix.env()),
      escript: escript(),
      deps: deps()
    ]
  end

  def application do
    [
      extra_applications: [:logger, :inets, :ssl]
    ]
  end

  defp elixirc_paths(:test), do: ["lib", "test/support"]
  defp elixirc_paths(_env), do: ["lib"]

  defp escript do
    [
      main_module: Aoc2026.CLI,
      name: "aoc"
    ]
  end

  # The project deliberately has no dependencies: downloading uses OTP's
  # :httpc/:ssl, so `mix test` and `mix escript.build` work offline.
  defp deps, do: []
end
