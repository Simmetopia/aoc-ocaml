defmodule Aoc2026.MixProject do
  use Mix.Project

  def project do
    [
      app: :aoc_2026,
      version: "0.1.0",
      elixir: "~> 1.15",
      start_permanent: Mix.env() == :prod,
      elixirc_paths: elixirc_paths(Mix.env()),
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

  # No dependencies: downloads use OTP's :httpc/:ssl, so nothing needs
  # fetching and `mix test` works offline.
  defp deps, do: []
end
