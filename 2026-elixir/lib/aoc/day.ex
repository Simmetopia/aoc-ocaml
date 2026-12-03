defmodule Aoc2026.Day do
  @moduledoc """
  Contract for one puzzle day.

  A day parses its input once and answers both parts from the parsed value.
  Puzzle examples live in the day's test file; production modules only run
  against the cached or downloaded input.
  """

  @type answer :: number() | String.t()

  @callback title() :: String.t()
  @callback parse(String.t()) :: term()
  @callback part1(term()) :: answer()
  @callback part2(term()) :: answer()

  @days %{
    1 => Aoc2026.Days.Day1,
    2 => Aoc2026.Days.Day2,
    3 => Aoc2026.Days.Day3
  }

  @doc "Returns the implemented day numbers in ascending order."
  @spec numbers() :: [pos_integer()]
  def numbers, do: @days |> Map.keys() |> Enum.sort()

  @doc "Returns `[{day, module}]` for every implemented day."
  @spec all() :: [{pos_integer(), module()}]
  def all, do: Enum.map(numbers(), fn day -> {day, Map.fetch!(@days, day)} end)

  @doc "Returns `{:ok, module}` for an implemented day, otherwise `:error`."
  @spec get(integer()) :: {:ok, module()} | :error
  def get(day) do
    case Map.fetch(@days, day) do
      {:ok, module} -> {:ok, module}
      :error -> :error
    end
  end

  @doc "Parses `input` once and evaluates both parts."
  @spec solve(module(), String.t()) :: %{part1: answer(), part2: answer()}
  def solve(module, input) do
    parsed = module.parse(input)

    %{
      part1: module.part1(parsed),
      part2: module.part2(parsed)
    }
  end
end
