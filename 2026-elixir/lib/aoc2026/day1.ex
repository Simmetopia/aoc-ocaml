defmodule Aoc2026.Day1 do
  @moduledoc """
  Day 1: the three most (part 1) and least (part 2) frequent IDs.

  Each ID is counted; ties are broken by the smallest numeric ID, matching
  the sorted-group behaviour of the OCaml solution.
  """

  @behaviour Aoc2026.Day

  @type t :: [integer()]

  @impl true
  @spec parse(String.t()) :: t()
  def parse(input) do
    input
    |> String.split("\n")
    |> Enum.map(&String.trim/1)
    |> Enum.reject(&(&1 == ""))
    |> Enum.map(&String.to_integer/1)
  end

  @impl true
  def part1(ids) do
    ids
    |> Enum.frequencies()
    |> Enum.sort_by(fn {id, count} -> {-count, id} end)
    |> Enum.take(3)
    |> product()
  end

  @impl true
  def part2(ids) do
    ids
    |> Enum.frequencies()
    |> Enum.sort_by(fn {id, count} -> {count, id} end)
    |> Enum.take(3)
    |> product()
  end

  defp product(entries) do
    Enum.reduce(entries, 1, fn {id, _count}, acc -> id * acc end)
  end
end
