defmodule Aoc2026.Day2 do
  @moduledoc """
  Day 2: colour-ring reduction.

  Walking `roygbv` in a circle, each requested colour advances the ring to
  that colour; landing on the current colour costs a full lap. Part 2
  reorders the sequence by `rvbgyo` first.
  """

  @behaviour Aoc2026.Day

  @type t :: String.t()

  @ring "roygbv"
  @ring_size 6
  @sort_order "rvbgyo"

  @impl true
  @spec parse(String.t()) :: t()
  def parse(input), do: String.trim(input)

  @impl true
  def part1(sequence) do
    sequence
    |> String.to_charlist()
    |> reduce_ring()
  end

  @impl true
  def part2(sequence) do
    sequence
    |> String.to_charlist()
    |> Enum.sort_by(fn char -> index_in(@sort_order, char) end)
    |> reduce_ring()
  end

  defp reduce_ring(chars), do: walk(chars, 0, 0)

  defp walk([], _position, sum), do: sum

  defp walk([char | rest], position, sum) do
    distance = distance_to_next(position, char)
    walk(rest, position + distance, sum + distance)
  end

  defp distance_to_next(position, target) do
    target_index = index_in(@ring, target)
    distance = Integer.mod(target_index - Integer.mod(position, @ring_size), @ring_size)
    if distance == 0, do: @ring_size, else: distance
  end

  defp index_in(order, char) do
    case :binary.match(order, <<char>>) do
      {index, 1} -> index
      :nomatch -> order_size(order)
    end
  end

  defp order_size(order), do: byte_size(order)
end
