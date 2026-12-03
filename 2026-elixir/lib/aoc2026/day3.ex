defmodule Aoc2026.Day3 do
  @moduledoc """
  Day 3: squares in a `#` grid.

  Part 1 counts axis-aligned squares; part 2 counts every square whose four
  corners are `#`, including rotated ones.
  """

  @behaviour Aoc2026.Day

  @type t :: %{
          rows: non_neg_integer(),
          columns: non_neg_integer(),
          cells: MapSet.t({non_neg_integer(), non_neg_integer()})
        }

  @impl true
  @spec parse(String.t()) :: t()
  def parse(input) do
    lines = input |> String.split("\n") |> Enum.map(&String.trim_trailing(&1, "\r"))
    lines = drop_trailing_blank(lines)

    cells =
      for {line, row} <- Enum.with_index(lines),
          {char, column} <- line |> String.to_charlist() |> Enum.with_index(),
          char == ?#,
          into: MapSet.new(),
          do: {row, column}

    %{
      rows: length(lines),
      columns: lines |> Enum.map(&length(String.to_charlist(&1))) |> Enum.max(fn -> 0 end),
      cells: cells
    }
  end

  @impl true
  def part1(%{rows: 0}), do: 0

  def part1(%{rows: rows, columns: columns, cells: cells}) do
    for row <- 0..(rows - 1)//1,
        column <- 0..(columns - 1)//1,
        MapSet.member?(cells, {row, column}),
        reduce: 0 do
      acc ->
        max_size = min(rows - 1 - row, columns - 1 - column)

        acc +
          Enum.count(1..max_size//1, fn size ->
            MapSet.member?(cells, {row, column + size}) and
              MapSet.member?(cells, {row + size, column}) and
              MapSet.member?(cells, {row + size, column + size})
          end)
    end
  end

  @impl true
  def part2(%{cells: cells}) do
    points = cells |> MapSet.to_list() |> Enum.sort()
    count_pairs(points, cells, 0)
  end

  defp count_pairs([], _cells, acc), do: acc

  defp count_pairs([point | rest], cells, acc) do
    count_pairs(rest, cells, acc + Enum.count(rest, &square?(point, &1, cells)))
  end

  defp square?({r1, c1}, {r2, c2}, cells) do
    dr = r2 - r1
    dc = c2 - c1

    dr > 0 and dc >= 0 and
      MapSet.member?(cells, {r1 - dc, c1 + dr}) and
      MapSet.member?(cells, {r2 - dc, c2 + dr})
  end

  defp drop_trailing_blank(lines) do
    case List.last(lines) do
      "" -> Enum.drop(lines, -1)
      _ -> lines
    end
  end
end
