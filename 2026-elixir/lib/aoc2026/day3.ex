defmodule Aoc2026.Day3 do
  @moduledoc """
  Day 3: squares in a `#` grid.

  Part 1 counts axis-aligned squares; part 2 counts every square whose four
  corners are `#`, including rotated ones.
  """

  @behaviour Aoc2026.Day

  @type cell :: {non_neg_integer(), non_neg_integer()}
  @type t :: %{
          rows: non_neg_integer(),
          columns: non_neg_integer(),
          cells: MapSet.t(cell())
        }

  @impl true
  @spec parse(String.t()) :: t()
  def parse(input) do
    lines =
      input
      |> String.split("\n", trim: true)
      |> Enum.map(&String.trim_trailing(&1, "\r"))

    cells =
      for {line, row} <- Enum.with_index(lines),
          {?#, column} <- Enum.with_index(String.to_charlist(line)),
          into: MapSet.new(),
          do: {row, column}

    %{
      rows: length(lines),
      columns: lines |> Enum.map(&String.length/1) |> Enum.max(fn -> 0 end),
      cells: cells
    }
  end

  @impl true
  def part1(%{rows: rows, columns: columns, cells: cells}) do
    Enum.sum(
      for {row, column} <- cells,
          size <- 1..max_side(row, column, rows, columns)//1,
          corners?(cells, row, column, size),
          do: 1
    )
  end

  @impl true
  def part2(%{cells: cells}) do
    points = cells |> MapSet.to_list() |> Enum.sort()

    Enum.sum(
      for {{row, column}, index} <- Enum.with_index(points),
          {other_row, other_column} <- Enum.drop(points, index + 1),
          square?(cells, {row, column}, {other_row, other_column}),
          do: 1
    )
  end

  defp max_side(row, column, rows, columns) do
    min(rows - 1 - row, columns - 1 - column)
  end

  defp corners?(cells, row, column, size) do
    MapSet.member?(cells, {row, column + size}) and
      MapSet.member?(cells, {row + size, column}) and
      MapSet.member?(cells, {row + size, column + size})
  end

  # `left` and `right` are a side of the square as listed, with `left` first.
  # Rotating that side a quarter turn gives the other two corners.
  defp square?(cells, {left_row, left_column}, {right_row, right_column}) do
    down = right_row - left_row
    across = right_column - left_column

    down > 0 and across >= 0 and
      MapSet.member?(cells, {left_row - across, left_column + down}) and
      MapSet.member?(cells, {right_row - across, right_column + down})
  end
end
