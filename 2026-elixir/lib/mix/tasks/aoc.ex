defmodule Mix.Tasks.Aoc do
  @shortdoc "Runs an Advent of Code day on its real input"
  @moduledoc """
  Runs `Aoc2026.Day<N>` on `inputs/<N>.in`, downloading the input first if
  it is not cached.

      mix aoc 4            # both parts
      mix aoc 4 1          # part 1 only
      mix aoc day4_test 2  # editor tasks may pass a file name
      mix aoc 4 --refresh  # download the input again

  Develop against the puzzle example with `mix test`; this task is for the
  real answer.
  """

  use Mix.Task

  alias Aoc2026.{Day, Input}

  @usage "Usage: mix aoc <day> [1|2] [--refresh]"

  @impl Mix.Task
  def run(args) do
    with {:ok, day, part, refresh} <- parse_args(args),
         {:ok, module} <- Day.module(day) do
      Mix.Task.run("app.start")
      input = Input.load(File.cwd!(), day, refresh: refresh)

      for {n, answer} <- Day.solve(module, input, part) do
        IO.puts("part #{n}: #{format(answer)}")
      end

      :ok
    else
      {:error, message} -> Mix.raise(message)
    end
  rescue
    error in Input.Error -> Mix.raise(error.message)
  end

  @doc false
  @spec parse_args([String.t()]) ::
          {:ok, pos_integer(), Day.selection(), boolean()} | {:error, String.t()}
  def parse_args(args) do
    case OptionParser.parse(args, strict: [refresh: :boolean], aliases: [r: :refresh]) do
      {opts, positional, []} ->
        with {:ok, day, part} <- positional(positional) do
          {:ok, day, part, Keyword.get(opts, :refresh, false)}
        end

      {_opts, _positional, _invalid} ->
        usage()
    end
  end

  defp positional([day]), do: positional([day, "both"])

  defp positional([day, part]) do
    with {:ok, day} <- day(day), {:ok, part} <- part(part), do: {:ok, day, part}
  end

  defp positional(_args), do: usage()

  defp day(text) do
    with [_, digits] <- Regex.run(~r/^(?:day)?(\d+)(?:_test)?$/, text),
         day when day in 1..25 <- String.to_integer(digits) do
      {:ok, day}
    else
      _ -> usage()
    end
  end

  defp part("both"), do: {:ok, :both}
  defp part("1"), do: {:ok, 1}
  defp part("2"), do: {:ok, 2}
  defp part(_text), do: usage()

  defp usage, do: {:error, @usage}

  defp format(answer) when is_binary(answer) or is_number(answer), do: to_string(answer)
  defp format(answer), do: inspect(answer)
end
