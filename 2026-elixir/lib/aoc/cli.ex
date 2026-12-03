defmodule Aoc2026.CLI do
  @moduledoc """
  Command-line entry point for the Advent of Code 2026 solutions.

      aoc <day>           Run day 1-12 (downloads input if not cached)
      aoc fetch <day>     Download/refresh a day's input without running
      aoc all             Run every implemented day with a cached input
      aoc list            Show which inputs are cached
      aoc clean [day]     Delete cached input(s)

  Options: `-r/--refresh`, `-t/--time`, `-h/--help`.
  """

  alias Aoc2026.Day
  alias Aoc2026.InputError
  alias Aoc2026.Inputs

  @first_day 1
  @last_day 12
  @usage """
  Advent of Code 2026 (Elixir)

  Usage:
    aoc <day>           Run day 1-12 (downloads input if not cached)
    aoc fetch <day>     Download/refresh a day's input without running
    aoc all             Run every implemented day with a cached input
    aoc list            Show which inputs are cached
    aoc clean [day]     Delete cached input(s)

  Options:
    -r, --refresh       Ignore the cache and download the input again
    -t, --time          Print per-part timings to stderr
    -h, --help          Show this help
  """

  @doc "Escript entry point."
  @spec main([String.t()]) :: no_return() | :ok
  def main(argv) do
    case run(argv) do
      0 -> :ok
      code -> System.halt(code)
    end
  end

  @doc "Runs the CLI and returns an exit code."
  @spec run([String.t()]) :: non_neg_integer()
  def run(argv) do
    case parse_args(argv) do
      {:ok, true, _opts, _args} ->
        IO.puts(@usage)
        0

      {:ok, false, opts, args} ->
        dispatch(args, opts)

      :error ->
        IO.puts(:stderr, @usage)
        2
    end
  rescue
    error in InputError ->
      IO.puts(:stderr, "error: " <> Exception.message(error))
      1
  end

  # -- argument parsing ------------------------------------------------------

  defp parse_args(argv, opts \\ %{refresh: false, time: false}, args \\ [])

  defp parse_args([], opts, args), do: {:ok, false, opts, Enum.reverse(args)}

  defp parse_args([arg | rest], opts, args) do
    case arg do
      help when help in ["-h", "--help"] ->
        {:ok, true, opts, args}

      refresh when refresh in ["-r", "--refresh"] ->
        parse_args(rest, %{opts | refresh: true}, args)

      time when time in ["-t", "--time"] ->
        parse_args(rest, %{opts | time: true}, args)

      "-" <> _unknown ->
        :error

      positional ->
        parse_args(rest, opts, [positional | args])
    end
  end

  # -- commands --------------------------------------------------------------

  defp dispatch([], _opts) do
    IO.puts(:stderr, @usage)
    2
  end

  defp dispatch(["fetch" | rest], _opts), do: command_fetch(rest)
  defp dispatch(["all"], opts), do: command_all(opts)
  defp dispatch(["list"], _opts), do: command_list()
  defp dispatch(["clean" | rest], _opts), do: command_clean(rest)

  defp dispatch([day_text | _rest], opts) do
    case parse_day(day_text) do
      {:ok, day} -> command_run(day, opts)
      :error -> unknown_day(day_text)
    end
  end

  defp command_run(day, opts) do
    case Day.get(day) do
      {:ok, module} ->
        root = Inputs.root()

        if opts.refresh do
          Inputs.load(root, day, refresh: true)
        end

        input = Inputs.load(root, day)
        run_day(module, input, opts)
        0

      :error ->
        IO.puts(:stderr, "Day #{day} is not implemented yet")
        2
    end
  end

  defp run_day(module, input, %{time: false}) do
    %{part1: part1, part2: part2} = Day.solve(module, input)

    IO.puts("== #{module.title()} ==")
    IO.puts("part 1: #{part1}")
    IO.puts("part 2: #{part2}")
  end

  defp run_day(module, input, %{time: true}) do
    parsed = module.parse(input)

    {micro1, part1} = :timer.tc(fn -> module.part1(parsed) end)
    {micro2, part2} = :timer.tc(fn -> module.part2(parsed) end)

    IO.puts("== #{module.title()} ==")
    IO.puts("part 1: #{part1}")
    IO.puts("part 2: #{part2}")
    IO.puts(:stderr, "part 1 took #{format_millis(micro1)}")
    IO.puts(:stderr, "part 2 took #{format_millis(micro2)}")
  end

  defp command_fetch([day_text | _rest]) do
    with {:ok, day} <- parse_day(day_text) do
      root = Inputs.root()
      Inputs.load(root, day, refresh: true)
      IO.puts(:stderr, "Saved input to #{Inputs.path(root, day)}")
      0
    else
      :error -> unknown_day(day_text)
    end
  end

  defp command_fetch([]) do
    IO.puts(:stderr, "Expected a day after 'fetch' (1-12)")
    2
  end

  defp command_all(opts) do
    root = Inputs.root()

    failures =
      Enum.reduce(Day.all(), 0, fn {day, module}, failures ->
        case Inputs.cached_size(root, day) do
          {:cached, _size} ->
            run_day(module, Inputs.load(root, day), opts)
            failures

          :missing ->
            IO.puts(:stderr, "day #{day}: skipped (no cached input)")
            failures
        end
      end)

    failures
  end

  defp command_list do
    root = Inputs.root()

    IO.puts("Year #{Inputs.year(root)}, cache at #{Path.join(root, "inputs")}")

    for day <- @first_day..@last_day do
      case Inputs.cached_size(root, day) do
        {:cached, size} -> IO.puts("  day #{pad(day)}: cached (#{size} bytes)")
        :missing -> IO.puts("  day #{pad(day)}: missing")
      end
    end

    0
  end

  defp command_clean([]) do
    root = Inputs.root()

    for day <- @first_day..@last_day do
      File.rm(Inputs.path(root, day))
    end

    IO.puts("Removed all cached inputs")
    0
  end

  defp command_clean([day_text | _rest]) do
    with {:ok, day} <- parse_day(day_text) do
      root = Inputs.root()
      path = Inputs.path(root, day)

      case File.rm(path) do
        :ok ->
          IO.puts("Removed #{path}")

        {:error, :enoent} ->
          IO.puts("No cached input for day #{day}")

        {:error, reason} ->
          IO.puts(:stderr, "Unable to remove #{path}: #{:file.format_error(reason)}")
      end

      0
    else
      :error -> unknown_day(day_text)
    end
  end

  # -- helpers ---------------------------------------------------------------

  @doc false
  @spec parse_day(String.t()) :: {:ok, pos_integer()} | :error
  def parse_day(text) do
    stripped =
      case text do
        "day" <> rest -> rest
        "Day" <> rest -> rest
        "DAY" <> rest -> rest
        other -> other
      end

    case Integer.parse(stripped) do
      {day, ""} when day >= @first_day and day <= @last_day -> {:ok, day}
      _ -> :error
    end
  end

  defp unknown_day(text) do
    IO.puts(:stderr, "Invalid day: #{text} (expected 1-12)\n\n#{@usage}")
    2
  end

  defp pad(day), do: day |> Integer.to_string() |> String.pad_leading(2)

  defp format_millis(microseconds) do
    :erlang.float_to_binary(microseconds / 1000, decimals: 3) <> " ms"
  end
end
