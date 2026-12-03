defmodule Aoc2026.CLITest do
  use ExUnit.Case, async: false

  import ExUnit.CaptureIO

  alias Aoc2026.CLI

  @day1_example """
  57
  57
  55
  57
  76
  78
  57
  45
  43
  78
  43
  76
  43
  78
  57
  45
  57
  76
  43
  43
  76
  """

  setup do
    root =
      Path.join(
        System.tmp_dir!(),
        "aoc-cli-#{System.unique_integer([:positive])}"
      )

    File.mkdir_p!(Path.join(root, "inputs"))
    File.write!(Path.join(root, ".year"), "2026\n")
    on_exit(fn -> File.rm_rf!(root) end)
    %{root: root}
  end

  defp in_project(root, fun), do: File.cd!(root, fun)

  # Returns {exit_code, stdout, stderr}.
  defp run_cli(args) do
    ref = make_ref()

    err =
      capture_io(:stderr, fn ->
        out = capture_io(fn -> Process.put(ref, CLI.run(args)) end)
        Process.put({ref, :out}, out)
      end)

    {Process.get(ref), Process.get({ref, :out}), err}
  end

  test "runs a cached day and prints both parts", %{root: root} do
    File.write!(Path.join(root, "inputs/1.in"), @day1_example)

    {code, out, _err} = in_project(root, fn -> run_cli(["1"]) end)

    assert code == 0
    assert out == "== Day 1 ==\npart 1: 186276\npart 2: 193050\n"
  end

  test "accepts day-prefixed arguments from an editor task", %{root: root} do
    File.write!(Path.join(root, "inputs/1.in"), @day1_example)

    {code, out, _err} = in_project(root, fn -> run_cli(["day1"]) end)

    assert code == 0
    assert out =~ "part 1: 186276"
  end

  test "rejects an unknown day with usage", %{root: root} do
    {code, out, err} = in_project(root, fn -> run_cli(["13"]) end)

    assert code == 2
    assert out == ""
    assert err =~ "Usage:"
  end

  test "--help prints usage and succeeds", %{root: root} do
    {code, out, _err} = in_project(root, fn -> run_cli(["--help"]) end)

    assert code == 0
    assert out =~ "aoc <day>"
    assert out =~ "aoc fetch <day>"
  end

  test "list shows cached and missing inputs", %{root: root} do
    File.write!(Path.join(root, "inputs/1.in"), "cached\n")

    {code, out, _err} = in_project(root, fn -> run_cli(["list"]) end)

    assert code == 0
    assert out =~ "day  1: cached (7 bytes)"
    assert out =~ "day  2: missing"
  end

  test "rejects the removed test command", %{root: root} do
    {code, out, err} = in_project(root, fn -> run_cli(["test"]) end)

    assert code == 2
    assert out == ""
    assert err =~ "Usage:"
  end

  test "fetch without a session cookie fails with a hint", %{root: root} do
    {code, out, err} = in_project(root, fn -> run_cli(["fetch", "1"]) end)

    assert code == 1
    assert out == ""
    assert err =~ "session cookie"
  end

  test "all runs only the cached days", %{root: root} do
    File.write!(Path.join(root, "inputs/1.in"), @day1_example)

    {code, out, _err} = in_project(root, fn -> run_cli(["all"]) end)

    assert code == 0
    assert out =~ "== Day 1 =="
    refute out =~ "== Day 2 =="
  end
end
