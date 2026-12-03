defmodule Mix.Tasks.AocTest do
  # Changes the working directory, so it cannot run alongside other tests.
  use ExUnit.Case, async: false

  import ExUnit.CaptureIO

  alias Mix.Tasks.Aoc

  @usage "Usage: mix aoc <day> [1|2]"

  setup do
    root = Path.join(System.tmp_dir!(), "aoc-task-#{System.unique_integer([:positive])}")
    File.mkdir_p!(Path.join(root, "inputs"))
    File.write!(Path.join(root, ".year"), "2026\n")

    previous = File.cwd!()
    File.cd!(root)

    on_exit(fn ->
      File.cd!(previous)
      File.rm_rf!(root)
    end)

    %{root: root}
  end

  describe "parse_args/1" do
    test "a day runs both parts" do
      assert Aoc.parse_args(["4"]) == {:ok, 4, :both, false}
    end

    test "accepts day and test file names from editor tasks" do
      assert Aoc.parse_args(["day4"]) == {:ok, 4, :both, false}
      assert Aoc.parse_args(["day4_test", "2"]) == {:ok, 4, 2, false}
    end

    test "selects a part" do
      assert Aoc.parse_args(["4", "1"]) == {:ok, 4, 1, false}
      assert Aoc.parse_args(["4", "both"]) == {:ok, 4, :both, false}
    end

    test "--refresh and -r re-download the input" do
      assert Aoc.parse_args(["day1", "--refresh"]) == {:ok, 1, :both, true}
      assert Aoc.parse_args(["-r", "1", "2"]) == {:ok, 1, 2, true}
    end

    test "rejects anything else with usage" do
      for args <- [[], ["foo"], ["0"], ["26"], ["1", "3"], ["1", "2", "3"], ["1", "--nope"]] do
        assert {:error, message} = Aoc.parse_args(args)
        assert message =~ @usage, "expected usage for #{inspect(args)}"
      end
    end
  end

  describe "run/1" do
    test "prints both parts of a cached day" do
      File.write!("inputs/2.in", "obbvb\n")
      assert capture_io(fn -> Aoc.run(["2"]) end) == "part 1: 16\npart 2: 25\n"
    end

    test "prints only the selected part" do
      File.write!("inputs/2.in", "obbvb\n")
      assert capture_io(fn -> Aoc.run(["day2_test", "1"]) end) == "part 1: 16\n"
    end

    test "inspects answers that are not numbers or strings" do
      File.write!("inputs/4.in", "anything\n")
      assert capture_io(fn -> Aoc.run(["4"]) end) == "part 1: nil\npart 2: nil\n"
    end

    test "a day without a module is a Mix error" do
      assert_raise Mix.Error, ~r/Day 13 is not implemented/, fn -> Aoc.run(["13"]) end
    end

    test "bad arguments are a Mix error with usage" do
      assert_raise Mix.Error, ~r/Usage: mix aoc/, fn -> Aoc.run(["foo"]) end
    end

    test "a missing input without .session is a Mix error", %{root: root} do
      assert_raise Mix.Error, ~r/#{Regex.escape(Path.join(root, ".session"))}/, fn ->
        Aoc.run(["4"])
      end
    end
  end
end
