defmodule Aoc2026.InputsTest do
  use ExUnit.Case, async: true

  alias Aoc2026.Inputs

  setup do
    root =
      Path.join(
        System.tmp_dir!(),
        "aoc-inputs-#{System.unique_integer([:positive])}"
      )

    File.mkdir_p!(Path.join(root, "inputs"))
    File.write!(Path.join(root, ".year"), "2026\n")
    on_exit(fn -> File.rm_rf!(root) end)
    %{root: root}
  end

  test "root walks up to the directory holding .year", %{root: root} do
    nested = Path.join([root, "a", "b"])
    File.mkdir_p!(nested)
    assert Inputs.root(nested) == root
  end

  test "root falls back to the starting directory", %{root: root} do
    File.rm!(Path.join(root, ".year"))
    bare = Path.join(root, "bare")
    File.mkdir_p!(bare)
    assert Inputs.root(bare) == bare
  end

  test "input path is inputs/<day>.in", %{root: root} do
    assert Inputs.path(root, 3) == Path.join([root, "inputs", "3.in"])
  end

  test "url uses the year from .year", %{root: root} do
    assert Inputs.url(root, 2) == "https://adventofcode.com/2026/day/2/input"
  end

  test "url defaults to 2026 without a .year file", %{root: root} do
    File.rm!(Path.join(root, ".year"))
    assert Inputs.url(root, 1) == "https://adventofcode.com/2026/day/1/input"
  end

  test "load returns the cached input without touching the network", %{root: root} do
    File.write!(Inputs.path(root, 1), "cached\n")
    fetcher = fn _, _ -> flunk("fetcher must not run when the cache exists") end

    assert Inputs.load(root, 1, fetcher: fetcher) == "cached\n"
  end

  test "load downloads a missing input and caches it", %{root: root} do
    fetcher = fn ^root, 2 -> "downloaded\n" end

    assert Inputs.load(root, 2, fetcher: fetcher) == "downloaded\n"
    assert File.read!(Inputs.path(root, 2)) == "downloaded\n"
    assert File.ls!(Path.join(root, "inputs")) == ["2.in"]
  end

  test "load with refresh replaces the cache", %{root: root} do
    File.write!(Inputs.path(root, 1), "old\n")
    fetcher = fn _, _ -> "new\n" end

    assert Inputs.load(root, 1, refresh: true, fetcher: fetcher) == "new\n"
    assert File.read!(Inputs.path(root, 1)) == "new\n"
  end

  test "fetch explains how to add the session cookie", %{root: root} do
    assert_raise Aoc2026.InputError, ~r/session cookie/, fn ->
      Inputs.fetch(root, 1)
    end
  end

  test "fetch rejects a session file with more than the cookie", %{root: root} do
    File.write!(Path.join(root, ".session"), "abc\ndef\n")

    assert_raise Aoc2026.InputError, ~r/only the session cookie/, fn ->
      Inputs.fetch(root, 1)
    end
  end
end
