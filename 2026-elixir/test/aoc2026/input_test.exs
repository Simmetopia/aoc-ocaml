defmodule Aoc2026.InputTest do
  use ExUnit.Case, async: true

  alias Aoc2026.Input

  setup do
    root = Path.join(System.tmp_dir!(), "aoc-input-#{System.unique_integer([:positive])}")
    File.mkdir_p!(Path.join(root, "inputs"))
    File.write!(Path.join(root, ".year"), "2026\n")
    on_exit(fn -> File.rm_rf!(root) end)
    %{root: root}
  end

  defp never_fetch(_root, _day), do: flunk("the fetcher must not run when the input is cached")

  test "path is inputs/<day>.in", %{root: root} do
    assert Input.path(root, 3) == Path.join([root, "inputs", "3.in"])
  end

  test "url uses the year from .year", %{root: root} do
    assert Input.url(root, 2) == "https://adventofcode.com/2026/day/2/input"
  end

  test "url defaults to 2026 without .year", %{root: root} do
    File.rm!(Path.join(root, ".year"))
    assert Input.url(root, 1) == "https://adventofcode.com/2026/day/1/input"
  end

  test "load returns a cached input without fetching", %{root: root} do
    File.write!(Input.path(root, 1), "cached\n")
    assert Input.load(root, 1, fetcher: &never_fetch/2) == "cached\n"
  end

  test "load fetches a missing input and caches it", %{root: root} do
    assert Input.load(root, 2, fetcher: fn ^root, 2 -> "downloaded\n" end) == "downloaded\n"
    assert File.read!(Input.path(root, 2)) == "downloaded\n"
    assert File.ls!(Path.join(root, "inputs")) == ["2.in"]
  end

  test "load creates the inputs directory", %{root: root} do
    File.rm_rf!(Path.join(root, "inputs"))
    assert Input.load(root, 1, fetcher: fn _, _ -> "x" end) == "x"
    assert File.read!(Input.path(root, 1)) == "x"
  end

  test "load with refresh replaces the cache", %{root: root} do
    File.write!(Input.path(root, 1), "old\n")
    assert Input.load(root, 1, refresh: true, fetcher: fn _, _ -> "new\n" end) == "new\n"
    assert File.read!(Input.path(root, 1)) == "new\n"
  end

  test "a failed fetch leaves no cached input", %{root: root} do
    fetcher = fn _, _ -> raise Input.Error, message: "boom" end

    assert_raise Input.Error, "boom", fn -> Input.load(root, 4, fetcher: fetcher) end
    assert File.ls!(Path.join(root, "inputs")) == []
  end

  test "fetch without .session explains where the cookie goes", %{root: root} do
    error = assert_raise Input.Error, fn -> Input.fetch(root, 1) end

    assert error.message =~ Path.join(root, ".session")
    assert error.message =~ Input.path(root, 1)
  end

  test "session_token! trims a trailing newline", %{root: root} do
    File.write!(Path.join(root, ".session"), "abc\n")
    assert Input.session_token!(root) == "abc"
  end

  test "session_token! rejects more than the cookie", %{root: root} do
    File.write!(Path.join(root, ".session"), "abc\ndef\n")

    assert_raise Input.Error, ~r/only the session cookie/, fn ->
      Input.session_token!(root)
    end
  end
end
