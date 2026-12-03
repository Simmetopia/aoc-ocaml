defmodule Aoc2026.InputError do
  @moduledoc "Raised when an input cannot be cached, downloaded, or written."
  defexception [:message]
end

defmodule Aoc2026.Inputs do
  @moduledoc """
  Locates the project, caches puzzle inputs in `inputs/<day>.in`, and
  downloads missing inputs from adventofcode.com.

  The project root is the nearest ancestor directory holding `.year` or
  `.session`, so the CLI works from the project root or any subdirectory.
  """

  alias Aoc2026.InputError

  @default_year "2026"
  @timeout 15_000

  @doc "Returns the project root for `start`, or `start` when no marker is found."
  @spec root(Path.t()) :: Path.t()
  def root(start \\ File.cwd!()) do
    start = Path.expand(start)
    find_root(start, start)
  end

  defp find_root(dir, fallback) do
    cond do
      File.exists?(Path.join(dir, ".year")) or
          File.exists?(Path.join(dir, ".session")) ->
        dir

      true ->
        parent = Path.dirname(dir)
        if parent == dir, do: fallback, else: find_root(parent, fallback)
    end
  end

  @doc "Returns `<root>/inputs/<day>.in`."
  @spec path(Path.t(), pos_integer()) :: Path.t()
  def path(root, day), do: Path.join([root, "inputs", "#{day}.in"])

  @doc "Returns the puzzle input URL, using the year in `.year`."
  @spec url(Path.t(), pos_integer()) :: String.t()
  def url(root, day) do
    "https://adventofcode.com/#{year(root)}/day/#{day}/input"
  end

  @doc "Returns the year from `.year`, or 2026 when the file is absent."
  @spec year(Path.t()) :: String.t()
  def year(root) do
    case read_trimmed(Path.join(root, ".year")) do
      "" -> @default_year
      year -> validate_year!(year)
    end
  end

  defp validate_year!(year) do
    if year =~ ~r/^\d{4}$/ do
      year
    else
      raise InputError,
        message: ".year must contain a four-digit year, got #{inspect(year)}"
    end
  end

  @doc """
  Returns a day's input, downloading and caching it when needed.

  Options:

    * `:refresh` - download even when a cached input exists
    * `:fetcher` - `(root, day -> body)` used instead of `fetch/2` in tests
  """
  @spec load(Path.t(), pos_integer(), keyword()) :: String.t()
  def load(root, day, opts \\ []) do
    file = path(root, day)

    if Keyword.get(opts, :refresh, false) or not File.exists?(file) do
      fetcher = Keyword.get(opts, :fetcher, &fetch/2)
      body = fetcher.(root, day)
      write!(root, day, body)
      body
    else
      read!(file)
    end
  end

  @doc "Returns `{:cached, bytes}` or `:missing` for a day's input."
  @spec cached_size(Path.t(), pos_integer()) :: {:cached, non_neg_integer()} | :missing
  def cached_size(root, day) do
    case File.stat(path(root, day)) do
      {:ok, %File.Stat{size: size}} -> {:cached, size}
      {:error, _reason} -> :missing
    end
  end

  @doc """
  Downloads a day's input with the session cookie from `.session`.

  Raises `Aoc2026.InputError` for a missing cookie, a non-200 response, or
  a network failure.
  """
  @spec fetch(Path.t(), pos_integer()) :: String.t()
  def fetch(root, day) do
    token = session_token!(root, day)
    url = url(root, day)

    IO.puts(:stderr, "Downloading input for day #{day}...")
    http_get(url, token)
  end

  defp session_token!(root, day) do
    session_file = Path.join(root, ".session")

    token =
      if File.exists?(session_file) do
        read_trimmed(session_file)
      else
        ""
      end

    cond do
      token == "" ->
        raise InputError,
          message:
            "No cached input at #{path(root, day)}. Add your Advent of Code " <>
              "session cookie to #{session_file} to download it."

      String.contains?(token, ["\n", "\r"]) ->
        raise InputError,
          message: "#{session_file} must contain only the session cookie"

      true ->
        token
    end
  end

  defp http_get(url, token) do
    ensure_http_started()
    uri = URI.parse(url)

    headers = [
      {~c"cookie", String.to_charlist("session=" <> token)},
      {~c"user-agent", ~c"advent-of-code-2026-elixir by me+aoc@fangyi.io"}
    ]

    request = {String.to_charlist(url), headers}
    http_opts = [timeout: @timeout, connect_timeout: @timeout] ++ ssl_opts(uri)

    case :httpc.request(:get, request, http_opts, body_format: :binary) do
      {:ok, {{_, 200, _}, _headers, body}} ->
        body

      {:ok, {{_, status, _}, _headers, body}} ->
        raise InputError,
          message: "Unable to download input: HTTP #{status}#{body_hint(body)}"

      {:error, reason} ->
        raise InputError,
          message: "Unable to download input: #{format_reason(reason)}"
    end
  end

  defp ensure_http_started do
    {:ok, _} = Application.ensure_all_started(:inets)
    {:ok, _} = Application.ensure_all_started(:ssl)
    :ok
  end

  defp ssl_opts(%URI{scheme: "https", host: host}) do
    [
      ssl: [
        verify: :verify_peer,
        cacerts: :public_key.cacerts_get(),
        depth: 3,
        server_name_indication: String.to_charlist(host),
        customize_hostname_check: [
          match_fun: :public_key.pkix_verify_hostname_match_fun(:https)
        ]
      ]
    ]
  end

  defp ssl_opts(_uri), do: []

  defp body_hint(body) when is_binary(body) do
    case body |> String.trim() |> String.slice(0, 200) do
      "" -> ""
      hint -> ": " <> hint
    end
  end

  defp body_hint(_body), do: ""

  defp format_reason(reason) do
    case reason do
      {:failed_connect, details} ->
        details
        |> Enum.map(fn
          {:to_address, address} -> to_string(address)
          other -> inspect(other)
        end)
        |> Enum.join(", ")

      other ->
        inspect(other)
    end
  end

  defp write!(root, day, body) do
    file = path(root, day)
    dir = Path.dirname(file)

    case File.mkdir_p(dir) do
      :ok ->
        temporary = Path.join(dir, ".aoc-#{System.unique_integer([:positive])}.tmp")

        try do
          File.write!(temporary, body)

          case File.rename(temporary, file) do
            :ok ->
              :ok

            {:error, reason} ->
              raise InputError,
                message: "Unable to save #{file}: #{:file.format_error(reason)}"
          end
        after
          File.rm(temporary)
        end

      {:error, reason} ->
        raise InputError,
          message: "Unable to create #{dir}: #{:file.format_error(reason)}"
    end
  end

  defp read!(file) do
    case File.read(file) do
      {:ok, body} ->
        body

      {:error, reason} ->
        raise InputError, message: "Unable to read #{file}: #{:file.format_error(reason)}"
    end
  end

  defp read_trimmed(file) do
    case File.read(file) do
      {:ok, body} ->
        String.trim(body)

      {:error, :enoent} ->
        ""

      {:error, reason} ->
        raise InputError, message: "Unable to read #{file}: #{:file.format_error(reason)}"
    end
  end
end
