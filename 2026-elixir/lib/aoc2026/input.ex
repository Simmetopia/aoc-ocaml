defmodule Aoc2026.Input do
  @moduledoc """
  Puzzle inputs: cached in `inputs/<day>.in`, downloaded on first use.

  Downloads use the session cookie in `.session` and the year in `.year`
  (default 2026), over OTP's `:httpc` with verified TLS and a 15 second
  timeout. The cache is written atomically, so a failed download never
  leaves a partial input behind.
  """

  defmodule Error do
    defexception [:message]
  end

  @default_year "2026"
  @timeout 15_000
  @user_agent ~c"github.com/simmetopia/aoc 2026-elixir"

  @spec path(Path.t(), pos_integer()) :: Path.t()
  def path(root, day), do: Path.join([root, "inputs", "#{day}.in"])

  @spec url(Path.t(), pos_integer()) :: String.t()
  def url(root, day), do: "https://adventofcode.com/#{year(root)}/day/#{day}/input"

  @doc """
  Returns the day's input, downloading and caching it when it is missing.

    * `:refresh` - download even when cached
    * `:fetcher` - `(root, day -> body)`, defaults to `fetch/2`
  """
  @spec load(Path.t(), pos_integer(), keyword()) :: String.t()
  def load(root, day, opts \\ []) do
    file = path(root, day)

    if Keyword.get(opts, :refresh, false) or not File.exists?(file) do
      body = Keyword.get(opts, :fetcher, &fetch/2).(root, day)
      write_atomic!(file, body)
      body
    else
      File.read!(file)
    end
  end

  @doc "Downloads the day's input. Raises `Aoc2026.Input.Error` on failure."
  @spec fetch(Path.t(), pos_integer()) :: String.t()
  def fetch(root, day) do
    token =
      try do
        session_token!(root)
      rescue
        error in Error ->
          reraise Error,
                  [message: "No cached input at #{path(root, day)}. " <> error.message],
                  __STACKTRACE__
      end

    IO.puts(:stderr, "Downloading input for day #{day}...")
    get!(url(root, day), token)
  end

  @doc "Reads the cookie from `.session`, ignoring surrounding whitespace."
  @spec session_token!(Path.t()) :: String.t()
  def session_token!(root) do
    file = Path.join(root, ".session")

    token =
      case File.read(file) do
        {:ok, contents} -> String.trim(contents)
        {:error, _reason} -> ""
      end

    cond do
      token == "" ->
        raise Error, message: "Put your Advent of Code session cookie in #{file}."

      String.contains?(token, ["\n", "\r"]) ->
        raise Error, message: "#{file} must contain only the session cookie."

      true ->
        token
    end
  end

  defp year(root) do
    case File.read(Path.join(root, ".year")) do
      {:ok, contents} -> String.trim(contents)
      {:error, _reason} -> @default_year
    end
  end

  defp get!(url, token) do
    {:ok, _} = Application.ensure_all_started([:inets, :ssl])

    headers = [
      {~c"cookie", String.to_charlist("session=" <> token)},
      {~c"user-agent", @user_agent}
    ]

    http_opts = [timeout: @timeout, connect_timeout: @timeout, ssl: ssl_opts(url)]

    case :httpc.request(:get, {String.to_charlist(url), headers}, http_opts, body_format: :binary) do
      {:ok, {{_, 200, _}, _headers, body}} ->
        body

      {:ok, {{_, status, _}, _headers, body}} ->
        raise Error, message: "Downloading #{url} failed: HTTP #{status} #{String.trim(body)}"

      {:error, reason} ->
        raise Error, message: "Downloading #{url} failed: #{inspect(reason)}"
    end
  end

  defp ssl_opts(url) do
    [
      verify: :verify_peer,
      cacerts: :public_key.cacerts_get(),
      server_name_indication: String.to_charlist(URI.parse(url).host),
      customize_hostname_check: [
        match_fun: :public_key.pkix_verify_hostname_match_fun(:https)
      ]
    ]
  end

  defp write_atomic!(file, body) do
    dir = Path.dirname(file)
    File.mkdir_p!(dir)
    temporary = Path.join(dir, ".aoc-#{System.unique_integer([:positive])}.tmp")

    try do
      File.write!(temporary, body)
      File.rename!(temporary, file)
    after
      File.rm(temporary)
    end
  end
end
