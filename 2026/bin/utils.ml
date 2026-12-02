let read_config path =
  In_channel.with_open_text path In_channel.input_all |> String.trim

let fetch_input ~url ~token =
  let headers =
    [ ("Cookie", "session=" ^ token)
    ; ( "User-Agent"
      , "github.com/fangyi-zhou/advent-of-code-ocaml-starter by \
         me+aoc@fangyi.io" ) ]
  in
  Eio_main.run (fun env ->
      match
        Https_eio.request ~net:env#net ~clock:env#clock ~timeout:15.
          ~meth:`GET ~url ~headers ()
      with
      | Ok (200, body) -> body
      | Ok (status, _) ->
          failwith
            (Printf.sprintf "Unable to download input: HTTP %d" status)
      | Error error ->
          failwith
            ( "Unable to download input: "
            ^ Https_eio.request_error_to_string error ) )

let download_input day input_file =
  let session_file = ".session" in
  let token =
    if Sys.file_exists session_file then read_config session_file else ""
  in
  if token = "" then (
    Printf.eprintf
      "No input at %s. Add a session cookie to %s to download it.\n"
      input_file session_file ;
    exit 1 ) ;
  if String.contains token '\n' || String.contains token '\r' then
    failwith ".session must contain only the session cookie value" ;
  let year = int_of_string (read_config ".year") in
  let url =
    Printf.sprintf "https://adventofcode.com/%d/day/%s/input" year day
  in
  Printf.eprintf "Downloading input for %d day %s...\n%!" year day ;
  let body = fetch_input ~url ~token in
  let temp_file =
    Filename.temp_file ~temp_dir:(Filename.dirname input_file) ".aoc-" ".tmp"
  in
  Fun.protect
    ~finally:(fun () ->
      if Sys.file_exists temp_file then Sys.remove temp_file )
    (fun () ->
      Out_channel.with_open_bin temp_file (fun file ->
          Out_channel.output_string file body ) ;
      Sys.rename temp_file input_file ) ;
  Printf.eprintf "Saved input to %s\n%!" input_file
