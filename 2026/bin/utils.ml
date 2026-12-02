open Lwt.Infix

let read_config path =
  In_channel.with_open_text path In_channel.input_all |> String.trim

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
  let year = int_of_string (read_config ".year") in
  let uri =
    Uri.of_string
      (Printf.sprintf "https://adventofcode.com/%d/day/%s/input" year day)
  in
  let headers =
    Cohttp.Header.of_list
      [ ("Cookie", "session=" ^ token)
      ; ( "User-Agent"
        , "github.com/fangyi-zhou/advent-of-code-ocaml-starter by \
           me+aoc@fangyi.io" ) ]
  in
  let body =
    Lwt_main.run
      ( Cohttp_lwt_unix.Client.get ~headers uri >>= fun (response, body) ->
        let status = Cohttp.Response.status response in
        if status = `OK then Cohttp_lwt.Body.to_string body
        else
          failwith
            (Printf.sprintf "Unable to download input for day %s: HTTP %d" day
               (Cohttp.Code.code_of_status status)) )
  in
  let temp_file =
    Filename.temp_file ~temp_dir:(Filename.dirname input_file) ".aoc-"
      ".tmp"
  in
  Fun.protect
    ~finally:(fun () -> if Sys.file_exists temp_file then Sys.remove temp_file)
    (fun () ->
      Out_channel.with_open_bin temp_file (fun file ->
        Out_channel.output_string file body) ;
      Sys.rename temp_file input_file)
