open Aoc

let usage () =
  prerr_endline "Usage: aoc DAY (1-12)" ;
  exit 2

let day_module day : (module Day.S) =
  match day with
  | "1" -> (module Day1)
  | "2" -> (module Day2)
  | "3" -> (module Day3)
  | "4" -> (module Day4)
  | "5" -> (module Day5)
  | "6" -> (module Day6)
  | "7" -> (module Day7)
  | "8" -> (module Day8)
  | "9" -> (module Day9)
  | "10" -> (module Day10)
  | "11" -> (module Day11)
  | "12" -> (module Day12)
  | _ -> usage ()

let () =
  let day = match Sys.argv with [| _; day |] -> day | _ -> usage () in
  let (module Solution) = day_module day in
  let input_file = Printf.sprintf "inputs/%s.in" day in
  if not (Sys.file_exists input_file) then
    Utils.download_input day input_file ;
  Solution.run (In_channel.with_open_bin input_file In_channel.input_all)
