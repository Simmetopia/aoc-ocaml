open! Imports
open! Base

module M = struct
  type t = int list

  let parse input : t =
    input |> String.split_lines |> List.map ~f:Int.of_string

  let part1 (s : t) =
    let a =
      s
      |> List.sort_and_group ~compare:Int.compare
      |> List.sort ~compare:(fun a b ->
          Int.compare (List.length b) (List.length a) )
    in
    let sum =
      List.take a 3 |> List.map ~f:List.hd_exn
      |> List.fold_left ~init:1 ~f:( * )
    in
    Stdio.printf "%i\n" sum

  let part2 (s : t) =
    let a =
      s
      |> List.sort_and_group ~compare:Int.compare
      |> List.sort ~compare:(fun a b ->
          Int.compare (List.length a) (List.length b) )
    in
    let sum =
      List.take a 3 |> List.map ~f:List.hd_exn
      |> List.fold_left ~init:1 ~f:( * )
    in
    Stdio.printf "%i" sum
end

include M
include Day.Make (M)

let example =
  "57\n\
   57\n\
   55\n\
   57\n\
   76\n\
   78\n\
   57\n\
   45\n\
   43\n\
   78\n\
   43\n\
   76\n\
   43\n\
   78\n\
   57\n\
   45\n\
   57\n\
   76\n\
   43\n\
   43\n\
   76"

let%expect_test _ = run example ; [%expect {|
186276
193050|}]
