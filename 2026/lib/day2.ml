open! Imports
open Base

module M = struct
  type t = char list

  let parse input : t = input |> String.strip |> String.to_list

  let distance_to_next ~pos target =
    let pattern = "roygbv" in
    let n = String.length pattern in
    let target_index = String.index_exn pattern target in
    let distance = Int.rem (target_index - Int.rem pos n + n) n in
    if distance = 0 then n else distance

  let rec reduction_step currpos position_list sum =
    match position_list with
    | a :: rest ->
        let d = distance_to_next ~pos:currpos a in
        reduction_step (d + currpos) rest (sum + d)
    | [] -> sum

  let part1 (i : t) =
    let a = reduction_step 0 i 0 in
    Stdio.printf "%i\n" a

  let part2_comparator chara charb =
    Int.compare
      (String.index_exn "rvbgyo" chara)
      (String.index_exn "rvbgyo" charb)

  let part2 (s : t) =
    let n_list = s |> List.sort ~compare:part2_comparator in
    let a = reduction_step 0 n_list 0 in
    Stdio.printf "%i" a
end

include M
include Day.Make (M)

let example = "obbvb"

let%expect_test _ = run example ; [%expect {|
16
25
    |}]
