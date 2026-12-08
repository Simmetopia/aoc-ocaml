open! Imports
open Base

module M = struct
  type t = char array array

  let count_axis_aligned_squares (grid : char array array) (target : char) :
      int =
    match grid with
    | [||] -> 0
    | _ ->
        let rows = Array.length grid in
        let cols = Array.length grid.(0) in
        let is_square r c d =
          phys_equal grid.(r).(c + d) target
          && phys_equal grid.(r + d).(c) target
          && phys_equal grid.(r + d).(c + d) target
        in
        let rec count_d r c d max_d acc =
          if d > max_d then acc
          else count_d r c (d + 1) max_d (acc + Bool.to_int (is_square r c d))
        in
        let rec scan r c acc =
          match (r, c) with
          | r, _ when r >= rows -> acc
          | r, c when c >= cols -> scan (r + 1) 0 acc
          | r, c when phys_equal grid.(r).(c) target ->
              let max_d = min (rows - 1 - r) (cols - 1 - c) in
              scan r (c + 1) (count_d r c 1 max_d acc)
          | r, c -> scan r (c + 1) acc
        in
        scan 0 0 0

  let parse input : t =
    String.split_lines input |> List.map ~f:String.to_array |> List.to_array

  let part1 (data : t) =
    Stdio.printf "%i\n" (count_axis_aligned_squares data '#')

  let count_all_squares (grid : char array array) (target : char) : int =
    match grid with
    | [||] -> 0
    | _ ->
        let rows = Array.length grid in
        let cols = Array.length grid.(0) in
        let is_target r c =
          r >= 0 && r < rows && c >= 0 && c < cols
          && phys_equal grid.(r).(c) target
        in
        let forms_square (r1, c1) (r2, c2) =
          let dr = r2 - r1 in
          let dc = c2 - c1 in
          dr > 0 && dc >= 0
          && is_target (r1 - dc) (c1 + dr)
          && is_target (r2 - dc) (c2 + dr)
        in
        let rec collect r c acc =
          match (r, c) with
          | r, _ when r < 0 -> acc
          | r, c when c < 0 -> collect (r - 1) (cols - 1) acc
          | r, c when phys_equal grid.(r).(c) target ->
              collect r (c - 1) ((r, c) :: acc)
          | r, c -> collect r (c - 1) acc
        in
        let rec count_with p1 acc = function
          | [] -> acc
          | p2 :: rest ->
              count_with p1 (acc + Bool.to_int (forms_square p1 p2)) rest
        in
        let rec count_pairs acc = function
          | [] -> acc
          | p1 :: rest -> count_pairs (count_with p1 acc rest) rest
        in
        collect (rows - 1) (cols - 1) [] |> count_pairs 0

  let part2 (data : t) = Stdio.printf "%i\n" (count_all_squares data '#')
end

include M
include Day.Make (M)

let example = "#######\n#######\n#######\n#######\n#######\n#######\n#######"

let%expect_test _ = run example ; [%expect {|91
196|}]
