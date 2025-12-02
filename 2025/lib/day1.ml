open! Imports
open Base

module M = struct
  (* Type to parse the input into *)
  type t = string list

  (* Parse the input to type t, invoked for both parts *)
  let parse inputs =
    String.split_lines inputs


  let string_to_math_opr strn acc: int * int =
    let (dial, zeroes) = acc in
    match String.to_list strn with
    | [] -> acc
    | operation::num ->
      match operation with
      | 'L' ->
          let a = (dial - Int.of_string (String.of_char_list num)+100 *100000)%100 in
          (a, if a = 0 then zeroes + 1 else zeroes)

      | 'R' ->
          let a = (dial + Int.of_string (String.of_char_list num))%100 in
          (a, if a = 0 then zeroes + 1 else zeroes)
      | _ ->  acc



  let rec do_math rest acc: (int * int) =
    match rest with
    | [] -> acc
    | hd::tl -> do_math tl (string_to_math_opr hd acc)

  let string_to_math_opr_part2 strn acc: int * int =
    let (dial, zeroes) = acc in
    match String.to_list strn with
    | [] -> acc
    | operation::num ->
        let to_rotate = Int.of_string (String.of_char_list num) in
        let rotate_dial_L = ((dial - to_rotate%100)+100)%100 in
        let rotate_dial_R = (dial + to_rotate)%100  in
        match operation with
      | 'L' ->
          let new_dial = rotate_dial_L in
          let full_rotations = to_rotate / 100 in
          let passed_zero_check = if dial = 0 then false else new_dial > dial in
          let new_z = match passed_zero_check, new_dial with
          | _, 0 -> zeroes + 1 + full_rotations
          | true, _ -> zeroes + 1 + full_rotations
          | _ -> zeroes + full_rotations  in

          (new_dial, new_z)


      | 'R' ->
          let new_dial = rotate_dial_R in
          let full_rotations =  to_rotate / 100  in

          let passed_zero_check = if dial = 0 then false else new_dial < dial in
          let new_z = match passed_zero_check, new_dial with
          | true, 0 -> zeroes + 1 + full_rotations
          | true, _ -> zeroes + 1 + full_rotations
          | _ -> zeroes + full_rotations  in

          (new_dial, new_z)
      | _ ->  acc


  let rec do_math2 rest acc: (int * int) =
    match rest with
    | [] -> acc
    | hd::tl -> do_math2 tl (string_to_math_opr_part2 hd acc)

  let part1 lines =
    let (_dial, zeroes) = do_math lines (50, 0) in
    print_endline_int (zeroes)


  let part2 lines =
    let (_dial, zeroes) = do_math2 lines (50, 0) in
    print_endline_int (zeroes)
end

include M
include Day.Make (M)

(* Example input *)
let example = "L68
L30
R48
L5
R60
L55
L1
L99
R14
L82
"

(* Expect test for example input *)
let%expect_test _ = run example ; [%expect {|
    3
    6
    |}]
