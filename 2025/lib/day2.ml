open! Imports
open Base

module M = struct
  (* Type to parse the input into *)
  (* Type to parse the input into *)
  type t = (int*int) list

  (* Parse the input to type t, invoked for both parts *)
  let parse inputs =
    inputs
    |> String.split_on_chars ~on:[',']
    |> List.map ~f:(String.split_on_chars ~on:['-'])
    |> List.map ~f:(
      fun x -> match x with
    | [] -> failwith "Invalid input"
    | [a; b] -> (Int.of_string a, Int.of_string b)
    | _ -> failwith "Invalid input"
    )



let is_repeating n =
  let s = Int.to_string n in
  let len = String.length s in
  (* Try all possible pattern lengths from 1 to len/2 *)
  let rec check_pattern pattern_len =
    if pattern_len > len / 2 then false
    else if len % pattern_len <> 0 then check_pattern (pattern_len + 1)
    else
      let pattern = String.prefix s pattern_len in
      let rec check_all pos =
        if pos >= len then true
        else if String.equal (String.sub s ~pos ~len:pattern_len) pattern
        then check_all (pos + pattern_len)
        else false
      in
      if check_all 0 then true
      else check_pattern (pattern_len + 1)
  in
  check_pattern 1

let check_thing_2 rangeStart rangeEnd =
  let s = Sequence.range ~start:`inclusive rangeStart ~stop:`inclusive rangeEnd in
  let b = Sequence.filter ~f:(is_repeating) s
    |> Sequence.filter ~f:(fun x ->
        let s = Int.to_string x |> String.to_list in
        List.length s % 2 = 0
  ) 
    |> Sequence.filter ~f:(fun x ->
        let s = Int.to_string x in
        let lis_s = String.to_list s in
        let (list1, list2) = List.split_n lis_s (List.length lis_s / 2) in
        List.for_alli ~f:(fun i x ->
          let compareable = List.nth_exn list2 i in
          Char.equal x compareable
        ) list1
        )


    |> Sequence.to_list in
  List.fold_left b ~init:0 ~f:( + )

let check_thing rangeStart rangeEnd =
  let s = Sequence.range ~start:`inclusive rangeStart ~stop:`inclusive rangeEnd in
  let b = Sequence.filter ~f:(is_repeating) s
    |> Sequence.to_list in
  List.fold_left b ~init:0 ~f:( + )



  (* Run part 1 with parsed inputs *)
  let part1 skibs =
    let a = List.map ~f:(fun (a, b) -> check_thing a b) skibs in
    Stdio.printf "%d\n" (List.fold_left ~init:0 ~f:( + ) a)


  (* Run part 2 with parsed inputs *)
  let part2 skibs= 
    let a = List.map ~f:(fun (a, b) -> check_thing_2 a b) skibs in
    Stdio.printf "%d\n" (List.fold_left ~init:0 ~f:( + ) a)
end

include M
include Day.Make (M)

(* Example input *)
let example = "11-22,95-115,998-1012,1188511880-1188511890,222220-222224,1698522-1698528,446443-446449,38593856-38593862,565653-565659,824824821-824824827,2121212118-2121212124"

(* Expect test for example input *)
let%expect_test _ = run example ; [%expect {|
4174379265
1227775554|}]
