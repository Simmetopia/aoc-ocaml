open! Imports
open Base

module M = struct
  (* Type to parse the input into *)
  (* Type to parse the input into *)
  type t = int list list

  (* Parse the input to type t, invoked for both parts *)
  let parse inputs =
    inputs
     |> String.split_lines
     |> List.map ~f:(String.to_list)
     |> List.map ~f:(fun x -> List.map ~f:(Char.get_digit_exn) x)

  let find_max_index lst inc_last =
    let working_lst = if inc_last then lst else List.drop_last_exn lst in
    List.foldi working_lst ~init:(0, Int.min_value) ~f:(fun i (max_idx, max_val) x ->
      if x > max_val then (i, x) else (max_idx, max_val))

  let biggest_skveeb lst =
    let max_idx = fst (find_max_index lst false) in
    let subL = List.sub lst ~pos:(max_idx+1) ~len:(List.length lst - max_idx -1) in
    let n_max = fst(find_max_index subL true )in

    (List.nth_exn lst max_idx) * 10 + List.nth_exn subL n_max

  let rec find_max_index_from_last lst max_index res =
    
    match lst, res with 
    | [], _ -> 
        res
    | _, res when List.length res = 12 -> res
    | working_lst, _ ->
        let choose_from_list = List.sub lst ~pos:0 ~len:(List.length working_lst - max_index) in
        let index, value = find_max_index choose_from_list true in
        let next_lst = List.sub working_lst ~pos:(index+1) ~len:(List.length working_lst - index-1) in
        find_max_index_from_last next_lst (max_index - 1) (value::res)


  let biggest_skveeber lst =
    let res =  find_max_index_from_last lst 11 [] in
    let res = List.rev res in
    res


  (* Run part 1 with parsed inputs *)
  let part1 inputs =
    let res = List.map inputs ~f:biggest_skveeb |> List.fold ~init:(0) ~f:( + )  in
    print_endline_int res


  (* Run part 2 with parsed inputs *)
   let part2 inputs =
    let r = List.map inputs ~f:biggest_skveeber 
            |> List.map ~f:(fun lst -> 
                String.concat (List.map lst ~f:Int.to_string) 
                |> Int.of_string)
            |> List.fold ~init:0 ~f:( + ) in
    print_endline_int r 
end

include M
include Day.Make (M)

(* Example input *)
let example = "987654321111111
811111111111119
234234234234278
818181911112111
"

(* Expect test for example input *)
let%expect_test _ = run example ; [%expect {| 357
            3121910778619|}]
