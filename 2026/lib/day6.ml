open! Imports

module M = struct
  type t = unit

  let parse _input : t = ()

  let part1 (_ : t) = ()

  let part2 (_ : t) = ()
end

include M
include Day.Make (M)

let example = ""

let%expect_test _ = run example ; [%expect {| |}]
