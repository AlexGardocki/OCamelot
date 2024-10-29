open OUnit2
open Cs3110Project.Level

(** [make_test expected actual name printer] is a test that checks equality
    between [expected] and [actual].*)
let make_test expected actual name printer =
  name ^ "_test" >:: fun _ -> assert_equal expected actual ~printer