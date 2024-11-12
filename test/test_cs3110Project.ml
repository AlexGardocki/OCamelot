open OUnit2
open Cs3110Project.Level
open Cs3110Project.Level_gen

(* ===== LIST TESTS ===== *)

(** [make_test expected actual name printer] is a test that checks equality
    between [expected] and [actual].*)
let make_test expected actual name printer =
  name ^ "_test" >:: fun _ -> assert_equal expected actual ~printer

(** [blocks_to_list lst] is a string representation of [lst]. *)
let blocks_to_list =
  List.fold_left
    (fun acc a ->
      acc ^ "\npos: ("
      ^ (a |> fst |> fst |> string_of_int)
      ^ ","
      ^ (a |> fst |> snd |> string_of_int)
      ^ "); name: " ^ snd a)
    ""

(** [points_to_list lst] is a string representation of [lst]. *)
let points_to_list =
  List.fold_left
    (fun acc a ->
      acc ^ "; ("
      ^ (a |> fst |> string_of_int)
      ^ ","
      ^ (a |> snd |> string_of_int)
      ^ ")")
    ""

(** [get_test expected input] is a list of four tests.
    - [get_blocks t] is the block list of [t], which contains blocks of pos
      specified in [input].
    - [get_enemies t] is the enemy list of [t], which contains enemies of pos
      specified in [input].
    - [get_blocks_pos] is the block_pos list of [t], which contains blocks of
      pos specified in [input].
    - [get_enemies_pos] is the enemy_pos list of [t], which contains enemies of
      pos specified in [input]. *)
let get_test expected input =
  let tst printer input expected get add name =
    make_test expected (List.fold_left add empty input |> get) name printer
  in
  let tst1 = tst blocks_to_list input in
  let tst2 = tst points_to_list input in
  let points = List.map fst expected in
  [
    tst1 expected get_blocks add_block "get_blocks";
    tst1 expected get_enemies add_enemy "get_enemies";
    tst2 points get_blocks_pos add_block "get_blocks_pos";
    tst2 points get_enemies_pos add_enemy "get_enemies_pos";
  ]

(** [get_rc_test expected input] is a test list that tests [get_column] and
    [get_row]. *)
let get_rc_test expected input =
  let sort = List.sort_uniq Stdlib.compare in
  let tst f expected name =
    make_test (sort expected)
      (f (fst input) (snd input) |> sort)
      name points_to_list
  in
  [
    tst get_column (fst expected) "get_column";
    tst get_row (snd expected) "get_row";
  ]

let is_collision_test expected input =
  make_test expected
    (is_collision (fst input) (snd input))
    "is_collision" string_of_bool

let to_string_test expected input =
  make_test expected (to_string input) "to_string" Fun.id

let obj_a = ((0, 0), "obj_a")
let obj_b = ((1, 5), "obj_b")

let t_rc =
  let add_name = List.map (fun a -> (a, "test")) in
  List.fold_left add_enemy
    (List.fold_left add_block empty
       (add_name
          [ (0, 0); (0, 2); (0, 4); (0, 6); (0, 0); (2, 0); (4, 0); (6, 0) ]))
    (add_name [ (0, 0); (0, 3); (0, 6); (0, 0); (3, 0); (6, 0) ])

(* ===== END OF LIST TESTS ===== *)
(* ===== LEVEL_GEN TESTS ===== *)
let level_gen_test expected path =
  make_test expected (level_gen path) "level_gen" to_string

let tests =
  "test suite"
  >::: (* LIST TESTS *)
  [] (* blocks & enemies list of [empty] are both [[]] *) @ get_test [] []
  (* block list of an object with a single block is that block, and enemy list
     of an object with a single enemy is that enemy. block_pos list of an object
     with a single block is the position of that block, and enemy_pos list of an
     object with a single enemy is the position of that enemy. *)
  @ get_test [ obj_a ] [ obj_a ]
  (* same tests as above but with objects with two blocks/enemies *)
  @ get_test [ obj_b; obj_a ] [ obj_a; obj_b ]
  @ get_rc_test
      ( [ (0, 0); (0, 2); (0, 3); (0, 4); (0, 6) ],
        [ (0, 0); (2, 0); (3, 0); (4, 0); (6, 0) ] )
      (t_rc, 0)
  @ get_rc_test ([], []) (t_rc, 1)
  @ get_rc_test ([ (3, 0) ], [ (0, 3) ]) (t_rc, 3)
  @ [
      is_collision_test true (t_rc, (0, 0));
      is_collision_test false (t_rc, (1, 0));
      is_collision_test false (t_rc, (0, 1));
      to_string_test "Blocks:\nEnemies:" empty;
      to_string_test
        "Blocks:\npos: (0,0); name: obj_a\nEnemies:\npos: (1,5); name: obj_b"
        (add_enemy (add_block empty obj_a) obj_b);
    ]
  @ (* LEVEL_GEN TESTS *)
  [
    level_gen_test empty "../data/test/empty.csv";
    level_gen_test
      (add_enemy
         (add_enemy
            (add_block (add_block empty ((5, 0), "")) ((0, 24), ""))
            ((10, 0), ""))
         ((2, 7), ""))
      "../data/test/2b2e.csv";
  ]

let _ = run_test_tt_main tests
