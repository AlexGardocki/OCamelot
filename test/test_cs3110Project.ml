open OUnit2
open Cs3110Project.Level
open Cs3110Project.Display
open Cs3110Project

(* ===== UTILITY FUNCTIONS ===== *)

(** [lvl_of_lsts blocks enemies] is a level with blocks at the coordinates in
    [blocks] and enemies at the coordinates in [enemies]. *)
let lvl_of_lsts ?(w = 40) ?(h = 10) blocks enemies =
  let add_enemy_of_pair lvl a = add_enemy lvl (Enemy.init (Point.of_pair a)) in
  let add_block_of_pair lvl a =
    add_block lvl (Block.init (Point.of_pair a) "")
  in
  List.fold_left add_enemy_of_pair
    (List.fold_left add_block_of_pair (empty ~w ~h ()) blocks)
    enemies

(** [make_test expected actual name printer] is a test that checks equality
    between [expected] and [actual].*)
let make_test expected actual name printer =
  name ^ "_test" >:: fun _ -> assert_equal expected actual ~printer

(** [floor_lvl] is a level that is empty except for a layer of blocks for the
    floor at y = 9. It has width [40] and height [10]. *)
let floor_lvl = Level.init "../data/test/empty_level.csv"

(** [box_lvl] is a level containing a box of blocks. *)
let box_lvl = Level.init "../data/test/box.csv"

(** [to_unit f x] causes the same side effects as [f x], but it returns [unit]. *)
let to_unit f x = ignore (f x)

(* ===== END OF UTILITY FUNCTIONS ===== *)

(* ===== LIST TESTS ===== *)

(** [blocks_to_string lst] is a string representation of [lst]. *)
let blocks_to_string =
  List.fold_left
    (fun acc a -> acc ^ "\npos: " ^ Point.to_string (Block.pos a))
    ""

(** [enemies_to_string lst] is a string representation of [lst]. *)
let enemies_to_string =
  List.fold_left
    (fun acc a -> acc ^ "\npos: " ^ Point.to_string (Enemy.pos a))
    ""

(** [points_to_list lst] is a string representation of [lst]. *)
let points_to_string =
  List.fold_left
    (fun acc (a : Point.t) -> acc ^ "\npos: " ^ Point.to_string a)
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
  let blocks = List.map (fun a -> Block.init a "") in
  let enemies = List.map (fun a -> Enemy.init a) in
  let level_blocks =
    List.fold_left (fun acc a -> add_block acc a) (empty ()) (blocks input)
  in
  let level_enemies =
    List.fold_left (fun acc a -> add_enemy acc a) (empty ()) (enemies input)
  in
  [
    make_test (blocks expected) (get_blocks level_blocks) "get_blocks"
      blocks_to_string;
    make_test
      (List.map Block.pos (blocks expected))
      (get_blocks_pos level_blocks)
      "get_blocks_pos" points_to_string;
    make_test (enemies expected)
      (get_enemies level_enemies)
      "get_enemies" enemies_to_string;
    make_test
      (List.map Enemy.pos (enemies expected))
      (get_enemies_pos level_enemies)
      "get_enemies_pos" points_to_string;
  ]

(** [get_rc_test expected input] is a test list that tests [get_column] and
    [get_row]. *)
let get_rc_test expected input =
  let sort = List.sort_uniq Stdlib.compare in
  let tst f points name =
    make_test (sort points)
      (f (fst input) (snd input) |> sort)
      name points_to_string
  in
  let points =
    ( List.map (fun (x, y) -> Point.init x y) (fst expected),
      List.map (fun (x, y) -> Point.init x y) (snd expected) )
  in
  [
    tst get_column (fst points) "get_column"; tst get_row (snd points) "get_row";
  ]

(** [is_collision_test expected input] is a test that tests [is_collision]. *)
let is_collision_test expected input =
  make_test expected
    (is_collision (fst input)
       (Point.init (snd input |> fst) (snd input |> snd)))
    "is_collision" string_of_bool

(** [clear_pos_test expected input] is a test that tests [clear_pos]. *)
let clear_pos_test expected input =
  make_test expected
    (clear_pos (fst input) (snd input |> Point.of_pair))
    "clear_pos" to_string

(** [enemy_at_test expected input] is a test that tests [enemy_at]. *)
let enemy_at_test expected input =
  make_test expected
    (enemy_at (snd input |> Point.of_pair) (fst input))
    "clear_pos" Enemy.to_string

(** [to_csv_test expected input] is a test that tests [to_csv]. *)
let to_csv_test expected input =
  make_test expected (to_csv input) "to_csv"
    (List.fold_left
       (fun acc i ->
         acc ^ "\n["
         ^
         let acc = ref "" in
         List.iteri
           (fun index j -> acc := !acc ^ (if index = 0 then "" else ",") ^ j)
           i;
         !acc ^ "]")
       "")

(** [obj_a] is a Point with position (0, 0). *)
let obj_a = Point.init 0 0

(** [obj_b] is a Point with position (1, 5). *)
let obj_b = Point.init 1 5

(** [enemy_zero] is an enemy (Goomba) at position (0, 0). *)
let enemy_zero = Enemy.init (Point.init 0 0)

(** [t_rc] is a Level object with blocks in positions
    [(0, 0); (0, 2); (0, 4); (0, 6); (0, 0); (2, 0); (4, 0); (6, 0)] and enemies
    (Goombas) in positions [ (0, 0); (0, 3); (0, 6); (0, 0); (3, 0); (6, 0) ]. *)
let t_rc =
  lvl_of_lsts
    [ (0, 0); (2, 0); (4, 0); (6, 0); (0, 2); (0, 4); (0, 6) ]
    [ (3, 0); (5, 0); (0, 3); (0, 5) ]

(* ===== END OF LIST TESTS ===== *)

(* ===== LEVEL_GEN TESTS ===== *)

(** [level_gen_test expected input] is a test that tests [Level.init]. *)
let level_gen_test expected path =
  make_test expected (Level.init path) "level_gen" to_string

(* ===== END OF LEVEL_GEN TESTS ===== *)

(* ===== PHYSICS TESTS ===== *)

(** [physcics_lvl] is a test level used for physics tests. *)
let physics_lvl = lvl_of_lsts [ (0, 8); (1, 7); (1, 9); (2, 8) ] []

(** [updated_pos pos lvl input] is the position of a player at [pos] in [lvl]
    after being updated with [input] as input.*)
let updated_pos pos lvl input =
  let player = Player.init pos 0 in
  Level.update_player player physics_lvl Input.Left;
  Player.pos player

(** [stationary_test name pos input] tests that the player at [pos] is in the
    same position after being updated with [input] as input. *)
let stationary_test name pos input =
  name >:: fun _ ->
  assert_equal pos (updated_pos pos physics_lvl input) ~printer:Point.to_string

(** [stationary_tests] test that when a player is surrounded by blocks, they
    cannot move in any direction. *)
let stationary_tests =
  let pos = Point.init 1 8 in
  [
    stationary_test "move left while blocked" pos Input.Left;
    stationary_test "move right while blocked" pos Input.Right;
    stationary_test "jump while blocked" pos Input.Jump;
    stationary_test "fall while blocked" pos Input.None;
  ]

(** [inputs_of_ints lst] is a list of inputs based on the ints in [lst]. *)
let inputs_of_ints =
  List.map (function
    | 0 -> Input.Right
    | 1 -> Input.Left
    | 2 -> Input.Jump
    | 3 -> Input.Back
    | _ -> Input.None)

(** [box_test inputs] tests that a player in a box will not end up outside the
    dimensions of that box after executing the inputs in [inputs]. *)
let box_test inputs =
  let inputs = inputs_of_ints inputs in
  let player = Player.init (Point.init 5 5) 5 in
  Player.end_jump player;
  List.iter (Level.update_player player box_lvl) inputs;
  let pos = Player.pos player in
  pos = Point.bound pos (5, 7) (5, 7)

(** [box_tests] test that when a player is in a box of blocks, they cannot leave
    the dimensions of the box. *)
let box_tests =
  QCheck2.Test.make ~count:1000 ~name:"players stays inside box"
    ~print:QCheck.Print.(list int)
    QCheck2.Gen.(small_list (int_bound 4))
    box_test

(** [staircase_lvl] is a level consisting of a staircase of blocks upwards. *)
let staircase_lvl =
  lvl_of_lsts ~w:20 ~h:30
    (List.init 20 (fun i -> (i, 29 - i)) @ List.init 19 (fun i -> (i + 1, 29)))
    []

(** [max_jump_test (x, y)] tests that an uninhibited jump starting at [(x, y)]
    in [staircase_lvl] reaches the max jump height. *)
let max_jump_test (x, y) =
  let player = Player.init (Point.init x y) 5 in
  (* Use minimum because upwards is negative y direction *)
  let min_y = ref y in
  Player.end_jump player;
  Level.update_player player staircase_lvl Input.Jump;
  min_y := min !min_y (Point.y (Player.pos player));
  (* Update player position to complete jump *)
  for n = 0 to Player.jump_height player * 2 do
    Level.update_player player staircase_lvl Input.None;
    min_y := min !min_y (Point.y (Player.pos player))
  done;
  "jump height on step " ^ string_of_int x >:: fun _ ->
  assert_equal (y - Player.jump_height player) !min_y ~printer:string_of_int

(** [max_jump_tests] test [max_jump_test] on every step of [staircase_lvl]. *)
let max_jump_tests = List.init 20 (fun step -> max_jump_test (step, 28 - step))

(** [jump_lim_test block_y] tests that the player cannot jump up through a block
    that is [block_y] blocks above. *)
let jump_lim_test block_y =
  let player = Player.init (Point.init (2 + block_y) 28) 0 in
  (* Use minimum because upwards is negative y direction *)
  let min_y = ref 28 in
  Level.update_player player staircase_lvl Input.Jump;
  min_y := min !min_y (Point.y (Player.pos player));
  (* Update player position to complete jump *)
  for n = 0 to Player.jump_height player * 2 do
    Level.update_player player staircase_lvl Input.None;
    min_y := min !min_y (Point.y (Player.pos player))
  done;
  "jump height with block " ^ string_of_int block_y ^ " above" >:: fun _ ->
  assert_equal
    (28 - min block_y (Player.jump_height player))
    !min_y ~printer:string_of_int

(** [jump_lim_tests] test that a player cannot jump through blocks above them. *)
let jump_lim_tests = List.init 10 jump_lim_test

(** [end_momentum_test] tests that after a player hits a block above them, they
    lose their upwards momentum and begin to fall. *)
let end_momentum_test =
  let player = Player.init (Point.init 3 28) 0 in
  Level.update_player player staircase_lvl Input.Jump;
  Level.update_player player staircase_lvl Input.Right;
  Level.update_player player staircase_lvl Input.None;
  "upwards momentum ends after hitting block" >:: fun _ ->
  assert_equal (Point.init 4 28) (Player.pos player) ~printer:Point.to_string

(** [fall_test p] tests that a player starting at [p] in [floor_lvl] will end at
    y = 8 after sufficient falling. *)
let fall_test p =
  let player = Player.init (Point.of_pair p) 0 in
  Player.end_jump player;
  for n = 0 to 10 do
    Level.update_player player floor_lvl Input.None
  done;
  Point.y (Player.pos player) = 8

(** [fall_tests] test that in an empty level with only a floor of blocks, the
    player always falls to ground level no matter their starting position. *)
let fall_tests =
  QCheck2.Test.make ~count:1000 ~name:"player falls to ground level"
    ~print:QCheck.Print.(pair int int)
    QCheck2.Gen.(pair (int_bound 20) (int_bound 8))
    fall_test

(** [fall_jump_test (x, y)] tests that a player starting at [(x, y)] in
    [floor_lvl] will fall to the ground even if they try to jump in the air. *)
let fall_jump_test (x, y) =
  let player = Player.init (Point.init x y) 0 in
  (* Use minimum because upwards is negative y direction *)
  let min_y = ref y in
  Level.update_player player floor_lvl Input.Jump;
  min_y := min !min_y (Point.y (Player.pos player));
  (* Update player position to complete jump *)
  for n = 0 to 10 do
    Level.update_player player floor_lvl Input.None;
    min_y := min !min_y (Point.y (Player.pos player))
  done;
  !min_y = y

(** [fall_jump_tests] test that if a player is not on the ground, they will
    still fall even if they try to jump. *)
let fall_jump_tests =
  QCheck2.Test.make ~count:1000 ~name:"player falls if jumping in air"
    ~print:QCheck.Print.(pair int int)
    QCheck2.Gen.(pair (int_bound 20) (int_bound 7))
    fall_jump_test

(** [no_jump_test (x, y)] tests that a player starting at [(x, y)] in
    [floor_lvl] will not be able to jump. *)
let no_jump_test (x, y) =
  let player = Player.init (Point.init x y) 0 in
  Level.update_player player floor_lvl Input.Jump;
  not (Player.is_jumping player)

(** [no_jump_tests] test that if a player is not on the ground, they cannot
    jump. *)
let no_jump_tests =
  QCheck2.Test.make ~count:1000 ~name:"player cannot jump if not on ground"
    ~print:QCheck.Print.(pair int int)
    QCheck2.Gen.(pair (int_bound 20) (int_bound 7))
    no_jump_test

(* ===== END OF PHYSICS TESTS ===== *)

(* ===== INPUT TESTS ===== *)

(** [input_times num key] is the result of parsing [key] into an input after
    parsing it [num] times. Requires [num] is greater than or equal to [1]. *)
let input_times num key =
  ignore (Input.parse_input None);
  for x = 1 to num - 1 do
    ignore (Input.parse_input (Some key))
  done;
  Input.parse_input (Some key)

(** [char_list_to_string lst] is a string representation of the [char]s in
    [lst]. *)
let char_list_to_string =
  List.fold_left (fun acc c -> acc ^ "'" ^ Char.escaped c ^ "', ") ""

(** [single_input_test (keys, expected)] tests if the characters [keys] are
    parsed into the input [expected]. *)
let single_input_test (keys, expected) =
  List.map
    (fun key ->
      "'" ^ Char.escaped key ^ "map to " ^ Input.to_string expected >:: fun _ ->
      assert_equal expected (input_times 1 key) ~printer:Input.to_string)
    keys

(** [mappings] is a list of characters and the corresponding inputs which they
    should map to. *)
let mappings =
  [
    ([ 'w'; 'W'; ' '; 'A' ], Input.Jump);
    ([ 'a'; 'D' ], Input.Left);
    ([ 'd'; 'C' ], Input.Right);
    ([ 'q'; 'Q' ], Input.Quit);
    ([ 'h' ], Input.None);
    ([ 'b' ], Input.Back);
    ([ 'z'; 'Z' ], Input.Zoom_In);
    ([ 'x'; 'X' ], Input.Zoom_Out);
  ]

(** [single_input_tests] test that all mapped keys parse to the correct input. *)
let single_input_tests = List.flatten (List.map single_input_test mappings)

(** [double_input_test key] tests if the second input is ignored when [key] is
    inputted twice. *)
let double_input_test key =
  "doubled input of '" ^ Char.escaped key ^ "' is ignored" >:: fun _ ->
  assert_equal Input.None (input_times 2 key) ~printer:Input.to_string

(** [input_keys] is a list of input keys to be tested. *)
let input_keys =
  [
    'w';
    'a';
    ' ';
    'd';
    'q';
    'h';
    'b';
    'W';
    'B';
    'Z';
    'z';
    'X';
    'x';
    'Q';
    'C';
    'D';
    'A';
  ]

(** [double_input_tests] test that the second input is ignored when inputted
    twice. *)
let double_input_tests = List.map double_input_test input_keys

(** [odd_inputs_tests] tests that if a character is inputted an odd number of
    times in a row, the last input should once again map to its expected
    mapping. *)
let odd_inputs_tests =
  QCheck2.Test.make ~count:1000 ~name:"odd number inputs maps to correct input"
    ~print:QCheck2.Print.(triple int char Input.to_string)
    QCheck2.Gen.(
      let* i = int_bound 7 in
      let mapping = List.nth mappings i in
      triple (1 -- 50) (oneofl (fst mapping)) (pure (snd mapping)))
    (fun (num, key, expected) -> input_times ((num * 2) + 1) key = expected)

(** [even_inputs_tests] tests that if a character is inputted an even number of
    times in a row, the last input should map to [Input.None]. *)
let even_inputs_tests =
  QCheck2.Test.make ~count:1000
    ~name:"even number inputs is ignored on last input"
    ~print:QCheck2.Print.(pair int char)
    QCheck2.Gen.(pair (1 -- 50) (oneofl input_keys))
    (fun (num, key) -> input_times (num * 2) key = Input.None)

(* ===== END OF INPUT TESTS ===== *)

(* ===== SETTINGS TESTS ===== *)

(** [random_num_setting default min_val max_val inputs] is a numerical setting
    with default value [default], minimum value [min_val], and maximum value
    [max_val]. It has been randomly incremented and decremented based on
    [inputs]. *)
let random_num_setting default min_val max_val inputs =
  let setting = Settings.num default min_val max_val in
  List.iter
    (fun x -> if x then Settings.dec setting else Settings.inc setting)
    inputs;
  setting

(** [make_num_setting_test f name] is a test with name [name] that tests [f] on
    a set of 1000 random numerical settings. *)
let make_num_setting_test f name =
  QCheck2.Test.make ~count:1000 ~name
    ~print:QCheck.Print.(quad int int int (list bool))
    QCheck2.Gen.(
      let* min_val = -100 -- 100 in
      let* max_val = min_val -- 100 in
      quad (min_val -- max_val) (return min_val) (return max_val) (list bool))
    (fun (default, min_val, max_val, inputs) ->
      f
        (random_num_setting default min_val max_val inputs)
        (default, min_val, max_val))

(** [expects_num] is a list of settings functions that expect a numerical
    setting as input. *)
let expects_num =
  let open Settings in
  [ to_unit value; to_unit inc; to_unit dec ]

(** [expect_num_test] tests that [Invalid_argument] is raised when a function
    that expects a numerical setting is given a non-numerical setting. *)
let expect_num_test =
  let setting = Settings.switch true in
  let raises_inv_arg f =
    try
      f setting;
      false
    with Invalid_argument _ -> true
  in
  "Raises when a numerical setting is expected but not given" >:: fun _ ->
  assert_equal true
    (List.fold_left ( && ) true (List.map raises_inv_arg expects_num))
    ~printer:string_of_bool

(** [expects_switch] is a list of settings functions that expect a switch
    setting as input. *)
let expects_switch =
  let open Settings in
  [ to_unit is_on; to_unit turn_off; to_unit turn_on ]

(** [expect_switch_test] tests that [Invalid_argument] is raised when a function
    that expects a switch setting is given a non-switch setting. *)
let expect_switch_test =
  let setting = Settings.num 5 1 10 in
  let raises_inv_arg f =
    try
      f setting;
      false
    with Invalid_argument _ -> true
  in
  "Raises when a switch setting is expected but not given" >:: fun _ ->
  assert_equal true
    (List.fold_left ( && ) true (List.map raises_inv_arg expects_switch))
    ~printer:string_of_bool

(** [reset_num_test setting (default, min_val, max_val)] tests that given a
    numerical setting [setting] with default value [default], if it is reset,
    then its value will be equal to [default]. *)
let reset_num_test setting (default, _, _) =
  Settings.reset setting;
  Settings.value setting = default

(** [reset_num_tests] test that resetting a numerical setting returns it to its
    default value. *)
let reset_num_tests =
  make_num_setting_test reset_num_test "reset numerical setting test"

(** [reset_switch_tests] tests that resetting a switch setting returns it to its
    default value. *)
let reset_switch_tests =
  let open Settings in
  let switches =
    [
      (switch true, true);
      (switch false, false);
      (switch true, true);
      (switch false, false);
    ]
  in
  let make_reset_switch_test (switch, default) =
    "reset switch setting test" >:: fun _ ->
    assert_equal default
      (reset switch;
       is_on switch)
      ~printer:string_of_bool
  in
  turn_off (fst (List.hd switches));
  turn_on (fst (List.nth switches 1));
  List.map make_reset_switch_test switches

(** [is_switch_tests] test that switch settings are identified as switch
    settings. *)
let is_switch_tests =
  let make_is_switch_test switch =
    "is switch setting test" >:: fun _ ->
    assert_equal true (Settings.is_switch switch) ~printer:string_of_bool
  in
  List.map make_is_switch_test [ Settings.switch true; Settings.switch false ]

(** [not_num_tests] test that switch settings are not identified as numerical
    settings. *)
let not_num_tests =
  let make_not_num_test switch =
    "not numerical setting test" >:: fun _ ->
    assert_equal false (Settings.is_num switch) ~printer:string_of_bool
  in
  List.map make_not_num_test [ Settings.switch true; Settings.switch false ]

(** [is_num_test setting (default, min_val, max_val)] tests that a numerical
    setting [setting] is identified as a numerical setting. *)
let is_num_test setting _ = Settings.is_num setting

(** [is_num_tests] test that numerical settings are identified as such. *)
let is_num_tests = make_num_setting_test is_num_test "is numerical setting test"

(** [not_switch_test setting (default, min_val, max_val)] tests that a numerical
    setting [setting] is not identified as a switch setting. *)
let not_switch_test setting _ = not (Settings.is_switch setting)

(** [not_switch_tests] test that numerical settings are not identified as switch
    settings. *)
let not_switch_tests =
  make_num_setting_test not_switch_test "not switch setting test"

(** [max_num_test setting (default, min_val, max_val)] tests that given a
    numerical setting [setting] with max value [max_val], if it is incremented
    repeatedly, its value will eventually reach but not exceed [max_val]. *)
let max_num_test setting (_, min_val, max_val) =
  for x = 0 to max_val - min_val + 1 do
    Settings.inc setting
  done;
  Settings.value setting = max_val

(** [max_num_tests] test that if a setting is incremented repeatedly, its value
    will eventually reach but not go above its maximum. *)
let max_num_tests =
  make_num_setting_test max_num_test "max value of numerical setting test"

(** [min_num_test setting (default, min_val, max_val)] tests that given a
    numerical setting [setting] with minimum value [min_val], if it is
    decremented repeatedly, its value will eventually reach but not go below
    [min_val]. *)
let min_num_test setting (_, min_val, max_val) =
  for x = 0 to max_val - min_val + 1 do
    Settings.dec setting
  done;
  Settings.value setting = min_val

(** [min_num_tests] test that if a setting is decremented repeatedly, its value
    will eventually reach but not go below its minimum. *)
let min_num_tests =
  make_num_setting_test max_num_test "min value of numerical setting test"

(* ===== END OF SETTINGS TESTS ===== *)

(* ===== COIN TESTS ===== *)

(** [random_coin_test name f] is a qcheck test with name [name] that tests [f]
    on 1000 random coins. *)
let random_coin_test name =
  QCheck2.Test.make ~count:1000 ~name
    ~print:QCheck.Print.(pair (pair int int) int)
    QCheck2.Gen.(pair (pair (int_bound 40) (int_bound 100)) (int_bound 100))

(** [coin_string_test ((x, y), value)] tests that a coin with position [(x, y)]
    and value [value] has the correct string representation. *)
let coin_string_test ((x, y), value) =
  Printf.sprintf "pos: (%i,%i); species: %i" x y value
  = (Powerup.init (Point.of_pair (x, y)) (string_of_int value)
    |> Powerup.to_string)

(** [coin_string_tests] test that the string representations of coins are
    accurate. *)
let coin_string_tests = random_coin_test "coin string test" coin_string_test

(** [coin_pos_test ((x, y), value)] tests that the position of a coin with
    position [(x, y)] and value [value] is [(x, y)]. *)
let coin_pos_test ((x, y), value) =
  let p = Point.of_pair (x, y) in
  p = (Powerup.init p (string_of_int value) |> Powerup.pos)

(** [coin_pos_tests] test that the positions of coins are accurate. *)
let coin_pos_tests = random_coin_test "coin position test" coin_pos_test

(** [coin_value_test ((x, y), value)] tests that the value of a coin with
    position [(x, y)] and value [value] is [value]. *)
let coin_value_test ((x, y), value) =
  value
  = (Powerup.init (Point.of_pair (x, y)) (string_of_int value) |> Powerup.value)

(** [coin_value_tests] test that the values of coins are accurate. *)
let coin_value_tests = random_coin_test "coin value test" coin_value_test

(** [collect_test ((x, y), value)] tests that a new coin with position [(x, y)]
    and value [value] can be collected. *)
let collect_test ((x, y), value) =
  Powerup.init (Point.of_pair (x, y)) (string_of_int value) |> Powerup.collect

(** [collect_tests] test that new coins can be collected. *)
let collect_tests = random_coin_test "coin collect test" collect_test

(** [no_collect_test ((x, y), value)] tests that a coin with position [(x, y)]
    and value [value] cannot be collected twice. *)
let no_collect_test ((x, y), value) =
  let c = Powerup.init (Point.of_pair (x, y)) (string_of_int value) in
  ignore (Powerup.collect c);
  not (Powerup.collect c)

(** [no_collect_tests] test that coins cannot be collected twice. *)
let no_collect_tests =
  random_coin_test "coins cannot be collected twice" no_collect_test

(** [reset_coin_test ((x, y), value)] tests that a coin with position [(x, y)]
    and value [value] can be collected after being collected and reset. *)
let reset_coin_test ((x, y), value) =
  let c = Powerup.init (Point.of_pair (x, y)) (string_of_int value) in
  ignore (Powerup.collect c);
  Powerup.reset c;
  Powerup.collect c

(** [reset_coin_tests] test that coins can be collected after being collected
    and reset. *)
let reset_coin_tests = random_coin_test "coin reset test" reset_coin_test

(* ===== END OF COIN TESTS ===== *)

(* ===== ENEMY TESTS ===== *)

(** [random_enemy_test name f] is a qcheck test with name [name] that tests [f]
    on 1000 random enemies. *)
let random_enemy_test name =
  QCheck2.Test.make ~count:1000 ~name
    ~print:QCheck.Print.(pair (pair int int) int)
    QCheck2.Gen.(pair (pair (int_bound 40) (int_bound 10)) (int_bound 3))

(** [make_random_enemy (p, species)] is an enemy at position [p] with a species
    corresponding to [species]. *)
let make_random_enemy (p, species) =
  let pos = Point.of_pair p in
  match species with
  | 0 -> Enemy.init_cannon pos
  | 1 -> Enemy.init_frog pos
  | 2 -> Enemy.init_projectile pos 1
  | _ -> Enemy.init pos

(** [stomp_test p] tests that a goomba, bat, or cannon at [p] will die if there
    is a player above to stomp them. *)
let stomp_test (p, s) =
  let pos = Point.of_pair p in
  (* Bats don’t fall, so player has to be one above *)
  let player =
    Player.init (if s = 2 then Point.translate pos 0 (-1) else pos) 5
  in
  let enemy =
    match s with
    | 0 -> Enemy.init_cannon pos
    | 1 -> Enemy.init pos
    | 2 -> Enemy.init_bat pos
    | _ -> Enemy.init pos
  in
  Enemy.update enemy 40 (Level.is_collision floor_lvl) player

(** [stomp_tests] test that enemies die if there is a player stomping them. *)
let stomp_tests =
  QCheck2.Test.make ~count:1000 ~name:"enemy dies test"
    ~print:QCheck.Print.(pair (pair int int) int)
    QCheck2.Gen.(
      pair (pair (int_bound 40) (oneof [ int_bound 7; 9 -- 10 ])) (int_bound 2))
    stomp_test

(** [enemy_to_string_test (expected, enemy)] tests that converting [enemy] to a
    string results in [expected]. *)
let enemy_to_string_test (expected, enemy) =
  "enemy to string test" >:: fun _ ->
  assert_equal expected (Enemy.to_string enemy) ~printer:Fun.id

(** [enemy_to_string_tests] is a list of [enemy_to_string_test]. *)
let enemy_to_string_tests =
  List.map enemy_to_string_test
    [
      ("Enemy (Goomba) at (2,5)", Enemy.init (Point.init 2 5));
      ("Enemy (Cannon) at (5,5)", Enemy.init_cannon (Point.init 5 5));
      ("Enemy (Frog) at (7,1)", Enemy.init_frog (Point.init 7 1));
      ("Enemy (Projectile) at (5,4)", Enemy.init_projectile (Point.init 5 4) 1);
      ("Enemy (Bat) at (3,3)", Enemy.init_bat (Point.init 3 3));
    ]

(** [enemy_string_rep_test (expected, enemy)] tests that
    [Enemy.string_rep enemy] is [expected]. *)
let enemy_string_rep_test (expected, enemy) =
  "enemy string_rep test" >:: fun _ ->
  assert_equal expected (Enemy.string_rep enemy) ~printer:Fun.id

(** [enemy_string_rep_tests] is a list of [enemy_string_rep_test]. *)
let enemy_string_rep_tests =
  List.map enemy_string_rep_test
    [
      ("G", Enemy.init (Point.init 2 5));
      ("C", Enemy.init_cannon (Point.init 5 5));
      ("F", Enemy.init_frog (Point.init 7 1));
      ("-", Enemy.init_projectile (Point.init 5 4) 1);
      ("B", Enemy.init_bat (Point.init 3 3));
    ]

(** [dir_test (expected, enemy)] tests that [Enemy.dir enemy] is [expected]. *)
let dir_test (expected_dir, enemy) =
  "dir test" >:: fun _ -> assert_equal expected_dir (Enemy.dir enemy)~printer:string_of_int

(** [dir_tests] is a list of [dir_test]. *)
let dir_tests =
  [
    dir_test (1, Enemy.init (Point.init 0 0));
    dir_test (1, Enemy.init_cannon (Point.init 3 5));
    dir_test (1, Enemy.init_frog (Point.init 7 8));
  ]

(** [non_cannon_shooting_test] tests whether an enemy that is not a cannon will
    not ever shoot. *)
let non_cannon_shooting_test =
  "Non-Cannon never shoots test" >:: fun __ ->
  let goomba = Enemy.init (Point.init 0 0) in
  let bat = Enemy.init_bat (Point.init 1 1) in
  let frog = Enemy.init_bat (Point.init 2 2) in
  let projectile = Enemy.init_bat (Point.init 3 3) in

  (* Dummy collision function and arbitrary width *)
  let no_collision _ = false in
  let width = 100 in
  assert_equal false ((Enemy.is_shooting goomba no_collision width))~printer:string_of_bool;
  assert_equal false ((Enemy.is_shooting bat no_collision width))~printer:string_of_bool;
  assert_equal false ((Enemy.is_shooting frog no_collision width))~printer:string_of_bool;
  assert_equal false ((Enemy.is_shooting projectile no_collision width))~printer:string_of_bool

(** [update_projectile_test] tests whether a projectile will die when it reaches
    above the projectile life the boolean will change. *)
let update_projectile_test =
  "Projectile dies correctly when there is no collision" >:: fun _ ->
  let projectile = Enemy.init_projectile (Point.init 0 0) 1 in
  let dummy_player = Player.init (Point.init 10 10) 5 in
  let is_collision _ = false in
  let results =
    List.init (40 + 2) (fun i ->
        let result = Enemy.update projectile 10 is_collision dummy_player in
        (i, result))
  in
  let last_frame, last_result = List.nth results (40 + 1) in
  let life_frame, life_result = List.nth results 5 in
  assert_equal 41 last_frame ~printer:string_of_int;
  assert_equal true last_result ~printer:string_of_bool;
  assert_equal false life_result ~printer:string_of_bool

(** [update_player_test] tests whether the invulnerability and decrement lives
    work correctly for updating the player when a collision exists. *)
let update_player_test =
  "Player lives and invulnerability test in update" >:: fun _ ->
  let pos = Point.init 0 0 in
  let projectile = Enemy.init_projectile pos 1 in
  let dummy_player = Player.init pos 5 in
  let is_collision _ = true in
  let _ = Enemy.update projectile 10 is_collision dummy_player in
  let lives_after_collision = Player.lives dummy_player in
  let is_invulnerable = Player.is_invulnerable dummy_player in
  assert_equal 4 lives_after_collision~printer:string_of_int;
  assert_equal true is_invulnerable~printer:string_of_bool

(** [update_frog_test_jump] tests whether the frog functions correctly when
    there is a block above it, it should not be able to jump and the position
    should be the starting position. *)
let update_frog_test_jump =
  "Frog test jump" >:: fun _ ->
  let dummy_player = Player.init (Point.init 0 0) 3 in
  let level_width = 10 in
  let is_collision pos =
    (Point.x pos = 5 && Point.y pos = 4) || (Point.x pos = 5 && Point.y pos = 6)
  in
  let frog = Enemy.init_frog (Point.init 5 5) in
  let update_results =
    ref (Enemy.update frog level_width is_collision dummy_player)
  in
  for i = 2 to 15 do
    update_results := Enemy.update frog level_width is_collision dummy_player
  done;

  assert_equal false !update_results~printer:string_of_bool;
  assert_equal (Point.init 6 5) (Enemy.pos frog) ~printer:Point.to_string

(** [update_frog_test_jump_side] tests whether the frog functions correctly when
    there are blocks to the left and right of it one block above, it should not
    be able to jump and the position should be the starting position after the
    frog falls back down. *)
let update_frog_test_jump_side =
  "Frog test jump side" >:: fun _ ->
  let dummy_player = Player.init (Point.init 0 0) 3 in
  let level_width = 10 in
  let is_collision pos =
    (Point.x pos = 4 && Point.y pos = 4)
    || (Point.x pos = 6 && Point.y pos = 4)
    || (Point.x pos = 5 && Point.y pos = 6)
  in
  let frog = Enemy.init_frog (Point.init 5 5) in
  let update_results =
    ref (Enemy.update frog level_width is_collision dummy_player)
  in
  for i = 2 to 19 do
    update_results := Enemy.update frog level_width is_collision dummy_player
  done;

  assert_equal false !update_results~printer:string_of_bool;
  assert_equal (Point.init 5 5) (Enemy.pos frog) ~printer:Point.to_string

let update_tests =
  [
    non_cannon_shooting_test;
    update_player_test;
    update_projectile_test;
    update_frog_test_jump;
    update_frog_test_jump_side;
  ]

(** [cannon_in_box_test] tests that a cannon placed inside a 3x3 box cannot
    shoot through the box. It simulates 100 frames of game updates and checks
    that no projectile spawns or moves outside the defined box boundaries. *)
let cannon_in_box_test p =
  let cannon = Enemy.init_cannon (Point.of_pair p) in
  let level = Level.add_enemy box_lvl cannon in
  let step_frame () =
    Level.update_enemies level (Player.init (Point.init 0 0) 3);
    let projectiles =
      List.filter
        (fun e -> Enemy.species e = "Projectile")
        (Level.get_enemies level)
    in
    List.for_all
      (fun p ->
        let px, py = Point.to_pair (Enemy.pos p) in
        px >= 5 && px <= 7 && py >= 5 && py <= 7)
      projectiles
  in

  let results = List.init 100 (fun _ -> step_frame ()) in
  List.fold_left ( && ) true results

(** [cannon_in_box_tests] test that cannons cannot shoot through walls. *)
let cannon_in_box_tests =
  let name = "Cannon in box test" in
  QCheck2.Test.make ~count:9 ~name
    ~print:QCheck2.Print.(pair int int)
    QCheck2.Gen.(pair (5 -- 7) (5 -- 7))
    cannon_in_box_test

(* ===== END OF ENEMY TESTS ===== *)

(* ===== PLAYER INVULNERABILITY/LIVES/COINS TESTS ===== *)

(** [random_player_test name (rand_min, rand_max) f] tests
    [f player pos lives rand] on 1000 random [player]s, each with position
    [pos], lives [lives], and a random input [rand] between [rand_min] and
    [rand_max]. *)
let random_player_test name (rand_min, rand_max) f =
  QCheck2.Test.make ~count:1000 ~name
    ~print:QCheck.Print.(triple (pair int int) int int)
    QCheck2.Gen.(
      triple
        (pair (int_bound 10) (int_bound 10))
        (int_bound 10) (rand_min -- rand_max))
    (fun (p, lives, rand) ->
      let pos = Point.of_pair p in
      let player = Player.init pos lives in
      f player pos lives rand)

(** [make_invulnerable_test player pos lives rand] tests that a player [player]
    with position [pos] and lives [lives] works correctly with invulnerability. *)
let make_invulnerable_test player _ _ _ =
  Player.make_invulnerable player;
  Player.invul_time player = Player.invul_max

(** [invulnerable_tests] test that the invulnerability are accurate. *)
let invulnerability_tests =
  random_player_test "invulnerability test" (0, 0) make_invulnerable_test

(** [make_decrement_lives_test player pos lives rand] tests that a player
    [player] with position [pos] and lives [lives] decrements lives by exactly
    [1], or decrementing lives does nothing if [lives] is already [0]. *)
let make_decrement_lives_test player pos lives _ =
  let after = max 0 (Player.lives player - 1) in
  Player.decrement_lives player;
  Player.lives player = after

(** [decrement_lives_tests] test that the invulnerability are accurate. *)
let decrement_lives_tests =
  random_player_test "decrementing lives test" (0, 0) make_decrement_lives_test

(** [make_decrement_invulnerability_test player pos lives decs] tests that a
    player [player] with position [pos], lives [lives], and an invulnerability
    timer that started at the max and was already decremented [decs] times will
    decrement by exactly [1], or by nothing if the timer is alread [0]. *)
let make_decrement_invulnerability_test player _ _ decs =
  Player.make_invulnerable player;
  for x = 1 to decs do
    Player.dec_invul_time player
  done;
  let after = max 0 (Player.invul_time player - 1) in
  Player.dec_invul_time player;
  Player.invul_time player = after

(** [decrement_invulnerability_tests] test that decreasing the invulnerability
    timer decreases it by exactly 1, or does nothing if the timer is already 0. *)
let decrement_invulnerability_tests =
  random_player_test "decrement invulnerability test" (0, 11)
    make_decrement_invulnerability_test

(** [make_set_lives_test player pos lives new_lives] tests that a player
    [player] with position [pos] and lives [lives] has [new_lives] lives after
    setting their lives to that value. *)
let make_set_lives_test player pos lives new_lives =
  Player.set_lives player new_lives;
  Player.lives player = new_lives

(** [set_lives_tests] test that the invulnerability are accurate. *)
let set_lives_tests =
  random_player_test "setting new lives for player test" (0, 10)
    make_set_lives_test

(** [player_coin_test player pos lives rand] tests that a player with position
    [pos] and lives [lives] starts with [0] coins. *)
let make_player_coin_test player _ _ _ = Player.coins player = 0

(** [player_coin_initialization_tests] test that players start with [0] coins. *)
let player_coin_initialization_tests =
  random_player_test "player starting coins test" (0, 0) make_player_coin_test

(** [make_inc_coins_test player pos lives coins] tests that a new player
    [player] with position [pos] and lives [lives] has [coins] coins after
    incrementing their coins by that value. *)
let make_inc_coins_test player _ _ coins =
  Player.inc_coins player coins;
  Player.coins player = coins

(** [inc_coins_tests] test that incrementing a player's coins increases their
    coins by that amount. *)
let inc_coins_tests =
  random_player_test "coin inc test" (0, 100) make_inc_coins_test

(** [make_reset_player_coins_test player pos lives coins] tests that a player
    [player] with position [pos] lives [lives], and [coins] coins has [0] coins
    after resetting their coins. *)
let make_reset_player_coins_test player _ _ coins =
  Player.inc_coins player coins;
  Player.reset_coins player;
  Player.coins player = 0

(** [reset_player_coins_tests] test that a player has [0] coins after resetting
    their coins. *)
let reset_player_coins_tests =
  random_player_test "reset player coins test" (0, 100)
    make_reset_player_coins_test

(* ===== END OF PLAYER INVULNERABILITY/LIVES/COINS TESTS ===== *)

(* ===== POWERUPS TESTS ===== *)

(** [random_powerup_test species_str f] is a qcheck test with species_str
    [species_str] that tests [f] on 1000 random powerups and their respective
    species. *)
let random_powerup_test name =
  QCheck2.Test.make ~count:1000 ~name
    ~print:QCheck.Print.(pair int int)
    QCheck2.Gen.(pair (int_bound 40) (int_bound 100))

(** [make_powerup_slow_enemies_test ((x, y))] tests that a powerup with position
    [(x, y)] and is correctly identified as slow_enemies powerup. *)
let make_powerup_slow_enemies_test (x, y) =
  let pos = Point.of_pair (x, y) in
  let powerup = Powerup.init pos "slow_enemies" in
  Powerup.species powerup = "Slow_enemies"

(** [powerup_initialization_slow_enemies_test] tests whether the initialization
    for slow_enemies is accurate. *)
let powerup_initialization_slow_enemies_test =
  random_powerup_test "slow enemies test" make_powerup_slow_enemies_test

(** [make_powerup_double_coins_test ((x, y))] tests that a powerup with position
    [(x, y)] and is correctly identified as double_coins powerup. *)
let make_powerup_double_coins_test (x, y) =
  let pos = Point.of_pair (x, y) in
  let powerup = Powerup.init pos "double_coins" in
  Powerup.species powerup = "Double_coins"

(** [powerup_initialization_double_coins_test] tests whether the initialization
    for double coins is accurate. *)
let powerup_initialization_double_coins_test =
  random_powerup_test "double coins test" make_powerup_double_coins_test

(** [make_powerup_double_jump_test ((x, y))] tests that a powerup with position
    [(x, y)] and is correctly identified as double jump powerup. *)
let make_powerup_double_jump_test (x, y) =
  let pos = Point.of_pair (x, y) in
  let powerup = Powerup.init pos "double_jump" in
  Powerup.species powerup = "Double_jump"

(** [powerup_initialization_double_jump_test] tests whether the initialization
    for double jump is accurate. *)
let powerup_initialization_double_jump_test =
  random_powerup_test "double jump test" make_powerup_double_jump_test

(** [make_powerup_double_jump_test ((x, y))] tests that a powerup with position
    [(x, y)] and is correctly identified as an invalid powerup and will throw an
    error or failure response. *)
let make_powerup_invalid_test (x, y) =
  let pos = Point.of_pair (x, y) in
  try
    let _ = Powerup.init pos "invalid" in
    false
  with
  | Failure _ -> true
  | _ -> false

(** [powerup_initialization_invalid_test] tests whether the initialization for
    invalidity is accurate. *)
let powerup_initialization_invalid_test =
  random_powerup_test "invalid test" make_powerup_invalid_test

(** [make_stringrep_slow_enemies_test ((x, y))] tests that a powerup with
    position [(x, y)] and is correctly identified as slow_enemies stringrep "S". *)
let make_stringrep_slow_enemies_test (x, y) =
  let pos = Point.of_pair (x, y) in
  let powerup = Powerup.init pos "slow_enemies" in
  Powerup.string_rep powerup = "S"

(** [powerup_stringrep_slow_enemies_test] tests whether the initialization for
    slow_enemies stringrep is accurate. *)
let powerup_stringrep_slow_enemies_test =
  random_powerup_test "slow enemies stringrep test"
    make_stringrep_slow_enemies_test

(** [make_stringrep_double_coins_test ((x, y))] tests that a powerup with
    position [(x, y)] and is correctly identified as double_coins stringrep "C". *)
let make_stringrep_double_coins_test (x, y) =
  let pos = Point.of_pair (x, y) in
  let powerup = Powerup.init pos "double_coins" in
  Powerup.string_rep powerup = "C"

(** [powerup_stringrep_double_coins_test] tests whether the initialization for
    double coins stringrep is accurate. *)
let powerup_stringrep_double_coins_test =
  random_powerup_test "double coins stringrep test"
    make_stringrep_double_coins_test

(** [make_stringrep_double_coins_test ((x, y))] tests that a powerup with
    position [(x, y)] and is correctly identified as double_jump stringrep "J". *)
let make_stringrep_double_jump_test (x, y) =
  let pos = Point.of_pair (x, y) in
  let powerup = Powerup.init pos "double_jump" in
  Powerup.string_rep powerup = "J"

(** [powerup_stringrep_double_coins_test] tests whether the initialization for
    double jump stringrep is accurate. *)
let powerup_stringrep_double_jump_test =
  random_powerup_test "double coins stringrep test"
    make_stringrep_double_jump_test

(** [make_stringrep_coin_test ((x, y))] tests that a powerup with position
    [(x, y)] and is correctly identified as a coin and the coins value. *)
let make_stringrep_coin_test ((x, y), value) =
  let pos = Point.of_pair (x, y) in
  let powerup = Powerup.init pos (string_of_int value) in
  Powerup.string_rep powerup = string_of_int value

(** [powerup_stringrep_coin_test] tests whether the initialization for a regular
    coin stringrep is accurate. *)
let powerup_stringrep_coin_test =
  random_coin_test "regular coin stringrep test" make_stringrep_coin_test

(* ===== END OF POWERUPS TESTS ===== *)

(* ===== DISPLAY TESTS ===== *)

(** [make_draw_level_string_test] makes the test to tests whether that specific
    element player or block is within the string printed for the game. *)
let make_draw_level_string_test level player size width height expected =
  let result = draw_level_string level player size width height in
  String.contains result expected

(** [dummy_level] represents the level for testing. *)
let dummy_level = Level.init "../data/test/empty.csv"

(** [dummy_player] represents a basic player for testing. *)
let dummy_player = Player.init (Point.init 0 0) 3

(** [draw_level_string_player_test] tests whether a player is contained within
    the string. *)
let draw_level_string_player_test =
  "Player representation test" >:: fun _ ->
  let result = draw_level_string dummy_level dummy_player 3 20 10 in
  assert_equal true (String.contains result 'P')~printer:string_of_bool

(** [draw_level_string_block_test] tests whether a block is accurately displayed
    onto the screen. *)
let draw_level_string_block_test =
  "Player representation test" >:: fun _ ->
  let block = Block.init (Point.init 2 2) "B" in
  let level_with_block = Level.add_block dummy_level block in
  let result = draw_level_string level_with_block dummy_player 3 20 10 in
  assert_equal true (String.contains result '#')~printer:string_of_bool

(** [draw_level_string_enemy_test] conducts 100 tests to test whether an enemy
    is accurately displayed onto the screen. *)
let draw_level_string_enemy_test =
  "Enemy representation test" >:: fun _ ->
  let enemy = Enemy.init (Point.init 2 2) in
  let level_with_block = Level.add_enemy dummy_level enemy in
  let result = draw_level_string level_with_block dummy_player 3 20 10 in
  assert_equal true (String.contains result 'G')~printer:string_of_bool

(** [draw_level_string_powerup_test] conducts 100 tests to test whether a
    powerup is accurately displayed onto the screen. *)
let draw_level_string_powerup_test =
  "Powerup representation test" >:: fun _ ->
  let powerup = Powerup.init (Point.init 2 2) "slow_enemies" in
  let dummy_player = Player.init (Point.init 0 0) 3 in
  let level_with_block = Level.add_powerup dummy_level powerup in
  let result = draw_level_string level_with_block dummy_player 1 10 10 in
  assert_equal true (String.contains result 'S')~printer:string_of_bool

(** [draw_level_string_camera_test] tests whether the camera is displayed
    correctly. *)
let draw_level_string_camera_test =
  "Camera representation test" >:: fun _ ->
  let level = Level.init "../data/test/empty.csv" in
  let cam_pos = Point.init 5 5 in
  let cursor_pos = Point.init (-1) (-1) in
  let result = level_editor_string level cam_pos cursor_pos 10 10 10 in
  assert_equal true (String.contains result '+')~printer:string_of_bool

(** [draw_level_string_boundary_test] tests whether the boundary is displayed
    correctly. *)
let draw_level_string_boundary_test =
  "Boundar representation test" >:: fun _ ->
  let level_with_boundary = Level.init "../data/test/boundary.csv" in
  let dummy_player = Player.init (Point.init 0 0) 5 in
  let result = draw_level_string level_with_boundary dummy_player 1 10 10 in
  assert_equal true (String.contains result '|')~printer:string_of_bool;
  assert_equal true (String.contains result '-')~printer:string_of_bool;
  assert_equal true (String.contains result '/')~printer:string_of_bool

(** [draw_level_string_cursor_test] tests whether the cursor is displayed
    correctly. *)
let draw_level_string_cursor_test =
  "Cursor representation test" >:: fun _ ->
  let level = Level.init "../data/test/empty.csv" in
  let cam_pos = Point.init 5 5 in
  let cursor_pos = Point.init 5 5 in
  let result = level_editor_string level cam_pos cursor_pos 10 10 10 in
  assert_equal true (String.contains result '.') ~printer:string_of_bool

let draw_level_string_all_tests =
  [
    draw_level_string_player_test;
    draw_level_string_block_test;
    draw_level_string_enemy_test;
    draw_level_string_powerup_test;
    draw_level_string_camera_test;
    draw_level_string_boundary_test;
    draw_level_string_cursor_test;
  ]

(* ===== END OF DISPLAY TESTS ===== *)

(** [list_tests] is all tests on the list generating functions of the Level
    module. *)
let list_tests =
  (* blocks & enemies list of [empty] are both [[]] *)
  get_test [] []
  (* block list of an object with a single block is that block, and enemy list
     of an object with a single enemy is that enemy. block_pos list of an object
     with a single block is the position of that block, and enemy_pos list of an
     object with a single enemy is the position of that enemy. *)
  @ get_test [ obj_a ] [ obj_a ]
  (* same tests as above but with objects with two blocks/enemies *)
  @ get_test [ obj_b; obj_a ] [ obj_a; obj_b ]
  (* [get_column t_rc 0] and [get_row t_rc 0] returns the points that are in
     column 0 and row 0 respectively. *)
  @ get_rc_test
      ( [ (0, 0); (0, 2); (0, 3); (0, 4); (0, 5); (0, 6) ],
        [ (0, 0); (2, 0); (3, 0); (4, 0); (5, 0); (6, 0) ] )
      (t_rc, 0)
    (* [get_column t_rc 1] and [get_row t_rc 1] returns an empty list since
       [t_rc] does not contain any points in either column 1 and row 1. *)
  @ get_rc_test ([], []) (t_rc, 1)
    (* [get_column t_rc 3] and [get_row t_rc 3] returns the points that are in
       column 3 and row 3 respectively. *)
  @ get_rc_test ([ (3, 0) ], [ (0, 3) ]) (t_rc, 3)
  @ [
      (* [is_collision t_rc point] is true if and only if [t_rc] contains a
         block or an enemy at [point]. *)
      is_collision_test true (t_rc, (0, 0));
      is_collision_test false (t_rc, (1, 0));
      is_collision_test false (t_rc, (0, 1));
      (* An empty Level object should be converted to [[[ "d"; "40"; "10" ]]] *)
      to_csv_test [ [ "d"; "50"; "10" ] ] (empty ());
      (* The csv generated by [to_csv (init "../data/test/test_all.csv")] is
         [Csv.load "../data/test/test_all.csv"]. *)
      to_csv_test
        (Csv.load "../data/test/test_all.csv")
        (init "../data/test/test_all.csv");
      (* The level object generated from [init (to_csv t_rc)] is [t_rc]. *)
      (Csv.save "../data/test/csv_test.csv" (to_csv t_rc);
       "csv_test" >:: fun _ ->
       assert_equal (init "../data/test/csv_test.csv") t_rc ~printer:to_string);
      (* [clear_pos t point] returns [t] if there is no blocks, enemies, or
         powerups at point [point]. *)
      clear_pos_test (empty ()) (empty (), (0, 0));
      (* [clear_pos t point] returns [t] without the block, enemy, or powerup at
         point [point]. *)
      clear_pos_test (empty ())
        (add_block (empty ()) (Block.init (Point.init 0 0) ""), (0, 0));
      clear_pos_test (empty ())
        (add_enemy (empty ()) (Enemy.init (Point.init 0 0)), (0, 0));
      clear_pos_test (empty ())
        (add_powerup (empty ()) (Powerup.init (Point.init 0 0) "0"), (0, 0));
      (* [enemy_at point t] returns the enemy at point [t]. *)
      enemy_at_test enemy_zero (add_enemy (empty ()) enemy_zero, (0, 0));
    ]

(** [level_gen_tests] is all tests for the level generator. *)
let level_gen_tests =
  let test_all = ref (empty ()) in
  List.iter
    (fun a -> test_all := add_block !test_all (Block.init (Point.of_pair a) ""))
    [ (3, 0); (0, 3) ];
  test_all :=
    add_enemy
      (add_enemy
         (add_enemy
            (add_enemy
               (add_enemy !test_all (Enemy.init_cannon (Point.init 2 0)))
               (Enemy.init (Point.init 6 0)))
            (Enemy.init_frog (Point.init 8 0)))
         (Enemy.init (Point.init 2 2)))
      (Enemy.init_bat (Point.init 3 2));
  List.iter
    (fun (x, y, species) ->
      test_all := add_powerup !test_all (Powerup.init (Point.init x y) species))
    [
      (1, 0, "Double_coins");
      (2, 1, "5");
      (6, 2, "Slow_enemies");
      (1, 3, "Double_jump");
    ];
  [
    level_gen_test (empty ()) "../data/test/empty.csv";
    level_gen_test !test_all "../data/test/test_all.csv";
  ]

(** [physics_tests] is all tests for the physics of the player. *)
let physics_tests =
  [ end_momentum_test ] @ stationary_tests @ max_jump_tests @ jump_lim_tests

(** [physics_qcheck_tests] is all qcheck tests for the physics of the player. *)
let physics_qcheck_tests =
  [ fall_tests; box_tests; fall_jump_tests; no_jump_tests ]

(** [coin_qcheck_tests] is all qcheck tests for the Coin module. *)
let coin_qcheck_tests =
  [
    coin_string_tests;
    coin_pos_tests;
    coin_value_tests;
    collect_tests;
    no_collect_tests;
    reset_coin_tests;
  ]

(** [input_tests] is all tests for the Input module. *)
let input_tests = single_input_tests @ double_input_tests

(** [input_qcheck_tests] is all qcheck tests for the Input module. *)
let input_qcheck_tests =
  [
    reset_num_tests;
    is_num_tests;
    not_switch_tests;
    max_num_tests;
    min_num_tests;
  ]

(** [settings_tests] is all tests for the Setting module. *)
let settings_tests =
  [ expect_num_test; expect_switch_test ]
  @ reset_switch_tests @ is_switch_tests @ not_num_tests

(** [enemy_tests] is all tests for the Enemy module. *)
let enemy_tests = enemy_to_string_tests @ enemy_string_rep_tests @ dir_tests

(** [qcheck_tests] is all the qcheck tests converted to OUnit tests. *)
let qcheck_tests =
  QCheck_runner.to_ounit2_test_list
    ([
       stomp_tests;
       invulnerability_tests;
       decrement_invulnerability_tests;
       decrement_lives_tests;
       set_lives_tests;
       reset_player_coins_tests;
       inc_coins_tests;
       player_coin_initialization_tests;
       powerup_initialization_slow_enemies_test;
       powerup_initialization_double_coins_test;
       powerup_initialization_double_jump_test;
       powerup_initialization_invalid_test;
       powerup_stringrep_slow_enemies_test;
       powerup_stringrep_double_coins_test;
       powerup_stringrep_double_jump_test;
       powerup_stringrep_coin_test;
       cannon_in_box_tests;
       odd_inputs_tests;
       even_inputs_tests;
     ]
    @ physics_qcheck_tests @ coin_qcheck_tests @ input_qcheck_tests)

(** [tests] is all tests in the test suite to be run. *)
let tests =
  "test suite"
  >::: list_tests @ level_gen_tests @ physics_tests @ input_tests @ qcheck_tests
       @ settings_tests @ enemy_tests @ draw_level_string_all_tests
       @ update_tests

(* Run tests *)
let _ = run_test_tt_main tests
