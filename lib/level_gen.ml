open Level

(** [level_gen path] generates a [Level.t] object as specified by the csv file
    in [path].

    CSV formatting rules:
    - First column of any row must be the corresponding row number (this allows
      the user to skip over any row without any blocks or enemies);
    - Entries of blocks and enemies must start with 'B' and 'E' respectively
      (any entry starting with any other char is ignored);
    - If <name> is the name of a block or an enemy, enter "B <name>" or "E
      <name>";
    - If no name is supplied, the name is "";
    - The name of any block or enemy must not contain ',', or leading or
      trailing whitespaces.

    Throws [Failure "int_of_string"] if the first column of any row is not an
    int. *)
let level_gen path =
  let acc = ref empty in
  List.iter
    (fun r ->
      let j = int_of_string (List.nth r 0) in
      List.iteri
        (fun i c ->
          if String.trim c = "" then ()
          else
            let tup : Point.t * name =
              ( { x = i; y = j },
                String.sub c 1 (String.length c - 1) |> String.trim )
            in
            if String.starts_with ~prefix:"B" c then acc := add_block !acc tup
            else if String.starts_with ~prefix:"E" c then
              acc := add_enemy !acc tup)
        (List.tl r))
    (Csv.load path);
  !acc
