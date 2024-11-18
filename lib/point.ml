type t = {
  x : int;
  y : int;
}

let of_pair = function
  | x, y -> ({ x; y } : t)
