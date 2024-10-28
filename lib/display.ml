open Level
open ANSITerminal

type position = {x: int; y:int}
type grid = {width: int; height: int; player_position: position}

let create_grid width height =
  {width = width; height = height; player_position = {x =1;y= 1}}

let draw_level storage = 
  erase Screen



  