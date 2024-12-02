open Display

let update_enemies lvl =
  let is_collision = Level.is_collision lvl in
  let level_width = Level.width lvl in
  let enemies = Level.get_enemies lvl in
  List.iter (fun enemy -> Enemy.update enemy level_width is_collision) enemies
