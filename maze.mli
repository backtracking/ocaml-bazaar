
(** Perfect Maze Generation *)

type tile = { n: bool; w: bool; s: bool; e: bool; }
  (** true means open *)

val closed: tile

type maze = {
  grid : tile Grid.t;
  start: Grid.position;
}

module S: Set.S with type elt = Grid.position

type generator = height:int -> width:int -> ?start:Grid.position -> unit -> maze

val gen_dfs   : generator
val gen_uf    : generator
val gen_wilson: generator
