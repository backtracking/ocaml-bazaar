
(** Perfect Maze Generation

    On a grid, using various algorithms.
    See https://en.wikipedia.org/wiki/Maze_generation_algorithm
*)

type tile = { n: bool; w: bool; s: bool; e: bool; }
  (** true means open *)

val closed: tile

type maze = {
  grid : tile Grid.t;
  start: Grid.position;
}

type generator = height:int -> width:int -> ?start:Grid.position -> unit -> maze

val gen_dfs   : generator
  (** Using DFS. Rather linear. *)

val gen_uf    : generator
  (** Using Union-Find. Lots of dead ends. *)

val gen_wilson: generator
  (** Wilson algorithm. Uniform distribution. *)

val check: maze -> unit
