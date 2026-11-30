
open Graphics
open Maze

let height = ref 8
let width = ref 13
let window_size = ref 800
let debug = ref false
let seed = ref None

type algo = Adfs | Auf | Awilson
let algo = ref Auf
let set_algo s = match String.lowercase_ascii s with
  | "dfs"    -> algo := Adfs
  | "uf"     -> algo := Auf
  | "wilson" -> algo := Awilson
  | _ -> raise (Arg.Bad ("no algorithm " ^ s))

let () =
  let usage_msg = "test_maze [options]d>" in
  let speclist = [
    "-h", Arg.Set_int height, "<int>  set height";
    "-w", Arg.Set_int width , "<int>  set width";
    "-a", Arg.String set_algo, "<name>  set algorithm";
    "-g", Arg.Set_int window_size, "<int>  set window size (default 800)";
    "-s", Arg.Int (fun i -> seed := Some i), "<int>  set random seed";
    "-d", Arg.Set debug, "  debug mode";
    ] in
  let anon_fun s = raise (Arg.Bad ("don't know what to do with " ^ s)) in
  Arg.parse speclist anon_fun usage_msg

let height = !height and width = !width
let () = Format.printf "size %dx%d@." height width
let () = match !seed with
  | Some s -> Random.init s
  | None when !debug -> ()
  | None -> Random.self_init ();
            let s = Random.bits () in
            Format.printf "seed %d@." s;
            Random.init s

let gen = match !algo with
  | Adfs    -> gen_dfs
  | Auf     -> gen_uf
  | Awilson -> gen_wilson

let maze = gen ~height ~width ()
let () = let i,j = maze.start in Format.eprintf "start = %d,%d@." i j

let step = !window_size / max height width
let pen = max 1 (step / 5)
let delta = pen / 2
let xy (i,j) =
  step * j + delta, step * (height - 1 - i) + delta

let draw_tile p t =
  let x,y = xy p in
  if not t.w then (moveto x y; lineto x (y+step));
  if not t.n then (moveto x (y+step); lineto (x+step) (y+step));
  if not t.e then (moveto (x+step) (y+step); lineto (x+step) y);
  if not t.s then (moveto (x+step) y; lineto x y)

let () =
  open_graph (Printf.sprintf " %dx%d"
                (width * step + pen + delta) (height * step + pen + delta));
  set_line_width pen;
  set_color black;
  Grid.iter draw_tile maze.grid;
  set_color red;
  let x, y = xy maze.start in
  fill_circle (x + step/2) (y + step/2) (2 * pen);
  ignore (read_key ())
