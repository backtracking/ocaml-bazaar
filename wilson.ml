
(** Animation of Wilson algorithm

     David Bruce Wilson.
     Generating random spanning trees more quickly than the cover time.
     STOC 1996.
*)

open Format
open Graphics
open Grid

let height = ref 8
let width = ref 13
let window_size = ref 800
let debug = ref false
let seed = ref None
let sleep = ref 0.01

let () =
  let usage_msg = "test_maze [options]d>" in
  let speclist = [
    "-h", Arg.Set_int height, "<int>  set height";
    "-w", Arg.Set_int width , "<int>  set width";
    "-g", Arg.Set_int window_size, "<int>  set window size (default 800)";
    "-s", Arg.Int (fun i -> seed := Some i), "<int>  set random seed";
    "-d", Arg.Set debug, "  debug mode";
    "-x", Arg.Set_float sleep, "<float>  set sleep";
    ] in
  let anon_fun s = raise (Arg.Bad ("don't know what to do with " ^ s)) in
  Arg.parse speclist anon_fun usage_msg

let height = !height and width = !width
let () = printf "size %dx%d@." height width
let () = Seed.set ?seed:!seed ()

let step = !window_size / max height width
let pen = max 1 (step / 5)
let xy (i,j) = step * j, step * (height - 1 - i)
let ctr (i,j) = step * j + step/2, step * (height - 1 - i) + step/2

let grid =
  Grid.make height width 0

let show ~color p =
  set_color color;
  let x,y = ctr p in fill_circle x y pen

let move p =
  show ~color:red   p;
  Unix.sleepf !sleep;
  show ~color:white p

let connect ~color p q =
  set_color color;
  let x1,y1 = ctr p in
  let x2,y2 = ctr q in
  moveto x1 y1; lineto x2 y2

let random_list l =
  List.nth l (Random.int (List.length l))
let shuffle_list l =
  let a = Array.of_list l in Array.shuffle ~rand:Random.int a; a

let next_color =
  let colors = [| black; red; green; blue; yellow; cyan; magenta |] in
  let next = ref 0 in
  fun () -> next := (!next + 1) mod 7; colors.(!next)

let wilson () =
  let n = height * width in
  let starti, startj as start = Random.int height, Random.int width in
  show ~color:red start;
  let cell (i,j) = i * width + j in
  let tree = Array.make n false in
  tree.(cell start) <- true;
  let next = Array.make n (0,0) in
  let rec walk len p =
    if tree.(cell p) then len else (
    let s = fold4 (fun q t s -> q :: s) grid p [] in
    let q = random_list s in
    move p;
    next.(cell p) <- q;
    walk (len+1) q
  ) in
  let rec add ~color p =
    tree.(cell p) <- true;
    let q = next.(cell p) in
    connect ~color p q;
    if not tree.(cell q) then add ~color q
  in
  let all = fold (fun p _ acc -> p :: acc) grid [] |> shuffle_list in
  let run p = if not tree.(cell p) then (
    let len = walk 1 p in
    printf "walk of length %d@." len;
    let color = next_color () in
    show ~color p;
    add ~color p
  ) in
  Array.iter run all

let gray = rgb 100 100 100

let () =
  let gwidth = width * step in
  let gheight = height * step in
  open_graph (Printf.sprintf " %dx%d" gwidth gheight);
  try while true do
    clear_graph ();
    set_line_width 1;
    set_color gray;
    for i = 0 to height do let _,y = xy (i,0) in moveto 0 y; lineto gwidth y done;
    for j = 0 to width  do let x,_ = xy (0,j) in moveto x 0; lineto x gheight done;
    set_line_width pen;
    wilson ();
    if read_key () = 'q' then raise Exit
  done with Exit -> close_graph ()
