
(** Perfect maze generation *)

open Grid
module UF = Uf.Int

type tile = { n: bool; w: bool; s: bool; e: bool }
  (** true means open *)

let closed = { n = false; w = false; s = false; e = false }

type maze = {
  grid: tile Grid.t;
  start: Grid.position;
}

let create ~height ~width =
  Grid.make height width closed

let connect g f p =
  let set_north p = set g p { (get g p) with n = true } in
  let set_south p = set g p { (get g p) with s = true } in
  let set_west  p = set g p { (get g p) with w = true } in
  let set_east  p = set g p { (get g p) with e = true } in
  if north f = p then (set_north f; set_south p) else
  if south f = p then (set_south f; set_north p) else
  if west  f = p then (set_west  f; set_east  p) else
  if east  f = p then (set_east  f; set_west  p) else assert false

let random_list l =
  List.nth l (Random.int (List.length l))
let shuffle_list l =
  let a = Array.of_list l in Array.shuffle ~rand:Random.int a; a

let run_dfs ~height ~width ~start g =
  let rec dfs ?from p = if get g p == closed then (
    (match from with None -> () | Some f -> connect g f p);
    let s = fold4 (fun q t s -> if t == closed then q::s else s)
              g p [] in
    shuffle_list s |> Array.iter @@ fun q -> dfs ~from:p q
    ) in
  dfs start

(* perfect maze using Union-Find
   ensures that `start` has a single neighbor *)
let run_uf ~height ~width ~start g =
  (* 1. build all possible connections *)
  let walls = ref [] in
  let walls_start = ref [] in
  let add p q =
    if p = start || q = start then
      walls_start := (p, q) :: !walls_start
    else
      walls := (p, q) :: !walls in
  for i = 0 to height - 1 do
    for j = 0 to width - 1 do
      let p = i, j in
      if j < width - 1 then add p (east p);
      if i < height - 1 then add p (south p)
    done
  done;
  walls := random_list !walls_start :: !walls;
  (* 2. consider them in a random order, and connect if not yet *)
  let n = height * width in
  let uf = UF.create n in
  let cell (i, j) = i * width + j in
  let connect (p, q) =
    let cp = cell p and cq = cell q in
    if not (UF.same_class uf cp cq) then (
      connect g p q; UF.union uf cp cq
    ) in
  shuffle_list !walls |> Array.iter connect

let print_position fmt (i,j) = Format.fprintf fmt "%d,%d" i j

(* Ref:
     David Bruce Wilson.
     Generating random spanning trees more quickly than the cover time.
     STOC 1996. *)

let run_wilson ~height ~width ~start g =
  let n = height * width in
  let cell (i,j) = i * width + j in
  let tree = Array.make n false in
  tree.(cell start) <- true;
  let next = Array.make n (0,0) in
  let rec walk p =
    if not tree.(cell p) then (
    let s = fold4 (fun q t s -> q :: s) g p [] in
    let q = random_list s in
    next.(cell p) <- q;
    walk q
  ) in
  let rec add p =
    tree.(cell p) <- true;
    let q = next.(cell p) in
    connect g p q;
    if not tree.(cell q) then add q
  in
  let all = fold (fun p _ acc -> p :: acc) g [] |> shuffle_list in
  let run p = if not tree.(cell p) then (walk p; add p) in
  Array.iter run all

let wrapper f ~height ~width ?(start=0,0) () =
  let grid = create ~height ~width in
  f ~height ~width ~start grid;
  { grid; start }

type generator = height:int -> width:int -> ?start:Grid.position -> unit -> maze

let gen_dfs    = wrapper run_dfs
let gen_uf     = wrapper run_uf
let gen_wilson = wrapper run_wilson

let check {grid=g} =
  let h = height g and w = width g in
  let error f = Format.kasprintf failwith ("@[" ^^ f ^^ "@]") in
  let bad_door s p = error "bad door %s at %a" s print_position p in
  let check_edges (i,j as p) t =
    if i = 0   && t.n then bad_door "north" p;
    if i = h-1 && t.s then bad_door "south" p;
    if j = 0   && t.w then bad_door "west"  p;
    if j = w-1 && t.e then bad_door "east"  p;
  in
  iter check_edges g;
  let n = h * w in
  let cell (i,j) = i * w + j in
  let uf = UF.create n in
  let connect p q =
    let cp = cell p and cq = cell q in
    if UF.same_class uf cp cq then
      error "cycle between %a and %a" print_position p print_position q;
    UF.union uf cp cq
  in
  let bad_door s p = error "inconsistent %s door at %a" s print_position p in
  let check_horiz p tp q tq =
    if tp.e <> tq.w then bad_door "east" p;
    if tp.e then connect p q
  in
  let check_vert p tp q tq =
    if tp.s <> tq.n then bad_door "south" p;
    if tp.s then connect p q
  in
  let check_doors (i,j as p) tp =
    if j < w-1 then (let q = east  p in check_horiz p tp q (get g q));
    if i < h-1 then (let q = south p in check_vert  p tp q (get g q))
  in
  iter check_doors g;
  if UF.num_classes uf <> 1 then error "more than one component"

