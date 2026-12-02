
(* A tiny library to set the random seed in a reproducible way

  Either the seed is user given, or it is choosen randomly and
  then printed for further reuse.

  A typical use case is as follows:

```
let () =
  let seed = ref None in
  Arg.parse [
    "--seed", Arg.Int (fun i -> seed := Some i), "<int>  set random seed";
    ...
  ] ...;
  Seed.set ?seed:!seed ()
```
*)

let set ?(print=true) ?seed () =
  match seed with
  | Some s ->
      Random.init s;
      if print then Format.printf "given seed = %d@." s
  | None ->
      Random.self_init ();
      let s = Random.bits () in
      if print then Format.printf "picked seed = %d@." s;
      Random.init s
