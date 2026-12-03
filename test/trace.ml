(* Written by GitHub Copilot (AI assistant). *)

(* Golden-output test: prints a narrated trace of what the engine computes.
   dune compares the output with trace.expected; after an intended change,
   inspect the diff and accept it with `dune promote`. *)

let section title = Printf.printf "\n== %s ==\n" title
let note fmt = Printf.printf ("  " ^^ fmt ^^ "\n")

let traced name f x =
  Printf.printf "    [compute] %s\n" name;
  f x

let traced2 name f x y =
  Printf.printf "    [compute] %s\n" name;
  f x y

let () =
  section "laziness, caching and early cutoff";
  let module E = Cascade.Engine () in
  let source = E.create_var (module Int) 10 in
  let positive =
    E.create_map (module Bool) (traced "positive" (fun x -> x > 0)) source
  in
  let label =
    E.create_map
      (module String)
      (traced "label" (fun b -> if b then "positive" else "non-positive"))
      positive
  in
  note "evaluate label = %S" (E.evaluate label);
  note "evaluate label = %S   (cached)" (E.evaluate label);
  note "set source 20";
  E.set source 20;
  note "evaluate label = %S   (positive unchanged: label cut off)"
    (E.evaluate label);
  note "set source -5";
  E.set source (-5);
  note "evaluate label = %S" (E.evaluate label)

let () =
  section "diamond: each node computed once per change";
  let module E = Cascade.Engine () in
  let source = E.create_var (module Int) 3 in
  let left =
    E.create_map (module Int) (traced "left" (fun x -> x + 1)) source
  in
  let right =
    E.create_map (module Int) (traced "right" (fun x -> x * 2)) source
  in
  let bottom = E.create_map2 (module Int) (traced2 "bottom" ( + )) left right in
  note "evaluate bottom = %d" (E.evaluate bottom);
  note "set source 4";
  E.set source 4;
  note "evaluate bottom = %d" (E.evaluate bottom)

let () =
  section "bind: only the selected branch runs";
  let module E = Cascade.Engine () in
  let sensor = E.create_var (module Int) 20 in
  let use_celsius = E.create_var (module Bool) true in
  let celsius = E.create_map (module Int) (traced "celsius" Fun.id) sensor in
  let fahrenheit =
    E.create_map
      (module Int)
      (traced "fahrenheit" (fun c -> (c * 9 / 5) + 32))
      sensor
  in
  let shown =
    E.create_bind
      (module Int)
      use_celsius
      (fun c ->
        Printf.printf "    [bind] choose %s\n"
          (if c then "celsius" else "fahrenheit");
        if c then E.Any celsius else E.Any fahrenheit)
  in
  note "evaluate shown = %d" (E.evaluate shown);
  note "set sensor 30";
  E.set sensor 30;
  note "evaluate shown = %d" (E.evaluate shown);
  note "set use_celsius false";
  E.set use_celsius false;
  note "evaluate shown = %d" (E.evaluate shown)

let () =
  section "listeners on a heartbeat";
  let module E = Cascade.Engine () in
  let temp = E.create_var (module Int) 18 in
  let status =
    E.create_map
      (module String)
      (traced "status" (fun t -> if t > 25 then "hot" else "ok"))
      temp
  in
  let _remove =
    E.on_change status (fun s -> Printf.printf "    [notify] status = %s\n" s)
  in
  List.iter
    (fun t ->
      note "set temp %d; stabilize" t;
      E.set temp t;
      E.stabilize ())
    [ 18; 20; 27; 30; 22 ]
