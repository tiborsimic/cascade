(* Written by GitHub Copilot (AI assistant). *)

(* Assertion-based tests for Cascade. Dependency-free: a tiny harness below
   runs every test, reports failures, and exits non-zero if any failed. *)

(* ---------- harness ---------- *)

exception Check_failed of string

let fail fmt = Printf.ksprintf (fun msg -> raise (Check_failed msg)) fmt

let check_eq pp msg expected actual =
  if expected <> actual then
    fail "%s: expected %s, got %s" msg (pp expected) (pp actual)

let check_int = check_eq string_of_int
let check_string = check_eq (Printf.sprintf "%S")
let check_bool = check_eq string_of_bool

let check_ints =
  check_eq (fun l -> "[" ^ String.concat "; " (List.map string_of_int l) ^ "]")

let check_strings =
  check_eq (fun l ->
      "[" ^ String.concat "; " (List.map (Printf.sprintf "%S") l) ^ "]")

let check_raises msg f =
  match f () with
  | _ -> fail "%s: expected an exception" msg
  | exception Check_failed m -> raise (Check_failed m)
  | exception _ -> ()

let run suites =
  let failed = ref [] and total = ref 0 in
  List.iter
    (fun (suite, tests) ->
      Printf.printf "%s\n" suite;
      List.iter
        (fun (name, test) ->
          incr total;
          match test () with
          | () -> Printf.printf "  ok    %s\n%!" name
          | exception e ->
              let msg =
                match e with
                | Check_failed m -> m
                | e -> "unexpected exception " ^ Printexc.to_string e
              in
              Printf.printf "  FAIL  %s\n        %s\n%!" name msg;
              failed := (suite ^ " / " ^ name) :: !failed)
        tests)
    suites;
  match List.rev !failed with
  | [] -> Printf.printf "\nAll %d tests passed.\n" !total
  | fs ->
      Printf.printf "\n%d of %d tests failed:\n" (List.length fs) !total;
      List.iter (Printf.printf "  %s\n") fs;
      exit 1

(* A listener that records the values it receives, oldest first. *)
let recorder () =
  let seen = ref [] in
  ((fun () -> List.rev !seen), fun v -> seen := v :: !seen)

(* ---------- basics ---------- *)

let basics =
  [
    ( "var holds its value and set changes it",
      fun () ->
        let module E = Cascade.Engine () in
        let v = E.create_var (module Int) 1 in
        check_int "initial" 1 (E.evaluate v);
        E.set v 2;
        check_int "after set" 2 (E.evaluate v) );
    ( "const holds its value",
      fun () ->
        let module E = Cascade.Engine () in
        let k = E.create_const (module String) "fixed" in
        check_string "value" "fixed" (E.evaluate k) );
    ( "map and map2 compute",
      fun () ->
        let module E = Cascade.Engine () in
        let a = E.create_var (module Int) 3 in
        let b = E.create_var (module Int) 4 in
        let sq = E.create_map (module Int) (fun x -> x * x) a in
        let sum = E.create_map2 (module Int) ( + ) sq b in
        check_int "a^2 + b" 13 (E.evaluate sum) );
    ( "set computes nothing (laziness)",
      fun () ->
        let module E = Cascade.Engine () in
        let a = E.create_var (module Int) 1 in
        let calls = ref 0 in
        let d =
          E.create_map
            (module Int)
            (fun x ->
              incr calls;
              x + 1)
            a
        in
        check_int "nothing before evaluate" 0 !calls;
        check_int "value" 2 (E.evaluate d);
        E.set a 5;
        E.set a 6;
        check_int "nothing computed by set" 1 !calls;
        check_int "updated" 7 (E.evaluate d);
        check_int "recomputed once" 2 !calls );
    ( "re-evaluating is cached",
      fun () ->
        let module E = Cascade.Engine () in
        let a = E.create_var (module Int) 1 in
        let calls = ref 0 in
        let d =
          E.create_map
            (module Int)
            (fun x ->
              incr calls;
              x + 1)
            a
        in
        ignore (E.evaluate d);
        ignore (E.evaluate d);
        ignore (E.evaluate d);
        check_int "computed once" 1 !calls );
    ( "setting an equal value is a no-op",
      fun () ->
        let module E = Cascade.Engine () in
        let a = E.create_var (module Int) 10 in
        let calls = ref 0 in
        let d =
          E.create_map
            (module Int)
            (fun x ->
              incr calls;
              x * 2)
            a
        in
        ignore (E.evaluate d);
        E.set a 10;
        check_int "value" 20 (E.evaluate d);
        check_int "not recomputed" 1 !calls );
    ( "several updates before evaluation recompute once",
      fun () ->
        let module E = Cascade.Engine () in
        let a = E.create_var (module Int) 10 in
        let b = E.create_var (module Int) 20 in
        let sum_calls = ref 0 and res_calls = ref 0 in
        let sum =
          E.create_map2
            (module Int)
            (fun x y ->
              incr sum_calls;
              x + y)
            a b
        in
        let result =
          E.create_map
            (module Int)
            (fun x ->
              incr res_calls;
              x * 2)
            sum
        in
        check_int "initial" 60 (E.evaluate result);
        E.set a 15;
        E.set b 25;
        check_int "updated" 80 (E.evaluate result);
        check_ints "calls" [ 2; 2 ] [ !sum_calls; !res_calls ] );
  ]

(* ---------- early cutoff ---------- *)

let label_graph () =
  let module E = Cascade.Engine () in
  let source = E.create_var (module Int) 10 in
  let pos_calls = ref 0 and label_calls = ref 0 in
  let positive =
    E.create_map
      (module Bool)
      (fun x ->
        incr pos_calls;
        x > 0)
      source
  in
  let label =
    E.create_map
      (module String)
      (fun b ->
        incr label_calls;
        if b then "positive" else "non-positive")
      positive
  in
  ( (fun v -> E.set source v),
    (fun () -> E.evaluate label),
    fun () -> (!pos_calls, !label_calls) )

let early_cutoff =
  [
    ( "unchanged derived value stops propagation",
      fun () ->
        let set, label, calls = label_graph () in
        check_string "initial" "positive" (label ());
        set 20;
        check_string "still positive" "positive" (label ());
        let p, l = calls () in
        check_int "positive recomputed" 2 p;
        check_int "label not recomputed" 1 l );
    ( "changed derived value propagates",
      fun () ->
        let set, label, calls = label_graph () in
        ignore (label ());
        set (-5);
        check_string "flipped" "non-positive" (label ());
        let p, l = calls () in
        check_int "positive recomputed" 2 p;
        check_int "label recomputed" 2 l );
    ( "diamond: one branch unchanged, bottom recomputes once",
      fun () ->
        let module E = Cascade.Engine () in
        let source = E.create_var (module Int) 10 in
        let l = ref 0 and r = ref 0 and btm = ref 0 in
        let left =
          E.create_map
            (module Bool)
            (fun x ->
              incr l;
              x > 0)
            source
        in
        let right =
          E.create_map
            (module Int)
            (fun x ->
              incr r;
              x * 2)
            source
        in
        let bottom =
          E.create_map2
            (module Int)
            (fun lv rv ->
              incr btm;
              (if lv then 1 else 0) + rv)
            left right
        in
        check_int "initial" 21 (E.evaluate bottom);
        E.set source 20;
        check_int "updated" 41 (E.evaluate bottom);
        check_ints "calls" [ 2; 2; 2 ] [ !l; !r; !btm ] );
    ( "diamond: both branches unchanged, bottom not recomputed",
      fun () ->
        let module E = Cascade.Engine () in
        let source = E.create_var (module Int) 10 in
        let btm = ref 0 in
        let left = E.create_map (module Bool) (fun x -> x > 0) source in
        let right = E.create_map (module Bool) (fun x -> x < 100) source in
        let bottom =
          E.create_map2
            (module Int)
            (fun lv rv ->
              incr btm;
              Bool.to_int lv + Bool.to_int rv)
            left right
        in
        check_int "initial" 2 (E.evaluate bottom);
        E.set source 20;
        check_int "unchanged" 2 (E.evaluate bottom);
        check_int "bottom computed once" 1 !btm );
    ( "set and set back before evaluating",
      fun () ->
        let module E = Cascade.Engine () in
        let source = E.create_var (module Int) 10 in
        let d_calls = ref 0 and down_calls = ref 0 in
        let doubled =
          E.create_map
            (module Int)
            (fun x ->
              incr d_calls;
              x * 2)
            source
        in
        let downstream =
          E.create_map
            (module Int)
            (fun x ->
              incr down_calls;
              x + 1)
            doubled
        in
        check_int "initial" 21 (E.evaluate downstream);
        E.set source 20;
        E.set source 10;
        check_int "unchanged" 21 (E.evaluate downstream);
        check_int "doubled recomputed (source was touched)" 2 !d_calls;
        check_int "downstream cut off" 1 !down_calls );
  ]

(* ---------- graph shapes ---------- *)

let shapes =
  [
    ( "linear graph recomputes only what changed",
      fun () ->
        let module E = Cascade.Engine () in
        let a = E.create_var (module Int) 10 in
        let b = E.create_var (module Int) 20 in
        let c = E.create_var (module Int) 5 in
        let s = ref 0 and d = ref 0 and r = ref 0 in
        let sum =
          E.create_map2
            (module Int)
            (fun x y ->
              incr s;
              x + y)
            a b
        in
        let doubled =
          E.create_map
            (module Int)
            (fun x ->
              incr d;
              x * 2)
            sum
        in
        let result =
          E.create_map2
            (module Int)
            (fun x y ->
              incr r;
              x * y)
            doubled c
        in
        check_int "initial" 300 (E.evaluate result);
        E.set a 15;
        check_int "after a" 350 (E.evaluate result);
        check_ints "whole chain" [ 2; 2; 2 ] [ !s; !d; !r ];
        E.set c 8;
        check_int "after c" 560 (E.evaluate result);
        check_ints "only result" [ 2; 2; 3 ] [ !s; !d; !r ] );
    ( "evaluating an intermediate node first, then the root",
      fun () ->
        let module E = Cascade.Engine () in
        let source = E.create_var (module Int) 10 in
        let m = ref 0 and r = ref 0 in
        let mid =
          E.create_map
            (module Int)
            (fun x ->
              incr m;
              x + 1)
            source
        in
        let root =
          E.create_map
            (module Int)
            (fun x ->
              incr r;
              x * 2)
            mid
        in
        ignore (E.evaluate root);
        E.set source 20;
        check_int "mid" 21 (E.evaluate mid);
        check_int "root sees the change" 42 (E.evaluate root);
        check_ints "each recomputed once" [ 2; 2 ] [ !m; !r ] );
    ( "two roots share a subgraph",
      fun () ->
        let module E = Cascade.Engine () in
        let source = E.create_var (module Int) 3 in
        let sq_calls = ref 0 in
        let sq =
          E.create_map
            (module Int)
            (fun x ->
              incr sq_calls;
              x * x)
            source
        in
        let plus1 = E.create_map (module Int) succ sq in
        let neg = E.create_map (module Int) Int.neg sq in
        check_ints "values" [ 10; -9 ] [ E.evaluate plus1; E.evaluate neg ];
        E.set source 4;
        check_ints "updated" [ -16; 17 ] [ E.evaluate neg; E.evaluate plus1 ];
        check_int "square computed once per change" 2 !sq_calls );
    ( "map2 with the same node twice",
      fun () ->
        let module E = Cascade.Engine () in
        let x = E.create_var (module Int) 4 in
        let calls = ref 0 in
        let sq =
          E.create_map2
            (module Int)
            (fun a b ->
              incr calls;
              a * b)
            x x
        in
        check_int "initial" 16 (E.evaluate sq);
        E.set x 5;
        check_int "updated" 25 (E.evaluate sq);
        check_int "once per change" 2 !calls );
    ( "deep shared tower is linear, not exponential",
      fun () ->
        let module E = Cascade.Engine () in
        let source = E.create_var (module Int) 1 in
        let calls = ref 0 in
        let rec tower n node =
          if n = 0 then node
          else
            tower (n - 1)
              (E.create_map2
                 (module Int)
                 (fun x y ->
                   incr calls;
                   x + y)
                 node node)
        in
        let top = tower 30 (E.create_map (module Int) Fun.id source) in
        check_int "2^30" (1 lsl 30) (E.evaluate top);
        check_int "30 calls" 30 !calls;
        E.set source 2;
        check_int "2^31" (1 lsl 31) (E.evaluate top);
        check_int "60 calls" 60 !calls;
        ignore (E.evaluate top);
        check_int "cached re-eval is free" 60 !calls );
  ]

(* ---------- const ---------- *)

let const =
  [
    ( "const as an input",
      fun () ->
        let module E = Cascade.Engine () in
        let x = E.create_var (module Int) 1 in
        E.set x 2;
        E.set x 3;
        let k = E.create_const (module Int) 10 in
        let calls = ref 0 in
        let s =
          E.create_map2
            (module Int)
            (fun a b ->
              incr calls;
              a + b)
            x k
        in
        check_int "initial" 13 (E.evaluate s);
        E.set x 4;
        check_int "updated" 14 (E.evaluate s);
        ignore (E.evaluate s);
        check_int "computed once per change" 2 !calls );
    ( "a node built only from consts is never recomputed",
      fun () ->
        let module E = Cascade.Engine () in
        let k1 = E.create_const (module Int) 2 in
        let k2 = E.create_const (module Int) 3 in
        let unrelated = E.create_var (module Int) 0 in
        let calls = ref 0 in
        let product =
          E.create_map2
            (module Int)
            (fun a b ->
              incr calls;
              a * b)
            k1 k2
        in
        check_int "initial" 6 (E.evaluate product);
        E.set unrelated 1;
        E.set unrelated 2;
        check_int "still" 6 (E.evaluate product);
        check_int "computed once" 1 !calls );
  ]

(* ---------- map_list ---------- *)

let map_list =
  [
    ( "sum over vars",
      fun () ->
        let module E = Cascade.Engine () in
        let a = E.create_var (module Int) 10 in
        let b = E.create_var (module Int) 20 in
        let c = E.create_var (module Int) 30 in
        let calls = ref 0 in
        let total =
          E.create_map_list
            (module Int)
            (fun vs ->
              incr calls;
              List.fold_left ( + ) 0 vs)
            [ E.Any a; E.Any b; E.Any c ]
        in
        check_int "initial" 60 (E.evaluate total);
        E.set b 25;
        check_int "updated" 65 (E.evaluate total);
        ignore (E.evaluate total);
        check_int "recomputed once" 2 !calls );
    ( "mixing var, const and derived inputs",
      fun () ->
        let module E = Cascade.Engine () in
        let k = E.create_const (module Int) 100 in
        let a = E.create_var (module Int) 1 in
        let a10 = E.create_map (module Int) (fun x -> x * 10) a in
        let total =
          E.create_map_list
            (module Int)
            (List.fold_left ( + ) 0)
            [ E.Any k; E.Any a; E.Any a10 ]
        in
        check_int "initial" 111 (E.evaluate total);
        E.set a 2;
        check_int "updated" 122 (E.evaluate total) );
    ( "empty list",
      fun () ->
        let module E = Cascade.Engine () in
        let total = E.create_map_list (module Int) List.length [] in
        check_int "length 0" 0 (E.evaluate total) );
  ]

(* ---------- map_n ---------- *)

let map_n =
  [
    ( "heterogeneous inputs: string, int, bool",
      fun () ->
        let module E = Cascade.Engine () in
        let name = E.create_var (module String) "x" in
        let count = E.create_var (module Int) 3 in
        let loud = E.create_var (module Bool) true in
        let calls = ref 0 in
        let msg =
          E.create_map_n
            (module String)
            (fun E.[ s; n; l ] ->
              incr calls;
              let r = String.concat "" (List.init n (fun _ -> s)) in
              if l then String.uppercase_ascii r else r)
            E.[ name; count; loud ]
        in
        check_string "initial" "XXX" (E.evaluate msg);
        E.set count 2;
        check_string "count" "XX" (E.evaluate msg);
        E.set name "ab";
        check_string "name" "ABAB" (E.evaluate msg);
        E.set loud false;
        check_string "loud" "abab" (E.evaluate msg);
        ignore (E.evaluate msg);
        check_int "once per change" 4 !calls );
    ( "early cutoff on one input",
      fun () ->
        let module E = Cascade.Engine () in
        let src = E.create_var (module Int) 10 in
        let other = E.create_var (module String) "!" in
        let positive = E.create_map (module Bool) (fun x -> x > 0) src in
        let calls = ref 0 in
        let out =
          E.create_map_n
            (module String)
            (fun E.[ p; suffix ] ->
              incr calls;
              (if p then "pos" else "neg") ^ suffix)
            E.[ positive; other ]
        in
        check_string "initial" "pos!" (E.evaluate out);
        E.set src 20;
        check_string "still" "pos!" (E.evaluate out);
        check_int "not recomputed" 1 !calls;
        E.set other "?";
        check_string "updated" "pos?" (E.evaluate out);
        check_int "recomputed" 2 !calls );
    ( "input from a derived node (evaluation order)",
      fun () ->
        let module E = Cascade.Engine () in
        let a = E.create_var (module Int) 2 in
        let k = E.create_const (module String) "n=" in
        let a_sq = E.create_map (module Int) (fun x -> x * x) a in
        let out =
          E.create_map_n
            (module String)
            (fun E.[ prefix; sq ] -> prefix ^ string_of_int sq)
            E.[ k; a_sq ]
        in
        check_string "initial" "n=4" (E.evaluate out);
        E.set a 3;
        check_string "updated" "n=9" (E.evaluate out) );
    ( "no inputs: computed once",
      fun () ->
        let module E = Cascade.Engine () in
        let unrelated = E.create_var (module Int) 0 in
        let calls = ref 0 in
        let answer =
          E.create_map_n
            (module Int)
            (fun E.[] ->
              incr calls;
              42)
            E.[]
        in
        check_int "value" 42 (E.evaluate answer);
        E.set unrelated 1;
        check_int "still" 42 (E.evaluate answer);
        check_int "computed once" 1 !calls );
  ]

(* ---------- bind ---------- *)

let bind =
  [
    ( "only the selected branch is computed",
      fun () ->
        let module E = Cascade.Engine () in
        let sensor = E.create_var (module Int) 10 in
        let use_celsius = E.create_var (module Bool) true in
        let c_calls = ref 0 and f_calls = ref 0 in
        let celsius =
          E.create_map
            (module Int)
            (fun c ->
              incr c_calls;
              c)
            sensor
        in
        let fahrenheit =
          E.create_map
            (module Int)
            (fun c ->
              incr f_calls;
              (c * 9 / 5) + 32)
            sensor
        in
        let shown =
          E.create_bind
            (module Int)
            use_celsius
            (fun c -> if c then E.Any celsius else E.Any fahrenheit)
        in
        check_int "celsius" 10 (E.evaluate shown);
        E.set sensor 20;
        check_int "celsius updated" 20 (E.evaluate shown);
        check_int "fahrenheit never computed" 0 !f_calls;
        E.set use_celsius false;
        check_int "fahrenheit" 68 (E.evaluate shown);
        E.set sensor 30;
        check_int "fahrenheit updated" 86 (E.evaluate shown);
        check_int "celsius untouched after the switch" 2 !c_calls );
    ( "f runs only when the lhs changes",
      fun () ->
        let module E = Cascade.Engine () in
        let pick = E.create_var (module Bool) true in
        let a = E.create_var (module Int) 1 in
        let b = E.create_var (module Int) 2 in
        let runs = ref 0 in
        let chosen =
          E.create_bind
            (module Int)
            pick
            (fun p ->
              incr runs;
              if p then E.Any a else E.Any b)
        in
        ignore (E.evaluate chosen);
        E.set a 5;
        check_int "rhs change" 5 (E.evaluate chosen);
        check_int "f not re-run" 1 !runs;
        E.set pick false;
        check_int "lhs change" 2 (E.evaluate chosen);
        check_int "f re-run" 2 !runs );
    ( "switching to a branch that changed long ago",
      fun () ->
        let module E = Cascade.Engine () in
        let old_branch = E.create_var (module Int) 7 in
        let pick = E.create_var (module Bool) true in
        let fresh = E.create_var (module Int) 1 in
        let chosen =
          E.create_bind
            (module Int)
            pick
            (fun p -> if p then E.Any fresh else E.Any old_branch)
        in
        ignore (E.evaluate chosen);
        E.set fresh 2;
        E.set fresh 3;
        check_int "fresh" 3 (E.evaluate chosen);
        E.set pick false;
        check_int "old branch, not stale" 7 (E.evaluate chosen) );
    ( "early cutoff across a switch",
      fun () ->
        let module E = Cascade.Engine () in
        let pick = E.create_var (module Bool) true in
        let a = E.create_var (module Int) 42 in
        let b = E.create_const (module Int) 42 in
        let chosen =
          E.create_bind
            (module Int)
            pick
            (fun p -> if p then E.Any a else E.Any b)
        in
        let calls = ref 0 in
        let down =
          E.create_map
            (module Int)
            (fun x ->
              incr calls;
              x + 1)
            chosen
        in
        ignore (E.evaluate down);
        E.set pick false;
        check_int "same value" 43 (E.evaluate down);
        check_int "downstream not recomputed" 1 !calls );
    ( "derived lhs with early cutoff does not re-run f",
      fun () ->
        let module E = Cascade.Engine () in
        let n = E.create_var (module Int) 10 in
        let positive = E.create_map (module Bool) (fun x -> x > 0) n in
        let yes = E.create_const (module String) "yes" in
        let no = E.create_const (module String) "no" in
        let runs = ref 0 in
        let label =
          E.create_bind
            (module String)
            positive
            (fun p ->
              incr runs;
              if p then E.Any yes else E.Any no)
        in
        ignore (E.evaluate label);
        E.set n 20;
        check_string "still yes" "yes" (E.evaluate label);
        check_int "f not re-run" 1 !runs;
        E.set n (-1);
        check_string "no" "no" (E.evaluate label);
        check_int "f re-run" 2 !runs );
    ( "f creating fresh nodes",
      fun () ->
        let module E = Cascade.Engine () in
        let k = E.create_var (module Int) 3 in
        let x = E.create_var (module Int) 10 in
        let scaled =
          E.create_bind
            (module Int)
            k
            (fun factor ->
              E.Any (E.create_map (module Int) (fun v -> v * factor) x))
        in
        check_int "10 * 3" 30 (E.evaluate scaled);
        E.set x 11;
        check_int "same inner node" 33 (E.evaluate scaled);
        E.set k 4;
        check_int "new inner node" 44 (E.evaluate scaled) );
    ( "nested binds",
      fun () ->
        let module E = Cascade.Engine () in
        let outer = E.create_var (module Bool) true in
        let inner = E.create_var (module Bool) true in
        let a = E.create_const (module String) "a" in
        let b = E.create_const (module String) "b" in
        let c = E.create_const (module String) "c" in
        let inner_choice =
          E.create_bind
            (module String)
            inner
            (fun i -> if i then E.Any a else E.Any b)
        in
        let result =
          E.create_bind
            (module String)
            outer
            (fun o -> if o then E.Any inner_choice else E.Any c)
        in
        (* Steps are bound with let: list elements are evaluated in an
           unspecified order (right to left in practice). *)
        let r1 = E.evaluate result in
        E.set inner false;
        let r2 = E.evaluate result in
        E.set outer false;
        let r3 = E.evaluate result in
        E.set inner true;
        let r4 = E.evaluate result in
        E.set outer true;
        let r5 = E.evaluate result in
        check_strings "sequence"
          [ "a"; "b"; "c"; "c"; "a" ]
          [ r1; r2; r3; r4; r5 ] );
  ]

(* ---------- exceptions ---------- *)

let exceptions =
  [
    ( "a raising function leaves the node retryable",
      fun () ->
        let module E = Cascade.Engine () in
        let source = E.create_var (module Int) 1 in
        let fail = ref true and calls = ref 0 in
        let fragile =
          E.create_map
            (module Int)
            (fun x ->
              incr calls;
              if !fail then failwith "boom" else x * 10)
            source
        in
        check_raises "first evaluate" (fun () -> E.evaluate fragile);
        fail := false;
        check_int "retry" 10 (E.evaluate fragile);
        check_int "computed twice" 2 !calls );
    ( "a raising bind function leaves the node retryable",
      fun () ->
        let module E = Cascade.Engine () in
        let n = E.create_var (module Int) 0 in
        let one = E.create_const (module Int) 1 in
        let runs = ref 0 in
        let guarded =
          E.create_bind
            (module Int)
            n
            (fun v ->
              incr runs;
              if v = 0 then failwith "zero" else E.Any one)
        in
        check_raises "first evaluate" (fun () -> E.evaluate guarded);
        E.set n 5;
        check_int "retry" 1 (E.evaluate guarded);
        check_int "f ran twice" 2 !runs );
  ]

(* ---------- listeners ---------- *)

let listeners =
  [
    ( "first stabilize reports initial values",
      fun () ->
        let module E = Cascade.Engine () in
        let v = E.create_var (module Int) 1 in
        let k = E.create_const (module String) "k" in
        let d = E.create_map (module Int) (fun x -> x * 10) v in
        let v_seen, v_rec = recorder () in
        let k_seen, k_rec = recorder () in
        let d_seen, d_rec = recorder () in
        let _remove = E.on_change v v_rec in
        let _remove = E.on_change k k_rec in
        let _remove = E.on_change d d_rec in
        check_ints "nothing before stabilize" [] (v_seen ());
        E.stabilize ();
        check_ints "var" [ 1 ] (v_seen ());
        check_strings "const" [ "k" ] (k_seen ());
        check_ints "derived" [ 10 ] (d_seen ()) );
    ( "only real changes are reported",
      fun () ->
        let module E = Cascade.Engine () in
        let v = E.create_var (module Int) 1 in
        let seen, record = recorder () in
        let _remove = E.on_change v record in
        E.stabilize ();
        E.stabilize ();
        check_ints "no change" [ 1 ] (seen ());
        E.set v 2;
        E.stabilize ();
        check_ints "change" [ 1; 2 ] (seen ());
        E.set v 3;
        E.set v 2;
        E.stabilize ();
        check_ints "set and set back" [ 1; 2 ] (seen ());
        E.set v 4;
        E.set v 5;
        E.stabilize ();
        check_ints "only the latest" [ 1; 2; 5 ] (seen ()) );
    ( "early cutoff suppresses notifications",
      fun () ->
        let module E = Cascade.Engine () in
        let n = E.create_var (module Int) 10 in
        let positive = E.create_map (module Bool) (fun x -> x > 0) n in
        let seen, record = recorder () in
        let _remove = E.on_change positive record in
        E.stabilize ();
        E.set n 20;
        E.stabilize ();
        check_eq
          (fun l -> String.concat ";" (List.map string_of_bool l))
          "not reported" [ true ] (seen ());
        E.set n (-1);
        E.stabilize ();
        check_eq
          (fun l -> String.concat ";" (List.map string_of_bool l))
          "reported" [ true; false ] (seen ()) );
    ( "stabilize with no changes recomputes nothing",
      fun () ->
        let module E = Cascade.Engine () in
        let n = E.create_var (module Int) 1 in
        let calls = ref 0 in
        let d =
          E.create_map
            (module Int)
            (fun x ->
              incr calls;
              x + 1)
            n
        in
        let _remove = E.on_change d ignore in
        E.stabilize ();
        E.stabilize ();
        E.stabilize ();
        check_int "computed once" 1 !calls );
    ( "observed intermediate node notified by evaluating the root",
      fun () ->
        let module E = Cascade.Engine () in
        let n = E.create_var (module Int) 1 in
        let mid = E.create_map (module Int) succ n in
        let root = E.create_map (module Int) (fun x -> x * 2) mid in
        let seen, record = recorder () in
        let _remove = E.on_change mid record in
        check_int "root" 4 (E.evaluate root);
        check_ints "mid reported" [ 2 ] (seen ()) );
    ( "registration order",
      fun () ->
        let module E = Cascade.Engine () in
        let a = E.create_var (module Int) 1 in
        let b = E.create_var (module Int) 2 in
        let seen, record = recorder () in
        let _remove = E.on_change a (fun _ -> record "a1") in
        let _remove = E.on_change b (fun _ -> record "b1") in
        let _remove = E.on_change a (fun _ -> record "a2") in
        E.stabilize ();
        check_strings "order" [ "a1"; "a2"; "b1" ] (seen ()) );
    ( "a raising listener does not stop the others (logs to stderr)",
      fun () ->
        let module E = Cascade.Engine () in
        let a = E.create_var (module Int) 1 in
        let b = E.create_var (module Int) 2 in
        let a_seen, a_rec = recorder () in
        let b_seen, b_rec = recorder () in
        let _remove = E.on_change a (fun _ -> failwith "expected test error") in
        let _remove = E.on_change a a_rec in
        let _remove = E.on_change b b_rec in
        E.stabilize ();
        check_ints "same node" [ 1 ] (a_seen ());
        check_ints "other node" [ 2 ] (b_seen ()) );
    ( "unsubscribe",
      fun () ->
        let module E = Cascade.Engine () in
        let n = E.create_var (module Int) 1 in
        let calls = ref 0 in
        let d =
          E.create_map
            (module Int)
            (fun x ->
              incr calls;
              x * 10)
            n
        in
        let seen1, rec1 = recorder () in
        let seen2, rec2 = recorder () in
        let remove1 = E.on_change d rec1 in
        let remove2 = E.on_change d rec2 in
        E.stabilize ();
        remove1 ();
        E.set n 2;
        E.stabilize ();
        check_ints "removed listener silent" [ 10 ] (seen1 ());
        check_ints "remaining listener fires" [ 10; 20 ] (seen2 ());
        remove1 ();
        remove2 ();
        E.set n 3;
        E.stabilize ();
        check_int "unobserved node not recomputed" 2 !calls );
    ( "set inside a listener is rejected",
      fun () ->
        let module E = Cascade.Engine () in
        let n = E.create_var (module Int) 1 in
        let rejected = ref false in
        let _remove =
          E.on_change n (fun v ->
              match E.set n (v + 1) with
              | () -> ()
              | exception Invalid_argument _ -> rejected := true)
        in
        E.stabilize ();
        check_bool "rejected" true !rejected;
        E.set n 5;
        check_int "set works afterwards" 5 (E.evaluate n) );
    ( "stabilize flag cleared after an exception",
      fun () ->
        let module E = Cascade.Engine () in
        let n = E.create_var (module Int) 0 in
        let fragile =
          E.create_map
            (module Int)
            (fun x -> if x = 0 then failwith "boom" else x)
            n
        in
        let _remove = E.on_change fragile ignore in
        check_raises "stabilize" E.stabilize;
        E.set n 1;
        check_int "set allowed" 1 (E.evaluate fragile) );
    ( "bind switching to an equal value is not reported",
      fun () ->
        let module E = Cascade.Engine () in
        let pick = E.create_var (module Bool) true in
        let a = E.create_var (module Int) 42 in
        let b = E.create_const (module Int) 42 in
        let c = E.create_const (module Int) 7 in
        let target = E.create_var (module Bool) true in
        let inner =
          E.create_bind
            (module Int)
            target
            (fun t -> if t then E.Any b else E.Any c)
        in
        let chosen =
          E.create_bind
            (module Int)
            pick
            (fun p -> if p then E.Any a else E.Any inner)
        in
        let seen, record = recorder () in
        let _remove = E.on_change chosen record in
        E.stabilize ();
        E.set pick false;
        E.stabilize ();
        check_ints "42 -> 42" [ 42 ] (seen ());
        E.set target false;
        E.stabilize ();
        check_ints "42 -> 7" [ 42; 7 ] (seen ()) );
  ]

let () =
  run
    [
      ("basics", basics);
      ("early cutoff", early_cutoff);
      ("graph shapes", shapes);
      ("const", const);
      ("map_list", map_list);
      ("map_n", map_n);
      ("bind", bind);
      ("exceptions", exceptions);
      ("listeners", listeners);
    ]
