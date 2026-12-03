(* Written by GitHub Copilot (AI assistant). *)

(* Demo: a budget spreadsheet.

   Income and expenses are input cells; totals, net income and the savings
   rate are formulas. A "show month" cell picks which month's net the
   summary displays (a bind). Every formula is observed by a "screen" that
   repaints a cell only when its value actually changes.

   Watch the counters: an edit recomputes only the formulas that depend on
   it, and an edit that does not change a total (moving money between two
   expense rows) stops right there. *)

module E = Cascade.Engine ()

let months = [| "Jan"; "Feb"; "Mar" |]

(* Instrumentation: how many formulas ran, how many cells were repainted. *)
let recomputed = ref 0
let repainted = ref 0

let formula f x =
  incr recomputed;
  f x

let sum = formula (List.fold_left ( +. ) 0.)

(* ---------- the sheet ---------- *)

let row values = Array.map (E.create_var (module Float)) values
let income = row [| 3000.; 3000.; 3200. |]
let rent = row [| 1200.; 1200.; 1200. |]
let food = row [| 400.; 450.; 420. |]
let fun_ = row [| 200.; 150.; 300. |]

let expenses =
  Array.init 3 (fun m ->
      E.create_map_list
        (module Float)
        sum
        [ E.Any rent.(m); E.Any food.(m); E.Any fun_.(m) ])

let net =
  Array.init 3 (fun m ->
      E.create_map2
        (module Float)
        (fun i e -> formula (fun () -> i -. e) ())
        income.(m) expenses.(m))

let total_of cells =
  E.create_map_list
    (module Float)
    sum
    (Array.to_list (Array.map (fun c -> E.Any c) cells))

let total_income = total_of income
let total_net = total_of net

let savings_rate =
  E.create_map2
    (module Float)
    (fun n i -> formula (fun () -> 100. *. n /. i) ())
    total_net total_income

let shown_month = E.create_var (module String) "Feb"

let shown_net =
  E.create_bind
    (module Float)
    shown_month
    (fun name ->
      incr recomputed;
      let rec index m = if months.(m) = name then m else index (m + 1) in
      E.Any net.(index 0))

(* ---------- the screen ---------- *)

let watch label to_string node =
  let _unsubscribe : Cascade.unsubscribe =
    E.on_change node (fun v ->
        incr repainted;
        Printf.printf "    repaint %-18s %s\n" label (to_string v))
  in
  ()

let money = Printf.sprintf "%9.2f"

let () =
  Array.iteri
    (fun m _ ->
      watch ("expenses " ^ months.(m)) money expenses.(m);
      watch ("net " ^ months.(m)) money net.(m))
    months;
  watch "total income" money total_income;
  watch "total net" money total_net;
  watch "savings rate" (Printf.sprintf "%8.1f%%") savings_rate;
  watch "summary: net" money shown_net

let print_sheet () =
  let v = E.evaluate in
  let line label cells =
    Printf.printf "  %-10s" label;
    Array.iter (fun c -> Printf.printf " %9.2f" (v c)) cells;
    print_newline ()
  in
  Printf.printf "\n  %-10s" "";
  Array.iter (Printf.printf " %9s") months;
  print_newline ();
  line "income" income;
  line "rent" rent;
  line "food" food;
  line "fun" fun_;
  line "expenses" expenses;
  line "net" net;
  Printf.printf "  savings rate %.1f%%, net for %s: %.2f\n" (v savings_rate)
    (v shown_month) (v shown_net)

(* One user action, followed by a heartbeat that updates the screen. *)
let step description action =
  Printf.printf "\n> %s\n" description;
  action ();
  recomputed := 0;
  repainted := 0;
  E.stabilize ();
  let plural n word =
    Printf.sprintf "%d %s%s" n word (if n = 1 then "" else "s")
  in
  Printf.printf "  (%s recomputed, %s repainted)\n"
    (plural !recomputed "formula")
    (plural !repainted "cell")

let () =
  step "open the sheet" ignore;
  step "Feb food: 450 -> 480" (fun () -> E.set food.(1) 480.);
  step "move 50 from Mar food to Mar fun (Mar expenses unchanged)" (fun () ->
      E.set food.(2) 370.;
      E.set fun_.(2) 350.);
  step "retype Jan rent as 1200 (same value)" (fun () -> E.set rent.(0) 1200.);
  step "show March in the summary" (fun () -> E.set shown_month "Mar");
  step "Mar income: 3200 -> 3500" (fun () -> E.set income.(2) 3500.);
  print_sheet ()
