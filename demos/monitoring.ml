(* Written by GitHub Copilot (AI assistant). *)

(* Demo: server monitoring on a heartbeat.

   Every tick, fresh metrics (CPU, p99 latency, error rate) arrive for each
   server and are written into input cells. Each server's health is derived
   from its three metrics (a map_n over values of different types), and the
   cluster status from all of them (a map_list).

   Alerts are listeners: they fire only when a health or status actually
   changes, not on every tick, even though the metrics change constantly.

   The pager is a bind: during a maintenance window it is switched to a
   constant "silenced" message, so the cluster status is not even computed
   for it. *)

module E = Cascade.Engine ()

type health = Ok | Degraded | Down

let string_of_health = function
  | Ok -> "ok"
  | Degraded -> "DEGRADED"
  | Down -> "DOWN"

module Health = struct
  type t = health

  let equal = ( = )
end

let health_checks = ref 0
let cluster_checks = ref 0

(* ---------- the graph ---------- *)

type server = {
  name : string;
  cpu : (float, Cascade.var) E.node; (* percent *)
  p99 : (int, Cascade.var) E.node; (* milliseconds *)
  errors : (float, Cascade.var) E.node; (* percent of requests *)
  health : (health, Cascade.derived) E.node;
}

let server name =
  let cpu = E.create_var (module Float) 0. in
  let p99 = E.create_var (module Int) 0 in
  let errors = E.create_var (module Float) 0. in
  let health =
    E.create_map_n
      (module Health)
      (fun E.[ cpu; p99; errors ] ->
        incr health_checks;
        if errors > 20. || p99 > 2000 then Down
        else if cpu > 90. || p99 > 500 || errors > 2. then Degraded
        else Ok)
      E.[ cpu; p99; errors ]
  in
  { name; cpu; p99; errors; health }

let servers = List.map server [ "web-1"; "web-2"; "db-1" ]

let cluster =
  E.create_map_list
    (module String)
    (fun hs ->
      incr cluster_checks;
      let count h = List.length (List.filter (( = ) h) hs) in
      match (count Down, count Degraded) with
      | 0, 0 -> "all systems operational"
      | 0, d -> Printf.sprintf "%d degraded" d
      | n, _ -> Printf.sprintf "OUTAGE: %d down" n)
    (List.map (fun s -> E.Any s.health) servers)

let maintenance = E.create_var (module Bool) false
let silenced = E.create_const (module String) "(paging silenced)"

let pager =
  E.create_bind
    (module String)
    maintenance
    (fun m -> if m then E.Any silenced else E.Any cluster)

(* ---------- alerts ---------- *)

let alerts = ref 0
let current_tick = ref 0

let alert fmt =
  incr alerts;
  Printf.printf ("  tick %2d  ALERT " ^^ fmt ^^ "\n") !current_tick

let () =
  List.iter
    (fun s ->
      let _unsubscribe : Cascade.unsubscribe =
        E.on_change s.health (fun h ->
            alert "%-6s is %s" s.name (string_of_health h))
      in
      ())
    servers;
  let _unsubscribe : Cascade.unsubscribe =
    E.on_change pager (fun msg -> alert "pager: %s" msg)
  in
  ()

(* ---------- simulated metrics ---------- *)

(* Deterministic "noise", so the run is reproducible. *)
let jitter tick k = float_of_int (((tick * 7919) + (k * 104729)) mod 10)

let metrics tick s =
  let base k = jitter tick k in
  match (s.name, tick) with
  | "db-1", t when t >= 4 && t <= 6 -> (95. +. base 1, 700, 0.5)
  | "web-2", t when t >= 9 && t <= 10 -> (40. +. base 2, 2500, 35.)
  | _ -> (30. +. base 3, 80 + int_of_float (base 4), 0.1)

let tick t =
  current_tick := t;
  List.iter
    (fun s ->
      let cpu, p99, errors = metrics t s in
      E.set s.cpu cpu;
      E.set s.p99 p99;
      E.set s.errors errors)
    servers;
  if t = 8 then (
    Printf.printf "  tick %2d  -- maintenance window starts --\n" t;
    E.set maintenance true);
  if t = 11 then (
    Printf.printf "  tick %2d  -- maintenance window ends --\n" t;
    E.set maintenance false);
  let before = !alerts in
  E.stabilize ();
  if !alerts = before then
    Printf.printf "  tick %2d  %d metrics updated, no alerts\n" t
      (3 * List.length servers)

let () =
  for t = 1 to 14 do
    tick t
  done;
  Printf.printf "\n%d ticks, %d metric updates, %d alerts sent\n" 14
    (14 * 3 * List.length servers)
    !alerts;
  Printf.printf "server health computed %d times\n" !health_checks;
  Printf.printf
    "cluster status computed %d times (not at all during maintenance)\n"
    !cluster_checks
