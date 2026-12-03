type var = Var_tag
type derived = Derived_tag
type const = Const_tag

module type Comparable = sig
  type t

  val equal : t -> t -> bool
end

type 'a comparable = (module Comparable with type t = 'a)
type 'a listener = 'a -> unit
type unsubscribe = unit -> unit

module type ENGINE = sig
  type ('a, 'role) node
  type 'a any_node = Any : ('a, 'r) node -> 'a any_node

  type _ values =
    | [] : unit values
    | ( :: ) : 'a * 'rest values -> ('a * 'rest) values

  type _ inputs =
    | [] : unit inputs
    | ( :: ) : ('a, 'r) node * 'rest inputs -> ('a * 'rest) inputs

  val create_var : 'a comparable -> 'a -> ('a, var) node
  val create_const : 'a comparable -> 'a -> ('a, const) node

  val create_map :
    'b comparable -> ('a -> 'b) -> ('a, _) node -> ('b, derived) node

  val create_map2 :
    'c comparable ->
    ('a -> 'b -> 'c) ->
    ('a, _) node ->
    ('b, _) node ->
    ('c, derived) node

  val create_map_n :
    'b comparable -> ('ts values -> 'b) -> 'ts inputs -> ('b, derived) node

  val create_map_list :
    'b comparable -> ('a list -> 'b) -> 'a any_node list -> ('b, derived) node

  val create_bind :
    'b comparable -> ('a, _) node -> ('a -> 'b any_node) -> ('b, derived) node

  val evaluate : ('a, _) node -> 'a
  val set : ('a, var) node -> 'a -> unit
  val on_change : ('a, _) node -> 'a listener -> unsubscribe
  val stabilize : unit -> unit
end

module Engine () : ENGINE = struct
  (* state *)

  type revision = int

  let revision : revision ref = ref 0
  let current () = !revision
  let advance () = incr revision
  let stabilizing = ref false

  (* types *)

  type _ values =
    | [] : unit values
    | ( :: ) : 'a * 'rest values -> ('a * 'rest) values

  type _ inputs =
    | [] : unit inputs
    | ( :: ) : ('a, 'r) node * 'rest inputs -> ('a * 'rest) inputs

  and (_, _) rule =
    | Var : ('a, var) rule
    | Derived : 'a computation -> ('a, derived) rule
    | Const : ('a, const) rule

  and _ computation =
    | Map : ('a -> 'b) * ('a, 'r) node -> 'b computation
    | Map2 :
        ('a -> 'b -> 'c) * ('a, 'r1) node * ('b, 'r2) node
        -> 'c computation
    | MapN : ('ts values -> 'b) * 'ts inputs -> 'b computation
    | MapList : ('a list -> 'b) * 'a any_node list -> 'b computation
    | Bind : {
        lhs : ('a, 'r) node;
        f : 'a -> 'b any_node;
        mutable rhs : 'b any_node option;
        mutable lhs_seen_at : revision;
      }
        -> 'b computation

  and ('a, 'role) node = {
    rule : ('a, 'role) rule;
    equal : 'a -> 'a -> bool;
    mutable value : 'a option;
    mutable changed_at : revision;
    mutable verified_at : revision;
    mutable listeners : (int * 'a listener) list;
    mutable notified : 'a option;
  }

  and 'a any_node = Any : ('a, 'r) node -> 'a any_node
  and packed = Pack : ('a, 'r) node -> packed

  (* constructors *)

  (* Only create_node unpacks the module; everyone else passes it along. *)
  let create_node (type a) ((module C) : a comparable) rule =
    {
      rule;
      equal = C.equal;
      value = None;
      changed_at = -1;
      verified_at = -1;
      listeners = [];
      notified = None;
    }

  let create_var (cmp : 'a comparable) (value : 'a) : ('a, var) node =
    let node = create_node cmp Var in
    node.value <- Some value;
    node.changed_at <- current ();
    node

  let create_const (cmp : 'a comparable) (value : 'a) : ('a, const) node =
    let node = create_node cmp Const in
    node.value <- Some value;
    node.changed_at <- current ();
    node

  let create_map (cmp : 'b comparable) (f : 'a -> 'b) (input : ('a, _) node) :
      ('b, derived) node =
    create_node cmp (Derived (Map (f, input)))

  let create_map2 (cmp : 'c comparable) (f : 'a -> 'b -> 'c)
      (input1 : ('a, _) node) (input2 : ('b, _) node) : ('c, derived) node =
    create_node cmp (Derived (Map2 (f, input1, input2)))

  let create_map_n (cmp : 'b comparable) (f : 'ts values -> 'b)
      (inputs : 'ts inputs) : ('b, derived) node =
    create_node cmp (Derived (MapN (f, inputs)))

  let create_map_list (cmp : 'b comparable) (f : 'a list -> 'b)
      (inputs : 'a any_node list) : ('b, derived) node =
    create_node cmp (Derived (MapList (f, inputs)))

  let create_bind (cmp : 'b comparable) (lhs : ('a, _) node)
      (f : 'a -> 'b any_node) : ('b, derived) node =
    create_node cmp (Derived (Bind { lhs; f; rhs = None; lhs_seen_at = -1 }))

  (* notification *)

  let observed : packed list ref = ref ([] : packed list)
  let next_listener_id = ref 0

  let call_listener f v =
    try f v with
    | (Out_of_memory | Stack_overflow | Sys.Break) as e -> raise e
    | e -> Printf.eprintf "listener raised: %s\n%!" (Printexc.to_string e)

  let notify n v =
    if not (List.is_empty n.listeners) then
      match n.notified with
      | Some old when n.equal old v -> ()
      | _ ->
          n.notified <- Some v;
          List.iter (fun (_, f) -> call_listener f v) n.listeners

  (* evaluation *)

  let recompute : type a r. (a, r) node -> revision -> a option -> a -> a =
   fun n now old v ->
    (match old with
    | Some prev when n.equal prev v -> ()
    | _ -> n.changed_at <- now);
    n.value <- Some v;
    v

  let rec evaluate : type a r. (a, r) node -> a =
   fun n ->
    let v =
      match n.rule with
      | Var -> Option.get n.value
      | Const -> Option.get n.value
      | Derived c -> evaluate_derived n c
    in
    notify n v;
    v

  and evaluate_derived : type a r. (a, r) node -> a computation -> a =
   fun n c ->
    let now = current () in
    match n.value with
    | Some v when n.verified_at = now -> v
    | old ->
        let compute, inputs_changed_at = evaluate_inputs c in
        let value =
          match old with
          | Some v when inputs_changed_at <= n.verified_at -> v
          | _ -> recompute n now old (compute ())
        in
        n.verified_at <- now;
        value

  and evaluate_inputs : type a. a computation -> (unit -> a) * revision =
    function
    | Map (f, x) ->
        let vx = evaluate x in
        ((fun () -> f vx), x.changed_at)
    | Map2 (f, x, y) ->
        let vx = evaluate x in
        let vy = evaluate y in
        ((fun () -> f vx vy), max x.changed_at y.changed_at)
    | MapN (f, xs) ->
        let vs, changed = evaluate_all xs in
        ((fun () -> f vs), changed)
    | MapList (f, xs) ->
        let vs = List.map (fun (Any x) -> evaluate x) xs in
        let changed =
          List.fold_left (fun acc (Any x) -> max acc x.changed_at) (-1) xs
        in
        ((fun () -> f vs), changed)
    | Bind b ->
        let va = evaluate b.lhs in
        (match b.rhs with
        | Some _ when b.lhs.changed_at = b.lhs_seen_at -> ()
        | _ ->
            b.rhs <- Some (b.f va);
            b.lhs_seen_at <- b.lhs.changed_at);
        let (Any r) = Option.get b.rhs in
        let vr = evaluate r in
        ((fun () -> vr), max b.lhs.changed_at r.changed_at)

  and evaluate_all : type ts. ts inputs -> ts values * revision = function
    | [] -> ([], -1)
    | x :: rest ->
        let v = evaluate x in
        let vs, changed = evaluate_all rest in
        (v :: vs, max x.changed_at changed)

  (* setting vars *)

  let set (n : ('a, var) node) (new_value : 'a) =
    if !stabilizing then invalid_arg "set: cannot be called during stabilize";
    match n.value with
    | Some old when n.equal old new_value -> ()
    | _ ->
        advance ();
        n.value <- Some new_value;
        n.changed_at <- current ()

  (* observation *)

  let on_change n f =
    let id = !next_listener_id in
    incr next_listener_id;
    if List.is_empty n.listeners then observed := Pack n :: !observed;
    n.listeners <- n.listeners @ [ (id, f) ];
    fun () ->
      n.listeners <- List.filter (fun (i, _) -> i <> id) n.listeners;
      if List.is_empty n.listeners then
        observed :=
          List.filter
            (fun (Pack m) -> not (List.is_empty m.listeners))
            !observed

  let stabilize () =
    stabilizing := true;
    Fun.protect
      ~finally:(fun () -> stabilizing := false)
      (fun () ->
        List.iter (fun (Pack n) -> ignore (evaluate n)) (List.rev !observed))
end
