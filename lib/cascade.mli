(* Written by GitHub Copilot (AI assistant). *)

(** Cascade: a small incremental computation engine.

    Build a graph of nodes. {e Var} nodes hold values you set by hand, {e const}
    nodes hold values that never change, and {e derived} nodes compute their
    value from other nodes. Evaluation is:

    - {b lazy}: [set] computes nothing; work happens on [evaluate] or
      [stabilize];
    - {b cached}: a node is recomputed only if one of its inputs changed;
    - {b cut off early}: a node that recomputes to an equal value does not cause
      its dependents to recompute.

    {[
    module E = Cascade.Engine ()

    let price = E.create_var (module Int) 100
    let qty = E.create_var (module Int) 3
    let total = E.create_map2 (module Int) ( * ) price qty
    let () = assert (E.evaluate total = 300)
    ]} *)

(** {1 Roles}

    Phantom types recording a node's role. They appear as the second type
    parameter of {!ENGINE.node}. *)

type var = Var_tag
type derived = Derived_tag
type const = Const_tag

(** {1 Helpers} *)

(** Equality for a node's values, used for early cutoff and change notification.
    [Stdlib.Int], [Stdlib.String], [Stdlib.Bool], ... match it. *)
module type Comparable = sig
  type t

  val equal : t -> t -> bool
end

type 'a comparable = (module Comparable with type t = 'a)

type 'a listener = 'a -> unit
(** Called with a node's new value. *)

type unsubscribe = unit -> unit
(** Removes a listener. Calling it more than once is harmless. *)

(** {1 Engines} *)

module type ENGINE = sig
  (** {2 Types} *)

  type ('a, 'role) node
  (** A node holding values of type ['a]. ['role] is {!var}, {!derived} or
      {!const}. *)

  (** A node whose role is hidden, so nodes of different roles fit in one list.
  *)
  type 'a any_node = Any : ('a, 'r) node -> 'a any_node

  (** Heterogeneous lists of values, as received by {!create_map_n}'s function.
  *)
  type _ values =
    | [] : unit values
    | ( :: ) : 'a * 'rest values -> ('a * 'rest) values

  (** Heterogeneous lists of nodes, the inputs of {!create_map_n}. *)
  type _ inputs =
    | [] : unit inputs
    | ( :: ) : ('a, 'r) node * 'rest inputs -> ('a * 'rest) inputs

  (** {2 Construction} *)

  val create_var : 'a comparable -> 'a -> ('a, var) node
  (** A node whose value is changed with {!set}. *)

  val create_const : 'a comparable -> 'a -> ('a, const) node
  (** A node whose value never changes. *)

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
  (** Any number of inputs of different types:
      {[
      E.create_map_n
        (module String)
        (fun [ name; count ] ->
          String.concat "" (List.init count (fun _ -> name)))
        [ name_node; count_node ]
      ]} *)

  val create_map_list :
    'b comparable -> ('a list -> 'b) -> 'a any_node list -> ('b, derived) node
  (** Any number of inputs of the same type, e.g. a sum. *)

  val create_bind :
    'b comparable -> ('a, _) node -> ('a -> 'b any_node) -> ('b, derived) node
  (** [create_bind cmp lhs f] has the value of the node [f] picks for the
      current value of [lhs]. Only the picked node is evaluated, and [f] runs
      again only when [lhs] changes. *)

  (** {2 Reading and writing} *)

  val evaluate : ('a, _) node -> 'a
  (** Brings the node up to date and returns its value. *)

  val set : ('a, var) node -> 'a -> unit
  (** Changes a var node. Computes nothing. Setting an equal value is a no-op.

      @raise Invalid_argument if called while {!stabilize} runs. *)

  (** {2 Observation} *)

  val on_change : ('a, _) node -> 'a listener -> unsubscribe
  (** Registers a listener. It is called with the node's first value, and then
      with every value not equal to the previous one, whenever the node is
      evaluated (directly, as an input, or by {!stabilize}). A listener that
      raises is logged to stderr; the remaining listeners still run.

      Limitation: change detection is per node, not per listener. A listener
      added after the node has already reported a value is only called on the
      next change. *)

  val stabilize : unit -> unit
  (** Brings every observed node up to date, notifying its listeners. Meant to
      be called on a heartbeat. *)
end

module Engine () : ENGINE
(** Creates an independent engine. Nodes from different engines have
    incompatible types, so they cannot be mixed. *)
