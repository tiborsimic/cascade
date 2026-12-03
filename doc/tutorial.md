# Building Cascade: an incremental computation engine in OCaml

*Written by GitHub Copilot (AI assistant), explaining code written by the
project author.*

*A tutorial on first-class modules, phantom types, GADTs, existential types and
generative functors, built around one small but useful library.*

This tutorial explains the code in [`lib/cascade.ml`](../lib/cascade.ml), in
roughly the order it was written. It assumes basic OCaml: `let`, functions,
variants, records and `match`. Everything else is introduced on the way.

**Contents**

1. [What we are building](#1-what-we-are-building)
2. [A quick tour of the API](#2-a-quick-tour-of-the-api)
3. [Comparing values: first-class modules](#3-comparing-values-first-class-modules)
4. [Roles: phantom types](#4-roles-phantom-types)
5. [Rules and computations: GADTs](#5-rules-and-computations-gadts)
6. [Hiding types: existentials](#6-hiding-types-existentials)
7. [Lists of different types](#7-lists-of-different-types)
8. [The node record and revisions](#8-the-node-record-and-revisions)
9. [One engine, many engines: generative functors](#9-one-engine-many-engines-generative-functors)
10. [Creating nodes](#10-creating-nodes)
11. [Setting an input](#11-setting-an-input)
12. [Evaluating](#12-evaluating)
13. [A worked example](#13-a-worked-example)
14. [Dynamic dependencies: bind](#14-dynamic-dependencies-bind)
15. [Listeners and the heartbeat](#15-listeners-and-the-heartbeat)
16. [How it is tested](#16-how-it-is-tested)
17. [Cheat sheet](#17-cheat-sheet)
18. [Exercises](#18-exercises)

---

## 1. What we are building

Think of a spreadsheet. Some cells hold numbers you type in, and others hold
formulas like `=A1 + B1`. When you change `A1`, every formula that depends on it
updates, and nothing else is touched.

Cascade does the same for any OCaml values:

1. **Lazy:** changing an input computes nothing. Work happens only when someone
   asks for a value.
2. **Cached:** if nothing relevant changed, asking again returns the stored
   value.
3. **Early cutoff:** if a formula is recomputed but its result is the same as
   before, the formulas that depend on it are not recomputed.
4. **Dynamic dependencies:** a formula can choose which cells to read based on
   another cell's value.
5. **Observers:** listeners are told when a value changes, on a regular
   heartbeat.

Early cutoff is the least obvious and the most valuable:

```
source   = 10
positive = source > 0                                     (* true *)
label    = if positive then "positive" else "non-positive"
```

Change `source` to 20. `positive` has to be recomputed, but it is still `true`,
so `label` keeps its cached string. In a large graph, that one equality check
can save most of the work.

Vocabulary:

- **Node:** one cell of the graph.
- **Var node:** an input you set by hand.
- **Const node:** an input that never changes.
- **Derived node:** a formula computed from other nodes.

## 2. A quick tour of the API

Before looking inside, here is what using the library looks like:

```ocaml
module E = Cascade.Engine ()            (* a fresh, independent engine *)

let price = E.create_var (module Float) 9.99
let qty   = E.create_var (module Int) 3

let total =
  E.create_map2 (module Float) (fun p q -> p *. float q) price qty

let () = Printf.printf "%.2f\n" (E.evaluate total)   (* 29.97, computed *)
let () = Printf.printf "%.2f\n" (E.evaluate total)   (* 29.97, cached *)

let () = E.set qty 4                    (* computes nothing *)
let () = Printf.printf "%.2f\n" (E.evaluate total)   (* 39.96, recomputed *)
```

All the constructors, as documented in [`cascade.mli`](../lib/cascade.mli):

| Function | Creates |
|---|---|
| `create_var` | an input, changed with `set` |
| `create_const` | an input that never changes |
| `create_map f x` | `f x` |
| `create_map2 f x y` | `f x y` |
| `create_map_n f [x; y; z]` | `f [vx; vy; vz]`, inputs of any types |
| `create_map_list f [Any x; Any y]` | `f [vx; vy]`, inputs of one type |
| `create_bind x f` | the value of whichever node `f vx` picks |

`on_change` registers a listener, and `stabilize ()` brings observed nodes up to
date and notifies their listeners. Call it on a heartbeat.

The type system rules out some mistakes completely:

```ocaml
let d = E.create_map (module Int) succ qty
let () = E.set d 5
(* Error: The value "d" has type "(Int.t, Cascade.derived) E.node"
   but an expression was expected of type "(Int.t, Cascade.var) E.node" *)
```

The rest of the tutorial shows how that works.

## 3. Comparing values: first-class modules

Early cutoff needs to ask "is the new value equal to the old one?". OCaml's
built-in `=` is not good enough: it raises an exception on functions, can loop
forever on cyclic values, and is wrong for types like sets or floats with NaN.
So every node is given its own equality, through a **module type**:

```ocaml
module type Comparable = sig
  type t

  val equal : t -> t -> bool
end
```

A module type (or signature) describes what a module must contain: here, some
type `t` and an `equal` on it. The standard library already has many matching
modules: `Int`, `Float`, `String` and `Bool` all have a `t` and an `equal`.

To pass a module to a function as if it were a value, OCaml uses
**first-class modules**. `(module Int)` packs the module into a value:

```ocaml
E.create_var (module Int) 10
```

The type of a packed module names the module type, and can add constraints:
`(module Comparable with type t = int)` is "a `Comparable` whose `t` is
`int`". Writing that in every signature gets long, so the library defines a
**type alias**:

```ocaml
type 'a comparable = (module Comparable with type t = 'a)

val create_var : 'a comparable -> 'a -> ('a, var) node
```

An alias is only a new name. `int comparable` and
`(module Comparable with type t = int)` are the same type. The `with type
t = 'a` part ties the module to the node's value type, so you can't compare
strings with `Int.equal`.

A packed module is an ordinary value: functions can pass it along without
looking inside. To use it, a function *unpacks* it with a `(module C)`
pattern, which gives the module the name `C`:

```ocaml
let create_node (type a) ((module C) : a comparable) rule = ...
```

Inside, the node keeps just the function: `equal = C.equal`.

**A syntax catch.** The alias can't go *inside* the pattern.
`(module C : a comparable)` is a syntax error, because after `(module C :`
OCaml expects a module type, and `a comparable` is an ordinary type. Either
spell the module type out, `(module C : Comparable with type t = a)`, or
annotate the pattern from outside as above.

For records and other composite values, build `equal` from the equalities of
the parts, using `Option.equal`, `List.equal` or combinators of your own. The
choice of equality defines what counts as a change. The
[`golden_records`](../demos/golden_records.ml) demo uses exact equality for
raw data, case-insensitive equality for published values, and a third one that
also compares where each value came from.

## 4. Roles: phantom types

```ocaml
type var = Var_tag
type derived = Derived_tag
type const = Const_tag
```

These types are never used for data: no `Var_tag` is ever stored anywhere.
They are **labels the compiler can read**. Every node type carries one as its
second parameter:

```ocaml
(int, var) node       (* an int input *)
(int, derived) node   (* an int formula *)
(int, _) node         (* an int node of any role *)
```

A type parameter that exists only for type checking is called a
**phantom type**. Here it records the node's *role*, so a function can demand
one:

```ocaml
val set : ('a, var) node -> 'a -> unit       (* only inputs can be set *)
val evaluate : ('a, _) node -> 'a            (* any node can be read *)
```

**Why give them constructors (`Var_tag`) that are never used?** That makes
`var`, `derived` and `const` three *different, concrete* types, and the
compiler can prove they are never equal. If you wrote just `type var` and
`type derived`, OCaml would have to allow that they might be the same type
defined elsewhere. The pattern matches in the next section would then lose
their precision.

## 5. Rules and computations: GADTs

A node's value is either set by hand or computed. That is the node's **rule**:

```ocaml
type (_, _) rule =
  | Var : ('a, var) rule
  | Derived : 'a computation -> ('a, derived) rule
  | Const : ('a, const) rule
```

This is a **GADT** (generalized algebraic data type). In an ordinary variant,
every constructor builds the same type:

```ocaml
type shape = Circle of float | Square of float   (* both are just shape *)
```

In a GADT, each constructor states its own result type. Read the lines as
function signatures:

- `Var` produces an `('a, var) rule`.
- `Derived` takes an `'a computation` and produces an `('a, derived) rule`.
- `Const` produces an `('a, const) rule`.

So the constructor you choose (a runtime value) fixes the role (a compile-time
label). You can't build a `Derived` rule labelled `var`. The two levels always
agree, and that's what makes the phantom type trustworthy.

The header `type (_, _) rule` only says that `rule` takes two type arguments.
The constructors decide what they are, so naming them in the header would be
pointless.

The formulas are a second GADT:

```ocaml
and _ computation =
  | Map : ('a -> 'b) * ('a, 'r) node -> 'b computation
  | Map2 :
      ('a -> 'b -> 'c) * ('a, 'r1) node * ('b, 'r2) node -> 'c computation
  | MapN : ('ts values -> 'b) * 'ts inputs -> 'b computation
  | MapList : ('a list -> 'b) * 'a any_node list -> 'b computation
  | Bind : { ... } -> 'b computation       (* section 14 *)
```

| Constructor | Meaning | Spreadsheet analogy |
|---|---|---|
| `Map (f, x)` | `f` applied to one input | `=ABS(A1)` |
| `Map2 (f, x, y)` | `f` applied to two inputs | `=A1 * B1` |
| `MapN (f, xs)` | `f` applied to inputs of different types | `=REPT(A1, B1)` |
| `MapList (f, xs)` | `f` applied to a list of same-typed inputs | `=SUM(A1:A9)` |

`computation` is a GADT for a different reason than `rule`, explained in the
next section.

`rule`, `computation` and `node` all refer to each other, so they're defined
together in one `type ... and ... and ...` group.

## 6. Hiding types: existentials

Look at `Map` again:

```ocaml
| Map : ('a -> 'b) * ('a, 'r) node -> 'b computation
```

Its arguments mention `'a` and `'r`, but its result only mentions `'b`. Once a
`Map` is built, the input's value type and role are gone from its type:

```ocaml
Map (string_of_int, an_int_node)     : string computation
Map (String.trim, a_string_node)     : string computation   (* same type *)
```

A type variable that appears in a constructor's arguments but not in its result
is an **existential type**: "there is some type here, but I won't say which".
That's what lets one graph hold nodes of many different types.

When you match on `Map (f, x)`, you get the hidden types back as fresh,
unnamed types. You can use `x` with anything that accepts *every* type, like
`evaluate`. You can't let those types escape, or compare `x` with a node of a
known type.

`Map2` uses `'r1` and `'r2`, not one shared `'r`. With a single `'r`, both
inputs would have to have the same role, and you couldn't combine a var with a
derived node. (In a GADT constructor you may also write `_` for an existential,
but named variables are clearer, and let you say when two positions share
one.)

The same trick appears in two small wrapper types:

```ocaml
and 'a any_node = Any : ('a, 'r) node -> 'a any_node
and packed = Pack : ('a, 'r) node -> packed
```

| Wrapper | Hides | Used for |
|---|---|---|
| `'a any_node` | the role | `MapList` inputs, `Bind` results: same value type, mixed roles |
| `packed` | value type *and* role | the engine's list of observed nodes (section 15) |

A plain list can't mix roles, because its elements must share one type:

```ocaml
[ a; d ]           (* type error: (int, var) node vs (int, derived) node *)
[ Any a; Any d ]   (* fine: both are int any_node *)
```

## 7. Lists of different types

`MapList` needs all inputs to have the same value type. To combine, say, a
`string`, an `int` and a `bool`, Cascade has **heterogeneous lists**, GADTs
whose type records the type of every element:

```ocaml
type _ values =
  | [] : unit values
  | ( :: ) : 'a * 'rest values -> ('a * 'rest) values

type _ inputs =
  | [] : unit inputs
  | ( :: ) : ('a, 'r) node * 'rest inputs -> ('a * 'rest) inputs
```

Because the constructors are called `[]` and `::`, ordinary list syntax works:

```ocaml
E.[ name; count; loud ]
(* : (string * (int * (bool * unit))) E.inputs *)
```

Read the type from left to right: a `string`, then an `int`, then a `bool`,
then the end. The function receives a `values` of the same shape and takes it
apart with a pattern. The pattern is exhaustive, so no `| _ -> assert false`
is needed:

```ocaml
E.create_map_n (module String)
  (fun E.[ s; n; loud ] ->
    let r = String.concat "" (List.init n (fun _ -> s)) in
    if loud then String.uppercase_ascii r else r)
  E.[ name; count; loud ]
```

`E.[ ... ]` is a *local open*: inside the brackets, `[]` and `::` mean `E`'s
versions.

**A trap.** Inside the module that defines them, the new `[]` and `::` hide the
standard ones. OCaml picks the right one when the expected type is known, but
not always:

```ocaml
let observed : packed list ref = ref []
(* Error: [] is read as one of our types, not as a list *)

let observed : packed list ref = ref ([] : packed list)    (* fine *)
```

The annotation on the `let` doesn't reach the `[]` inside `ref`, so the empty
list itself needs the annotation.

## 8. The node record and revisions

```ocaml
and ('a, 'role) node = {
  rule : ('a, 'role) rule;
  equal : 'a -> 'a -> bool;
  mutable value : 'a option;
  mutable changed_at : revision;
  mutable verified_at : revision;
  mutable listeners : (int * 'a listener) list;
  mutable notified : 'a option;
}
```

| Field | Purpose |
|---|---|
| `rule` | `Var`, `Const`, or `Derived` with its formula |
| `equal` | used for early cutoff and change notification |
| `value` | the cached value; `None` = not computed yet |
| `changed_at` | revision at which the value last *actually changed* |
| `verified_at` | revision at which the value was last *confirmed up to date* |
| `listeners`, `notified` | observation (section 15) |

`mutable` lets a field change in place with `<-`. OCaml fields are immutable by
default. `'a option` means "maybe a value", either `None` or `Some v`, since
OCaml has no `null`.

`'role` is used only in `rule : ('a, 'role) rule`. That ties the node's label
to its rule.

**Revisions** are the heart of the caching. The engine keeps one counter:

```ocaml
type revision = int

let revision : revision ref = ref 0
let current () = !revision
let advance () = incr revision
```

Every real change to an input advances the counter, so a revision works like a
timestamp: "the world as of change 7". `type revision = int` is an alias that
documents what those `int`s mean. Each node records two timestamps:

- **`changed_at`** answers "when did my value last change?". Nodes downstream
  compare against it.
- **`verified_at`** answers "when did I last check that I'm up to date?". If
  that's the current revision, nothing can have changed since.

The early cutoff comes from keeping them separate. A node can be *verified* at
revision 9 while its value last *changed* at revision 3.

## 9. One engine, many engines: generative functors

All of the above lives inside a **functor**, a function from modules to
modules:

```ocaml
module Engine () : ENGINE = struct
  let revision = ... (* state *)
  type ... node = ...
  let create_var ... let evaluate ... let set ...
end
```

and you create engines by applying it:

```ocaml
module E1 = Cascade.Engine ()
module E2 = Cascade.Engine ()
```

The empty `()` makes `Engine` a **generative** functor: every application
creates *new, incompatible* types. `E1.node` and `E2.node` are different types,
so mixing engines doesn't compile:

```ocaml
let v = E1.create_var (module Int) 1
let d = E2.create_map (module Int) succ v
(* Error: The value "v" has type "(Int.t, Cascade.var) E1.node"
   but an expression was expected of type "(int, 'a) E2.node" *)
```

Each engine also gets its own revision counter, because the functor body runs
again for every application.

**Sealing.** `: ENGINE` restricts what the outside world sees. The signature
declares `node` as **abstract**:

```ocaml
module type ENGINE = sig
  type ('a, 'role) node        (* no fields visible *)
  type 'a any_node = Any : ('a, 'r) node -> 'a any_node
  type _ values = ...
  type _ inputs = ...
  val create_var : 'a comparable -> 'a -> ('a, var) node
  ...
  val evaluate : ('a, _) node -> 'a
  val set : ('a, var) node -> 'a -> unit
  val on_change : ('a, _) node -> 'a listener -> unsubscribe
  val stabilize : unit -> unit
end
```

Callers can't reach `revision`, `advance`, `rule`, `computation`, the node's
fields or the evaluation helpers. `E.revision := 0` is an "Unbound value"
error. The types callers build themselves (`any_node`, `values`, `inputs`) stay
visible together with their constructors.

The phantom tags are defined *outside* the functor, so every engine shares the
same `var`, `derived` and `const`.

## 10. Creating nodes

One helper builds the record. It's the only function that unpacks the
comparison module:

```ocaml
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
```

- **`(type a)`** introduces a *locally abstract type*, a name for "whatever type
  this call uses". Unpacking a module needs it: the type `C.t` must be equal
  to a type with a name, and a type variable like `'a` won't do there.
- **`{ rule; ... }`** is *field punning*, short for `{ rule = rule; ... }`.
- **`-1`** means "never". Real revisions start at 0.

The role doesn't appear anywhere in this function. It flows from the `rule`
argument into the result: pass `Var` and you get a var node, pass
`Derived (...)` and you get a derived node.

Inputs get their value immediately. They pass the packed module along without
unpacking it:

```ocaml
let create_var (cmp : 'a comparable) (value : 'a) : ('a, var) node =
  let node = create_node cmp Var in
  node.value <- Some value;
  node.changed_at <- current ();
  node
```

How to read the annotations:

- **`(value : 'a)`:** the parameter `value` has type `'a`. A colon means "has
  type".
- **`: ('a, var) node`:** written after the last parameter and before `=`, this
  is the *return* type.
- **Type arguments come before the type name:** `('a, var) node` is like
  `Node<A, Var>` in Java, and `int list` is `List<Integer>`.

Formulas only wrap their computation in `Derived`:

```ocaml
let create_map (cmp : 'b comparable) (f : 'a -> 'b) (input : ('a, _) node) :
    ('b, derived) node =
  create_node cmp (Derived (Map (f, input)))
```

In a function annotation, `('a, _) node` means "any role", so formulas can read
from inputs and from other formulas alike.

## 11. Setting an input

```ocaml
let set (n : ('a, var) node) (new_value : 'a) =
  if !stabilizing then invalid_arg "set: cannot be called during stabilize";
  match n.value with
  | Some old when n.equal old new_value -> ()
  | _ ->
      advance ();
      n.value <- Some new_value;
      n.changed_at <- current ()
```

- **The annotation `('a, var) node` is the whole safety story.** Only a var
  node fits, so `set` doesn't need to check the rule, and has no runtime error
  case for "not an input".
- **`when` adds a guard to a pattern.** Setting an equal value does nothing:
  the revision doesn't advance, so nothing downstream is ever considered stale.
- **Otherwise:** advance the revision, store the value, and record that it
  changed now.

That is all `set` does. It computes nothing, and doesn't even notify the nodes
that depend on it, which is why the engine is lazy. (`stabilizing` is
explained in section 15.)

## 12. Evaluating

Evaluation is split into small functions that call each other, so they're
defined together with `let rec ... and ...`:

```ocaml
let rec evaluate : type a r. (a, r) node -> a =
 fun n ->
  let v =
    match n.rule with
    | Var -> Option.get n.value
    | Const -> Option.get n.value
    | Derived c -> evaluate_derived n c
  in
  notify n v;      (* section 15 *)
  v
```

**`type a r.`** makes `evaluate` work for *every* value type and role,
including in its own recursive calls. That's necessary: evaluating a `string`
node may evaluate an `int` input, whose types are existentials nobody can name.
Without the annotation, OCaml would fix `a` to the first type it sees and
report an error. This is called *polymorphic recursion*.

### Is the cache still good?

```ocaml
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
```

There are three outcomes:

1. **Already verified at this revision:** return immediately. This is what
   keeps a shared subgraph from being walked once per path. A tower of 30
   `map2 f x x` nodes costs 30 calls instead of about 2³⁰.
2. **No input changed since the last check:** keep the old value without
   calling `f`.
3. **Otherwise:** recompute.

Either way, the node is now verified at `now`. If `f` raises an exception, that
line is never reached, so the node stays unverified and the next `evaluate`
tries again.

### Bringing the inputs up to date

```ocaml
and evaluate_inputs : type a. a computation -> (unit -> a) * revision =
  function
  | Map (f, x) ->
      let vx = evaluate x in
      ((fun () -> f vx), x.changed_at)
  | Map2 (f, x, y) ->
      let vx = evaluate x in
      let vy = evaluate y in
      ((fun () -> f vx vy), max x.changed_at y.changed_at)
  | ...
```

For each kind of formula, evaluate the inputs and return two things:

- **A *thunk*,** `fun () -> f vx`: a computation wrapped in a function so it can
  run later. We don't know yet whether recomputing is needed, and `f` may be
  expensive.
- **The latest revision at which any input changed.**

For `MapN`, a recursive helper walks the heterogeneous list. It also needs
polymorphic recursion, since every step works on a shorter list type:

```ocaml
and evaluate_all : type ts. ts inputs -> ts values * revision = function
  | [] -> ([], -1)
  | x :: rest ->
      let v = evaluate x in
      let vs, changed = evaluate_all rest in
      (v :: vs, max x.changed_at changed)
```

> **The evaluation-order bug.** An earlier version wrote
> `(evaluate x :: vs, max x.changed_at changed)`. OCaml doesn't specify the
> evaluation order of tuple components or function arguments, and in practice
> it goes right to left. So `x.changed_at` was read *before* `evaluate x` had
> updated it, and a `MapN` reading a derived node missed changes. The fix is to
> bind with `let` first. **Whenever order matters, use `let ... in`.** A test
> later fell into the same trap with a list literal
> `[ E.evaluate r; step (); E.evaluate r ]`.

### Recomputing, with early cutoff

```ocaml
let recompute : type a r. (a, r) node -> revision -> a option -> a -> a =
 fun n now old v ->
  (match old with
  | Some prev when n.equal prev v -> ()
  | _ -> n.changed_at <- now);
  n.value <- Some v;
  v
```

If the new value equals the old one, `changed_at` is *not* moved. Nodes
downstream compare against `changed_at`, see nothing new, and keep their cached
values. That one `match` is the whole early-cutoff feature.

## 13. A worked example

```ocaml
let source   = E.create_var (module Int) 10
let positive = E.create_map (module Bool) (fun x -> x > 0) source
let label    = E.create_map (module String)
                 (fun b -> if b then "positive" else "non-positive") positive
```

| Step | rev | source (value / changed) | positive (value / changed / verified) | label (value / changed / verified) |
|---|---|---|---|---|
| created | 0 | 10 / 0 | – / -1 / -1 | – / -1 / -1 |
| `evaluate label` | 0 | 10 / 0 | true / 0 / 0 *(computed)* | "positive" / 0 / 0 *(computed)* |
| `set source 20` | 1 | 20 / 1 | unchanged | unchanged |
| `evaluate label` | 1 | 20 / 1 | true / **0** / 1 *(recomputed, equal)* | "positive" / 0 / 1 *(not recomputed)* |

On the last row:

1. `label` is not verified at revision 1, so it evaluates its input `positive`.
2. `positive` is not verified at revision 1 either. Its input changed at 1,
   later than its last check at 0, so it recomputes: `true`. That's equal to the
   old value, so `changed_at` stays **0**.
3. Back in `label`: its input changed at 0, not later than `label`'s last check
   at 0. `label` keeps `"positive"` without calling its function.

The golden test [`test/trace.ml`](../test/trace.ml) prints exactly this
scenario.

## 14. Dynamic dependencies: bind

Every formula so far has fixed inputs. `create_bind` makes a node whose inputs
are *chosen by a value*:

```ocaml
let shown =
  E.create_bind (module Int) use_celsius (fun c ->
      if c then E.Any celsius else E.Any fahrenheit)
```

While `use_celsius` is true, `shown` depends only on `celsius`: `fahrenheit` is
never computed. Flip the switch, and `shown` depends on `fahrenheit` instead.
`Map2` couldn't express this, because it always evaluates both inputs.

Some terms: the **lhs** (`use_celsius`) is read first, and the **rhs** is the
node `f` picks.

A bind needs state that changes, the current rhs, but the other computations
are immutable. A GADT constructor can carry an **inline record**, and inline
record fields can be `mutable`:

```ocaml
| Bind : {
    lhs : ('a, 'r) node;
    f : 'a -> 'b any_node;
    mutable rhs : 'b any_node option;     (* what f picked last time *)
    mutable lhs_seen_at : revision;       (* lhs.changed_at when f last ran *)
  }
    -> 'b computation
```

`'a` and `'r` are existentials again. `lhs_seen_at` is needed because
`evaluate_inputs` only receives the computation, not the node, so the bind has
to remember for itself when it last ran `f`.

The algorithm is one more case in `evaluate_inputs`, so caching and early
cutoff come for free:

```ocaml
| Bind b ->
    (* 1. bring the lhs up to date *)
    let va = evaluate b.lhs in
    (* 2. call f again only if the lhs changed since the last call *)
    (match b.rhs with
    | Some _ when b.lhs.changed_at = b.lhs_seen_at -> ()
    | _ ->
        b.rhs <- Some (b.f va);
        b.lhs_seen_at <- b.lhs.changed_at);
    (* 3. bring the chosen rhs up to date *)
    let (Any r) = Option.get b.rhs in
    let vr = evaluate r in
    (* 4. the value is the rhs's value; it changed if either side did *)
    ((fun () -> vr), max b.lhs.changed_at r.changed_at)
```

- **Step 2 avoids calling `f` needlessly.** `f` may build fresh nodes each
  time, and a fresh node has no cached value.
- **Step 4's `max` covers the subtle case.** When `f` switches to a branch that
  last changed long ago, that branch's `changed_at` is old, but the lhs just
  changed, so the node still recomputes. If both branches happen to hold equal
  values, `recompute`'s equality check stops the change from spreading.
- **No cleanup is needed.** Cascade only *pulls* values: nodes don't keep lists
  of their dependents. When a bind switches away from a node, nothing refers to
  it any more, and the garbage collector frees it. In push-based designs,
  unhooking the old branch is the hardest part of `bind`.

## 15. Listeners and the heartbeat

Callers often don't want to *ask* for values. They want to be *told* when they
change, for example to repaint a screen or send an alert. That's what
`on_change` and `stabilize` are for:

```ocaml
let _unsubscribe = E.on_change status (fun s -> print_endline s)

let rec loop () =
  read_sensors_and_set_inputs ();
  E.stabilize ();        (* listeners fire here, only on real changes *)
  Unix.sleepf 1.0;
  loop ()
```

### Who gets told, and when

Each node has a list of listeners, and remembers the last value it reported:

```ocaml
let notify n v =
  if not (List.is_empty n.listeners) then
    match n.notified with
    | Some old when n.equal old v -> ()
    | _ ->
        n.notified <- Some v;
        List.iter (fun (_, f) -> call_listener f v) n.listeners
```

- **`notified` starts as `None`,** so the first value counts as a change.
- **Values are compared, not timestamps.** A var that is set to 3 and back to 2
  between two heartbeats has a new `changed_at`, but its listener isn't told
  "2" twice.
- **`notified` is updated before any listener runs,** so a failing listener
  doesn't cause the same value to be reported again.
- **`notify` is called from `evaluate`,** so an observed node in the *middle*
  of the graph reports whenever anything evaluates it.

### A listener that raises

A listener is user code running in the middle of an evaluation. If its
exception escaped, it would abort the evaluation and skip every other listener.
So each one runs on its own:

```ocaml
let call_listener f v =
  try f v with
  | (Out_of_memory | Stack_overflow | Sys.Break) as e -> raise e
  | e -> Printf.eprintf "listener raised: %s\n%!" (Printexc.to_string e)
```

`try ... with` catches exceptions by pattern. Serious ones (out of memory,
Ctrl-C) are re-raised, and everything else is logged.

### Registering and unsubscribing

```ocaml
let on_change n f =
  let id = !next_listener_id in
  incr next_listener_id;
  if List.is_empty n.listeners then observed := Pack n :: !observed;
  n.listeners <- n.listeners @ [ (id, f) ];
  fun () ->
    n.listeners <- List.filter (fun (i, _) -> i <> id) n.listeners;
    if List.is_empty n.listeners then
      observed :=
        List.filter (fun (Pack m) -> not (List.is_empty m.listeners)) !observed
```

- **The engine keeps a list of observed nodes** for `stabilize` to visit. The
  nodes hold different value types, so the list uses the fully hiding
  `packed` wrapper.
- **A node is added once, with its first listener.** You can't simply search
  the list for it: the existential types inside `Pack` can't be compared with
  `n`, not even with `==`.
- **Every listener gets a unique id,** because functions can't be compared
  either: `=` raises on them. The returned function removes exactly that id,
  and calling it twice is harmless.
- **A node is removed from `observed` by filtering out every node with no
  listeners left.** That keeps the rule "observed means has listeners" without
  ever comparing nodes.

### The heartbeat

```ocaml
let stabilize () =
  stabilizing := true;
  Fun.protect
    ~finally:(fun () -> stabilizing := false)
    (fun () ->
      List.iter (fun (Pack n) -> ignore (evaluate n)) (List.rev !observed))
```

- **Evaluating each observed node is enough:** `evaluate` notifies, and
  `verified_at` ensures shared subgraphs are computed once. A heartbeat with
  nothing changed costs one cheap check per observed node.
- **`List.rev`** visits nodes in registration order, because `on_change` adds
  to the front.
- **`stabilizing` makes `set` raise during `stabilize`.** A listener that
  changes an input in the middle of an evaluation would move the revision under
  the engine's feet.
- **`Fun.protect ~finally`** clears the flag however the body exits, normally
  or with an exception from a formula.

**Known limitation:** `notified` belongs to the node, not to each listener. A
listener added after the node has already reported a value only hears about
the *next* change. Exercise 1 fixes this.

## 16. How it is tested

`dune test` runs three kinds of tests:

- **[`test/test_cascade.ml`](../test/test_cascade.ml):** 46 assertion tests in
  suites (basics, early cutoff, graph shapes, const, map_list, map_n, bind,
  exceptions, listeners). Most of them count how often each function runs, which
  is the only way to *see* caching and cutoff.
- **[`test/trace.ml`](../test/trace.ml):** a golden-output test. It prints a
  narrated trace, and dune compares it with `trace.expected`. After an intended
  change, check the diff and accept it with `dune promote`.
- **[`test/compile_errors/`](../test/compile_errors):** programs that must *not*
  compile (`set` on derived and const nodes, mixing engines). dune captures the
  compiler's error messages and compares them with `errors.expected`. This is
  how you test guarantees that live in the type system.

## 17. Cheat sheet

| Pattern | Where | In one line |
|---|---|---|
| Module type | `Comparable` | an interface for modules |
| First-class module | `(module Int)` | passing a module as a value |
| Type alias | `'a comparable`, `revision` | a shorter or more meaningful name |
| Locally abstract type | `(type a)` | naming the type a call works on |
| Phantom type | `var`, `derived`, `const` | a compile-time label, no runtime data |
| GADT | `rule`, `computation` | constructors choose their own result type |
| Existential type | `'r` in `Map`, `Any`, `Pack` | "some type, I won't say which" |
| Heterogeneous list | `values`, `inputs` | a list whose type records every element's type |
| Inline record in a GADT | `Bind { ... }` | mutable state inside a constructor |
| Recursive types | `type ... and ...` | types that refer to each other |
| Polymorphic recursion | `type a r.` | recursive calls at different types |
| Generative functor | `Engine ()` | fresh, incompatible types per application |
| Signature sealing | `: ENGINE` | hide everything not listed |
| Guarded pattern | `when ...` | a pattern with an extra condition |
| Thunk | `fun () -> f vx` | postpone a computation |
| `Fun.protect` | `stabilize` | cleanup that always runs |

## 18. Exercises

1. **Per-listener change detection.** Move `notified` from the node into each
   listener entry, so a listener added late still receives the current value on
   the next `stabilize`.
2. **Separate observation from evaluation.** Remove `notify` from `evaluate`.
   Instead, let `stabilize` first evaluate every observed node, then notify in a
   second pass. Listeners then always see a consistent snapshot of the graph.
   Which existing tests change, and why?
3. **Cycle detection.** A `bind` can, through a `ref`, end up depending on
   itself, and `evaluate` then recurses forever. Detect it and raise a helpful
   error.
4. **Statistics.** Add `E.stats ()`, returning how many nodes were recomputed
   and how many were cut off since the last call. The demos count by hand at
   the moment.
5. **Another demo.** Pick a domain you know, such as a form with validation, a
   game's derived state, or pricing rules, and model it with Cascade. Where does
   `bind` help?
