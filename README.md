# Cascade

*This README, the tests, the demos, the tutorial and the project setup were written
by GitHub Copilot (AI assistant). The engine in `lib/cascade.ml` was written by
the project author.*

A toy computation engine in OCaml, built as a learning project.

Its API is inspired by Jane Street's
[Incremental](https://github.com/janestreet/incremental/blob/master/src/incremental_intf.ml),
though the implementation is different: Cascade pulls values on demand and
checks them against revision timestamps, where Incremental pushes changes
through the graph.

Describe a computation as a graph of nodes. Cascade keeps the results up to
date while the inputs change:

- **Lazy:** `set` computes nothing. Work happens on `evaluate` or `stabilize`.
- **Cached:** a node is recomputed only if one of its inputs changed.
- **Early cutoff:** a node that recomputes to an equal value does not cause
  the nodes that depend on it to recompute.
- **Dynamic dependencies:** `create_bind` picks which node to read based on
  another node's value. Only the picked node is evaluated.
- **Observers:** `on_change` registers listeners, and `stabilize` notifies them
  of real changes. Call `stabilize` on a heartbeat.

```ocaml
module E = Cascade.Engine ()

let price = E.create_var (module Float) 9.99
let qty = E.create_var (module Int) 3
let total = E.create_map2 (module Float) (fun p q -> p *. float q) price qty

let _unsubscribe = E.on_change total (Printf.printf "total: %.2f\n")
let () = E.stabilize ()          (* total: 29.97 *)
let () = E.set qty 4; E.stabilize ()   (* total: 39.96 *)
```

The type system rules out two kinds of misuse at compile time:
- `set` only accepts var nodes. Derived and const nodes are rejected.
- Each `Engine ()` creates its own node types, so nodes from two engines can't
  be mixed.

The API is documented in [`lib/cascade.mli`](lib/cascade.mli).

**New to the code?** [The tutorial](doc/tutorial.md) walks through the
implementation step by step: first-class modules, phantom types, GADTs,
existential types, heterogeneous lists and generative functors, each where the
engine needs it.

## Layout

| Path | Contents |
|---|---|
| `lib/` | The library: `cascade.mli` (API and docs) and `cascade.ml` |
| `doc/tutorial.md` | A step-by-step tutorial explaining the implementation |
| `test/test_cascade.ml` | Assertion tests, grouped into suites |
| `test/trace.ml` | Golden-output test, compared with `trace.expected` |
| `test/compile_errors/` | Programs that must not compile, with their expected error messages |
| `demos/` | Four example programs |

## Requirements

OCaml 5.1 or later and dune 3.0 or later. No other libraries are needed.
`dune fmt` also needs ocamlformat 0.29.0.

## Commands

```sh
dune build                          # build everything
dune test                           # run all tests (silent if nothing changed)
dune test --force                   # run all tests, even if cached
dune promote                        # accept changed trace / error output
dune fmt                            # format with ocamlformat
dune exec demos/spreadsheet.exe     # run a demo (yes, you need .exe on every platform)
```

## Demos

- **`spreadsheet`:** a budget sheet whose screen repaints only the cells that
  changed. Moving money between two expense rows recomputes one formula and
  stops there. The summary cell uses `bind` to show the selected month.
- **`build_system`:** an incremental build in the style of `make`. Editing a
  comment re-parses that one file and compiles nothing. Changing a function
  body doesn't recompile the modules that import it. Each module's imports are read from its source
  and wired up with `bind`.
- **`monitoring`:** a heartbeat loop over live server metrics. Alerts fire only
  when a server's health changes, and paging is silenced during maintenance
  by switching a `bind` to a constant.
- **`golden_records`:** a toy master data management hub that merges three
  systems' copies of a customer into one golden record. It shows equality on
  composite types. Exact equality for raw source records, semantic equality
  (case-insensitive emails, digits-only phones) for published values, and
  values plus lineage for the audit log. A reformatted phone number triggers a
  merge but no publish, and a change of winning system is audited but not
  published.

## Limitations

- **Late listeners:** change detection is per node, not per listener. A
  listener added after the node has already reported a value hears only about
  the next change.
- **No cycle detection:** a `bind` that ends up depending on itself makes
  `evaluate` recurse forever.
- **Single-threaded:** engines are not safe to use from several domains at
  once.
