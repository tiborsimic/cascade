(* Written by GitHub Copilot (AI assistant). *)

(* set only accepts var nodes. *)
module E = Cascade.Engine ()

let v = E.create_var (module Int) 1
let d = E.create_map (module Int) succ v
let () = E.set d 5
