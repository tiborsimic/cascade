(* Written by GitHub Copilot (AI assistant). *)

(* Each Engine () creates incompatible node types. *)
module E1 = Cascade.Engine ()
module E2 = Cascade.Engine ()

let v = E1.create_var (module Int) 1
let d = E2.create_map (module Int) succ v
