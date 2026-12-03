(* Written by GitHub Copilot (AI assistant). *)

(* const nodes cannot be set either. *)
module E = Cascade.Engine ()

let k = E.create_const (module Int) 1
let () = E.set k 5
