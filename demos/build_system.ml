(* Written by GitHub Copilot (AI assistant). *)

(* Demo: an incremental build system.

   Each source file is an input cell. From it we derive, per module:

     source --> parse (strip comments) --> interface (its "val" lines)
            \-> imports
     compile = parse + interfaces of the imported modules
     link    = all compiled objects

   Two things make this better than plain timestamps (like make):

   - Early cutoff: editing a comment changes the source but not the parsed
     code, so nothing downstream rebuilds. Editing a function body changes
     the module's object but not its interface, so modules that import it
     are not recompiled.

   - Dynamic dependencies (bind): a module's imports are read from its own
     source. When they change, compile switches to the new set of
     interfaces, and stops reacting to modules it no longer imports. *)

module E = Cascade.Engine ()

module Strings = struct
  type t = string list

  let equal = List.equal String.equal
end

let lines s = String.split_on_char '\n' s |> List.map String.trim
let short_hash s = String.sub (Digest.to_hex (Digest.string s)) 0 8
let work = ref 0

let step_log what name =
  incr work;
  Printf.printf "    %-9s %s\n" what name

(* ---------- per-module rules ---------- *)

type modul = {
  name : string;
  source : (string, Cascade.var) E.node;
  interface : (string, Cascade.derived) E.node;
  parsed : (string, Cascade.derived) E.node;
  imports : (string list, Cascade.derived) E.node;
}

let modules : (string, modul) Hashtbl.t = Hashtbl.create 8

let add_module name text =
  let source = E.create_var (module String) text in
  let parsed =
    E.create_map
      (module String)
      (fun src ->
        step_log "parse" (name ^ ".ml");
        lines src
        |> List.filter (fun l -> l <> "" && l.[0] <> '#')
        |> String.concat "\n")
      source
  in
  let interface =
    E.create_map
      (module String)
      (fun code ->
        lines code
        |> List.filter (String.starts_with ~prefix:"val ")
        |> String.concat "\n")
      parsed
  in
  let imports =
    E.create_map
      (module Strings)
      (fun code ->
        lines code
        |> List.filter_map (fun l ->
            match String.split_on_char ' ' l with
            | [ "open"; m ] -> Some m
            | _ -> None)
        |> List.sort_uniq String.compare)
      parsed
  in
  Hashtbl.replace modules name { name; source; interface; parsed; imports }

let find name = Hashtbl.find modules name

(* compile depends on this module's code and on the interfaces of whatever
   it imports right now: a bind over the imports. *)
let compile m =
  E.create_bind
    (module String)
    m.imports
    (fun deps ->
      Printf.printf "    %-9s %s now depends on [%s]\n" "deps" m.name
        (String.concat "; " deps);
      E.Any
        (E.create_map_list
           (module String)
           (fun inputs ->
             step_log "compile" m.name;
             short_hash (String.concat "\n--\n" inputs))
           (E.Any m.parsed :: List.map (fun d -> E.Any (find d).interface) deps)))

(* ---------- the project ---------- *)

let () =
  add_module "util"
    {|# string helpers
val shout : string -> string
let shout s = String.uppercase_ascii s|};
  add_module "parser"
    {|open util
val parse : string -> string list
let parse s = String.split_on_char ' ' (shout s)|};
  add_module "main"
    {|open parser
open util
let () = List.iter print_endline (parse "hello world")|}

let objects =
  List.map (fun n -> (n, compile (find n))) [ "util"; "parser"; "main" ]

let app =
  E.create_map_list
    (module String)
    (fun objs ->
      step_log "link" "app";
      short_hash (String.concat "" objs))
    (List.map (fun (_, o) -> E.Any o) objects)

let _unsubscribe : Cascade.unsubscribe =
  E.on_change app (fun h -> Printf.printf "    => app binary %s\n" h)

(* ---------- edit, rebuild, repeat ---------- *)

let edit name f =
  let m = find name in
  E.set m.source (f (E.evaluate m.source))

(* Replaces every line equal to [sub] with [by]. *)
let replace ~sub ~by s =
  String.split_on_char '\n' s
  |> List.map (fun l -> if l = sub then by else l)
  |> String.concat "\n"

let build description change =
  Printf.printf "\n> %s\n" description;
  change ();
  work := 0;
  E.stabilize ();
  Printf.printf "  (%d build step%s)\n" !work (if !work = 1 then "" else "s")

let () =
  build "initial build" ignore;
  build "nothing changed" ignore;
  build "edit a comment in util.ml" (fun () ->
      edit "util" (replace ~sub:"# string helpers" ~by:"# helpers for strings"));
  build "change the body of util.shout (interface unchanged)" (fun () ->
      edit "util"
        (replace ~sub:"let shout s = String.uppercase_ascii s"
           ~by:"let shout s = String.uppercase_ascii s ^ \"!\""));
  build "add a function to util's interface" (fun () ->
      edit "util" (fun s ->
          s
          ^ "\n\
             val whisper : string -> string\n\
             let whisper = String.lowercase_ascii"));
  build "main.ml stops importing util" (fun () ->
      edit "main" (replace ~sub:"open util" ~by:""));
  build "change util's interface again (main no longer cares)" (fun () ->
      edit "util" (fun s ->
          s ^ "\nval nothing : unit -> unit\nlet nothing () = ()"))
