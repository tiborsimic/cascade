(* Written by GitHub Copilot (AI assistant). *)

(* Demo: golden records in a (toy) master data management system.

   Three systems keep their own copy of customer #42: the CRM, Billing and
   the web shop. They disagree on formatting, and sometimes on facts. The MDM
   hub merges them into one "golden record" with survivorship rules, keeps an
   audit log of where each field came from, and publishes the result to
   downstream systems.

   The point of the demo is equality on composite types. The engine decides
   what counts as a change by calling each node's [equal], so we build
   equalities field by field, and pick a different one for each purpose:

   - source records: exact equality, so every edit is stored, even a
     formatting one;
   - published values: semantic equality, so "Jane.Doe@Example.com" equals
     "jane.doe@example.com" and "(555) 010-2000" equals "555-010-2000";
   - the golden record: semantic values *and* lineage, so the audit log sees
     a change of winning system even when the value stays the same. *)

module E = Cascade.Engine ()

(* ---------- field equalities ---------- *)

let normalize s = String.lowercase_ascii (String.trim s)

module Email = struct
  type t = string

  (* Case-insensitive, ignoring surrounding spaces. *)
  let equal a b = String.equal (normalize a) (normalize b)
end

module Phone = struct
  type t = string

  let digits s =
    String.to_seq s
    |> Seq.filter (fun c -> c >= '0' && c <= '9')
    |> String.of_seq

  (* Only the digits matter: "(555) 010-2000" = "555-010-2000". *)
  let equal a b = String.equal (digits a) (digits b)
end

module Address = struct
  type t = { street : string; city : string; zip : string }

  (* A record compared field by field, each field case-insensitively. *)
  let equal a b =
    String.equal (normalize a.street) (normalize b.street)
    && String.equal (normalize a.city) (normalize b.city)
    && String.equal (normalize a.zip) (normalize b.zip)

  let to_string a = Printf.sprintf "%s, %s %s" a.street a.zip a.city
end

(* ---------- source records: exact equality ---------- *)

type origin = Crm | Billing | Web | Steward

let string_of_origin = function
  | Crm -> "crm"
  | Billing -> "billing"
  | Web -> "web"
  | Steward -> "steward"

module Record = struct
  type t = {
    updated : int; (* day of the last change in the source system *)
    name : string option;
    email : string option;
    phone : string option;
    address : Address.t option;
  }

  (* Plain data (strings, ints and options; no functions, no floats), so the
     built-in structural equality is safe here. It is also exact, which is
     what we want for raw data: a reformatted phone number is a real edit. *)
  let equal : t -> t -> bool = ( = )
end

(* ---------- the golden record: values plus lineage ---------- *)

type 'a sourced = { value : 'a; origin : origin }

(* An equality combinator: given an equality on values, build one on sourced
   values that also requires the same winning system. *)
let sourced_equal equal a b = equal a.value b.value && a.origin = b.origin

module Golden = struct
  type t = {
    name : string sourced option;
    email : Email.t sourced option;
    phone : Phone.t sourced option;
    address : Address.t sourced option;
  }

  let equal a b =
    Option.equal (sourced_equal String.equal) a.name b.name
    && Option.equal (sourced_equal Email.equal) a.email b.email
    && Option.equal (sourced_equal Phone.equal) a.phone b.phone
    && Option.equal (sourced_equal Address.equal) a.address b.address
end

(* What downstream systems receive: the values, without lineage. *)
module Customer = struct
  type t = {
    name : string option;
    email : Email.t option;
    phone : Phone.t option;
    address : Address.t option;
  }

  let equal a b =
    Option.equal String.equal a.name b.name
    && Option.equal Email.equal a.email b.email
    && Option.equal Phone.equal a.phone b.phone
    && Option.equal Address.equal a.address b.address

  let of_golden (g : Golden.t) =
    let value s = s.value in
    {
      name = Option.map value g.name;
      email = Option.map value g.email;
      phone = Option.map value g.phone;
      address = Option.map value g.address;
    }
end

(* The data steward's manual correction, if any. *)
module Override = struct
  type t = Email.t option

  let equal = Option.equal Email.equal
end

(* ---------- survivorship rules ---------- *)

let merges = ref 0

(* The first system in [order] that has a value wins. *)
let by_trust order pick =
  List.find_map
    (fun (origin, r) -> Option.map (fun value -> { value; origin }) (pick r))
    order

(* The most recently updated system that has a value wins; ties go to the
   more trusted system, because the sort is stable. *)
let most_recent order pick =
  order
  |> List.filter_map (fun (origin, (r : Record.t)) ->
      Option.map (fun value -> (r.updated, { value; origin })) (pick r))
  |> List.stable_sort (fun (a, _) (b, _) -> Int.compare b a)
  |> function
  | [] -> None
  | (_, winner) :: _ -> Some winner

let merge crm billing web override : Golden.t =
  incr merges;
  let trust = [ (Crm, crm); (Billing, billing); (Web, web) ] in
  let mailing = [ (Billing, billing); (Crm, crm); (Web, web) ] in
  {
    name = by_trust trust (fun r -> r.Record.name);
    email =
      (match override with
      | Some e -> Some { value = e; origin = Steward }
      | None -> most_recent trust (fun r -> r.Record.email));
    phone = by_trust mailing (fun r -> r.Record.phone);
    address = by_trust mailing (fun r -> r.Record.address);
  }

(* ---------- the graph ---------- *)

let elm_street =
  { Address.street = "12 Elm St."; city = "Springfield"; zip = "01101" }

let crm =
  E.create_var
    (module Record)
    {
      updated = 10;
      name = Some "Jane Doe";
      email = None;
      phone = Some "555 010 2000";
      address = Some { elm_street with street = "12 Elm Street" };
    }

let billing =
  E.create_var
    (module Record)
    {
      updated = 5;
      name = Some "J. Doe";
      email = Some "Jane.Doe@Example.com";
      phone = Some "555-010-2000";
      address = Some elm_street;
    }

let web =
  E.create_var
    (module Record)
    {
      updated = 12;
      name = None;
      email = Some "jane.doe@example.com";
      phone = None;
      address = None;
    }

let override = E.create_var (module Override) None

let golden =
  E.create_map_n
    (module Golden)
    (fun E.[ c; b; w; o ] -> merge c b w o)
    E.[ crm; billing; web; override ]

(* Note: semantic equality decides whether a change is *reported*, not
   whether the cached value is replaced. When Billing reformats the phone,
   the merge stores "(555) 010-2000", but nothing is published, because it
   equals the old number. The new formatting reaches downstream systems with
   the next real change (Jane's move, in the run below). *)
let published = E.create_map (module Customer) Customer.of_golden golden

(* ---------- listeners ---------- *)

let audits = ref 0
let publishes = ref 0

let show_sourced to_string = function
  | None -> "-"
  | Some s ->
      Printf.sprintf "%s (%s)" (to_string s.value) (string_of_origin s.origin)

(* The audit log records, per field, what changed: the value, the winning
   system, or both. It keeps the last golden record it saw to compare. *)
let audit_log =
  let last = ref None in
  fun (g : Golden.t) ->
    incr audits;
    let entry label equal to_string before after =
      if not (Option.equal (sourced_equal equal) before after) then
        Printf.printf "    audit    %-8s %s -> %s\n" label
          (show_sourced to_string before)
          (show_sourced to_string after)
    in
    let before : Golden.t =
      Option.value !last
        ~default:
          Golden.{ name = None; email = None; phone = None; address = None }
    in
    entry "name" String.equal Fun.id before.name g.name;
    entry "email" Email.equal Fun.id before.email g.email;
    entry "phone" Phone.equal Fun.id before.phone g.phone;
    entry "address" Address.equal Address.to_string before.address g.address;
    last := Some g

let publish (c : Customer.t) =
  incr publishes;
  let show = Option.value ~default:"-" in
  Printf.printf "    publish  %s | %s | %s | %s\n" (show c.name) (show c.email)
    (show c.phone)
    (show (Option.map Address.to_string c.address))

let () =
  let _unsubscribe : Cascade.unsubscribe = E.on_change golden audit_log in
  let _unsubscribe : Cascade.unsubscribe = E.on_change published publish in
  ()

(* ---------- what happens over a month ---------- *)

let update node f = E.set node (f (E.evaluate node))

let step description change =
  Printf.printf "\n> %s\n" description;
  change ();
  merges := 0;
  audits := 0;
  publishes := 0;
  E.stabilize ();
  let count n one many =
    Printf.sprintf "%d %s" n (if n = 1 then one else many)
  in
  Printf.printf "  (%s, %s, %s)\n"
    (count !merges "merge" "merges")
    (count !audits "audit" "audits")
    (count !publishes "publish" "publishes")

let () =
  step "initial load" ignore;
  step "CRM nightly resync sends an identical record" (fun () ->
      update crm Fun.id);
  step "Billing reformats the phone: 555-010-2000 -> (555) 010-2000" (fun () ->
      update billing (fun r -> { r with phone = Some "(555) 010-2000" }));
  step "Billing sends an invoice (record touched on day 20)" (fun () ->
      update billing (fun r -> { r with updated = 20 }));
  step "Jane moves; the CRM is updated first, on day 25" (fun () ->
      update crm (fun r ->
          {
            r with
            updated = 25;
            address =
              Some
                { street = "7 Oak Avenue"; city = "Shelbyville"; zip = "01202" };
          }));
  step "Billing catches up with the move on day 26" (fun () ->
      update billing (fun r ->
          {
            r with
            updated = 26;
            address =
              Some
                { street = "7 Oak Ave."; city = "Shelbyville"; zip = "01202" };
          }));
  step "A data steward sets her preferred email by hand" (fun () ->
      E.set override (Some "jane@doe.family"));
  step "The web shop sends a newer email in capitals (day 30)" (fun () ->
      update web (fun r ->
          { r with updated = 30; email = Some "JANE.DOE@EXAMPLE.COM" }))
