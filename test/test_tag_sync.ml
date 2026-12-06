(* Model-based tests for Tag_sync: random command sequences run against a
   simulated Emacs, compared with a simple model of what the user wants. *)

open Elfeed_shared
open QCheck2

type cmd =
  | Toggle of string * string
  | Sync_start
  | Sync_ok
  | Sync_fail
  | Sync_lost
  | Reload

let webids = ["u"; "s"]

let tags = ["unread"; "starred"]

let webid_gen = Gen.oneof_list webids

let tag_gen = Gen.oneof_list tags

let cmd_gen =
  Gen.oneof_weighted
    [ (4, Gen.map (fun (k, v) -> Toggle (k, v)) (Gen.pair webid_gen tag_gen))
    ; (1, Gen.pure Sync_start)
    ; (1, Gen.pure Sync_ok)
    ; (1, Gen.pure Sync_fail)
    ; (1, Gen.pure Sync_lost)
    ; (1, Gen.pure Reload) ]

let cmd_show = function
  | Toggle (w, t) ->
      Printf.sprintf "Toggle (%S, %S)" w t
  | Sync_start ->
      "Sync_start"
  | Sync_ok ->
      "Sync_ok"
  | Sync_fail ->
      "Sync_fail"
  | Sync_lost ->
      "Sync_lost"
  | Reload ->
      "Reload"

type tag_map = (string * string list) list

type world =
  { emacs: tag_map
  ; snapshot: tag_map
  ; pending: Tag_sync.t
  ; in_flight: Tag_sync.request list option }

let init =
  let emacs = [("u", ["unread"]); ("s", ["starred"])] in
  {emacs; snapshot= emacs; pending= Tag_sync.empty; in_flight= None}

let apply_op (op : Tag_sync.op) tag tags =
  match op with
  | Add ->
      if List.mem tag tags then tags else tag :: tags
  | Remove ->
      List.filter (( <> ) tag) tags

(* What Emacs does with a sync request: apply every (tag, op) to every
   webid it lists. *)
let apply (tags : tag_map) (requests : Tag_sync.request list) : tag_map =
  List.fold_left
    (fun acc {Tag_sync.op; tag; webids} ->
      List.fold_left
        (fun acc webid ->
          List.map
            (fun (w, ts) ->
              if w = webid then (w, apply_op op tag ts) else (w, ts) )
            acc )
        acc webids )
    tags requests

let step (world : world) (cmd : cmd) : world =
  match cmd with
  | Toggle (webid, tag) ->
      (* The user flips [tag] on [webid], based on what the app shows *)
      let tags_snapshot = List.assoc webid world.snapshot in
      let shown = Tag_sync.shown ~webid ~tags_snapshot world.pending in
      let op : Tag_sync.op = if List.mem tag shown then Remove else Add in
      { world with
        pending= Tag_sync.change ~tags_snapshot ~webid ~tag op world.pending }
  | Sync_start -> (
    (* Send everything pending, unless a sync is already running *)
    match world.in_flight with
    | Some _ ->
        world
    | None ->
        {world with in_flight= Some (Tag_sync.pending world.pending)} )
  | Sync_ok -> (
    (* Emacs applied the request, and the app got the OK *)
    match world.in_flight with
    | None ->
        world
    | Some sent ->
        { emacs=
            apply world.emacs sent
            (* The app folds what landed into its snapshot, so the pending
             table and the snapshot move together *)
        ; snapshot= apply world.snapshot sent
        ; pending= Tag_sync.ack sent world.pending
        ; in_flight= None } )
  | Sync_fail ->
      (* The request never reached Emacs: the changes stay pending *)
      {world with in_flight= None}
  | Sync_lost -> (
    (* Emacs applied the request, but the OK never came back: the changes
       stay pending, and will be sent again *)
    match world.in_flight with
    | None ->
        world
    | Some sent ->
        {world with emacs= apply world.emacs sent; in_flight= None} )
  | Reload ->
      {world with snapshot= world.emacs}

(* The model: what the user wants. Start from Emacs's initial tags and flip
   the tag for every Toggle, ignoring everything else. It knows nothing
   about syncing, so it can't have sync bugs. *)
let model_step (tags : tag_map) (cmd : cmd) : tag_map =
  match cmd with
  | Toggle (webid, tag) ->
      List.map
        (fun (w, ts) ->
          if w <> webid then (w, ts)
          else if List.mem tag ts then (w, apply_op Remove tag ts)
          else (w, apply_op Add tag ts) )
        tags
  | Sync_start | Sync_ok | Sync_fail | Sync_lost | Reload ->
      tags

let model (cmds : cmd list) : tag_map =
  List.fold_left model_step init.emacs cmds

let run cmds = List.fold_left step init cmds

(* Let any request in flight land, then do one clean sync *)
let finish world = List.fold_left step world [Sync_ok; Sync_start; Sync_ok]

let normalize (tags : tag_map) : tag_map =
  List.map (fun (w, ts) -> (w, List.sort String.compare ts)) tags
  |> List.sort compare

let show_tag_map (tags : tag_map) =
  Print.list (Print.pair Print.string (Print.list Print.string)) tags

let eventually_consistent =
  Test.make ~name:"after a final sync, Emacs has what the user wants"
    ~count:1000 ~print:(Print.list cmd_show) (Gen.list cmd_gen) (fun cmds ->
      let emacs = normalize (finish (run cmds)).emacs in
      let wanted = normalize (model cmds) in
      emacs = wanted
      || Test.fail_reportf "Emacs has %s@.but the user wants %s"
           (show_tag_map emacs) (show_tag_map wanted) )

(* What the app shows for each webid: the snapshot with the pending
   changes applied *)
let displayed (world : world) : tag_map =
  List.map
    (fun (webid, tags_snapshot) ->
      (webid, Tag_sync.shown ~webid ~tags_snapshot world.pending) )
    world.snapshot

(* After every command, not just at the end, the app shows what the user
   wants. Walks the commands with the world and the model side by side, and
   stops at the first step where they disagree. *)
let always_shows_wanted =
  Test.make ~name:"after every command, the app shows what the user wants"
    ~count:1000 ~print:(Print.list cmd_show) (Gen.list cmd_gen) (fun cmds ->
      let rec go i world wanted = function
        | [] ->
            true
        | cmd :: rest ->
            let world = step world cmd and wanted = model_step wanted cmd in
            let shown = normalize (displayed world)
            and wanted_n = normalize wanted in
            if shown = wanted_n then go (i + 1) world wanted rest
            else
              Test.fail_reportf
                "After command %d (%s),@.the app shows %s@.but the user wants \
                 %s"
                i (cmd_show cmd) (show_tag_map shown) (show_tag_map wanted_n)
      in
      go 1 init init.emacs cmds )

let tests =
  List.map QCheck_alcotest.to_alcotest
    [eventually_consistent; always_shows_wanted]
