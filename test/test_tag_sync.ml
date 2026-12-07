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
  | Emacs_delete of string

let webids = [ "u"; "s" ]
let tags = [ "unread"; "starred" ]
let webid_gen = Gen.oneof_list webids
let tag_gen = Gen.oneof_list tags

let cmd_gen =
  Gen.oneof_weighted
    [ 4, Gen.map (fun (k, v) -> Toggle (k, v)) (Gen.pair webid_gen tag_gen)
    ; 1, Gen.pure Sync_start
    ; 1, Gen.pure Sync_ok
    ; 1, Gen.pure Sync_fail
    ; 1, Gen.pure Sync_lost
    ; 1, Gen.pure Reload
    ; 1, Gen.map (fun k -> Emacs_delete k) webid_gen
    ]
;;

let cmd_show = function
  | Toggle (w, t) -> Printf.sprintf "Toggle (%S, %S)" w t
  | Sync_start -> "Sync_start"
  | Sync_ok -> "Sync_ok"
  | Sync_fail -> "Sync_fail"
  | Sync_lost -> "Sync_lost"
  | Reload -> "Reload"
  | Emacs_delete w -> Printf.sprintf "Emacs_delete %S" w
;;

type tag_map = (string * string list) list

type world =
  { emacs : tag_map
  ; snapshot : tag_map
  ; pending : Tag_sync.t
  ; in_flight : Tag_sync.request list option
  }

let init =
  let emacs = [ "u", [ "unread" ]; "s", [ "starred" ] ] in
  { emacs; snapshot = emacs; pending = Tag_sync.empty; in_flight = None }
;;

let apply_op (op : Tag_sync.op) tag tags =
  match op with
  | Add -> if List.mem tag tags then tags else tag :: tags
  | Remove -> List.filter (( <> ) tag) tags
;;

(* What Emacs does with a sync request: apply every (tag, op) to every
   webid it lists. *)
let apply (tags : tag_map) (requests : Tag_sync.request list) : tag_map =
  List.fold_left
    (fun acc { Tag_sync.op; tag; webids } ->
       List.fold_left
         (fun acc webid ->
            List.map
              (fun (w, ts) -> if w = webid then w, apply_op op tag ts else w, ts)
              acc)
         acc
         webids)
    tags
    requests
;;

(* What a sync's replies tell the app, as elfeed-web answers: a request
   whose webids all exist is applied (200); a request with an unknown webid
   changes nothing (404), so the app retries it one webid at a time. Returns
   the requests that landed, and the webids Emacs doesn't know. *)
let sync_replies (emacs : tag_map) (sent : Tag_sync.request list)
  : Tag_sync.request list * string list
  =
  let known w = List.mem_assoc w emacs in
  let ok, rejected =
    List.partition (fun (r : Tag_sync.request) -> List.for_all known r.webids) sent
  in
  let singles =
    List.concat_map
      (fun (r : Tag_sync.request) ->
         List.map (fun w -> { r with webids = [ w ] }) r.webids)
      rejected
  in
  let ok_singles, missing =
    List.partition (fun (r : Tag_sync.request) -> known (List.hd r.webids)) singles
  in
  ok @ ok_singles, List.concat_map (fun (r : Tag_sync.request) -> r.webids) missing
;;

let step (world : world) (cmd : cmd) : world =
  match cmd with
  | Toggle (webid, tag) ->
    (* The user flips [tag] on [webid], based on what the app shows. An
         entry that's no longer in the snapshot isn't on screen, so it can't
         be toggled. *)
    (match List.assoc_opt webid world.snapshot with
     | None -> world
     | Some tags_snapshot ->
       let shown = Tag_sync.shown ~webid ~tags_snapshot world.pending in
       let op : Tag_sync.op = if List.mem tag shown then Remove else Add in
       { world with
         pending = Tag_sync.change ~tags_snapshot ~webid ~tag op world.pending
       })
  | Sync_start ->
    (* Send everything pending, unless a sync is already running *)
    (match world.in_flight with
     | Some _ -> world
     | None -> { world with in_flight = Some (Tag_sync.pending world.pending) })
  | Sync_ok ->
    (* Emacs answered every request, and the app got the replies. A request
       with a webid Emacs doesn't know gets a 404 and changes nothing; the
       app then retries it one webid at a time, and drops the changes for
       the webids that 404 again. *)
    (match world.in_flight with
     | None -> world
     | Some sent ->
       let landed, missing = sync_replies world.emacs sent in
       { emacs =
           apply world.emacs landed
           (* The app folds what landed into its snapshot, so the pending
             table and the snapshot move together *)
       ; snapshot = apply world.snapshot landed
       ; pending =
           List.fold_left
             (fun pending webid -> Tag_sync.drop ~webid pending)
             (Tag_sync.ack landed world.pending)
             missing
       ; in_flight = None
       })
  | Sync_fail ->
    (* The request never reached Emacs: the changes stay pending *)
    { world with in_flight = None }
  | Sync_lost ->
    (* Emacs applied the request, but the OK never came back: the changes
       stay pending, and will be sent again *)
    (match world.in_flight with
     | None -> world
     | Some sent ->
       (* Only requests with no unknown webids change anything *)
       let all_known (r : Tag_sync.request) =
         List.for_all (fun w -> List.mem_assoc w world.emacs) r.webids
       in
       { world with
         emacs = apply world.emacs (List.filter all_known sent)
       ; in_flight = None
       })
  | Reload -> { world with snapshot = world.emacs }
  | Emacs_delete webid ->
    (* Only Emacs changes: the app finds out from a 404 when it syncs *)
    { world with emacs = List.remove_assoc webid world.emacs }
;;

(* The model: what the user wants. Start from Emacs's initial tags and flip
   the tag for every Toggle, ignoring everything else. It knows nothing
   about syncing, so it can't have sync bugs. *)
let model_step (tags : tag_map) (cmd : cmd) : tag_map =
  match cmd with
  | Toggle (webid, tag) ->
    List.map
      (fun (w, ts) ->
         if w <> webid
         then w, ts
         else if List.mem tag ts
         then w, apply_op Remove tag ts
         else w, apply_op Add tag ts)
      tags
  | Emacs_delete webid -> List.remove_assoc webid tags
  | Sync_start | Sync_ok | Sync_fail | Sync_lost | Reload -> tags
;;

let model (cmds : cmd list) : tag_map = List.fold_left model_step init.emacs cmds
let run cmds = List.fold_left step init cmds

(* Let any request in flight land, then do one clean sync *)
let finish world = List.fold_left step world [ Sync_ok; Sync_start; Sync_ok ]

let normalize (tags : tag_map) : tag_map =
  List.map (fun (w, ts) -> w, List.sort String.compare ts) tags |> List.sort compare
;;

let show_tag_map (tags : tag_map) =
  Print.list (Print.pair Print.string (Print.list Print.string)) tags
;;

let eventually_consistent =
  Test.make
    ~name:"after a final sync, Emacs has what the user wants, and nothing is pending"
    ~count:1000
    ~print:(Print.list cmd_show)
    (Gen.list cmd_gen)
    (fun cmds ->
       let world = finish (run cmds) in
       let emacs = normalize world.emacs in
       let wanted = normalize (model cmds) in
       (* Every change either landed or was dropped for an unknown entry *)
       let left = Tag_sync.pending world.pending in
       (emacs = wanted
        || Test.fail_reportf
             "Emacs has %s@.but the user wants %s"
             (show_tag_map emacs)
             (show_tag_map wanted))
       && (left = []
           || Test.fail_reportf
                "Still pending after the final sync: %d request(s)"
                (List.length left)))
;;

(* What the app shows for each webid: the snapshot with the pending
   changes applied *)
let displayed (world : world) : tag_map =
  List.map
    (fun (webid, tags_snapshot) ->
       webid, Tag_sync.shown ~webid ~tags_snapshot world.pending)
    world.snapshot
;;

(* After every command, not just at the end, the app shows what the user
   wants. Walks the commands with the world and the model side by side, and
   stops at the first step where they disagree. *)
let always_shows_wanted =
  Test.make
    ~name:"after every command, the app shows what the user wants"
    ~count:1000
    ~print:(Print.list cmd_show)
    (Gen.list cmd_gen)
    (fun cmds ->
       let rec go i world wanted = function
         | [] -> true
         | cmd :: rest ->
           let world = step world cmd
           and wanted = model_step wanted cmd in
           (* The app keeps showing a deleted entry until it reloads: it
               can't know. Compare only the entries the user can still want. *)
           let shown =
             displayed world
             |> List.filter (fun (w, _) -> List.mem_assoc w wanted)
             |> normalize
           and wanted_n = normalize wanted in
           if shown = wanted_n
           then go (i + 1) world wanted rest
           else
             Test.fail_reportf
               "After command %d (%s),@.the app shows %s@.but the user wants %s"
               i
               (cmd_show cmd)
               (show_tag_map shown)
               (show_tag_map wanted_n)
       in
       go 1 init init.emacs cmds)
;;

(* The table survives being stored and sent *)
let round_trip =
  Test.make
    ~name:"of_list (to_list t) is t"
    ~count:1000
    ~print:(Print.list cmd_show)
    (Gen.list cmd_gen)
    (fun cmds ->
       let t = (run cmds).pending in
       Tag_sync.to_list (Tag_sync.of_list (Tag_sync.to_list t)) = Tag_sync.to_list t)
;;

(* The app moves its snapshot the way Emacs applies a request *)
let apply_landed_like_emacs =
  Test.make
    ~name:"apply_landed applies requests like Emacs"
    ~count:1000
    ~print:(Print.list cmd_show)
    (Gen.list cmd_gen)
    (fun cmds ->
       let world = run cmds in
       let requests = Tag_sync.pending world.pending in
       let by_app =
         List.map
           (fun (webid, tags) -> webid, Tag_sync.apply_landed ~webid tags requests)
           world.emacs
       in
       normalize by_app = normalize (apply world.emacs requests))
;;

let tests =
  List.map
    QCheck_alcotest.to_alcotest
    [ eventually_consistent; always_shows_wanted; round_trip; apply_landed_like_emacs ]
;;
