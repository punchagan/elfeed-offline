open Brr
module Fetch = Brr_io.Fetch
module Message = Brr_io.Message
module Sw = Brr_webworkers.Service_worker
open Elfeed_offline_web
open Util
open Nav
module Msg = Elfeed_shared.Elfeed_message
open Brr_lwd

(* Also refilter when the opened entry changes, to drop the previously opened
   one if it no longer matches the query *)
let entries_doc =
  Lwd.map2 (Lwd.get State.update_entries) (Lwd.get State.state.opened) ~f:(fun _ _ -> ())
;;

(* Recompute the shown tags of every loaded entry from its snapshot and the
   pending changes *)
let apply_tag_updates () =
  Hashtbl.filter_map_inplace
    (fun _ e -> Some (Entry.update_entry_tags ~state:State.state e))
    State.state.entries
;;

let refilter_entries () =
  (* Re-filter results based on updated tags and current query *)
  let query = Lwd.peek State.state.search_query in
  let matching =
    State.state.results
    |> List.filter_map (fun webid -> Hashtbl.find_opt State.state.entries webid)
    |> Offline_search.filter_results ~query
    |> List.map (fun (e : State.entry) -> e.webid)
  in
  (* Keep the opened entry where it is, even if it no longer matches *)
  let opened = Lwd.peek State.state.opened in
  let visible_entries =
    State.state.results
    |> List.filter (fun webid -> Some webid = opened || List.mem webid matching)
  in
  State.state.results <- visible_entries;
  Lwd.set State.state.visible_entries visible_entries
;;

let update_selected_index () =
  let results = State.state.results in
  let selected =
    match Option.bind (Lwd.peek State.state.opened) (Selection.index_of results) with
    | Some i -> Some i
    | None ->
      Selection.clamp ~n:(List.length results) (Lwd.peek State.state.selected_index)
  in
  Util.set_if_changed State.state.selected_index selected
;;

let update_status () =
  let n = List.length State.state.results in
  let status = "found " ^ string_of_int n ^ " items" in
  set_status status
;;

(* How many tag changes haven't reached Emacs yet. Its own line, so search
   statuses don't overwrite it; hidden when there are none. *)
let update_pending_tags () =
  let el = get_element_by_id_exn "pending-tags" in
  let n = List.length (Elfeed_shared.Tag_sync.to_list State.state.pending_tags) in
  if n = 0
  then El.set_at (Jstr.v "hidden") (Some Jstr.empty) el
  else (
    El.set_at (Jstr.v "hidden") None el;
    set_text
      el
      (if n = 1
       then "1 tag change waiting to sync"
       else Printf.sprintf "%d tag changes waiting to sync" n))
;;

let update_entries () =
  let root = Lwd.observe entries_doc in
  let render () =
    Lwd.quick_sample root;
    apply_tag_updates ();
    refilter_entries ();
    update_selected_index ();
    update_status ();
    update_pending_tags ()
  in
  Lwd.set_on_invalidate root (fun _ ->
    G.request_animation_frame (fun _ -> render ()) |> ignore);
  render ()
;;

let results_sidebar_doc : Elwd.t Lwd.t =
  let children : El.t Lwd_seq.t Lwd.t =
    Lwd.map2
      (Lwd.get State.state.visible_entries)
      (Lwd.get State.state.selected_index)
      ~f:(fun visible_ids selected_idx ->
        visible_ids
        |> List.mapi (fun idx webid ->
          let is_selected =
            match selected_idx with
            | Some i -> i = idx
            | None -> false
          in
          is_selected, webid)
        |> List.filter_map (fun (is_selected, webid) ->
          match Hashtbl.find_opt State.state.entries webid with
          | Some entry -> Entry.make_entry ~is_selected entry |> Option.some
          | None -> None)
        |> Lwd_seq.of_list)
  in
  (* container for results; children are reactive *)
  Elwd.div ~at:[ `P (At.class' (Jstr.v "results")) ] [ `S children ]
;;

let scroll_to_selected_entry () =
  El.find_first_by_selector (Jstr.v ".entry.selected")
  |> function
  | Some el -> El.scroll_into_view ~align_v:`Center ~behavior:`Smooth el
  | None -> ()
;;

let mount_into (host : El.t) (doc : Elwd.t Lwd.t) =
  let root = Lwd.observe doc in
  let prev_selected = ref None in
  let render () =
    El.set_children host [ Lwd.quick_sample root ];
    if Lwd.peek State.state.selected_index <> !prev_selected
    then (
      prev_selected := Lwd.peek State.state.selected_index;
      scroll_to_selected_entry ())
  in
  Lwd.set_on_invalidate root (fun _ ->
    G.request_animation_frame (fun _ -> render ()) |> ignore);
  render ()
;;

let prefetch_top_n ?(n = 30) _click_evt =
  let hashes =
    State.state.results
    |> List.take n
    |> List.filter_map (fun webid -> Hashtbl.find_opt State.state.entries webid)
    |> List.map (fun (e : State.entry) -> e.content_hash)
  in
  if
    Msg.request_prefetch
      ~notify:true
      ~notify_last_update:false
      ~prefetch_search:true
      hashes
  then ()
  else set_status "No service worker found."
;;

let confirm_cache_delete _click_evt =
  let confirm = Jv.get Jv.global "confirm" in
  let msg = "Are you sure you want to clear the offline cache?" in
  let ok = Jv.call confirm "call" [| Jv.undefined; Jv.of_string msg |] |> Jv.to_bool in
  if ok
  then (
    let container = Sw.Container.of_navigator G.navigator in
    match Sw.Container.controller container with
    | Some w ->
      let worker = Sw.as_worker w in
      let msg = Msg.Delete_cache |> Msg.to_jv in
      Brr_webworkers.Worker.post worker msg;
      set_status "Requested cache deletion."
    | None -> set_status "No service worker found.")
  else ()
;;

let request_offline_tags () =
  let container = Sw.Container.of_navigator G.navigator in
  match Sw.Container.controller container with
  | Some w ->
    let worker = Sw.as_worker w in
    let msg = Msg.Offline_tags_request |> Msg.to_jv in
    Brr_webworkers.Worker.post worker msg
  | None ->
    Console.log [ Jv.of_string "No service worker found when requesting offline tags." ]
;;

(* The query of the results being shown *)
let shown_query = ref None

let update_app_state ~query data =
  let _entries =
    data |> Jv.to_jv_list |> List.filter (Jv.has "content") |> List.map Entry.entry_of_jv
  in
  List.iter
    (fun (e : State.entry) -> Hashtbl.replace State.state.entries e.webid e)
    _entries;
  let new_results = List.map (fun (e : State.entry) -> e.webid) _entries in
  let results =
    match Lwd.peek State.state.opened with
    | Some opened when !shown_query = Some query ->
      (* The same query reloaded, e.g. with fresh results from Emacs: keep
           your place *)
      Selection.keep_opened ~old_results:State.state.results ~new_results opened
    | _ ->
      (* A new query: start at the top, unless the opened entry is in it *)
      if !shown_query <> Some query
      then Util.set_if_changed State.state.selected_index None;
      new_results
  in
  shown_query := Some query;
  State.state.results <- results;
  State.bump_update_entries ()
;;

let display_results ~is_current ~query response =
  let open Fut.Result_syntax in
  let* data = response |> Fetch.Response.as_body |> Fetch.Body.json in
  (* Skip it if a newer search started while this one was in flight *)
  if is_current ()
  then (
    (* NOTE: We are always using offline search, since we are being
         cache-first now. This means any discrepancies between the two searches
         are more likely to be user visible than before. *)
    update_app_state ~query data;
    match Lwd.peek State.state.opened with
    | Some webid ->
      (* Keep the entry open unless we don't have it's data *)
      if not (Hashtbl.mem State.state.entries webid) then Actions.close_entry ()
    | None -> ());
  Fut.ok ()
;;

(* Counts searches, so that only the latest one's response is shown. *)
let search_count = ref 0

let do_search ~is_current =
  let base = "/elfeed/search?q=" |> Jstr.of_string in
  let q = Lwd.peek State.state.search_query |> Jstr.of_string in
  match q |> Uri.encode_component with
  | Error e ->
    let msg =
      e |> Jv.Error.message |> Jstr.to_string |> Printf.sprintf "Search aborted: %s"
    in
    msg |> Jstr.v |> Jv.Error.v |> Fut.error
  | Ok s ->
    let open Fut.Result_syntax in
    let url = Jstr.append base s in
    let resp = Fetch.url url in
    let* response = resp in
    let status = Fetch.Response.status response in
    (match status with
     | 200 -> display_results ~is_current ~query:(Jstr.to_string q) response
     | 401 -> Fut.error (Jv.Error.v (Jstr.v "Unauthorized: The server requires a login"))
     | 500 | 403 (* Emacs elfeed server stopped, but httpd running *) ->
       Fut.error (Jv.Error.v (Jstr.v "Is the Elfeed web server running?"))
     | _ ->
       Fut.error
         (Jv.Error.v (Jstr.v "offline or backend unavailable & no cache data found")))
;;

let search () =
  incr search_count;
  let count = !search_count in
  let is_current () = count = !search_count in
  set_status "searching ...";
  Fut.await (do_search ~is_current) (fun r ->
    match r with
    | _ when not (is_current ()) -> ()
    | Error e ->
      e
      |> Jv.Error.message
      |> Jstr.to_string
      |> Printf.sprintf "Search failed: %s"
      |> set_status
    | _ ->
      (* Prefetch the content for the entries on every successful search *)
      Console.log [ Jv.of_string "Prefetching content for search results..." ];
      let hashes =
        State.state.results
        |> List.filter_map (fun webid -> Hashtbl.find_opt State.state.entries webid)
        |> List.map (fun (e : State.entry) -> e.content_hash)
      in
      Msg.request_prefetch
        ~notify:false
        ~notify_last_update:false
        ~prefetch_search:false
        hashes
      |> ignore;
      ())
;;

let on_message e =
  let data = e |> Ev.as_type |> Message.Ev.data in
  match Msg.of_jv data with
  | exception Msg.Parse_error _ ->
    Console.log [ Jv.of_string "Failed to parse message received in app.ml"; data ]
  | Prefetch_started { total } -> set_status (Printf.sprintf "Starting… 0/%d" total)
  | Prefetch_done { total } -> set_status (Printf.sprintf "Saved %d items." total)
  | Prefetch_progress { done_; total } ->
    set_status (Printf.sprintf "Saving… %d/%d" done_ total)
  | Prefetch_error { msg } -> set_status (Printf.sprintf "Error: %s" msg)
  | Search_update { delay } ->
    if delay < 0.75
    then
      (* When the previous response was probably not "read" by the user,
           automatically update the UI. *)
      search ()
    else set_status "UPDATED results available. Submit search to see updated results."
  | Cache_cleared status ->
    if status
    then (
      Heartbeat.set_last_update 0.0;
      set_status "Offline cache cleared.")
    else set_status "Failed to clear offline cache."
  | Pending_tags { pending; landed } ->
    State.state.pending_tags <- Elfeed_shared.Tag_sync.of_list pending;
    (* What Emacs confirmed is part of the snapshot now *)
    Hashtbl.filter_map_inplace
      (fun webid (e : State.entry) ->
         Some
           { e with
             tags_snapshot =
               Elfeed_shared.Tag_sync.apply_landed ~webid e.tags_snapshot landed
           })
      State.state.entries;
    State.bump_update_entries ()
  | Set_last_update { timestamp } ->
    Heartbeat.set_last_update timestamp;
    (match Ptime.of_float_s timestamp with
     | Some pt ->
       let fmt = Ptime.to_rfc3339 pt in
       let msg = Printf.sprintf "Prefetched content from Elfeed last update at %s" fmt in
       set_status msg
     | None -> ())
  | Prefetch_request _
  | Delete_cache
  | Tag_changes _
  | Offline_tags_request
  | Synchronize_tags ->
    Console.warn [ Jv.of_string "Received unexpected message from SW in app.ml"; data ];
    ()
;;

let mark_all_as_read _ =
  Actions.Tags.change
    (List.map
       (fun webid -> webid, "unread", Elfeed_shared.Tag_sync.Remove)
       State.state.results)
;;

let confirm_mark_all_as_read evt =
  Ev.prevent_default evt;
  Ev.stop_propagation evt;
  let confirm = Jv.get Jv.global "confirm" in
  let prompt = Jv.get Jv.global "prompt" in
  match List.length State.state.results with
  | 0 -> set_status "No entries to mark as read."
  | n when n < 10 ->
    let msg = Printf.sprintf "Mark all %d entries as read?" n in
    let ok = Jv.call confirm "call" [| Jv.undefined; Jv.of_string msg |] |> Jv.to_bool in
    if ok then mark_all_as_read () else ()
  | n ->
    let msg =
      Printf.sprintf "Mark all entries %d as read? Type READ-%d below to confirm." n n
    in
    let user_input =
      Jv.call prompt "call" [| Jv.undefined; Jv.of_string msg |] |> Jv.to_string
    in
    let expected_input = Printf.sprintf "READ-%d" n in
    if String.equal user_input expected_input
    then mark_all_as_read ()
    else set_status "Mark all as read cancelled."
;;

let search_add_remove_starred evt = Util.toggle_query_term (Jstr.v "+starred")
let search_add_remove_unread evt = Util.toggle_query_term (Jstr.v "+unread")

let setup_handlers () =
  (* Hook up keyboard nav handler *)
  Keyboard_nav.setup_keyboard_handlers ();
  (* Hook up hashchange so that history works correctly *)
  Ev.listen
    Ev.hashchange
    (fun _e -> Location.set_state_from_location_hash ())
    (Window.as_target G.window)
  |> ignore;
  (* Hook up search-form submit event handler *)
  let form_el = get_element_by_id_exn "search-form" in
  let submit = Ev.Type.create (Jstr.v "submit") in
  Ev.listen
    submit
    (fun e ->
       Ev.prevent_default e;
       (* NOTE: We always set the variable here, since we want to allow firing
         searches with the same query to display updated data. *)
       Lwd.set State.state.search_query (get_query () |> Jstr.to_string))
    (El.as_target form_el)
  |> ignore;
  (* Hook up save-offline btn click handler *)
  let n = 100 in
  let offline_btn_el = get_element_by_id_exn "save-offline" in
  Ev.listen Ev.click (prefetch_top_n ~n) (El.as_target offline_btn_el) |> ignore;
  (* Hook up clear-cache btn click handler *)
  let clear_cache_btn_el = get_element_by_id_exn "clear-cache" in
  Ev.listen Ev.click confirm_cache_delete (El.as_target clear_cache_btn_el) |> ignore;
  (* Hook up mark-all-read btn click handler *)
  let mark_all_read_btn_el = get_element_by_id_exn "mark-all-read" in
  Ev.listen Ev.click confirm_mark_all_as_read (El.as_target mark_all_read_btn_el)
  |> ignore;
  (* Hook up toggle-starred btn click handler *)
  let toggle_starred_btn_el = get_element_by_id_exn "toggle-starred" in
  Ev.listen Ev.click search_add_remove_starred (El.as_target toggle_starred_btn_el)
  |> ignore;
  (* Hook up toggle-unread btn click handler *)
  let toggle_unread_btn_el = get_element_by_id_exn "toggle-unread" in
  Ev.listen Ev.click search_add_remove_unread (El.as_target toggle_unread_btn_el)
  |> ignore;
  (* Hook up handlers for nav buttons *)
  setup_nav_handlers ();
  (* Hook up message listener  *)
  let container = Sw.Container.of_navigator G.navigator in
  match Ev.listen Message.Ev.message on_message (Sw.Container.as_target container) with
  | _ -> ()
  | exception Jv.Error _ -> set_status "Failed to setup service worker!"
;;

let hookup_reading_mode () =
  let root = State.state.reading |> Lwd.get |> Lwd.observe in
  let render () =
    let is_reading = Lwd.quick_sample root in
    Document.body G.document |> El.set_class (Jstr.of_string "reading") is_reading;
    (* Set focus to iframe for arrow keys, etc to work for navigation *)
    let content_el = get_element_by_id_exn "content" in
    El.set_has_focus is_reading content_el
  in
  Lwd.set_on_invalidate root (fun _ ->
    G.request_animation_frame (fun _ -> render ()) |> ignore);
  render ()
;;

let hookup_search_query_value () =
  let root = State.state.search_query |> Lwd.get |> Lwd.observe in
  let render () =
    let q = Lwd.quick_sample root in
    Util.set_query (Jstr.of_string q);
    search ()
  in
  Lwd.set_on_invalidate root (fun _ ->
    G.request_animation_frame (fun _ -> render ()) |> ignore);
  render ()
;;

let hookup_iframe_url () =
  (* The entry last marked read on opening: this also runs again on tag
     changes, which mustn't count as opening it again *)
  let marked = ref None in
  let root =
    (* NOTE: opened webid could get set much earlier than the entries have been
       fetched, and the entry may not be found in the state.entries. We use
       visible_entries as a proxy for data being fetched. *)
    Lwd.map2
      (Lwd.get State.state.opened)
      (Lwd.get State.state.visible_entries)
      ~f:(fun opened visible_entries -> opened)
    |> Lwd.observe
  in
  let render () =
    let opened = Lwd.quick_sample root in
    let iframe = get_element_by_id_exn "content" in
    match opened with
    | Some webid ->
      (match Hashtbl.find_opt State.state.entries webid with
       | Some entry ->
         let content_url =
           Printf.sprintf "/elfeed/content/%s" entry.content_hash |> Jstr.v
         in
         if !marked <> Some webid
         then (
           marked := Some webid;
           if entry.is_unread then Actions.Tags.mark_entry_as_read webid);
         Util.replace_iframe_location iframe content_url
       | None -> ())
    | None -> Util.replace_iframe_location iframe (Jstr.v "start.html")
  in
  Lwd.set_on_invalidate root (fun _ ->
    G.request_animation_frame (fun _ -> render ()) |> ignore);
  render ()
;;

let () =
  setup_handlers ();
  Player.init ();
  (* Mount sidebar results *)
  let results_el = get_element_by_id_exn "results" in
  mount_into results_el results_sidebar_doc;
  (* Hook up entries updates *)
  update_entries ();
  (* Set state from URL params *)
  Location.set_state_from_location_hash ();
  Location.hook_location_update ();
  hookup_reading_mode ();
  hookup_search_query_value ();
  hookup_iframe_url ();
  (* Setup heartbeat *)
  Heartbeat.heartbeat ();
  request_offline_tags ()
;;
