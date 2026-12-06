open Brr
open State
open Util
module Clipboard = Brr_io.Clipboard

module Tags = struct
  module Msg = Elfeed_shared.Elfeed_message
  module Tag_sync = Elfeed_shared.Tag_sync

  (** Record tag changes: apply them here first, so they show at once, then
      send them to the service worker, which owns the pending changes and
      syncs them. Entries that aren't loaded are skipped. *)
  let change (changes : (string * string * Tag_sync.op) list) =
    let changes =
      List.filter_map
        (fun (webid, tag, op) ->
          Hashtbl.find_opt state.entries webid
          |> Option.map (fun (e : entry) ->
              {Msg.webid; tag; op; tags_snapshot= e.tags_snapshot} ) )
        changes
    in
    if changes <> [] then (
      List.iter
        (fun {Msg.webid; tag; op; tags_snapshot} ->
          state.pending_tags <-
            Tag_sync.change ~tags_snapshot ~webid ~tag op state.pending_tags )
        changes ;
      State.bump_update_entries () ;
      if not (Msg.send_message (Tag_changes changes)) then
        set_status "No service worker found." )

  let mark_entry_as_read webid = change [(webid, "unread", Remove)]

  let mark_entry_as_unread webid = change [(webid, "unread", Add)]

  let star_entry webid = change [(webid, "starred", Add)]

  let unstar_entry webid = change [(webid, "starred", Remove)]
end

let status_msg = Lwd.var ""

let set_status_msg msg = Lwd.update (fun _ -> msg) status_msg

let hook_nav_status () =
  let root = Lwd.observe (Lwd.get status_msg) in
  let render () =
    let msg = Lwd.quick_sample root in
    let status_el = get_element_by_id_exn "nav-status" in
    El.set_at At.Name.class' (Some (Jstr.v "empty")) status_el ;
    set_text status_el msg ;
    G.request_animation_frame (fun _ ->
        El.set_at At.Name.class' (Some (Jstr.v "set")) status_el )
    |> ignore
  in
  Lwd.set_on_invalidate root (fun _ ->
      G.request_animation_frame (fun _ -> render ()) |> ignore ) ;
  render ()

let open_selected_entry () =
  match Lwd.peek state.selected_index with
  | None ->
      ()
  | Some idx -> (
      let opened = List.nth_opt state.results idx in
      match opened with
      | None ->
          ()
      | Some webid ->
          Lwd.set State.state.reading true ;
          Lwd.set State.state.opened (Some webid) )

let close_entry () =
  Lwd.set State.state.opened None ;
  Lwd.set State.state.reading false ;
  set_status_msg ""

let open_index index =
  match List.nth_opt state.results index with
  | None ->
      ()
  | Some webid ->
      Lwd.set state.selected_index (Some index) ;
      Lwd.set state.opened (Some webid)

let open_prev_entry () =
  Lwd.peek state.opened
  |> Option.iter (fun webid ->
      Selection.prev ~results:state.results webid |> Option.iter open_index )

let open_next_entry () =
  Lwd.peek state.opened
  |> Option.iter (fun webid ->
      Selection.next ~results:state.results
        ~selected:(Lwd.peek state.selected_index)
        webid
      |> Option.iter open_index )

let select_next_entry () =
  let n = List.length state.results in
  Lwd.peek state.selected_index |> Selection.select_next ~n
  |> Util.set_if_changed state.selected_index

let select_prev_entry () =
  let n = List.length state.results in
  Lwd.peek state.selected_index |> Selection.select_prev ~n
  |> Util.set_if_changed state.selected_index

let copy_entry_url () =
  let open_entry =
    match Lwd.peek state.opened with
    | None ->
        None
    | Some webid ->
        Hashtbl.find_opt state.entries webid
  in
  match open_entry with
  | None ->
      ()
  | Some entry ->
      let link = entry.link |> Jstr.v in
      let clipboard = Clipboard.of_navigator G.navigator in
      Fut.await (Clipboard.write_text clipboard link) (fun result ->
          match result with
          | Ok () ->
              set_status_msg "URL copied to clipboard"
          | Error _ ->
              set_status_msg "Failed to copy URL to clipboard" )

let share_entry () =
  let open_entry =
    match Lwd.peek state.opened with
    | None ->
        None
    | Some webid ->
        Hashtbl.find_opt state.entries webid
  in
  match open_entry with
  | None ->
      ()
  | Some entry -> (
      let nav_jv = Navigator.to_jv G.navigator in
      match Jv.get nav_jv "share" with
      | t when Jv.is_none t ->
          Console.log [Jv.of_string "Share API not supported"] ;
          copy_entry_url ()
      | share ->
          let d = Jv.obj [||] in
          Jv.set d "title" (Jv.of_string entry.title) ;
          Jv.set d "url" (Jv.of_string entry.link) ;
          let selection =
            let iframe = get_element_by_id_exn "content" in
            let doc = Jv.get (El.to_jv iframe) "contentDocument" in
            let s = Jv.call doc "getSelection" [||] in
            Jv.call s "toString" [||]
          in
          Jv.set d "text" selection ;
          let p = Jv.call nav_jv "share" [|d|] in
          Fut.await (Fut.of_promise' p ~ok:Fun.id ~error:Fun.id) (function
            | Ok _ ->
                set_status_msg "Entry shared successfully"
            | Error _ ->
                set_status_msg "Failed to share entry" ) )

let listen_entry () =
  let open_entry =
    match Lwd.peek state.opened with
    | None ->
        None
    | Some webid ->
        Hashtbl.find_opt state.entries webid
  in
  match open_entry with
  | None ->
      ()
  | Some entry -> (
    match !Player.current with
    | Some {entry= entry_s; _} when entry_s.webid = entry.webid ->
        (* Pause, if listen button clicked with same entry. *)
        Player.pause ()
    | _ ->
        (* Listen to the new entry. *)
        let playlist =
          List.filter_map
            (fun webid -> Hashtbl.find_opt state.entries webid)
            state.results
        in
        let entry_index =
          List.find_index (fun e -> e.webid = entry.webid) playlist
          (* If entry not in playlist, 'next' is first playlist entry *)
          |> Option.value ~default:(-1)
        in
        Player.listen ~open_selected_entry ~playlist ~entry_index entry )

let browse_entry () =
  let open_entry =
    match Lwd.peek state.opened with
    | None ->
        None
    | Some webid ->
        Hashtbl.find_opt state.entries webid
  in
  match open_entry with
  | None ->
      ()
  | Some entry ->
      let link = entry.link |> Jstr.v in
      Window.open' G.window link |> ignore

let mark_as_read () =
  match Lwd.peek state.opened with
  | None ->
      ()
  | Some webid ->
      Tags.mark_entry_as_read webid

let mark_as_unread () =
  match Lwd.peek state.opened with
  | None ->
      ()
  | Some webid ->
      Tags.mark_entry_as_unread webid

let star_entry () =
  match Lwd.peek state.opened with
  | None ->
      ()
  | Some webid ->
      Tags.star_entry webid

let unstar_entry () =
  match Lwd.peek state.opened with
  | None ->
      ()
  | Some webid ->
      Tags.unstar_entry webid

let focus_search_input () =
  let search_input_el = get_element_by_id_exn "q" in
  El.set_has_focus true search_input_el
