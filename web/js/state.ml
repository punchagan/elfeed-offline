type feed = {title: string; url: string}

type entry =
  { webid: string
  ; title: string
  ; link: string
  ; content_hash: string
  ; feed: feed
  ; tags: string list
  ; is_unread: bool
  ; is_starred: bool
  ; published_ms: float }

type entry_map = (string, entry) Hashtbl.t

type tag_map = (string, string list) Hashtbl.t

type model =
  { mutable entries: entry_map
  ; mutable results: string list
  ; mutable tags_added: tag_map
  ; mutable tags_removed: tag_map
  ; opened: string option Lwd.var
  ; selected_index: int option Lwd.var
        (** This is used to keep track of the index of the currently selected entry to
      be able to navigate to prev/next entries when the results list changes to
      exclude the currently selected entry, for instance, the current search
      results only contain unread items, and the currently selected entry is
      marked as read. *)
  ; search_query: string Lwd.var
  ; reading: bool Lwd.var
  ; visible_entries: string list Lwd.var }

let state =
  { entries= Hashtbl.create 30
  ; results= []
  ; opened= Lwd.var None
  ; selected_index= Lwd.var (Some 0)
  ; search_query= Lwd.var Elfeed_shared.Defaults.search_query
  ; tags_added= Hashtbl.create 10
  ; tags_removed= Hashtbl.create 10
  ; reading= Lwd.var false
  ; visible_entries= Lwd.var [] }

(* Reactive state *)

let update_entries = Lwd.var 0

let bump_update_entries () = Lwd.update (fun n -> n + 1) update_entries

(* State update helpers *)
let add_tags webid tags =
  (* Add tags to tags_added if not present *)
  let existing =
    match Hashtbl.find_opt state.tags_added webid with
    | Some ts ->
        ts
    | None ->
        []
  in
  let new_tags =
    List.fold_left
      (fun acc t -> if List.mem t acc then acc else t :: acc)
      existing tags
  in
  Hashtbl.replace state.tags_added webid new_tags ;
  (* Also remove from tags_removed if present *)
  let removed =
    match Hashtbl.find_opt state.tags_removed webid with
    | Some ts ->
        ts
    | None ->
        []
  in
  let updated_removed = List.filter (fun t -> not (List.mem t tags)) removed in
  if updated_removed = [] then Hashtbl.remove state.tags_removed webid
  else Hashtbl.replace state.tags_removed webid updated_removed ;
  bump_update_entries ()

let remove_tags webid tags =
  (* Add tags to tags_removed if not present *)
  let existing =
    match Hashtbl.find_opt state.tags_removed webid with
    | Some ts ->
        ts
    | None ->
        []
  in
  let new_tags =
    List.fold_left
      (fun acc t -> if List.mem t acc then acc else t :: acc)
      existing tags
  in
  Hashtbl.replace state.tags_removed webid new_tags ;
  (* Also remove from tags_added if present *)
  let added =
    match Hashtbl.find_opt state.tags_added webid with
    | Some ts ->
        ts
    | None ->
        []
  in
  let updated_added = List.filter (fun t -> not (List.mem t tags)) added in
  if updated_added = [] then Hashtbl.remove state.tags_added webid
  else Hashtbl.replace state.tags_added webid updated_added ;
  bump_update_entries ()
