type feed =
  { title : string
  ; url : string
  }

type entry =
  { webid : string
  ; title : string
  ; link : string
  ; content_hash : string
  ; feed : feed
  ; tags_snapshot : string list
    (** The tags from the last search response, as Emacs had them *)
  ; tags : string list
    (** The tags shown: [tags_snapshot] with the pending changes applied *)
  ; is_unread : bool
  ; is_starred : bool
  ; published_ms : float
  }

type entry_map = (string, entry) Hashtbl.t

type model =
  { mutable entries : entry_map
  ; mutable results : string list
  ; mutable pending_tags : Elfeed_shared.Tag_sync.t
    (** A copy of the service worker's pending tag changes, with the
            changes made here that it hasn't confirmed yet *)
  ; opened : string option Lwd.var
  ; selected_index : int option Lwd.var (** The cursor in [results]: see {!Selection} *)
  ; search_query : string Lwd.var
  ; reading : bool Lwd.var
  ; visible_entries : string list Lwd.var
  }

let state =
  { entries = Hashtbl.create 30
  ; results = []
  ; opened = Lwd.var None
  ; selected_index = Lwd.var None
  ; search_query = Lwd.var Elfeed_shared.Defaults.search_query
  ; pending_tags = Elfeed_shared.Tag_sync.empty
  ; reading = Lwd.var false
  ; visible_entries = Lwd.var []
  }
;;

(* Reactive state *)

let update_entries = Lwd.var 0
let bump_update_entries () = Lwd.update (fun n -> n + 1) update_entries
