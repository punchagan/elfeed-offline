open Brr
module Sw = Brr_webworkers.Service_worker

(** A tag change the user made, with the entry's tags from the last search
    response, which {!Tag_sync.change} needs *)
type tag_change =
  {webid: string; tag: string; op: Tag_sync.op; tags_snapshot: string list}

type t =
  (* Messages from SW to app *)
  | Search_update of {delay: float}
  | Prefetch_started of {total: int}
  | Prefetch_done of {total: int}
  | Prefetch_progress of {done_: int; total: int}
  | Prefetch_error of {msg: string}
  | Cache_cleared of bool
  | Pending_tags of {pending: Tag_sync.entry list; landed: Tag_sync.request list}
      (** The service worker's pending tag changes, and the requests Emacs
          just confirmed, which the app applies to its snapshot *)
  | Set_last_update of {timestamp: float}
  (* Messages from app to SW *)
  | Prefetch_request of
      { hashes: string list
      ; notify: bool
      ; prefetch_search: bool
      ; notify_last_update: bool }
      (** Request the service worker to prefetch entries with given hashes *)
  | Delete_cache
      (** Request the service worker to delete all cached content  *)
  | Tag_changes of tag_change list
      (** Record tag changes in the service worker, and sync them *)
  | Offline_tags_request
      (** Ask the service worker to send its [Pending_tags] *)
  | Synchronize_tags
      (** Request the service worker to attempt syncing tags with server*)

exception Parse_error of string

let type_ = function
  | Search_update _ ->
      "SEARCH_UPDATE"
  | Prefetch_started _ ->
      "PREFETCH_STARTED"
  | Prefetch_done _ ->
      "PREFETCH_DONE"
  | Prefetch_progress _ ->
      "PREFETCH_PROGRESS"
  | Prefetch_error _ ->
      "PREFETCH_ERROR"
  | Prefetch_request _ ->
      "PREFETCH_REQUEST"
  | Delete_cache ->
      "DELETE_CACHE"
  | Cache_cleared _ ->
      "CACHE_CLEARED"
  | Tag_changes _ ->
      "TAG_CHANGES"
  | Pending_tags _ ->
      "PENDING_TAGS"
  | Offline_tags_request ->
      "OFFLINE_TAGS_REQUEST"
  | Set_last_update _ ->
      "SET_LAST_UPDATE"
  | Synchronize_tags ->
      "SYNCHRONIZE_TAGS"

let op_to_jv (op : Tag_sync.op) =
  Jv.of_string (match op with Add -> "ADD" | Remove -> "REMOVE")

let op_of_jv jv : Tag_sync.op =
  match Jv.to_string jv with
  | "ADD" ->
      Add
  | "REMOVE" ->
      Remove
  | x ->
      raise (Parse_error ("Unknown tag op: " ^ x))

let strings_to_jv l = Jv.of_jstr_list (List.map Jstr.of_string l)

let strings_of_jv jv = Jv.to_jstr_list jv |> List.map Jstr.to_string

let tag_change_to_jv {webid; tag; op; tags_snapshot} =
  Jv.obj
    [| ("webid", Jv.of_string webid)
     ; ("tag", Jv.of_string tag)
     ; ("op", op_to_jv op)
     ; ("tags_snapshot", strings_to_jv tags_snapshot) |]

let tag_change_of_jv jv =
  { webid= Jv.get jv "webid" |> Jv.to_string
  ; tag= Jv.get jv "tag" |> Jv.to_string
  ; op= Jv.get jv "op" |> op_of_jv
  ; tags_snapshot= Jv.get jv "tags_snapshot" |> strings_of_jv }

let pending_entry_to_jv ({webid; tag; op} : Tag_sync.entry) =
  Jv.obj
    [| ("webid", Jv.of_string webid)
     ; ("tag", Jv.of_string tag)
     ; ("op", op_to_jv op) |]

let pending_entry_of_jv jv : Tag_sync.entry =
  { webid= Jv.get jv "webid" |> Jv.to_string
  ; tag= Jv.get jv "tag" |> Jv.to_string
  ; op= Jv.get jv "op" |> op_of_jv }

let request_to_jv ({op; tag; webids} : Tag_sync.request) =
  Jv.obj
    [| ("op", op_to_jv op)
     ; ("tag", Jv.of_string tag)
     ; ("webids", strings_to_jv webids) |]

let request_of_jv jv : Tag_sync.request =
  { op= Jv.get jv "op" |> op_of_jv
  ; tag= Jv.get jv "tag" |> Jv.to_string
  ; webids= Jv.get jv "webids" |> strings_of_jv }

(** The table, as the service worker stores it *)
let pending_to_jv t =
  Tag_sync.to_list t |> List.map pending_entry_to_jv |> Jv.of_jv_list

let pending_of_jv jv =
  Jv.to_jv_list jv |> List.map pending_entry_of_jv |> Tag_sync.of_list

let to_jv m =
  let o = Jv.obj [||] in
  Jv.set o "type" (Jv.of_string (type_ m)) ;
  match m with
  | Search_update {delay} ->
      Jv.set o "delay" (Jv.of_float delay) ;
      o
  | Prefetch_started {total} ->
      Jv.set o "total" (Jv.of_int total) ;
      o
  | Prefetch_done {total} ->
      Jv.set o "total" (Jv.of_int total) ;
      o
  | Prefetch_progress {done_; total} ->
      Jv.set o "done" (Jv.of_int done_) ;
      Jv.set o "total" (Jv.of_int total) ;
      o
  | Prefetch_error {msg} ->
      Jv.set o "msg" (Jv.of_string msg) ;
      o
  | Prefetch_request {hashes; prefetch_search; notify; notify_last_update} ->
      Jv.set o "hashes" (Jv.of_jstr_list (List.map Jstr.of_string hashes)) ;
      Jv.set o "prefetch_search" (Jv.of_bool prefetch_search) ;
      Jv.set o "notify" (Jv.of_bool notify) ;
      Jv.set o "notify_last_update" (Jv.of_bool notify_last_update) ;
      o
  | Delete_cache ->
      o
  | Cache_cleared status ->
      Jv.set o "status" (Jv.of_bool status) ;
      o
  | Tag_changes changes ->
      Jv.set o "changes" (Jv.of_jv_list (List.map tag_change_to_jv changes)) ;
      o
  | Pending_tags {pending; landed} ->
      Jv.set o "pending" (Jv.of_jv_list (List.map pending_entry_to_jv pending)) ;
      Jv.set o "landed" (Jv.of_jv_list (List.map request_to_jv landed)) ;
      o
  | Offline_tags_request ->
      o
  | Set_last_update {timestamp} ->
      Jv.set o "timestamp" (Jv.of_float timestamp) ;
      o
  | Synchronize_tags ->
      o

let of_jv (v : Jv.t) : t =
  match Jv.get v "type" |> Jv.to_string with
  | "SEARCH_UPDATE" ->
      Search_update {delay= Jv.get v "delay" |> Jv.to_float}
  | "PREFETCH_STARTED" ->
      Prefetch_started {total= Jv.get v "total" |> Jv.to_int}
  | "PREFETCH_DONE" ->
      Prefetch_done {total= Jv.get v "total" |> Jv.to_int}
  | "PREFETCH_PROGRESS" ->
      Prefetch_progress
        { done_= Jv.get v "done" |> Jv.to_int
        ; total= Jv.get v "total" |> Jv.to_int }
  | "PREFETCH_ERROR" ->
      Prefetch_error {msg= Jv.get v "msg" |> Jv.to_string}
  | "PREFETCH_REQUEST" ->
      Prefetch_request
        { hashes= Jv.get v "hashes" |> Jv.to_jstr_list |> List.map Jstr.to_string
        ; prefetch_search= Jv.get v "prefetch_search" |> Jv.to_bool
        ; notify= Jv.get v "notify" |> Jv.to_bool
        ; notify_last_update= Jv.get v "notify_last_update" |> Jv.to_bool }
  | "DELETE_CACHE" ->
      Delete_cache
  | "CACHE_CLEARED" ->
      Cache_cleared (Jv.get v "status" |> Jv.to_bool)
  | "TAG_CHANGES" ->
      Tag_changes
        (Jv.get v "changes" |> Jv.to_jv_list |> List.map tag_change_of_jv)
  | "PENDING_TAGS" ->
      Pending_tags
        { pending=
            Jv.get v "pending" |> Jv.to_jv_list |> List.map pending_entry_of_jv
        ; landed= Jv.get v "landed" |> Jv.to_jv_list |> List.map request_of_jv }
  | "OFFLINE_TAGS_REQUEST" ->
      Offline_tags_request
  | "SET_LAST_UPDATE" ->
      Set_last_update {timestamp= Jv.get v "timestamp" |> Jv.to_float}
  | "SYNCHRONIZE_TAGS" ->
      Synchronize_tags
  | x ->
      raise (Parse_error x)

let send_message msg =
  let container = Sw.Container.of_navigator G.navigator in
  match Sw.Container.controller container with
  | Some w ->
      let worker = Sw.as_worker w in
      let msg = msg |> to_jv in
      Brr_webworkers.Worker.post worker msg ;
      true
  | None ->
      false

let request_prefetch ?(notify = true) ?(notify_last_update = false)
    ?(prefetch_search = false) hashes =
  let msg =
    Prefetch_request {hashes; notify; prefetch_search; notify_last_update}
  in
  send_message msg
