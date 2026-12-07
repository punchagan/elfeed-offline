(** Tag changes made in the app, waiting to be synced to Emacs.

    The app shows each entry's tags from the last search response (the
    snapshot) with the pending changes applied on top. A change records the
    user's latest intent for one (entry, tag) pair, replacing any earlier
    one. A sync sends everything pending; when Emacs confirms it, {!ack}
    drops what landed and keeps what the user changed in the meantime.

    Sending a change twice is harmless, so a request that reached Emacs but
    whose reply was lost is simply sent again.

    When a sync is acknowledged, the app must also apply the same requests
    to its snapshot, or the shown tags fall back to stale ones. *)

type op =
  | Add
  | Remove

(** The pending changes. *)
type t

val empty : t

(** [shown ~webid ~tags_snapshot t] is the tags the app shows for [webid]:
    [tags_snapshot] with the pending changes applied, without duplicates. *)
val shown : webid:string -> tags_snapshot:string list -> t -> string list

(** [change ~tags_snapshot ~webid ~tag op t] records that the user added or
    removed [tag] on [webid]. A change that doesn't alter what's shown is
    ignored. *)
val change : tags_snapshot:string list -> webid:string -> tag:string -> op -> t -> t

(** [drop ~webid t] is [t] without any pending changes for [webid]. Use it when
    Emacs doesn't know [webid] (a 404 for a request with only that webid):
    those changes can never apply. *)
val drop : webid:string -> t -> t

(** One request to Emacs: apply [op] with [tag] to all of [webids]. *)
type request =
  { op : op
  ; tag : string
  ; webids : string list
  }

(** [pending t] is everything to send, grouped into one request per tag and
    op. *)
val pending : t -> request list

(** [ack sent t] is [t] after Emacs confirmed [sent]: the changes that
    landed are dropped, and changes the user made since [sent] was taken
    from {!pending} are kept. *)
val ack : request list -> t -> t

(** {1 Storing and sending the table} *)

(** One pending change, as stored or sent between the app and the service
    worker. *)
type entry =
  { webid : string
  ; tag : string
  ; op : op
  }

val to_list : t -> entry list

(** [of_list entries] is the table with [entries]; a later entry for the same
    (webid, tag) replaces an earlier one. [of_list (to_list t)] is [t]. *)
val of_list : entry list -> t

(** [apply_landed ~webid tags landed] is the snapshot [tags] of [webid] with
    the requests that Emacs confirmed applied, as Emacs applied them. Use it
    to move the snapshot along with {!ack}. *)
val apply_landed : webid:string -> string list -> request list -> string list
