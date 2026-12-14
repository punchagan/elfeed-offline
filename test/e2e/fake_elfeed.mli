(** A fake elfeed-web, so that the tests never touch a real Elfeed database.

    Serves the built app under [/elfeed/], and a few made-up entries. Unlike
    elfeed-web, it doesn't filter by query: every search returns all entries.

    The entries are called "Entry 1", "Entry 2", and so on. Entry 1 has the webid
    ["e1"], the content hash ["hash1"], and the article "Content of hash1". *)

type t

(** Starts a server on a free port. It stops with the switch. *)
val start
  :  sw:Eio.Switch.t
  -> net:_ Eio.Net.t
  -> clock:_ Eio.Time.clock
  -> dist:_ Eio.Path.t (** The built web app *)
  -> ?entries:int (** How many entries to make up; 4 by default *)
  -> ?sample:_ Eio.Path.t
       (** Serve the demo's sample data from this directory instead of made-up
           entries: its [search] file and its [content/] *)
  -> unit
  -> t

(** The app's URL, ending in [/elfeed/] *)
val url : t -> string

(** {1 Changing how it behaves} *)

(** Seconds to wait before sending an article *)
val set_article_delay : t -> float -> unit

(** Wait this many seconds before answering the next request to change tags,
    and only then change them *)
val hang_next_tag_request : t -> float -> unit

(** Use this HTML for the article with this content hash *)
val set_article : t -> string -> string -> unit

(** A page on another origin, for embedding in an article, like a video player. It
    shows "Embedded page works", with a script. *)
val embed_url : t -> string

(** Answer 404 for the articles with these content hashes *)
val set_failing_articles : t -> string list -> unit

(** Answer 403, like Emacs does when elfeed-web is disabled *)
val set_forbidden : t -> bool -> unit

(** Close the connection without an answer, as if Emacs were out of reach *)
val set_offline : t -> bool -> unit

(** Add and remove tags of the entry with this webid, as if in Emacs *)
val change_tags_in_emacs : t -> string -> add:string list -> remove:string list -> unit

(** Delete the entry with this webid, as if in Emacs *)
val delete_entry : t -> string -> unit

(** As if Elfeed had fetched its feeds: the time of the last update moves on *)
val bump_update_time : t -> unit

(** {1 What it was asked} *)

(** How many times the full offline list was downloaded *)
val full_searches : t -> int

(** The content hashes of the articles that were asked for, oldest first *)
val article_requests : t -> string list

(** The webids of each request to change tags, oldest first, and whether the
    answer was 200 or 404 *)
val tag_requests : t -> (string list * int) list

(** An entry's tags, by webid *)
val tags : t -> string -> string list
