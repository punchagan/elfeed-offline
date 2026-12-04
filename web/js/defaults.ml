(** Defaults shared by the web app and the service worker *)

let search_query = "@30-days-ago +unread"

(** The query the service worker caches, with the content of every entry, for
    offline reading. Searches that aren't cached are answered from it. *)
let offline_query = "@999-days-old"
