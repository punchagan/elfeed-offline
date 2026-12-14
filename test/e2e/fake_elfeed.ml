type entry =
  { webid : string
  ; title : string
  ; link : string
  ; feed : Yojson.Safe.t
  ; hash : string
  ; date : float
  ; mutable tags : string list
  }

type t =
  { port : int
  ; mutable entries : entry list
  ; mutable articles : (string * string) list (* HTML by content hash *)
  ; sample_article : string -> string option
  ; mutable article_delay : float
  ; mutable hang_next_tag_request : float
  ; mutable failing_articles : string list
  ; mutable forbidden : bool
  ; mutable offline : bool
  ; mutable update_time : float
  ; mutable full_searches : int
  ; mutable article_requests : string list (* Newest first *)
  ; mutable tag_requests : (string list * int) list (* Newest first *)
  }

let url t = Printf.sprintf "http://127.0.0.1:%d/elfeed/" t.port

(* Another host name makes it another origin *)
let embed_url t = Printf.sprintf "http://localhost:%d/embed" t.port
let set_article t hash html = t.articles <- (hash, html) :: t.articles
let set_article_delay t delay = t.article_delay <- delay
let hang_next_tag_request t seconds = t.hang_next_tag_request <- seconds
let set_failing_articles t hashes = t.failing_articles <- hashes
let set_forbidden t forbidden = t.forbidden <- forbidden
let set_offline t offline = t.offline <- offline
let bump_update_time t = t.update_time <- t.update_time +. 1.
let full_searches t = t.full_searches
let article_requests t = List.rev t.article_requests
let tag_requests t = List.rev t.tag_requests
let delete_entry t webid = t.entries <- List.filter (fun e -> e.webid <> webid) t.entries
let find t webid = List.find_opt (fun e -> e.webid = webid) t.entries
let tags t webid = (find t webid |> Option.get).tags

let change_entry_tags e ~add ~remove =
  let added = List.filter (fun tag -> not (List.mem tag e.tags)) add in
  e.tags <- List.filter (fun tag -> not (List.mem tag remove)) (e.tags @ added)
;;

let change_tags_in_emacs t webid ~add ~remove =
  change_entry_tags (find t webid |> Option.get) ~add ~remove
;;

let respond ?(status = `OK) ~content_type body =
  let headers = Http.Header.of_list [ "content-type", content_type ] in
  Cohttp_eio.Server.respond_string ~headers ~status ~body ()
;;

let json ?status value =
  respond ?status ~content_type:"application/json" (Yojson.Safe.to_string value)
;;

let error status = json ~status (`Assoc [ "error", `Int (Http.Status.to_int status) ])
let strings l = `List (List.map (fun s -> `String s) l)

let json_of_entry { webid; title; link; feed; hash; date; tags } =
  `Assoc
    [ "webid", `String webid
    ; "title", `String title
    ; "link", `String link
    ; "date", `Float date
    ; "content", `String hash
    ; "contentType", `String "html"
    ; "enclosures", `List []
    ; "tags", strings tags
    ; "feed", feed
    ]
;;

let search t uri =
  if Uri.get_query_param uri "q" = Some Elfeed_shared.Defaults.offline_query
  then t.full_searches <- t.full_searches + 1;
  json (`List (List.map json_of_entry t.entries))
;;

let article t ~clock hash =
  t.article_requests <- hash :: t.article_requests;
  Eio.Time.sleep clock t.article_delay;
  if List.mem hash t.failing_articles
  then error `Not_found
  else (
    let default () =
      match t.sample_article hash with
      | Some html -> html
      | None -> Printf.sprintf "<p>Content of %s</p>" hash
    in
    (match List.assoc_opt hash t.articles with
     | Some html -> html
     | None -> default ())
    |> respond ~content_type:"text/html")
;;

(* Like elfeed-web: if any of the webids is unknown, change nothing *)
let change_tags t body =
  let open Yojson.Safe.Util in
  let request = Yojson.Safe.from_string body in
  let field name = request |> member name |> to_option (convert_each to_string) in
  let field name = Option.value (field name) ~default:[] in
  let add = field "add"
  and remove = field "remove" in
  let webids = field "entries" in
  let entries = List.filter_map (find t) webids in
  let found = List.compare_lengths entries webids = 0 in
  t.tag_requests <- (webids, if found then 200 else 404) :: t.tag_requests;
  if not found
  then error `Not_found
  else (
    List.iter (change_entry_tags ~add ~remove) entries;
    json (`Assoc (List.map (fun e -> e.webid, strings e.tags) entries)))
;;

let content_type path =
  match Filename.extension path with
  | ".html" -> "text/html"
  | ".js" | ".mjs" -> "text/javascript"
  | ".css" -> "text/css"
  | ".png" -> "image/png"
  | ".ico" -> "image/x-icon"
  | ".webmanifest" -> "application/manifest+json"
  | ".wasm" -> "application/wasm"
  | _ -> "application/octet-stream"
;;

let file ~dist path =
  let path = if path = "" then "index.html" else path in
  match Eio.Path.load Eio.Path.(dist / path) with
  | body -> respond ~content_type:(content_type path) body
  | exception Eio.Io (Eio.Fs.E _, _) -> error `Not_found
;;

exception Offline

let handle t ~clock ~dist request body =
  let uri = Uri.of_string (Http.Request.resource request) in
  let path = String.split_on_char '/' (Uri.path uri) in
  let is_api =
    match path with
    | [ ""; "elfeed"; ("search" | "update" | "tags") ] | [ ""; "elfeed"; "content"; _ ] ->
      true
    | _ -> false
  in
  if is_api && t.offline then raise Offline;
  if is_api && t.forbidden
  then (
    (* Read the body anyway: the browser sends its next request on the same
       connection, which would otherwise start with what's left of this one *)
    ignore (Eio.Flow.read_all body);
    error `Forbidden)
  else (
    match Http.Request.meth request, path with
    | `GET, [ ""; "elfeed"; "search" ] -> search t uri
    | `GET, [ ""; "elfeed"; "content"; hash ] -> article t ~clock hash
    (* elfeed-web sends whole seconds, with a decimal: "1765550000.0" *)
    | `GET, [ ""; "elfeed"; "update" ] ->
      respond ~content_type:"application/json" (Printf.sprintf "%.1f" t.update_time)
    | `PUT, [ ""; "elfeed"; "tags" ] ->
      let body = Eio.Flow.read_all body in
      let hang = t.hang_next_tag_request in
      t.hang_next_tag_request <- 0.;
      Eio.Time.sleep clock hang;
      change_tags t body
    | `GET, [ ""; "embed" ] ->
      respond
        ~content_type:"text/html"
        "<body><script>document.body.append('Embedded page works')</script></body>"
    | `GET, "" :: "elfeed" :: rest -> file ~dist (String.concat "/" rest)
    | _ -> error `Not_found)
;;

(* The entries of the demo's sample data, from its [search] file *)
let sample_entries sample =
  let open Yojson.Safe.Util in
  Eio.Path.(load (sample / "search"))
  |> Yojson.Safe.from_string
  |> to_list
  |> List.map (fun e ->
    let string name = e |> member name |> to_string in
    { webid = string "webid"
    ; title = string "title"
    ; link = string "link"
    ; feed = member "feed" e
    ; hash = string "content"
    ; date = e |> member "date" |> to_number
    ; tags = e |> member "tags" |> convert_each to_string
    })
;;

let start ~sw ~net ~clock ~dist ?(entries = 4) ?sample () =
  let now = Eio.Time.now clock in
  let entry i =
    let i = i + 1 in
    { webid = Printf.sprintf "e%d" i
    ; title = Printf.sprintf "Entry %d" i
    ; link = Printf.sprintf "https://example.com/e%d" i
    ; feed =
        `Assoc
          [ "webid", `String "f1"
          ; "url", `String "https://example.com/feed"
          ; "title", `String "Example"
          ; "author", `Null
          ]
    ; hash = Printf.sprintf "hash%d" i
    ; date = (now -. (3600. *. float i)) *. 1000.
    ; tags = [ "unread" ]
    }
  in
  let entries, sample_article =
    match sample with
    | None -> List.init entries entry, fun _ -> None
    | Some sample ->
      ( sample_entries sample
      , fun hash ->
          (* Not a path into another directory *)
          if String.contains hash '/'
          then None
          else (
            try Some Eio.Path.(load (sample / "content" / hash)) with
            | Eio.Io (Eio.Fs.E _, _) -> None) )
  in
  let socket =
    Eio.Net.listen net ~sw ~backlog:128 (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
  in
  let port =
    match Eio.Net.listening_addr socket with
    | `Tcp (_, port) -> port
    | `Unix _ -> assert false
  in
  let t =
    { port
    ; entries
    ; articles = []
    ; sample_article
    ; article_delay = 0.
    ; hang_next_tag_request = 0.
    ; failing_articles = []
    ; forbidden = false
    ; offline = false
    ; update_time = 1765550000.
    ; full_searches = 0
    ; article_requests = []
    ; tag_requests = []
    }
  in
  let callback _conn request body = handle t ~clock ~dist request body in
  let server = Cohttp_eio.Server.make ~callback () in
  (* Includes [Offline], and the browser closing a connection *)
  let on_error _ = () in
  Eio.Fiber.fork_daemon ~sw (fun () -> Cohttp_eio.Server.run socket server ~on_error);
  t
;;
