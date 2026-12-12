open Brr
open Brr_io
module Cache = Fetch.Cache
module Cache_storage = Cache.Storage
module Workers = Brr_webworkers
module Sw = Workers.Service_worker
module Msg = Elfeed_shared.Elfeed_message
module Tag_sync = Elfeed_shared.Tag_sync

(** Configuration for caches and resources to cache  *)
module Config = struct
  let c_shell = "shell-v4" |> Jstr.v
  let c_content = "content-v5" |> Jstr.v
  let c_tts = "tts-v2" |> Jstr.v
  let c_tags = "tags-v2" |> Jstr.v
  let caches = [ c_shell; c_content; c_tags; c_tts ]

  let shell =
    [ "/elfeed/"
    ; "/elfeed/index.html"
    ; "/elfeed/start.html"
    ; "/elfeed/manifest.webmanifest"
    ; "/elfeed/css/app.css"
    ; "/elfeed/js/app.js"
    ; (* Icons *)
      "/elfeed/favicon.ico"
    ; "/elfeed/icons/icon-144x144.png"
    ; "/elfeed/icons/icon-192x192.png"
    ; "/elfeed/icons/icon-512x512.png"
    ; "/elfeed/icons/icon-maskable-192x192.png"
    ; "/elfeed/icons/icon-maskable-512x512.png"
    ; (* Install screenshots *)
      "/elfeed/screenshots/mobile.png"
    ; "/elfeed/screenshots/desktop.png"
    ]
    |> List.map Jstr.v
  ;;

  let default_query = Elfeed_shared.Defaults.search_query
  let alternate_query = Elfeed_shared.Defaults.offline_query
end

module WrapContent = struct
  let wrap_html html =
    Printf.sprintf
      {|
<!doctype html>
<html>
    <head>
        <style type='text/css'>
        :root {
            color-scheme: light dark;
        }
        body {
            margin: 0 auto;
            max-width: 540px;
            padding: 0 8px;
        }
        img {
            max-width: 100%%;
            height: auto;
            object-fit: contain;
        }
        iframe {
            max-width: 100%%;
            object-fit: contain;
        }
        pre {
            overflow-x: auto;
        }
        </style>
        <meta charset='utf-8' />
        <base target='_blank' />
    </head>
    <body>
        %s
    </body>
</html>
|}
      html
  ;;

  let html_response ~status html =
    (* Articles are on the app's origin, so their scripts could do anything the app
       can. This blocks them, but not those of pages embedded from other sites,
       like video players. *)
    let headers =
      Fetch.Headers.of_assoc
        [ Jstr.v "content-type", Jstr.v "text/html; charset=utf-8"
        ; Jstr.v "content-security-policy", Jstr.v "script-src 'none'"
        ]
    in
    let init = Fetch.Response.init ~headers ~status () in
    let body = Fetch.Body.of_jstr (Jstr.v (wrap_html html)) in
    Fetch.Response.v ~init ~body ()
  ;;

  let wrap_content response =
    let error status msg = Fut.ok (html_response ~status ("<h1>" ^ msg ^ "</h1>")) in
    Fut.bind response (function
      | Error _ -> error 503 "Can't reach Emacs, and this article isn't cached."
      | Ok r when not (Fetch.Response.ok r) ->
        error (Fetch.Response.status r) "Failed to load this article."
      | Ok r ->
        let open Fut.Result_syntax in
        let* body = Fetch.Response.as_body r |> Fetch.Body.text in
        Fut.ok (html_response ~status:200 (Jstr.to_string body)))
  ;;
end

(** Helpers to return content by strategy  *)
module Fetch_strategy = struct
  let _network_request_and_cache ~cache request =
    let open Fut.Result_syntax in
    let* response = Fetch.request request in
    let clone = Fetch.Response.of_response response in
    let status = Fetch.Response.status response in
    (* Cache the request only on success *)
    if status >= 200 && status < 300 then Fetch.Cache.put cache request clone |> ignore;
    Fut.ok response
  ;;

  let network_only_and_cache request cache_name =
    let open Fut.Result_syntax in
    let storage = Fetch.caches () in
    let* cache = Cache_storage.open' storage cache_name in
    _network_request_and_cache ~cache request
  ;;

  let cache_first request cache_name =
    let open Fut.Result_syntax in
    let storage = Fetch.caches () in
    let* cache = Cache_storage.open' storage cache_name in
    let* cached_response = Fetch.Cache.match' cache request in
    match cached_response with
    | Some response -> Fut.ok response
    | None -> _network_request_and_cache ~cache request
  ;;

  let cache_first_with_refresh request cache_name =
    let open Fut.Result_syntax in
    let storage = Fetch.caches () in
    let* cache = Cache_storage.open' storage cache_name in
    let* cached_response = Fetch.Cache.match' cache request in
    match cached_response with
    | Some response ->
      let _ = _network_request_and_cache ~cache request in
      Fut.ok response
    | None -> _network_request_and_cache ~cache request
  ;;

  let cache_first_with_alternate_and_refresh ~onrefresh request alternate cache_name =
    let open Fut.Result_syntax in
    let storage = Fetch.caches () in
    let* cache = Cache_storage.open' storage cache_name in
    let* cached_response = Fetch.Cache.match' cache request in
    match cached_response with
    | Some response ->
      let network_response = _network_request_and_cache ~cache request in
      let old = Fetch.Response.of_response response in
      Fut.await network_response (onrefresh ~old);
      Fut.ok response
    | None ->
      let* alternate_cached = Fetch.Cache.match' cache alternate in
      (match alternate_cached with
       | Some response ->
         let network_response = _network_request_and_cache ~cache request in
         let old = Fetch.Response.of_response response in
         Fut.await network_response (onrefresh ~old);
         Fut.ok response
       | None -> _network_request_and_cache ~cache request)
  ;;
end

module Notify = struct
  let notify_all msg =
    let jv = Msg.to_jv msg in
    let open Fut.Result_syntax in
    let* clients = Sw.Clients.match_all Sw.G.clients in
    let _ = List.iter (fun client -> Sw.Client.post client jv) clients in
    Fut.ok ()
  ;;

  let search_update () =
    let now = Ptime_clock.now () in
    fun ~old r ->
      match r with
      | Ok response ->
        if Fetch.Response.status response <> 200
        then ()
        else
          let open Fut.Result_syntax in
          let _ =
            let* old = Fetch.Response.as_body old |> Fetch.Body.json in
            let old = Jv.to_jv_list old in
            let* new_ = Fetch.Response.as_body response |> Fetch.Body.json in
            let new_ = Jv.to_jv_list new_ in
            (* Each entry's webid and tags, so that a change of tags alone,
                 e.g. made in Emacs, also counts *)
            let summary entries =
              List.map
                (fun jv ->
                   ( Jv.get jv "webid" |> Jv.to_string
                   , Jv.get jv "tags"
                     |> Jv.to_list Jv.to_string
                     |> List.sort String.compare ))
                entries
              |> List.sort compare
            in
            let is_different = summary old <> summary new_ in
            if not is_different
            then Fut.ok ()
            else (
              let elapsed =
                Ptime.diff (Ptime_clock.now ()) now |> Ptime.Span.to_float_s
              in
              let (msg : Msg.t) = Search_update { delay = elapsed } in
              notify_all msg)
          in
          ()
      | Error e ->
        Console.log [ Jv.of_string "Search cache failed to update."; e ];
        ()
  ;;
end

module Prefetch = struct
  let concurrency = 4

  (* Delay before firing prefetch_alternate_search_with_content to prevent
     overloading the server during a user action. *)
  let delay_ms = 5000

  let clear_other_cache_keys () =
    let keep_keys = [ Config.default_query; Config.alternate_query ] in
    let open Fut.Result_syntax in
    let storage = Fetch.caches () in
    let* cache = Cache_storage.open' storage Config.c_content in
    let* keys = Cache.keys cache in
    let old_keys =
      List.filter
        (fun k ->
           let uri = Uri.of_jstr (Fetch.Request.url k) |> Result.get_ok in
           match Uri.path uri |> Jstr.to_string with
           | "/elfeed/search" ->
             let query_params = Uri.query_params uri in
             let search_query_opt = Uri.Params.find (Jstr.v "q") query_params in
             (match search_query_opt with
              | None -> false
              | Some q ->
                let q = q |> Jstr.trim |> Jstr.to_string in
                not (List.mem q keep_keys))
           | _ -> false)
        keys
    in
    List.iter (fun k -> Cache.delete cache k |> ignore) old_keys;
    Fut.ok ()
  ;;

  let alternate_search_req () =
    let q_param =
      Config.alternate_query |> Jstr.v |> Uri.encode_component |> Result.get_ok
    in
    Jstr.append (Jstr.v "/elfeed/search?q=") q_param |> Fetch.Request.v
  ;;

  let request_last_update_and_notify () =
    let open Fut.Result_syntax in
    let request = Fetch.Request.v (Jstr.v "/elfeed/update") in
    let* response = Fetch.request request in
    let* body = Fetch.Response.as_body response |> Fetch.Body.text in
    let ts = float_of_string (Jstr.to_string body) in
    let msg = Msg.Set_last_update { timestamp = ts } in
    Notify.notify_all msg
  ;;

  (* The result is determined once the whole download is finished *)
  let prefetch_content ?(notify = true) ?(notify_last_update = false) hashes =
    let total = List.length hashes in
    let q = Queue.create () in
    List.iter (fun h -> Queue.push h q) hashes;
    let done_ = ref 0 in
    let running = ref 0 in
    let finished = ref false in
    let result, set_result = Fut.create () in
    let finish_if_done () =
      if (not !finished) && !running = 0 && Queue.is_empty q
      then (
        finished := true;
        if notify
        then
          (match !done_ with
           | 0 when total > 0 ->
             let msg = "Failed to prefetch any content hashes." in
             Notify.notify_all (Prefetch_error { msg })
           | d -> Notify.notify_all (Prefetch_done { total = d }))
          |> ignore;
        if notify_last_update
        then Fut.await (request_last_update_and_notify ()) (fun _ -> set_result (Ok ()))
        else set_result (Ok ()))
    in
    let rec worker () =
      if Queue.is_empty q
      then (
        decr running;
        finish_if_done ())
      else (
        let hash = Queue.pop q in
        let request =
          Fetch.Request.v (Jstr.append (Jstr.v "/elfeed/content/") (Jstr.v hash))
        in
        Fut.await (Fetch_strategy.cache_first request Config.c_content) (fun r ->
          if notify
          then
            (match r with
             | Ok r when Fetch.Response.ok r ->
               incr done_;
               Notify.notify_all (Prefetch_progress { done_ = !done_; total })
             | _ -> Notify.notify_all (Prefetch_error { msg = hash }))
            |> ignore;
          (* Best-effort fetch; don’t kill the pool on error *)
          ignore (worker ())))
    in
    if notify then Notify.notify_all (Prefetch_started { total }) |> ignore;
    let n = min concurrency total in
    running := n;
    for _ = 1 to n do
      worker ()
    done;
    (* No workers, so nobody else does it *)
    if total = 0 then finish_if_done ();
    result
  ;;

  let download_alternate_search_with_content ~notify_last_update () =
    let open Fut.Result_syntax in
    let request = alternate_search_req () in
    let response = Fetch_strategy.network_only_and_cache request Config.c_content in
    Fut.bind response (function
      | Ok response when Fetch.Response.ok response ->
        let* response = Fetch.Response.as_body response |> Fetch.Body.json in
        let hashes =
          response
          |> Jv.to_jv_list
          |> List.filter (Jv.has "content")
          |> List.map (fun jv -> Jv.get jv "content" |> Jv.to_string)
        in
        Console.log
          [ Jv.of_string
              (Printf.sprintf "Prefetching %d content hashes." (List.length hashes))
          ];
        clear_other_cache_keys () |> ignore;
        let* () = prefetch_content ~notify:false ~notify_last_update hashes in
        Console.log [ Jv.of_string "Prefetched alternate search content." ];
        Fut.ok ()
      | Ok response ->
        Console.log
          [ Jv.of_string "Failed to prefetch alternate search content."; response ];
        Fut.ok ()
      | Error e ->
        Console.log [ Jv.of_string "Failed to prefetch alternate search content."; e ];
        Fut.ok ())
  ;;

  (* Only one at a time: a long download can still be running when the next
     heartbeat asks for another *)
  let downloading = ref false

  let prefetch_alternate_search_with_content ~notify_last_update () =
    if !downloading
    then Fut.ok ()
    else (
      downloading := true;
      Fut.map
        (fun result ->
           downloading := false;
           result)
        (download_alternate_search_with_content ~notify_last_update ()))
  ;;
end

module Tags = struct
  (** The service worker owns the pending tag changes: it keeps them in
      memory, persists them in the tags cache, and sends a copy to the pages
      whenever they change. *)

  let pending_request = Jstr.v "pending-tags" |> Fetch.Request.v

  let json_response jv =
    let headers =
      Fetch.Headers.of_assoc [ Jstr.v "content-type", Jstr.v "application/json" ]
    in
    let init = Fetch.Response.init ~headers ~status:200 () in
    Fetch.Response.v
      ~init
      ~body:(Fetch.Body.of_jstr (Json.encode jv) :> Fetch.Body.init)
      ()
  ;;

  let read_json cache request =
    let open Fut.Result_syntax in
    let* response = Cache.match' cache request in
    match response with
    | None -> Fut.ok None
    | Some response ->
      let* body = Fetch.Response.as_body response |> Fetch.Body.text in
      (match Json.decode body with
       | Ok jv -> Fut.ok (Some jv)
       | Error e -> Fut.error e)
  ;;

  (* The table, once loaded. All changes go through [update], which applies
     them to the latest table synchronously, so concurrent updates can't
     overwrite each other. *)
  let table : Tag_sync.t option ref = ref None

  let load () =
    match !table with
    | Some t -> Fut.ok t
    | None ->
      let open Fut.Result_syntax in
      let storage = Fetch.caches () in
      let* cache = Cache_storage.open' storage Config.c_tags in
      let* stored = read_json cache pending_request in
      let t =
        match stored with
        | Some jv -> Msg.pending_of_jv jv
        | None -> Tag_sync.empty
      in
      (* Another load may have finished first, and been updated since *)
      (match !table with
       | None -> table := Some t
       | Some _ -> ());
      Fut.ok (Option.get !table)
  ;;

  let save () =
    let open Fut.Result_syntax in
    match !table with
    | None -> Fut.ok ()
    | Some t ->
      let storage = Fetch.caches () in
      let* cache = Cache_storage.open' storage Config.c_tags in
      Cache.put cache pending_request (json_response (Msg.pending_to_jv t))
  ;;

  let update f =
    let open Fut.Result_syntax in
    let* _ = load () in
    table := Some (f (Option.get !table));
    save ()
  ;;

  let notify ~landed =
    let open Fut.Result_syntax in
    let* t = load () in
    Notify.notify_all (Msg.Pending_tags { pending = Tag_sync.to_list t; landed })
  ;;

  (* A request Emacs hasn't answered by then is given up, and its changes
     stay pending. Otherwise a connection that hangs would keep [syncing] set,
     and block every later sync until the browser stops the service worker. *)
  let request_timeout_ms = 10_000

  let mk_tags_request ({ op; tag; webids } : Tag_sync.request) =
    let action_key =
      match op with
      | Add -> "add"
      | Remove -> "remove"
    in
    let body_json =
      Jv.obj
        [| "entries", Jv.of_jstr_list (List.map Jstr.v webids)
         ; action_key, Jv.of_jstr_list [ Jstr.v tag ]
        |]
      |> Json.encode
    in
    let headers =
      Fetch.Headers.of_assoc [ Jstr.v "content-type", Jstr.v "application/json" ]
    in
    let signal =
      Jv.call
        (Jv.get Jv.global "AbortSignal")
        "timeout"
        [| Jv.of_int request_timeout_ms |]
      |> Abort.Signal.of_jv
    in
    let init =
      Fetch.Request.init
        ~signal
        ~method':(Jstr.v "PUT")
        ~headers
        ~credentials:Fetch.Request.Credentials.same_origin
        ~body:(Fetch.Body.of_jstr body_json :> Fetch.Body.init)
        ()
    in
    Fetch.Request.v ~init (Jstr.v "/elfeed/tags")
  ;;

  (* Send [requests] one after the other. A 200 acks the request; a 404 for
     several webids means at least one is unknown and nothing was applied, so
     the request is retried one webid at a time; a 404 for a single webid
     drops its changes. Stops at a network error or any other status: what
     wasn't acked stays pending. Returns the requests that landed. *)
  let rec send_all ~landed requests =
    match requests with
    | [] -> Fut.return landed
    | (r : Tag_sync.request) :: rest ->
      Fut.bind
        (Fetch.request (mk_tags_request r))
        (function
          | Error e ->
            Console.log [ Jv.of_string "Tag sync: network error"; e ];
            Fut.return landed
          | Ok response ->
            (match Fetch.Response.status response with
             | 200 ->
               table := Option.map (Tag_sync.ack [ r ]) !table;
               send_all ~landed:(r :: landed) rest
             | 404 when List.length r.webids > 1 ->
               let singles = List.map (fun w -> { r with webids = [ w ] }) r.webids in
               send_all ~landed (singles @ rest)
             | 404 ->
               Console.log
                 [ Jv.of_string ("Tag sync: unknown entry, dropping: " ^ List.hd r.webids)
                 ];
               table := Option.map (Tag_sync.drop ~webid:(List.hd r.webids)) !table;
               send_all ~landed rest
             | status ->
               Console.log [ Jv.of_string (Printf.sprintf "Tag sync: status %d" status) ];
               Fut.return landed))
  ;;

  (* Apply what Emacs confirmed to the tags in every cached search response,
     so that a search answered from the cache doesn't bring back the tags
     from before the sync *)
  let patch_cached_searches (landed : Tag_sync.request list) =
    let open Fut.Result_syntax in
    let is_search request =
      match Uri.of_jstr (Fetch.Request.url request) with
      | Ok uri -> Jstr.equal (Uri.path uri) (Jstr.v "/elfeed/search")
      | Error _ -> false
    in
    let patch cache key =
      let* response = Cache.match' cache key in
      match response with
      | None -> Fut.ok ()
      | Some response ->
        let* jv = Fetch.Response.as_body response |> Fetch.Body.json in
        let changed = ref false in
        List.iter
          (fun e ->
             let webid = Jv.get e "webid" |> Jv.to_string in
             let tags = Jv.get e "tags" |> Jv.to_list Jv.to_string in
             let tags' = Tag_sync.apply_landed ~webid tags landed in
             if tags' <> tags
             then (
               changed := true;
               Jv.set e "tags" (Jv.of_list Jv.of_string tags')))
          (Jv.to_jv_list jv);
        if !changed then Cache.put cache key (json_response jv) else Fut.ok ()
    in
    let rec patch_all cache = function
      | [] -> Fut.ok ()
      | key :: rest ->
        let* () = patch cache key in
        patch_all cache rest
    in
    if landed = []
    then Fut.ok ()
    else (
      let storage = Fetch.caches () in
      let* cache = Cache_storage.open' storage Config.c_content in
      let* keys = Cache.keys cache in
      patch_all cache (List.filter is_search keys))
  ;;

  (* Log a failure, and carry on as if it had worked *)
  let or_log msg fut =
    Fut.map
      (function
        | Ok () -> Ok ()
        | Error e ->
          Console.log [ Jv.of_string msg; e ];
          Ok ())
      fut
  ;;

  (* Only one sync at a time *)
  let syncing = ref false

  let sync () =
    if !syncing
    then ()
    else (
      syncing := true;
      Fut.await (load ()) (function
        | Error e ->
          syncing := false;
          Console.log [ Jv.of_string "Tag sync: failed to load pending changes"; e ]
        | Ok t ->
          (match Tag_sync.pending t with
           | [] -> syncing := false
           | requests ->
             Fut.await (send_all ~landed:[] requests) (fun landed ->
               syncing := false;
               let landed = List.rev landed in
               let _ =
                 let open Fut.Result_syntax in
                 (* Neither failing must keep the pages from hearing what
                    landed: the table in memory is up to date anyway *)
                 let* () = or_log "Failed to save pending tag changes" (save ()) in
                 let* () =
                   or_log "Failed to patch cached searches" (patch_cached_searches landed)
                 in
                 notify ~landed
               in
               ()))))
  ;;

  let record_changes (changes : Msg.tag_change list) =
    let apply t ({ webid; tag; op; tags_snapshot } : Msg.tag_change) =
      Tag_sync.change ~tags_snapshot ~webid ~tag op t
    in
    Fut.await
      (update (fun t -> List.fold_left apply t changes))
      (function
        | Ok () ->
          notify ~landed:[] |> ignore;
          sync ()
        | Error e -> Console.log [ Jv.of_string "Failed to record tag changes."; e ])
  ;;
end

let on_install e =
  let request_shell =
    let open Fut.Result_syntax in
    let storage = Fetch.caches () in
    let requests = List.map Fetch.Request.v Config.shell in
    let* cache = Cache_storage.open' storage Config.c_shell in
    Fetch.Cache.add_all cache requests
  in
  Ev.Extendable.wait_until (Ev.as_type e) request_shell;
  Sw.G.skip_waiting () |> ignore;
  Console.(log [ Jv.of_string "Service worker installed and resources cached." ]);
  ()
;;

let on_activate e =
  let delete_old_caches =
    let open Fut.Result_syntax in
    let storage = Fetch.caches () in
    let* keys = Cache_storage.keys storage in
    let old_caches = List.filter (fun k -> not (List.mem k Config.caches)) keys in
    let _ = List.iter (fun k -> Cache_storage.delete storage k |> ignore) old_caches in
    Fut.ok ()
  in
  Sw.Clients.claim Sw.G.clients |> ignore;
  Ev.Extendable.wait_until (Ev.as_type e) delete_old_caches;
  Console.(log [ Jv.of_string "Service worker activated." ]);
  ()
;;

let on_fetch e =
  let e = Ev.as_type e in
  let request = Fetch.Ev.request e in
  let url = Fetch.Request.url request in
  let _ =
    let open Result.Syntax in
    let* uri = Uri.of_jstr url in
    let path = Uri.path uri in
    (match path with
     (* We update the SHELL on install, so use what's in the cache! But,
         refresh for next time. *)
     | s when List.mem s Config.shell ->
       let response = Fetch_strategy.cache_first_with_refresh request Config.c_shell in
       Fetch.Ev.respond_with e response
     | s when Jstr.starts_with ~prefix:(Jstr.of_string "/elfeed/content") path ->
       let response = Fetch_strategy.cache_first request Config.c_content in
       Fetch.Ev.respond_with e (WrapContent.wrap_content response)
     (* Vendored TTS assets. This wouldn't change until we update the vendored
       code. In such cases, we invalidate the cache by bumping up the version
       number. *)
     | s
       when Jstr.starts_with ~prefix:(Jstr.of_string "/elfeed/vendor/") path
            || Jstr.starts_with ~prefix:(Jstr.of_string "/gradium/phonon") path
            || Jstr.starts_with ~prefix:(Jstr.of_string "/api/models/gradium/phonon") path
       ->
       let response = Fetch_strategy.cache_first request Config.c_tts in
       Fetch.Ev.respond_with e response
     (* Return cached response for /elfeed/search *)
     | s when Jstr.starts_with ~prefix:(Jstr.of_string "/elfeed/search") path ->
       let alternate = Prefetch.alternate_search_req () in
       let response =
         Fetch_strategy.cache_first_with_alternate_and_refresh
           ~onrefresh:(Notify.search_update ())
           request
           alternate
           Config.c_content
       in
       Fetch.Ev.respond_with e response;
       Tags.sync ()
     | _ ->
       Console.log [ Jv.of_string "SW fetch"; Jv.of_jstr path ];
       ());
    Result.ok ()
  in
  ()
;;

let on_message e =
  let data = e |> Ev.as_type |> Message.Ev.data in
  try
    match Msg.of_jv data with
    | Prefetch_request { hashes; notify; prefetch_search; notify_last_update } ->
      (* Chrome stops a service worker that looks idle after about 30 seconds *)
      let wait_until fut =
        Ev.Extendable.wait_until (Message.Ev.as_extendable (Ev.as_type e)) fut
      in
      let n = List.length hashes in
      if n > 0 then wait_until (Prefetch.prefetch_content ~notify hashes);
      if prefetch_search
      then (
        let delay_ms = if n > 0 then Prefetch.delay_ms else 0 in
        wait_until
          (Fut.bind (Fut.tick ~ms:delay_ms) (fun () ->
             Prefetch.prefetch_alternate_search_with_content ~notify_last_update ())))
    | Delete_cache ->
      let storage = Fetch.caches () in
      Fut.await (Cache_storage.delete storage Config.c_content) (function
        | Ok _ -> Notify.notify_all (Cache_cleared true) |> ignore
        | Error e -> Notify.notify_all (Cache_cleared false) |> ignore)
    | Tag_changes changes -> Tags.record_changes changes
    | Offline_tags_request -> Tags.notify ~landed:[] |> ignore
    | Synchronize_tags -> Tags.sync ()
    | Search_update _
    | Prefetch_started _
    | Prefetch_done _
    | Prefetch_progress _
    | Prefetch_error _
    | Cache_cleared _
    | Pending_tags _
    | Set_last_update _ ->
      Console.warn [ Jv.of_string "Received unexpected message type" ];
      ()
  with
  | Msg.Parse_error _ ->
    Console.warn [ Jv.of_string "Failed to parse message in SW" ];
    ()
  | e ->
    Console.error [ Jv.of_string "Unknown error while parsing message"; e ];
    ()
;;

let () =
  let self = Ev.target_of_jv Jv.global in
  ignore (Ev.listen Ev.install on_install self);
  ignore (Ev.listen Ev.activate on_activate self);
  ignore (Ev.listen Fetch.Ev.fetch on_fetch self);
  ignore (Ev.listen Message.Ev.message on_message self)
;;
