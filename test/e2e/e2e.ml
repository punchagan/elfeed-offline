open Playwright

(* {1 The page} *)

let status page = Page.locator page "#status"
let button page id = Page.locator page ("#" ^ id)

let entry page title =
  Page.locator page "#results .entry" |> Locator.filter ~has_text:title
;;

(* The text of the open article, which is in an iframe *)
let article page =
  Page.locator page "#content" |> Locator.content_frame |> FrameLocator.locator "body"
;;

let press page key = Keyboard.press (Page.keyboard page) key

(* Load the app, and wait until it shows the entries and the service worker
   controls it *)
let open_app ?(entries = 4) server page =
  ignore (Page.goto page (Fake_elfeed.url server));
  ignore (Page.wait_for_function page "() => !!navigator.serviceWorker.controller");
  Expect.to_have_text (Printf.sprintf "found %d items" entries) (status page)
;;

(* Let the next heartbeat happen. Needs [Clock.install] before [open_app]. Only
   the page's clock is fake: the service worker and the server need a moment of
   real time. *)
let next_heartbeat context =
  Clock.run_for context 61_000.;
  Eio_unix.sleep 0.3
;;

(* {1 The tests} *)

let n_then_p server _context page =
  open_app server page;
  (* Also lists read entries: opening Entry 1 marks it read, and p goes back
     to it. A search also saves its articles: not Entry 2's, which must come
     from the server, slowly. *)
  let hash2_requests () =
    List.length (List.filter (String.equal "hash2") (Fake_elfeed.article_requests server))
  in
  let before = hash2_requests () in
  Fake_elfeed.set_failing_articles server [ "hash2" ];
  let q = Page.locator page "#q" in
  Locator.fill "@30-days-ago" q;
  Locator.press "Enter" q;
  Expect.to_have_text "found 4 items" (status page);
  while hash2_requests () = before do
    Eio_unix.sleep 0.05
  done;
  Fake_elfeed.set_failing_articles server [];
  Fake_elfeed.set_article_delay server 1.;
  entry page "Entry 1" |> Locator.locator ".title" |> Locator.click;
  Expect.to_contain_text "Content of hash1" (article page);
  press page "n";
  Expect.to_contain_text "Loading" (article page);
  press page "p";
  Expect.to_contain_text "Content of hash1" (article page);
  (* Entry 2's article must not show up late, either *)
  Eio_unix.sleep 1.5;
  Expect.to_contain_text "Content of hash1" (article page)
;;

(* Videos, charts and podcast players need their scripts. But the article is on
   the app's origin, so its own scripts could do anything the app can. *)
let embeds_but_no_scripts server _context page =
  Fake_elfeed.set_article
    server
    "hash1"
    (Printf.sprintf
       {|<p id="text">The article</p>
         <script>document.getElementById("text").append(", script ran")</script>
         <img src="data:," onerror="document.getElementById('text').append(', handler ran')">
         <iframe src="%s"></iframe>|}
       (Fake_elfeed.embed_url server));
  open_app server page;
  entry page "Entry 1" |> Locator.locator ".title" |> Locator.click;
  let article = Page.locator page "#content" |> Locator.content_frame in
  let embed = FrameLocator.frame_locator "iframe" article in
  Expect.to_have_text "Embedded page works" (FrameLocator.locator "body" embed);
  Expect.to_have_text "The article" (FrameLocator.locator "#text" article)
;;

let links_leave_the_app_open server context page =
  let url = Fake_elfeed.embed_url server in
  Fake_elfeed.set_article
    server
    "hash1"
    (Printf.sprintf
       {|<a id="plain" href="%s">A link</a> <a id="top" target="_top" href="%s">Another</a>|}
       url
       url);
  open_app server page;
  entry page "Entry 1" |> Locator.locator ".title" |> Locator.click;
  let click id =
    Page.locator page "#content"
    |> Locator.content_frame
    |> FrameLocator.locator id
    |> Locator.click
  in
  let tab =
    BrowserContext.expect_event context BrowserContext.Page (fun () -> click "#plain")
  in
  Expect.to_have_text "Embedded page works" (Page.locator tab "body");
  (* Would replace the whole app, if it could *)
  click "#top";
  Eio_unix.sleep 0.5;
  Expect.to_have_text "found 4 items" (status page)
;;

let full_download_once server context page =
  let check msg n = Alcotest.(check int) msg n (Fake_elfeed.full_searches server) in
  Clock.install context;
  open_app server page;
  next_heartbeat context;
  Expect.to_contain_text "Prefetched content" (status page);
  check "downloaded at the first heartbeat" 1;
  for _ = 1 to 5 do
    next_heartbeat context
  done;
  check "not again while idle" 1;
  Fake_elfeed.bump_update_time server;
  next_heartbeat context;
  next_heartbeat context;
  check "once more after an Elfeed update" 2
;;

let save_with_a_failure server _context page =
  Fake_elfeed.set_failing_articles server [ "hash2" ];
  open_app server page;
  button page "save-offline" |> Locator.click;
  Expect.to_contain_text "Saved 3 items" (status page);
  Alcotest.(check bool)
    "asked for the failing article"
    true
    (List.mem "hash2" (Fake_elfeed.article_requests server))
;;

let clear_then_download_again server context page =
  let check msg n = Alcotest.(check int) msg n (Fake_elfeed.full_searches server) in
  Clock.install context;
  open_app server page;
  next_heartbeat context;
  (* Wait for the download to finish, so that it doesn't overlap with Clear *)
  Expect.to_contain_text "Prefetched content" (status page);
  check "downloaded at the first heartbeat" 1;
  (* "Are you sure?" *)
  ignore (Page.once page Page.Dialog Dialog.accept);
  button page "clear-cache" |> Locator.click;
  Expect.to_have_text "Offline cache cleared." (status page);
  next_heartbeat context;
  Expect.to_contain_text "Prefetched content" (status page);
  check "downloaded again after Clear" 2;
  (* The articles too, not only the list *)
  let times hash =
    List.length (List.filter (String.equal hash) (Fake_elfeed.article_requests server))
  in
  Alcotest.(check int) "Entry 1's article was downloaded again" 2 (times "hash1")
;;

let star_while_online server _context page =
  let star = entry page "Entry 1" |> Locator.locator ".star" in
  open_app server page;
  star |> Locator.click;
  Expect.to_have_class "star starred" star;
  (* Saved straight away, with nothing left waiting *)
  Expect.to_be_hidden (Page.locator page "#pending-tags");
  let rec wait_for_emacs tries =
    if List.mem "starred" (Fake_elfeed.tags server "e1") || tries = 0
    then ()
    else (
      Eio_unix.sleep 0.1;
      wait_for_emacs (tries - 1))
  in
  wait_for_emacs 50;
  Alcotest.(check (list string))
    "Emacs has it starred, once"
    [ "unread"; "starred" ]
    (Fake_elfeed.tags server "e1")
;;

let tags_changed_offline_sync_later server context page =
  let pending = Page.locator page "#pending-tags" in
  let entry_2 = entry page "Entry 2" in
  let emacs_has_unread () = List.mem "unread" (Fake_elfeed.tags server "e2") in
  Clock.install context;
  open_app server page;
  Fake_elfeed.set_offline server true;
  entry_2 |> Locator.locator ".read-btn" |> Locator.click;
  (* The default view only lists unread entries *)
  Expect.to_have_text "found 3 items" (status page);
  Expect.to_have_count 0 entry_2;
  Expect.to_have_text "1 tag change waiting to sync" pending;
  Alcotest.(check bool) "Emacs still has it unread" true (emacs_has_unread ());
  Fake_elfeed.set_offline server false;
  (* The app syncs at every heartbeat that reaches Emacs *)
  next_heartbeat context;
  Expect.to_be_hidden pending;
  Alcotest.(check bool) "Emacs has it read" false (emacs_has_unread ())
;;

let offline_change_survives_reload server context page =
  let star = entry page "Entry 4" |> Locator.locator ".star" in
  let pending = Page.locator page "#pending-tags" in
  Clock.install context;
  open_app server page;
  (* On a first visit, nothing is saved for offline use until the first
     heartbeat *)
  next_heartbeat context;
  Expect.to_contain_text "Prefetched content" (status page);
  Fake_elfeed.set_offline server true;
  star |> Locator.click;
  Expect.to_have_text "1 tag change waiting to sync" pending;
  (* The articles list comes from the service worker's copy, which is from
     before the change *)
  ignore (Page.reload page);
  Expect.to_have_text "found 4 items" (status page);
  Expect.to_have_class "star starred" star;
  Expect.to_have_text "1 tag change waiting to sync" pending;
  Alcotest.(check bool)
    "Emacs doesn't have it yet"
    false
    (List.mem "starred" (Fake_elfeed.tags server "e4"))
;;

let read_entry_stays_hidden_offline server context page =
  Clock.install context;
  open_app server page;
  (* Saves a copy of the list for offline use, with Entry 1 unread *)
  next_heartbeat context;
  Expect.to_contain_text "Prefetched content" (status page);
  entry page "Entry 1" |> Locator.locator ".read-btn" |> Locator.click;
  Expect.to_have_text "found 3 items" (status page);
  Expect.to_be_hidden (Page.locator page "#pending-tags");
  Alcotest.(check bool)
    "Emacs has it read"
    false
    (List.mem "unread" (Fake_elfeed.tags server "e1"));
  (* Offline, the list comes from the saved copy, which must know it's read *)
  Fake_elfeed.set_offline server true;
  ignore (Page.reload page);
  Expect.to_have_text "found 3 items" (status page);
  Expect.to_have_count 0 (entry page "Entry 1")
;;

let changes_while_disabled_land_later server context page =
  let entry_1 = entry page "Entry 1" in
  let click button = entry_1 |> Locator.locator button |> Locator.click in
  let pending = Page.locator page "#pending-tags" in
  Clock.install context;
  open_app server page;
  (* Also lists read entries, so that Entry 1 stays on the page *)
  let q = Page.locator page "#q" in
  Locator.fill "@30-days-ago" q;
  Locator.press "Enter" q;
  Expect.to_have_text "found 4 items" (status page);
  (* Like Emacs with elfeed-web disabled *)
  Fake_elfeed.set_forbidden server true;
  click ".read-btn";
  click ".unread-btn";
  click ".read-btn";
  Expect.to_be_visible (entry_1 |> Locator.locator ".unread-btn");
  Expect.to_contain_text "waiting to sync" pending;
  Fake_elfeed.set_forbidden server false;
  next_heartbeat context;
  Expect.to_be_hidden pending;
  Expect.to_be_visible (entry_1 |> Locator.locator ".unread-btn");
  Alcotest.(check bool)
    "Emacs has it read"
    false
    (List.mem "unread" (Fake_elfeed.tags server "e1"))
;;

let tags_changed_in_emacs_show_up server context page =
  let star = entry page "Entry 2" |> Locator.locator ".star" in
  Clock.install context;
  open_app server page;
  (* The saved copy of the list, which a search is answered from first *)
  next_heartbeat context;
  Expect.to_contain_text "Prefetched content" (status page);
  Fake_elfeed.change_tags_in_emacs server "e2" ~add:[ "starred" ] ~remove:[];
  (* The same entries in the same order: only the tags differ *)
  Locator.press "Enter" (Page.locator page "#q");
  Expect.to_have_class "star starred" star;
  Expect.to_have_text "found 4 items" (status page)
;;

let entry_deleted_in_emacs server context page =
  let read title = entry page title |> Locator.locator ".read-btn" |> Locator.click in
  Clock.install context;
  open_app server page;
  (* Sent together, as one request *)
  Fake_elfeed.set_offline server true;
  read "Entry 3";
  read "Entry 4";
  Expect.to_have_text "2 tag changes waiting to sync" (Page.locator page "#pending-tags");
  Fake_elfeed.delete_entry server "e3";
  Fake_elfeed.set_offline server false;
  next_heartbeat context;
  Expect.to_be_hidden (Page.locator page "#pending-tags");
  (* Emacs refuses the whole request if it doesn't know one of the entries *)
  let requests =
    List.map (fun (webids, status) -> List.sort compare webids, status)
    @@ Fake_elfeed.tag_requests server
  in
  let check msg expected actual =
    Alcotest.(check (list (pair (list string) int))) msg expected actual
  in
  check "tried together first" [ [ "e3"; "e4" ], 404 ] [ List.hd requests ];
  check
    "then one by one, in any order"
    [ [ "e3" ], 404; [ "e4" ], 200 ]
    (List.sort compare (List.tl requests));
  Alcotest.(check bool)
    "Emacs has Entry 4 read"
    false
    (List.mem "unread" (Fake_elfeed.tags server "e4"))
;;

(* Slow: the service worker gives up on a request after 10 s of real time *)
let hung_sync_doesnt_block_the_next server context page =
  let pending = Page.locator page "#pending-tags" in
  Clock.install context;
  open_app server page;
  Fake_elfeed.hang_next_tag_request server 60.;
  entry page "Entry 4" |> Locator.locator ".star" |> Locator.click;
  Expect.to_have_text "1 tag change waiting to sync" pending;
  (* Stop the page's clock while the service worker gives up, or it would get
     so close to the next heartbeat that the jump to it would also time out
     the heartbeat's own request *)
  Clock.pause_at context (Js.to_float (Page.evaluate page "Date.now() + 1000"));
  Eio_unix.sleep 11.;
  next_heartbeat context;
  Clock.resume context;
  Expect.to_be_hidden pending;
  Alcotest.(check bool)
    "Emacs has it starred"
    true
    (List.mem "starred" (Fake_elfeed.tags server "e4"))
;;

let opened_is_read server _context page =
  open_app server page;
  entry page "Entry 1" |> Locator.locator ".title" |> Locator.click;
  Expect.to_contain_text "Content of hash1" (article page);
  Expect.to_be_visible (button page "mark-unread");
  Expect.to_be_hidden (Page.locator page "#pending-tags");
  Alcotest.(check bool)
    "Emacs has it read"
    false
    (List.mem "unread" (Fake_elfeed.tags server "e1"))
;;

let opened_then_unread_stays_unread server context page =
  Clock.install context;
  open_app server page;
  entry page "Entry 1" |> Locator.locator ".title" |> Locator.click;
  Expect.to_be_visible (button page "mark-unread");
  button page "mark-unread" |> Locator.click;
  Expect.to_be_visible (button page "mark-read");
  (* Tag changes and fresh lists must not count as opening it again *)
  next_heartbeat context;
  Expect.to_be_hidden (Page.locator page "#pending-tags");
  Expect.to_be_visible (button page "mark-read");
  Alcotest.(check bool)
    "Emacs has it unread"
    true
    (List.mem "unread" (Fake_elfeed.tags server "e1"))
;;

(* Runs [f] with a page in a Chrome that Playwright only connects to, and leaves
   again when [f] returns. Then runs [after], with Chrome and the page still
   open, but nobody debugging them. *)
let with_undebugged_chrome env pw f ~after =
  let profile = Filename.temp_dir "elfeed-offline-e2e" "" in
  (* Some of Chrome's processes can still write to it for a moment *)
  let rec delete_profile tries =
    try Eio.Path.rmtree ~missing_ok:true Eio.Path.(env#fs / profile) with
    | Eio.Io _ when tries > 0 ->
      Eio_unix.sleep 0.2;
      delete_profile (tries - 1)
    | Eio.Io _ -> Printf.eprintf "Couldn't delete %s\n%!" profile
  in
  Fun.protect ~finally:(fun () -> delete_profile 25)
  @@ fun () ->
  Eio.Switch.run
  @@ fun sw ->
  let null = Eio.Path.(open_out ~sw ~create:`Never (env#fs / "/dev/null")) in
  let chrome =
    Eio.Process.spawn
      ~sw
      env#process_mgr
      ~stdout:null
      ~stderr:null
      [ "google-chrome"
      ; "--headless=new"
      ; "--no-sandbox"
      ; "--no-first-run"
      ; "--remote-debugging-port=0"
      ; "--user-data-dir=" ^ profile
      ; "about:blank"
      ]
  in
  Fun.protect ~finally:(fun () ->
    Eio.Process.signal chrome Sys.sigterm;
    ignore (Eio.Process.await chrome))
  @@ fun () ->
  (* Chrome writes the port it picked to this file *)
  let port_file = Filename.concat profile "DevToolsActivePort" in
  let read_port () =
    try In_channel.with_open_text port_file In_channel.input_line with
    | Sys_error _ -> None
  in
  let rec port tries =
    match read_port () with
    | Some port -> port
    | None when tries = 0 -> failwith "Chrome didn't start"
    | None ->
      Eio_unix.sleep 0.1;
      port (tries - 1)
  in
  let browser =
    BrowserType.connect_over_cdp (chromium pw) ("http://127.0.0.1:" ^ port 100)
  in
  let context = List.hd (Browser.contexts browser) in
  f context (BrowserContext.new_page context);
  Browser.close browser;
  after ()
;;

(* Chrome stops a service worker that looks idle after 30 seconds, but not while
   it's being debugged, as Playwright does. This download takes 75 seconds: 100
   articles, 4 at a time, 3 seconds each. So there's a heartbeat in the middle of
   it, which must not start a second download. *)
let long_download env pw server =
  Fake_elfeed.set_article_delay server 3.;
  with_undebugged_chrome
    env
    pw
    (fun context page ->
       Clock.install context;
       open_app ~entries:100 server page;
       next_heartbeat context)
    ~after:(fun () ->
      let distinct () =
        List.length (List.sort_uniq String.compare (Fake_elfeed.article_requests server))
      in
      let deadline = Unix.gettimeofday () +. 85. in
      while distinct () < 100 && Unix.gettimeofday () < deadline do
        Eio_unix.sleep 0.5
      done;
      Alcotest.(check int) "all articles downloaded" 100 (distinct ());
      Alcotest.(check int)
        "each of them once"
        100
        (List.length (Fake_elfeed.article_requests server)))
;;

(* {1 Running them} *)

(* Relative to the root of the repository, where [dune exec] is run *)
let dist = "_build/default/web/dist"

let () =
  if not (Sys.file_exists dist) then failwith "Build the app first: dune build @web/dist";
  Driver.install ();
  Eio_main.run
  @@ fun env ->
  Playwright.run ~env
  @@ fun pw ->
  let browser = BrowserType.launch ~channel:"chrome" (chromium pw) in
  (* Each test gets its own server and a fresh browser profile *)
  let with_server ?entries f =
    Eio.Switch.run
    @@ fun sw ->
    let dist = Eio.Path.(env#fs / dist) in
    f (Fake_elfeed.start ~sw ~net:env#net ~clock:env#clock ~dist ?entries ())
  in
  let test ?(speed = `Quick) name f =
    Alcotest.test_case name speed (fun () ->
      with_server
      @@ fun server ->
      let context = Browser.new_context browser in
      Fun.protect
        ~finally:(fun () -> BrowserContext.close context)
        (fun () -> f server context (BrowserContext.new_page context)))
  in
  let result =
    match
      Alcotest.run
        ~and_exit:false
        "elfeed-offline e2e"
        [ ( "articles"
          , [ test "n then p shows the first article" n_then_p
            ; test "embedded pages run, article scripts don't" embeds_but_no_scripts
            ; test "links can't replace the app" links_leave_the_app_open
            ] )
        ; ( "offline copy"
          , [ test "is downloaded once per update" full_download_once
            ; test "saves what it can" save_with_a_failure
            ; test "is downloaded again after Clear" clear_then_download_again
            ; Alcotest.test_case "isn't cut off when it's long" `Slow (fun () ->
                with_server ~entries:100 (long_download env pw))
            ] )
        ; ( "tags"
          , [ test "starred while online, saved in Emacs" star_while_online
            ; test "changed offline, synced when back" tags_changed_offline_sync_later
            ; test
                "changed offline, still there after a reload"
                offline_change_survives_reload
            ; test
                "read, then not listed by the offline copy"
                read_entry_stays_hidden_offline
            ; test
                "changed while elfeed-web is disabled, saved once it's back"
                changes_while_disabled_land_later
            ; test "changed in Emacs, shown after a search" tags_changed_in_emacs_show_up
            ; test
                "changed for an entry deleted in Emacs, others still saved"
                entry_deleted_in_emacs
            ; test
                ~speed:`Slow
                "a sync that hangs doesn't block the next"
                hung_sync_doesnt_block_the_next
            ; test "opened, marked read" opened_is_read
            ; test
                "opened, then marked unread, stays unread"
                opened_then_unread_stays_unread
            ] )
        ]
    with
    | () -> 0
    | exception Alcotest.Test_error -> 1
  in
  Browser.close browser;
  if result <> 0 then exit result
;;
