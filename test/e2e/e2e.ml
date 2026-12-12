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
let open_app server page =
  ignore (Page.goto page (Fake_elfeed.url server));
  ignore (Page.wait_for_function page "() => !!navigator.serviceWorker.controller");
  Expect.to_have_text "found 4 items" (status page)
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
  Fake_elfeed.set_article_delay server 1.;
  open_app server page;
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
  let test name f =
    Alcotest.test_case name `Quick (fun () ->
      Eio.Switch.run
      @@ fun sw ->
      let dist = Eio.Path.(env#fs / dist) in
      let server = Fake_elfeed.start ~sw ~net:env#net ~clock:env#clock ~dist () in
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
        [ "articles", [ test "n then p shows the first article" n_then_p ]
        ; ( "offline copy"
          , [ test "is downloaded once per update" full_download_once
            ; test "saves what it can" save_with_a_failure
            ; test "is downloaded again after Clear" clear_then_download_again
            ] )
        ]
    with
    | () -> 0
    | exception Alcotest.Test_error -> 1
  in
  Browser.close browser;
  if result <> 0 then exit result
;;
