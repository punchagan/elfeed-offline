(* Takes the screenshots of the web app's manifest, with the demo's sample
   data, served by the fake elfeed-web. See the dune file for how to run it.

   Opens the newest of Elfeed-offline's own releases, from the sample data, or
   the first entry whose title contains the text given as an argument. *)

open Playwright

(* Relative to the root of the repository, where [dune exec] is run *)
let dist = "_build/default/web/dist"
let sample = "web/elfeed"

let open_app server page =
  ignore (Page.goto page (Fake_elfeed.url server));
  ignore (Page.wait_for_function page "() => !!navigator.serviceWorker.controller");
  Expect.to_contain_text ~timeout:30_000. "found" (Page.locator page "#status")
;;

(* Opens the entry from the URL, like a link to it would, with a search for its
   feed, so that the list shows it however old it is. reading=1 is what tapping
   an entry on a phone adds: without it, a narrow screen shows the list, not the
   article. *)
let open_entry (webid, title, feed_url) page =
  let params =
    `Assoc
      [ "q", `String ("=" ^ feed_url); "webid", `String webid; "reading", `String "1" ]
  in
  Printf.sprintf
    "location.hash = new URLSearchParams(%s).toString()"
    (Yojson.Safe.to_string params)
  |> Page.evaluate page
  |> ignore;
  Expect.to_have_text title (Page.locator page "#nav-title");
  Page.locator page "#content"
  |> Locator.content_frame
  |> FrameLocator.locator "body"
  |> Expect.to_be_visible;
  (* Its images come from the web *)
  Eio_unix.sleep 2.
;;

let releases_feed = "https://github.com/punchagan/elfeed-offline/releases.atom"

(* The webid, title and feed URL of the entry to open *)
let entry_to_open () =
  let open Yojson.Safe.Util in
  let entries =
    In_channel.with_open_text (Filename.concat sample "search") In_channel.input_all
    |> Yojson.Safe.from_string
    |> to_list
  in
  let title e = e |> member "title" |> to_string in
  let feed_url e = e |> member "feed" |> member "url" |> to_string in
  let webid_title e = e |> member "webid" |> to_string, title e, feed_url e in
  let version e =
    let t = title e in
    let t =
      if String.starts_with ~prefix:"v" t then String.sub t 1 (String.length t - 1) else t
    in
    String.split_on_char '.' t |> List.map int_of_string_opt
  in
  match Array.to_list Sys.argv with
  | _ :: part :: _ ->
    (match
       List.find_opt
         (fun e ->
            let t = title e in
            let n = String.length part in
            let rec has i =
              i + n <= String.length t && (String.sub t i n = part || has (i + 1))
            in
            has 0)
         entries
     with
     | Some e -> webid_title e
     | None -> failwith ("No entry's title contains " ^ part))
  | _ ->
    entries
    |> List.filter (fun e -> feed_url e = releases_feed)
    |> List.sort (fun a b -> compare (version b) (version a))
    |> (function
     | e :: _ -> webid_title e
     | [] -> failwith ("No entries from " ^ releases_feed ^ " in the sample data"))
;;

(* Generating audio can fail, as it once did for no clear reason. Then play
   tries again. *)
let listen page =
  let position = Page.locator page "#player-position" in
  Page.locator page "#listen-entry" |> Locator.click;
  let rec wait tries =
    match Locator.text_content position with
    | Some text when String.ends_with ~suffix:"(playing)" text -> ()
    | Some text when String.ends_with ~suffix:"try again)" text && tries > 0 ->
      prerr_endline text;
      Page.locator page "#player-toggle" |> Locator.click;
      wait (tries - 1)
    | Some text when String.ends_with ~suffix:"try again)" text -> failwith text
    | _ ->
      Eio_unix.sleep 0.5;
      wait tries
  in
  (* The first time, the voice model is downloaded, and the first chunk takes
     a while to generate *)
  wait 3
;;

let rec mkdir_p dir =
  if not (Sys.file_exists dir)
  then (
    mkdir_p (Filename.dirname dir);
    Sys.mkdir dir 0o755)
;;

let mobile = 390, 844
let desktop = 1200, 800

let () =
  if not (Sys.file_exists dist) then failwith "Build the app first: dune build @web/dist";
  if not (Sys.file_exists (Filename.concat sample "search"))
  then
    failwith "Generate the sample data first: dune exec -- elfeed-offline-generate-sample";
  let entry = entry_to_open () in
  let shots =
    [ ("web/screenshots/desktop.png", desktop, fun page -> open_entry entry page)
    ; ( "web/screenshots/mobile.png"
      , mobile
      , fun page ->
          open_entry entry page;
          listen page )
    ]
  in
  Driver.install ();
  Eio_main.run
  @@ fun env ->
  Playwright.run ~env
  @@ fun pw ->
  let browser = BrowserType.launch ~channel:"chrome" (chromium pw) in
  Fun.protect ~finally:(fun () -> Browser.close browser)
  @@ fun () ->
  List.iter
    (fun (file, viewport, prepare) ->
       (* A fresh server and profile for each, so that nothing is read yet:
          opening an entry marks it read *)
       Eio.Switch.run
       @@ fun sw ->
       let server =
         Fake_elfeed.start
           ~sw
           ~net:env#net
           ~clock:env#clock
           ~dist:Eio.Path.(env#fs / dist)
           ~sample:Eio.Path.(env#fs / sample)
           ()
       in
       let is_mobile = viewport = mobile in
       let context =
         Browser.new_context
           ~viewport
           ~device_scale_factor:1.
           ~is_mobile
           ~has_touch:is_mobile
           browser
       in
       Fun.protect ~finally:(fun () -> BrowserContext.close context)
       @@ fun () ->
       let page = BrowserContext.new_page context in
       open_app server page;
       prepare page;
       let png = Page.screenshot ~animations:`Disabled ~caret:`Hide page in
       mkdir_p (Filename.dirname file);
       Out_channel.with_open_bin file (fun oc -> Out_channel.output_string oc png);
       Printf.printf "Saved %s\n%!" file)
    shots
;;
