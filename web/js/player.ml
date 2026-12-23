open Brr
module Storage = Brr_io.Storage
module Media = Brr_io.Media

type session =
  { entry : State.entry
  ; playlist : State.entry list
  ; open_selected_entry : unit -> unit
  ; entry_index : int
  ; chunks : string list Lwd.var
  ; chunk_index : int Lwd.var
  ; paused : bool Lwd.var
  ; loaded : bool Lwd.var
  ; mutable audio : (Blob.t, Jv.Error.t) result Fut.t option array
  ; error : string option Lwd.var
  }

type snapshot =
  { chunks : string list
  ; chunk_index : int
  ; paused : bool
  ; loaded : bool
  ; error : string option
  }

let snapshot_of_session (session : session) =
  let open Lwd.Infix in
  Lwd.get session.chunks
  >>= fun chunks ->
  Lwd.get session.chunk_index
  >>= fun chunk_index ->
  Lwd.get session.paused
  >>= fun paused ->
  Lwd.get session.loaded
  >>= fun loaded ->
  Lwd.get session.error
  >>= fun error -> Lwd.return { chunks; chunk_index; paused; loaded; error }
;;

let current_url = ref None
let current : session option Lwd.var = Lwd.var None
let audio = lazy (Util.get_element_by_id_exn "tts-player" |> Media.El.of_el)
let player_bar = lazy (Util.get_element_by_id_exn "player-bar")

module PlaybackSpeed = struct
  let storage = Storage.local G.window
  let speeds = [ 0.75; 1.0; 1.25; 1.5; 1.75; 2.0; 2.25; 2.5 ]

  let stored_speed () =
    Storage.get_item storage (Jstr.v "playback_speed")
    |> Option.map Jstr.to_float
    |> Option.value ~default:1.0
  ;;

  let speed = Lwd.var (stored_speed ())

  let next_speed () =
    let current = Lwd.peek speed in
    let spd = List.find_opt (fun s -> s > current) speeds in
    match spd with
    | Some next -> Lwd.set speed next
    | None -> Lwd.set speed (List.hd speeds)
  ;;

  let update speed =
    Storage.set_item storage (Jstr.v "playback_speed") (Jstr.v (string_of_float speed))
    |> ignore;
    Media.El.set_playback_rate (Lazy.force audio) speed;
    Media.El.set_default_playback_rate (Lazy.force audio) speed
  ;;

  let hookup_localstorage () =
    let root = Lwd.get speed |> Lwd.observe in
    Lwd.set_on_invalidate root (fun _ ->
      G.request_animation_frame (fun _ -> update (Lwd.quick_sample root)) |> ignore);
    update (Lwd.quick_sample root)
  ;;
end

module AutoPlay = struct
  let storage = Storage.local G.window

  let stored () =
    Storage.get_item storage (Jstr.v "autoplay")
    |> Option.map Jstr.to_string
    |> Option.map bool_of_string
    |> Option.value ~default:true
  ;;

  let enabled = Lwd.var (stored ())

  let toggle () =
    let current = Lwd.peek enabled in
    Lwd.set enabled (not current)
  ;;

  let update enabled =
    Storage.set_item storage (Jstr.v "autoplay") (Jstr.v (string_of_bool enabled))
    |> ignore
  ;;

  let hookup_localstorage () =
    let root = Lwd.get enabled |> Lwd.observe in
    Lwd.set_on_invalidate root (fun _ ->
      G.request_animation_frame (fun _ -> update (Lwd.quick_sample root)) |> ignore);
    update (Lwd.quick_sample root)
  ;;
end

(* Silent audio used to trick Android to continue playing audio with screen locked *)
let keepalive =
  lazy
    (let el = El.v (Jstr.v "audio") [] in
     let a = Media.El.of_el el in
     let sr = 24000 in
     let silence = Jv.new' (Jv.get Jv.global "Float32Array") [| Jv.of_int sr |] in
     let wav = Jv.call Jv.global "phononEncodeWav" [| silence; Jv.of_int sr |] in
     let url = Jv.call (Jv.get Jv.global "URL") "createObjectURL" [| wav |] in
     Media.El.set_src a (Jv.to_jstr url);
     Jv.set (Media.El.to_jv a) "loop" Jv.true';
     a)
;;

let play_blob blob =
  let audio = Lazy.force audio in
  let url_api = Jv.get Jv.global "URL" in
  let url = Jv.call url_api "createObjectURL" [| Blob.to_jv blob |] |> Jv.to_jstr in
  Media.El.set_src audio url;
  (match !current_url with
   | Some old_url -> ignore (Jv.call url_api "revokeObjectURL" [| Jv.of_jstr old_url |])
   | None -> ());
  current_url := Some url;
  Media.El.play audio
;;

let on_event ~event ~once f =
  let target = El.as_target (Media.El.to_el (Lazy.force audio)) in
  let opts = Ev.listen_opts ~once () in
  ignore (Ev.listen ~opts event f target)
;;

let render doc =
  let player_bar = Lazy.force player_bar in
  let session_doc, speed, auto_play = doc in
  (* Display playback speed *)
  let speed_el = Util.get_element_by_id_exn "player-speed" in
  Util.set_text speed_el (Printf.sprintf "%gx" speed);
  (* Set autoplay switch  position *)
  let autoplay_switch = Util.get_element_by_id_exn "player-autoplay" in
  El.set_prop El.Prop.checked auto_play autoplay_switch;
  match session_doc with
  | None -> El.set_at At.Name.hidden (Some (Jstr.v "")) player_bar
  | Some
      ({ entry; entry_index; playlist; _ }, { chunks; chunk_index; paused; loaded; error })
    ->
    let title_el = Util.get_element_by_id_exn "player-title" in
    Util.set_text title_el entry.title;
    let total = List.length chunks in
    (* Disable prev chunk button *)
    if chunk_index = 0
    then
      El.set_at
        At.Name.disabled
        (Some (Jstr.v "true"))
        (Util.get_element_by_id_exn "player-prev")
    else El.set_at At.Name.disabled None (Util.get_element_by_id_exn "player-prev");
    (* Disable next chunk button *)
    if chunk_index >= total - 1
    then
      El.set_at
        At.Name.disabled
        (Some (Jstr.v "true"))
        (Util.get_element_by_id_exn "player-next")
    else El.set_at At.Name.disabled None (Util.get_element_by_id_exn "player-next");
    (* Disable prev entry button *)
    let prev_entry_btn = Util.get_element_by_id_exn "player-prev-entry" in
    if entry_index <= 0
    then El.set_at At.Name.disabled (Some (Jstr.v "true")) prev_entry_btn
    else El.set_at At.Name.disabled None prev_entry_btn;
    (* Disable next entry button *)
    let next_entry_btn = Util.get_element_by_id_exn "player-next-entry" in
    if entry_index >= List.length playlist - 1
    then El.set_at At.Name.disabled (Some (Jstr.v "true")) next_entry_btn
    else El.set_at At.Name.disabled None next_entry_btn;
    let location =
      if total > 0 then Printf.sprintf "%d / %d" (chunk_index + 1) total else ""
    in
    let progress =
      match error, paused, loaded with
      | Some error, _, _ -> Printf.sprintf "%s · %s (%s)" entry.feed.title location error
      | None, true, _ -> Printf.sprintf "%s · %s (paused)" entry.feed.title location
      | None, false, true -> Printf.sprintf "%s · %s (playing)" entry.feed.title location
      | None, false, false ->
        Printf.sprintf "%s · %s (loading...)" entry.feed.title location
    in
    Media_session.set_metadata ~title:entry.title ~feed:entry.feed.title;
    El.set_class (Jstr.v "paused") paused player_bar;
    let progress_el = Util.get_element_by_id_exn "player-position" in
    Util.set_text progress_el progress;
    El.set_at At.Name.hidden None player_bar;
    ()
;;

let hookup_render () =
  let doc =
    let open Lwd.Infix in
    Lwd.get current
    >>= function
    | None ->
      Lwd.get PlaybackSpeed.speed
      >>= fun s -> Lwd.get AutoPlay.enabled >>= fun auto -> Lwd.return (None, s, auto)
    | Some session ->
      snapshot_of_session session
      >>= fun snap ->
      Lwd.get PlaybackSpeed.speed
      >>= fun speed ->
      Lwd.get AutoPlay.enabled >|= fun auto_play -> Some (session, snap), speed, auto_play
  in
  let root = Lwd.observe doc in
  Lwd.set_on_invalidate root (fun _ ->
    G.request_animation_frame (fun _ -> render (Lwd.quick_sample root)) |> ignore);
  (* Initial render: caches the value so future invalidations fire the callback *)
  render (Lwd.quick_sample root)
;;

let pause () =
  (match Lwd.peek current with
   | Some cur -> Lwd.set cur.paused true
   | None -> ());
  Media_session.set_state "paused";
  (* NOTE: the order of pausing here is important, otherwise the controls on
     Android lock screen are lost on resuming after a pause. *)
  Media.El.pause (Lazy.force audio);
  Media.El.pause (Lazy.force keepalive)
;;

let stop () =
  Lwd.set current None;
  Media_session.set_state "none";
  Media.El.pause (Lazy.force audio);
  Media.El.pause (Lazy.force keepalive)
;;

let get_audio_blob index =
  match Lwd.peek current with
  | Some { audio; chunks; _ } when index >= 0 && index < Array.length audio ->
    (match Array.get audio index with
     | Some fut -> fut
     | None ->
       let chunk = List.nth (Lwd.peek chunks) index in
       let fut = Tts.speak chunk in
       Array.set audio index (Some fut);
       fut)
  | Some _ -> Fut.error (Jv.Error.v (Jstr.v "Invalid chunk index"))
  | None -> Fut.error (Jv.Error.v (Jstr.v "No current session"))
;;

let is_current_session_index session index =
  match Lwd.peek current with
  | Some cur -> cur == session && Lwd.peek cur.chunk_index = index
  | None -> false
;;

let play_chunk index =
  match Lwd.peek current with
  | Some ({ chunks; _ } as cur) ->
    let n = List.length (Lwd.peek chunks) in
    if index >= 0 && index < n
    then (
      Lwd.set cur.chunk_index index;
      Lwd.set cur.loaded false;
      Lwd.set cur.error None;
      (* NOTE: We don't want to set media state to pause *)
      Media.El.pause (Lazy.force audio);
      let blob = get_audio_blob index in
      (* Generate next chunk audio, if needed *)
      if index + 1 < n then get_audio_blob (index + 1) |> ignore;
      Fut.await blob (function
        | Ok blob ->
          let paused = Lwd.peek cur.paused in
          if is_current_session_index cur index && not paused
          then (
            Lwd.set cur.loaded true;
            play_blob blob |> ignore)
        | Error e ->
          (* Forget the failure, so that pressing play tries again *)
          Array.set cur.audio index None;
          if is_current_session_index cur index
          then (
            Lwd.set cur.error (Some "couldn't generate audio, press play to try again");
            pause ());
          Console.log
            [ Jv.of_string
                (Printf.sprintf
                   "Error generating TTS audio: %s"
                   (e |> Jv.Error.message |> Jstr.to_string))
            ]))
    else Console.log [ Jstr.v (Printf.sprintf "Invalid chunk index: %d" index) ]
  | None -> ()
;;

let resume () =
  match Lwd.peek current with
  | Some cur ->
    Lwd.set cur.paused false;
    if not (Lwd.peek cur.loaded)
    then play_chunk (Lwd.peek cur.chunk_index)
    else Lazy.force audio |> Media.El.play |> ignore;
    Lazy.force keepalive |> Media.El.play |> ignore;
    Media_session.set_state "playing"
  | None -> ()
;;

let prev () =
  match Lwd.peek current with
  | Some cur ->
    let prev_index = Lwd.peek cur.chunk_index - 1 in
    if prev_index >= 0 then play_chunk prev_index
  | None -> ()
;;

let next () =
  match Lwd.peek current with
  | Some cur ->
    let next_index = Lwd.peek cur.chunk_index + 1 in
    if next_index < List.length (Lwd.peek cur.chunks) then play_chunk next_index
  | None -> ()
;;

let hookup_handler btn handler =
  let btn_el = Util.get_element_by_id_exn btn in
  Ev.listen Ev.click (fun _evt -> handler ()) (El.as_target btn_el) |> ignore
;;

let listen ~open_selected_entry ~playlist ~entry_index entry =
  Media.El.pause (Lazy.force audio);
  Fut.await
    (Lazy.force keepalive |> Media.El.play)
    (function
      | Ok () -> ()
      | Error e ->
        (* Not worth telling the user: it only keeps the lock screen controls
           working, and reading aloud works without it *)
        Console.log
          [ Jv.of_string
              (Printf.sprintf
                 "Error playing keepalive audio: %s"
                 (e |> Jv.Error.message |> Jstr.to_string))
          ]);
  let session =
    { chunks = Lwd.var []
    ; chunk_index = Lwd.var 0
    ; entry
    ; open_selected_entry
    ; playlist
    ; entry_index
    ; paused = Lwd.var false
    ; loaded = Lwd.var false
    ; audio = [||]
    ; error = Lwd.var None
    }
  in
  Lwd.set current (Some session);
  Media_session.set_state "playing";
  Fut.await (Entry_content.content_paragraphs entry) (function
    | Ok chunks ->
      (match Lwd.peek current with
       | Some cur when session == cur ->
         Lwd.set cur.chunks chunks;
         cur.audio <- Array.make (List.length chunks) None;
         play_chunk 0
       | _ -> ())
    | Error e ->
      (match Lwd.peek current with
       | Some cur when session == cur ->
         stop ();
         Util.set_status "Couldn't load this article to read it aloud."
       | _ -> ());
      Console.log
        [ Jv.of_string
            (Printf.sprintf
               "Error fetching entry content: %s"
               (e |> Jv.Error.message |> Jstr.to_string))
        ])
;;

let next_entry () =
  match Lwd.peek current with
  | Some cur ->
    let next_index = cur.entry_index + 1 in
    if next_index < List.length cur.playlist
    then (
      let next_entry = List.nth cur.playlist next_index in
      listen
        ~open_selected_entry:cur.open_selected_entry
        ~playlist:cur.playlist
        ~entry_index:next_index
        next_entry)
  | None -> ()
;;

let prev_entry () =
  match Lwd.peek current with
  | Some cur ->
    let prev_index = cur.entry_index - 1 in
    if prev_index >= 0
    then (
      let prev_entry = List.nth cur.playlist prev_index in
      listen
        ~open_selected_entry:cur.open_selected_entry
        ~playlist:cur.playlist
        ~entry_index:prev_index
        prev_entry)
  | None -> ()
;;

let on_ended =
  fun _evt ->
  match Lwd.peek current with
  | Some { chunk_index; chunks; entry_index; playlist; _ } ->
    let next_index = Lwd.peek chunk_index + 1 in
    if next_index < List.length (Lwd.peek chunks)
    then play_chunk next_index
    else if Lwd.peek AutoPlay.enabled && entry_index < List.length playlist - 1
    then next_entry ()
    else stop ()
  | None -> ()
;;

let init () =
  hookup_render ();
  let title_el = Util.get_element_by_id_exn "player-title" in
  Ev.listen
    Ev.click
    (fun _evt ->
       match Lwd.peek current with
       | Some cur ->
         (match
            List.find_index (fun webid -> webid = cur.entry.webid) State.state.results
          with
          | Some idx ->
            Lwd.set State.state.selected_index (Some idx);
            cur.open_selected_entry ()
          | None -> ())
       | None -> ())
    (El.as_target title_el)
  |> ignore;
  PlaybackSpeed.hookup_localstorage ();
  AutoPlay.hookup_localstorage ();
  on_event ~event:Ev.ended ~once:false on_ended;
  Media_session.on "pause" pause;
  Media_session.on "play" resume;
  Media_session.on "nexttrack" next_entry;
  Media_session.on "previoustrack" prev_entry;
  hookup_handler "player-next" next;
  hookup_handler "player-prev" prev;
  hookup_handler "player-stop" stop;
  hookup_handler "player-toggle" (fun () ->
    match Lwd.peek current with
    | Some cur -> if Lwd.peek cur.paused then resume () else pause ()
    | None -> ());
  hookup_handler "player-speed" (fun () -> PlaybackSpeed.next_speed ());
  hookup_handler "player-next-entry" next_entry;
  hookup_handler "player-prev-entry" prev_entry;
  hookup_handler "player-autoplay" AutoPlay.toggle;
  ()
;;
