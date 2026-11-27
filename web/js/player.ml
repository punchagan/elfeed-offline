open Brr
module Media = Brr_io.Media

type session = {chunks: string list; index: int; webid: string}

let current_url = ref None

let current : session option ref = ref None

let audio = lazy (Util.get_element_by_id_exn "tts-player" |> Media.El.of_el)

let play_blob blob =
  let audio = Lazy.force audio in
  let url_api = Jv.get Jv.global "URL" in
  let url =
    Jv.call url_api "createObjectURL" [|Blob.to_jv blob|] |> Jv.to_jstr
  in
  Media.El.set_src audio url ;
  ( match !current_url with
  | Some old_url ->
      ignore (Jv.call url_api "revokeObjectURL" [|Jv.of_jstr old_url|])
  | None ->
      () ) ;
  current_url := Some url ;
  Media.El.play audio

let on_event event f =
  let target = El.as_target (Media.El.to_el (Lazy.force audio)) in
  let opts = Ev.listen_opts ~once:true () in
  ignore (Ev.listen ~opts event f target)

let wait_ended () =
  let fut, set = Fut.create () in
  on_event Ev.ended (fun _ -> set (Ok ())) ;
  fut

let generation = ref 0

let stop () =
  incr generation ;
  current := None ;
  Media_session.set_state "none" ;
  Media.El.pause (Lazy.force audio)

let play_all ?finished_cb ?voice ~webid paragraphs =
  stop () ;
  current := Some {chunks= paragraphs; index= 0; webid} ;
  Media_session.set_state "playing" ;
  let me = !generation in
  let live () = !generation = me in
  let open Fut.Result_syntax in
  let rec aux cur rest =
    (* start generating the next one before playing the current one *)
    let next, rest =
      match rest with
      | [] ->
          (None, [])
      | p :: rest ->
          (Some (Tts.speak ?voice p), rest)
    in
    let* blob = cur in
    if not (live ()) then Fut.ok ()
    else
      let* () = play_blob blob in
      let* () = wait_ended () in
      match next with
      | Some next when live () ->
          aux next rest
      | _ ->
          (match finished_cb with Some cb -> cb () | _ -> ()) ;
          stop () ; Fut.ok ()
  in
  match paragraphs with
  | [] ->
      Fut.ok ()
  | p :: rest ->
      Console.log
        [Jstr.v (Printf.sprintf "Generating TTS for next paragraph: %s" p)] ;
      aux (Tts.speak ?voice p) rest
