open Brr
module Media = Brr_io.Media

(* Loaded on first use. Forgotten if loading fails, say when offline, so that
   the next try loads it again *)
let loaded = ref None

let model () =
  match !loaded with
  | Some fut -> fut
  | None ->
    let phonon = Jv.get Jv.global "PhononTTS" in
    let config =
      Jv.obj
        [| "lang", Jv.of_string "en"
         ; "device", Jv.of_string "auto"
         ; (* Also read dates, times and phone numbers like a person would *)
           "rewrites", Jv.of_string "all"
        |]
    in
    let fut = Fut.of_promise ~ok:Fun.id (Jv.call phonon "load" [| config |]) in
    loaded := Some fut;
    Fut.await fut (function
      | Error _ -> loaded := None
      | Ok _ -> ());
    fut
;;

let speak ?voice text =
  let open Fut.Result_syntax in
  let* tts = model () in
  let opts =
    match voice with
    | None -> Jv.obj [||]
    | Some v -> Jv.obj [| "voice", Jv.of_string v |]
  in
  Fut.of_promise ~ok:Blob.of_jv (Jv.call tts "synthWav" [| Jv.of_string text; opts |])
;;

let speak_timed ?voice text =
  let open Fut.Result_syntax in
  let* tts = model () in
  let now () = Performance.now_ms G.performance in
  let t0 = now () in
  let* blob = speak ?voice text in
  let t1 = now () in
  let sample_rate = Jv.get tts "sampleRate" |> Jv.to_float in
  let audio_s = float (Blob.byte_length blob - 44) /. (2. *. sample_rate) in
  let gen_s = (t1 -. t0) /. 1000. in
  Console.log
    [ Jstr.v
        (Printf.sprintf
           "TTS generation took %.2f seconds for %.2f seconds audio (%.2fx real-time)"
           gen_s
           audio_s
           (audio_s /. gen_s))
    ];
  Fut.ok blob
;;

(* DEBUG: Use this to log the time it takes to generate TTS audio *)
(* let speak = speak_timed *)
