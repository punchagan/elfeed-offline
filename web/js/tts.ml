open Brr
module Media = Brr_io.Media

let model =
  lazy
    (let phonon = Jv.get Jv.global "PhononTTS" in
     let config =
       Jv.obj [|("lang", Jv.of_string "en"); ("device", Jv.of_string "auto")|]
     in
     let promise = Jv.call phonon "load" [|config|] in
     Fut.of_promise ~ok:Fun.id promise )

let speak ?voice text =
  let open Fut.Result_syntax in
  let* tts = Lazy.force model in
  let opts =
    match voice with
    | None ->
        Jv.obj [||]
    | Some v ->
        Jv.obj [|("voice", Jv.of_string v)|]
  in
  Fut.of_promise ~ok:Blob.of_jv
    (Jv.call tts "synthWav" [|Jv.of_string text; opts|])
