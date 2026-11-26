open Brr
module Media = Brr_io.Media

let audio = lazy (Util.get_element_by_id_exn "tts-player" |> Media.El.of_el)

let play_blob blob =
  let audio = Lazy.force audio in
  let url_api = Jv.get Jv.global "URL" in
  let url =
    Jv.call url_api "createObjectURL" [|Blob.to_jv blob|] |> Jv.to_jstr
  in
  Media.El.set_src audio url ; Media.El.play audio
