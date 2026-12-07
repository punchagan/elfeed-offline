open Brr

let ms () = Jv.get (Jv.get Jv.global "navigator") "mediaSession"

let set_metadata ~title ~feed =
  let ctor = Jv.get Jv.global "MediaMetadata" in
  let md =
    Jv.new'
      ctor
      [| Jv.obj [| "title", Jv.of_string title; "artist", Jv.of_string feed |] |]
  in
  Jv.set (ms ()) "metadata" md
;;

let set_state s = Jv.set (ms ()) "playbackState" (Jv.of_string s)

let on action f =
  ignore
    (Jv.call
       (ms ())
       "setActionHandler"
       [| Jv.of_string action; Jv.callback ~arity:1 (fun _ -> f ()) |])
;;
