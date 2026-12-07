open Brr
module Fetch = Brr_io.Fetch

let paragraphs_of_html html =
  let parser = Jv.new' (Jv.get Jv.global "DOMParser") [||] in
  let doc =
    Jv.call parser "parseFromString" [| Jv.of_string html; Jv.of_string "text/html" |]
  in
  let body = Jv.get doc "body" |> El.of_jv in
  (* TODO: Skip code blocks? *)
  (* TODO: Replace image with alt/title text *)
  (* TODO: List items need to be handled correctly. Maybe as separate sentences
     or something. *)
  El.children body
  |> List.map (fun el -> El.text_content el |> Jstr.to_string)
  |> List.filter (fun s -> String.trim s <> "")
;;

let content_paragraphs (entry : State.entry) =
  let open Fut.Result_syntax in
  let url = Jstr.v ("/elfeed/content/" ^ entry.content_hash) in
  let* resp = Fetch.url url in
  let* html = Fetch.Response.as_body resp |> Fetch.Body.text in
  Fut.ok
    (html
     |> Jstr.to_string
     |> paragraphs_of_html
     |> (fun paragraphs -> Printf.sprintf "%s. " entry.title :: paragraphs)
     |> Text_processing.equalize_chunk_lengths)
;;
