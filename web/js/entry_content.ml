open Brr
module Fetch = Brr_io.Fetch

(* Brr has no function for an element's attributes *)
let attrs el =
  let attributes = Jv.get (El.to_jv el) "attributes" in
  Jv.call (Jv.get Jv.global "Array") "from" [| attributes |]
  |> Jv.to_list (fun at -> Jv.Jstr.get at "name", Jv.Jstr.get at "value")
  |> List.map (fun (name, value) -> Jstr.to_string name, Jstr.to_string value)
;;

let body_to_article_nodes (body : El.t) : Article_text.node list =
  let rec aux acc nodes =
    match nodes with
    | [] -> List.rev acc
    | node :: rest ->
      let new_acc =
        if El.is_txt node
        then Article_text.Text (Jstr.to_string (El.txt_text node)) :: acc
        else if El.is_el node
        then (
          let tag = Jstr.to_string (El.tag_name node) in
          let children = aux [] (El.children node) in
          Article_text.Element { tag; attrs = attrs node; children } :: acc)
        else (* Comments *)
          acc
      in
      aux new_acc rest
  in
  aux [] (El.children body)
;;

let paragraphs_of_html html =
  let parser = Jv.new' (Jv.get Jv.global "DOMParser") [||] in
  let doc =
    Jv.call parser "parseFromString" [| Jv.of_string html; Jv.of_string "text/html" |]
  in
  let body = Jv.get doc "body" |> El.of_jv in
  body_to_article_nodes body |> Article_text.paragraphs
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
