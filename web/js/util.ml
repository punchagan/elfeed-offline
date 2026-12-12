open Brr

let get_element_by_id_exn id =
  match id |> Jstr.of_string |> Document.find_el_by_id G.document with
  | Some el -> el
  | _ -> "Failed to find element with id: " ^ id |> failwith
;;

let set_text el txt =
  let text_node = El.txt (Jstr.v txt) in
  El.set_children el [ text_node ]
;;

let set_status txt =
  let status_el = get_element_by_id_exn "status" in
  set_text status_el txt
;;

let get_query () =
  let q_el = get_element_by_id_exn "q" in
  El.prop El.Prop.value q_el |> Jstr.trim
;;

let set_query q =
  let q_el = get_element_by_id_exn "q" in
  El.set_prop El.Prop.value q q_el
;;

let set_if_changed var new_value =
  let current_value = Lwd.peek var in
  if current_value <> new_value then Lwd.set var new_value
;;

let toggle_query_term text =
  let current_q = Lwd.peek State.state.search_query in
  let new_q = Offline_search.Query.toggle_term current_q (Jstr.to_string text) in
  set_if_changed State.state.search_query new_q
;;

let requested_path = ref (Jstr.v "start.html")

let replace_iframe_location (el : El.t) (path : Jstr.t) =
  if not (Jstr.equal !requested_path path)
  then (
    let win = Jv.get (El.to_jv el) "contentWindow" in
    let loc = Jv.get win "location" in
    requested_path := path;
    ignore @@ Jv.call loc "replace" [| Jv.of_jstr path |];
    (* Clear iframe body for visual feedback  *)
    let doc = Jv.get (El.to_jv el) "contentDocument" in
    match Jv.find doc "body" with
    | Some body ->
      let loading = El.v (Jstr.v "span") [ El.txt (Jstr.v "Loading ...") ] in
      El.set_children (El.of_jv body) [ loading ]
    | None -> ())
;;
