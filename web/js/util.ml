open Brr

let add_or_remove_substring s sub =
  match Jstr.find_sub ~sub s with
  | Some pos ->
      (* Remove sub from s *)
      let n = Jstr.length sub in
      let before = Jstr.sub ~start:0 ~len:pos s |> Jstr.trim in
      let after =
        Jstr.sub ~start:(pos + n) ~len:(Jstr.length s - pos - n) s |> Jstr.trim
      in
      if Jstr.is_empty before then after
      else if Jstr.is_empty after then before
      else Jstr.append before (Jstr.append (Jstr.of_string " ") after)
  | None ->
      (* Add sub to s *)
      if Jstr.is_empty s then sub
      else Jstr.append (Jstr.trim s) (Jstr.append (Jstr.of_string " ") sub)

let get_element_by_id_exn id =
  match id |> Jstr.of_string |> Document.find_el_by_id G.document with
  | Some el ->
      el
  | _ ->
      "Failed to find element with id: " ^ id |> failwith

let set_text el txt =
  let text_node = El.txt (Jstr.v txt) in
  El.set_children el [text_node]

let set_status txt =
  let status_el = get_element_by_id_exn "status" in
  set_text status_el txt

let get_query () =
  let q_el = get_element_by_id_exn "q" in
  El.prop El.Prop.value q_el |> Jstr.trim

let set_query q =
  let q_el = get_element_by_id_exn "q" in
  El.set_prop El.Prop.value q q_el

let set_if_changed var new_value =
  let current_value = Lwd.peek var in
  if current_value <> new_value then Lwd.set var new_value

let toggle_query_term text =
  let current_q = Lwd.peek State.state.search_query |> Jstr.of_string in
  let new_q = add_or_remove_substring current_q text in
  set_if_changed State.state.search_query (Jstr.to_string new_q)

let replace_iframe_location (el : El.t) (path : Jstr.t) =
  let win = Jv.get (El.to_jv el) "contentWindow" in
  let loc = Jv.get win "location" in
  let pathname = Jv.get loc "pathname" in
  if not (Jstr.equal (Jv.to_jstr pathname) path) then (
    ignore @@ Jv.call loc "replace" [|Jv.of_jstr path|] ;
    (* Clear iframe body for visual feedback  *)
    let doc = Jv.get (El.to_jv el) "contentDocument" in
    match Jv.find doc "body" with
    | Some body ->
        let loading = El.v (Jstr.v "span") [El.txt (Jstr.v "Loading ...")] in
        El.set_children (El.of_jv body) [loading]
    | None ->
        () )
