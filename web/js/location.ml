open Brr
open Brr_lwd

let set_state_from_location_hash () =
  let location = G.window |> Window.location in
  let params = Uri.fragment_params location in
  ( match Uri.Params.find (Jstr.v "q") params with
  | None ->
      ()
  | Some v ->
      Util.set_if_changed State.state.search_query (Jstr.to_string v) ) ;
  (* Only set values that changed: every set re-renders the navbar and re-runs
     the focus effect, and this runs on every hashchange. *)
  let opened =
    Uri.Params.find (Jstr.v "webid") params |> Option.map Jstr.to_string
  in
  Util.set_if_changed State.state.opened opened ;
  let reading =
    match Uri.Params.find (Jstr.v "reading") params with
    | None ->
        false
    | Some v ->
        not (Jstr.equal (Jstr.v "0") v)
  in
  Util.set_if_changed State.state.reading reading

let set_location_hash ~reading ~query opened =
  let location = G.window |> Window.location in
  let fragments_assoc =
    if query <> "" then [(Jstr.v "q", Jstr.v query)] else []
  in
  let fragments_assoc =
    if reading then (Jstr.v "reading", Jstr.v "1") :: fragments_assoc
    else fragments_assoc
  in
  let fragments =
    ( match opened with
      | Some webid ->
          (Jstr.v "webid", Jstr.v webid) :: fragments_assoc
      | None ->
          fragments_assoc )
    |> Uri.Params.of_assoc
  in
  let uri = Uri.with_fragment_params location fragments in
  Window.set_location G.window uri

let hook_location_update () =
  let open Lwd.Infix in
  let root =
    Lwd.return (fun opened reading query -> (opened, reading, query))
    <*> Lwd.get State.state.opened
    <*> Lwd.get State.state.reading
    <*> Lwd.get State.state.search_query
    |> Lwd.observe
  in
  let update_hash () =
    let opened, reading, query = Lwd.quick_sample root in
    set_location_hash ~reading ~query opened
  in
  Lwd.set_on_invalidate root (fun _ ->
      G.request_animation_frame (fun _ -> update_hash ()) |> ignore ) ;
  update_hash ()
