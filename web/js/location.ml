open Brr
open Brr_lwd

let set_state_from_location_hash () =
  let location = G.window |> Window.location in
  let params = Uri.fragment_params location in
  ( match Uri.Params.find (Jstr.v "q") params with
  | None ->
      ()
  | Some v ->
      State.state.search_query <- Jstr.to_string v ) ;
  ( match Uri.Params.find (Jstr.v "webid") params with
  | None ->
      ()
  | Some v ->
      Lwd.set State.state.opened (Some (Jstr.to_string v)) ) ;
  match Uri.Params.find (Jstr.v "reading") params with
  | None ->
      State.state.reading <- false
  | Some v ->
      State.state.reading <- not (Jstr.equal (Jstr.v "0") v)

let set_location_hash opened =
  let location = G.window |> Window.location in
  let fragments_assoc =
    if State.state.search_query <> "" then
      [(Jstr.v "q", Jstr.v State.state.search_query)]
    else []
  in
  let fragments_assoc =
    if State.state.reading then
      (Jstr.v "reading", Jstr.v "1") :: fragments_assoc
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
  let root =
    (* NOTE: search_query and reading are directly read from the app state to
       update the location hash. visible_entries is used as a proxy for updates
       to search query. reading is updated in the code when opened changes. *)
    Lwd.map2 (Lwd.get State.state.opened) (Lwd.get State.state.visible_entries)
      ~f:(fun o _ -> o )
    |> Lwd.observe
  in
  let update_hash () =
    let opened = Lwd.quick_sample root in
    set_location_hash opened
  in
  Lwd.set_on_invalidate root (fun _ ->
      G.request_animation_frame (fun _ -> update_hash ()) |> ignore ) ;
  update_hash ()
