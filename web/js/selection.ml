(** Moving through the results list.

    The selected index is a cursor into the results: [None] if, and only if,
    the results are empty. The opened entry stays in the results while it is
    open, even if it no longer matches the query, e.g. after marking it as read
    in an unread view, so next and previous are relative to its position. *)

let index_of results webid = List.find_index (String.equal webid) results

(** [clamp ~n selected] is a valid selected index for [n] results *)
let clamp ~n selected =
  if n = 0 then None
  else Some (Option.value selected ~default:0 |> max 0 |> min (n - 1))

let select_next ~n selected = clamp ~n (Option.map (fun i -> i + 1) selected)

let select_prev ~n selected = clamp ~n (Option.map (fun i -> i - 1) selected)

(** The index of the entry to open after [opened]. If [opened] isn't in the
    results, e.g. it was opened from a link, that's the selected entry. *)
let next ~results ~selected opened =
  let n = List.length results in
  match index_of results opened with
  | Some i ->
      if i + 1 < n then Some (i + 1) else None
  | None ->
      clamp ~n selected

(** The index of the entry to open before [opened], if [opened] is in the
    results. *)
let prev ~results opened =
  match index_of results opened with
  | Some i when i > 0 ->
      Some (i - 1)
  | _ ->
      None
