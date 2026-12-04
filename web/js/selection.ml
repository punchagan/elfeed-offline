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

(** [keep_opened ~old_results ~new_results opened] keeps [opened] in the
    results when they are reloaded for the same query, so that you don't lose
    your place, e.g. after marking it as read in an unread view. If [opened] was
    in [old_results] and isn't in [new_results], it goes before the first entry
    that followed it and is still there, or at the end. *)
let keep_opened ~old_results ~new_results opened =
  if List.mem opened new_results || not (List.mem opened old_results) then
    new_results
  else
    let rec after = function
      | [] ->
          []
      | x :: rest ->
          if String.equal x opened then rest else after rest
    in
    match List.find_opt (fun w -> List.mem w new_results) (after old_results) with
    | None ->
        new_results @ [opened]
    | Some next ->
        List.concat_map
          (fun w -> if String.equal w next then [opened; w] else [w])
          new_results
