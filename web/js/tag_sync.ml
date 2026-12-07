module Key = struct
  type t =
    { webid : string
    ; tag : string
    }

  let compare = compare
end

module KeyMap = Map.Make (Key)

let empty = KeyMap.empty

type op =
  | Add
  | Remove

type t = op KeyMap.t

module GroupMap = Map.Make (struct
    type t = string * op

    let compare = compare
  end)

let shown ~webid ~tags_snapshot t =
  KeyMap.fold
    (fun { Key.webid = w; tag } op acc ->
       match op with
       | Add when w = webid && not (List.mem tag acc) -> tag :: acc
       | Remove when w = webid && List.mem tag acc -> List.filter (fun t -> t <> tag) acc
       | _ -> acc)
    t
    tags_snapshot
;;

let change ~tags_snapshot ~webid ~tag op t =
  let shown_tags = shown ~webid ~tags_snapshot t in
  let has_tag = List.mem tag shown_tags in
  match has_tag, op with
  | true, Add | false, Remove -> t
  | _ ->
    (* The entry is the user's latest intent for this key, replacing any
         earlier one *)
    KeyMap.add { Key.webid; tag } op t
;;

let drop ~webid t = KeyMap.filter (fun { Key.webid = w; _ } _ -> w <> webid) t

type request =
  { op : op
  ; tag : string
  ; webids : string list
  }

let pending t =
  KeyMap.fold
    (fun { Key.webid; tag } op acc ->
       let key = tag, op in
       let webids =
         match GroupMap.find_opt key acc with
         | Some l -> l
         | None -> []
       in
       GroupMap.add key (webid :: webids) acc)
    t
    GroupMap.empty
  |> GroupMap.bindings
  |> List.map (fun ((tag, op), webids) -> { op; tag; webids })
;;

let ack (sent : request list) (t : t) : t =
  List.fold_left
    (fun acc { op; tag; webids } ->
       List.fold_left
         (fun acc webid ->
            KeyMap.update
              { Key.webid; tag }
              (function
                | Some o when o = op ->
                  (* The latest intent landed *)
                  None
                | other ->
                  (* The user changed it during the sync: send it next time *)
                  other)
              acc)
         acc
         webids)
    t
    sent
;;

type entry =
  { webid : string
  ; tag : string
  ; op : op
  }

let to_list t =
  KeyMap.bindings t |> List.map (fun ({ Key.webid; tag }, op) -> { webid; tag; op })
;;

let of_list entries =
  List.fold_left
    (fun t { webid; tag; op } -> KeyMap.add { Key.webid; tag } op t)
    empty
    entries
;;

let apply_landed ~webid tags (landed : request list) =
  List.fold_left
    (fun tags { op; tag; webids } ->
       if not (List.mem webid webids)
       then tags
       else (
         match op with
         | Add -> if List.mem tag tags then tags else tags @ [ tag ]
         | Remove -> List.filter (( <> ) tag) tags))
    tags
    landed
;;
