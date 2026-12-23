(* Turns an article into the paragraphs that are read aloud. *)

type node =
  | Text of string
  | Element of
      { tag : string (* in lower case *)
      ; attrs : (string * string) list
      ; children : node list
      }

(* Each of these starts a new paragraph, and so does the text after it *)
let is_block = function
  | "address"
  | "article"
  | "aside"
  | "blockquote"
  | "body"
  | "caption"
  | "dd"
  | "details"
  | "div"
  | "dl"
  | "dt"
  | "figcaption"
  | "figure"
  | "footer"
  | "h1"
  | "h2"
  | "h3"
  | "h4"
  | "h5"
  | "h6"
  | "header"
  | "hr"
  | "li"
  | "main"
  | "nav"
  | "ol"
  | "p"
  | "pre"
  | "section"
  | "summary"
  | "table"
  | "tbody"
  | "tfoot"
  | "thead"
  | "tr"
  | "ul" -> true
  | _ -> false
;;

(* Newlines and repeated spaces in HTML are just spaces *)
let normalise_whitespace s =
  String.map
    (function
      | '\n' | '\r' | '\t' | '\012' -> ' '
      | c -> c)
    s
  |> String.replace_all ~sub:"\xc2\xa0" ~by:" " (* non-breaking space *)
  |> String.split_on_char ' '
  |> List.filter (fun word -> word <> "")
  |> String.concat " "
;;

let rec text_content = function
  | Text s -> s
  | Element { tag = "br"; _ } -> "\n"
  | Element { children; _ } -> String.concat "" (List.map text_content children)
;;

let code_skipped node =
  let code = text_content node in
  let lines =
    String.split_on_char '\n' code |> List.filter (fun line -> String.trim line <> "")
  in
  match List.length lines with
  | 0 -> ""
  | 1 -> "Skipped a line of code."
  | n -> Printf.sprintf "Skipped %d lines of code." n
;;

let add_stop s =
  let s = String.trim s in
  if s = ""
  then ""
  else if String.contains ".,!?:" (String.get s (String.length s - 1))
  then s
  else s ^ "."
;;

(* The site's name, for a link whose text is just a URL *)
let url_host node =
  let text = String.trim (text_content node) in
  let is_url =
    String.starts_with ~prefix:"http://" text
    || String.starts_with ~prefix:"https://" text
  in
  let drop_www host =
    if String.starts_with ~prefix:"www." host
    then String.sub host 4 (String.length host - 4)
    else host
  in
  if is_url then Uri.of_string text |> Uri.host |> Option.map drop_www else None
;;

(* The first of these that isn't blank, for an image's description *)
let first_text texts =
  List.filter_map Fun.id texts
  |> List.find_opt (fun text -> String.trim text <> "")
  |> Option.value ~default:""
;;

(* Commas between table cells, except after one that ends with punctuation *)
let join_cells cells =
  List.fold_left
    (fun row cell ->
       if row = ""
       then cell
       else if add_stop row = row
       then row ^ " " ^ cell
       else row ^ ", " ^ cell)
    ""
    cells
;;

let paragraphs nodes =
  (* The text of the current paragraph, until a block starts or ends *)
  let current = Buffer.create 256 in
  let finish ?(no_stop = false) done_ =
    let text = Buffer.contents current |> normalise_whitespace in
    let text = if no_stop then text else add_stop text in
    Buffer.clear current;
    if text = "" then done_ else text :: done_
  in
  let rec walk done_ = function
    | Text s ->
      Buffer.add_string current s;
      done_
    (* Skip these elements *)
    | Element { tag = "script" } | Element { tag = "style" } -> done_
    (* Skip these elements, but say so, in a paragraph of its own *)
    | Element { tag = "iframe"; _ } -> "Skipped embedded content." :: finish done_
    | Element { tag = "video"; _ } -> "Skipped a video." :: finish done_
    | Element { tag = "audio"; _ } -> "Skipped an audio clip." :: finish done_
    (* Convert to space *)
    | Element { tag = "br"; _ } ->
      Buffer.add_char current ' ';
      done_
    (* Quotes *)
    | Element { tag = "blockquote"; children; _ } ->
      let prev = finish done_ in
      let quote = List.fold_left walk [] children |> finish in
      (match quote with
       | [] -> prev
       | _ -> ("End quote." :: quote) @ ("Quote:" :: prev))
    (* Code blocks *)
    | Element { tag = "pre"; _ } as node ->
      code_skipped node :: finish done_
      |> List.filter (fun line -> String.trim line <> "")
    (* Links: a URL is tedious to listen to, so only say which site it is *)
    | Element { tag = "a"; children; _ } as node ->
      (match url_host node with
       | Some host ->
         Buffer.add_string current ("link to " ^ host);
         done_
       | None -> List.fold_left walk done_ children)
    (* Table: Comma separated cells, period separated rows *)
    | Element { tag = "tr"; children = cells; _ } ->
      let row =
        List.map
          (function
            | Text s -> [ String.trim s ] |> List.filter (fun s -> String.trim s <> "")
            | Element { children; _ } ->
              List.fold_left walk [] children
              |> finish ~no_stop:true
              |> List.filter (fun s -> String.trim s <> "")
              |> List.rev)
          cells
        |> List.flatten
        |> join_cells
      in
      Buffer.add_string current row;
      finish done_
    (* Image: alt text or title *)
    | Element { tag = "img"; attrs; _ } ->
      let text =
        first_text [ List.assoc_opt "alt" attrs; List.assoc_opt "title" attrs ]
      in
      Buffer.add_string current (" " ^ add_stop text ^ " ");
      done_
    (* SVG: aria label or title. Without either, it's most likely an icon *)
    | Element { tag = "svg"; attrs; children; _ } ->
      let title =
        List.find_map
          (function
            | Element { tag = "title"; _ } as title_el -> Some (text_content title_el)
            | _ -> None)
          children
      in
      let text = first_text [ List.assoc_opt "aria-label" attrs; title ] in
      Buffer.add_string current (" " ^ add_stop text ^ " ");
      done_
    | Element { tag; children; _ } when is_block tag ->
      List.fold_left walk (finish done_) children |> finish
    | Element { children; _ } -> List.fold_left walk done_ children
  in
  List.fold_left walk [] nodes |> finish |> List.rev
;;

(* Many articles start with their title, sometimes after a label, like
   "Release: foo 1.0": don't read it twice *)
let with_title ~title paragraphs =
  let title = title |> normalise_whitespace |> add_stop in
  match paragraphs with
  | _ when title = "" -> paragraphs
  | first :: _ when first = title || String.ends_with ~suffix:(": " ^ title) first ->
    paragraphs
  | _ -> title :: paragraphs
;;
