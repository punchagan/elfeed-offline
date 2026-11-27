let split_sentences_with_punctuation text =
  let n = String.length text in
  let max_idx = n - 1 in
  let rec aux acc start i =
    if i >= n then
      let sentence = String.sub text start (i - start) in
      List.rev (String.trim sentence :: acc)
    else
      match text.[i] with
      | ('.' | '!' | '?') when i < max_idx && text.[i + 1] = ' ' ->
          let sentence = String.sub text start (i - start + 1) in
          aux (String.trim sentence :: acc) (i + 1) (i + 1)
      | _ ->
          aux acc start (i + 1)
  in
  aux [] 0 0

let equalize_chunk_lengths ?(min_length = 250) ?(max_length = 400) chunks =
  let sentences =
    List.map split_sentences_with_punctuation chunks |> List.flatten
  in
  let chunks =
    List.fold_left
      (fun acc sentence ->
        match acc with
        | [] ->
            [sentence]
        | last_chunk :: rest -> (
            let new_chunk = last_chunk ^ " " ^ sentence in
            let n = String.length new_chunk in
            let m = String.length last_chunk in
            match (m < min_length, n > max_length) with
            | true, _ | false, false ->
                new_chunk :: rest
            | false, true ->
                sentence :: last_chunk :: rest ) )
      [] sentences
    |> List.rev
  in
  (* DEBUG code for finding good values for min and max lengths *)
  List.iter
    (fun chunk ->
      if String.length chunk > max_length then
        Printf.printf "Warning: chunk '%s' exceeds max_length: %d > %d\n"
          (String.sub chunk 0 20) (String.length chunk) max_length )
    chunks ;
  chunks
