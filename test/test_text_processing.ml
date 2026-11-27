module TP = Elfeed_offline_web.Text_processing

let test_split_sentences =
  let test_data =
    [ ( "This is a sentence. This is another sentence! Yet another one? And \
         one more."
      , [ "This is a sentence."
        ; "This is another sentence!"
        ; "Yet another one?"
        ; "And one more." ] )
    ; ("No punctuation here", ["No punctuation here"])
    ; ( "Multiple sentences... with ellipses. And more!"
      , ["Multiple sentences..."; "with ellipses."; "And more!"] )
    ; ( "Multiple punctuation?!!? Yes, we do that. Or not"
      , ["Multiple punctuation?!!?"; "Yes, we do that."; "Or not"] ) ]
  in
  List.map
    (fun (input, expected) ->
      let test_name = Printf.sprintf "split_sentences \"%s\"" input in
      Alcotest.test_case test_name `Quick (fun () ->
          let result = TP.split_sentences_with_punctuation input in
          Alcotest.(check (list string)) "split sentences" expected result ) )
    test_data

let test_equalize_chunk_lengths =
  let min_length = 50 in
  let max_length = 80 in
  let test_data =
    [ ( [ "This is a short sentence."
        ; "This is another short sentence."
        ; "This is a third short sentence." ]
      , [ "This is a short sentence. This is another short sentence."
        ; "This is a third short sentence." ] )
    ; ( [ "This is a long sentence that exceeds the maximum length limit \
           imposed by the function."
        ; "This is another long sentence that also exceeds the maximum length \
           limit." ]
      , [ "This is a long sentence that exceeds the maximum length limit \
           imposed by the function."
        ; "This is another long sentence that also exceeds the maximum length \
           limit." ] )
    ; ( [ "This is a short sentence."
        ; "This is a long sentence that exceeds the maximum length limit \
           imposed by the function many many fold, and many more words to make \
           it even longer."
        ; "This is a third short sentence."
        ; "This is a fourth short sentence."
        ; "This is a fifth short sentence." ]
      , [ "This is a short sentence. This is a long sentence that exceeds the \
           maximum length limit imposed by the function many many fold, and \
           many more words to make it even longer."
        ; "This is a third short sentence. This is a fourth short sentence."
        ; "This is a fifth short sentence." ] )
    ; ( [ "Short one."
        ; "Short two."
        ; "Short three."
        ; "Short four."
        ; "Short five." ]
      , ["Short one. Short two. Short three. Short four. Short five."] ) ]
  in
  List.map
    (fun (input, expected) ->
      let test_name =
        Printf.sprintf "equalize_chunk_lengths \"%s\""
          (String.concat "; " input)
      in
      Alcotest.test_case test_name `Quick (fun () ->
          let result =
            TP.equalize_chunk_lengths ~min_length ~max_length input
          in
          Alcotest.(check (list string)) "equalized chunks" expected result ) )
    test_data
