module AT = Test_article_text
module OS = Test_offline_search
module TP = Test_text_processing
module Sel = Test_selection
module TS = Test_tag_sync

let () =
  Alcotest.run
    "Elfeed Offline Tests"
    [ "Offline Search: parse_date_tests", OS.parse_date_tests
    ; "Offline Search: parse_query_tests", OS.parse_query_tests
    ; "Offline Search: toggle_term_tests", OS.toggle_term_tests
    ; "Selection: clamp", Sel.clamp_tests
    ; "Selection: select_next, select_prev", Sel.select_tests
    ; "Selection: next, prev", Sel.next_prev_tests
    ; "Selection: keep_opened", Sel.keep_opened_tests
    ; "Tag sync: model", TS.tests
    ; "Article text: paragraphs", AT.test_paragraphs
    ; "Article text: with_title", AT.test_with_title
    ; "Entry content: split_paragraph_sentences", TP.test_split_sentences
    ; "Entry content: equalize_chunk_lengths", TP.test_equalize_chunk_lengths
    ]
;;
