module OS = Test_offline_search

let () =
  Alcotest.run "Elfeed Offline Search Tests"
    [("Parse Date", OS.parse_date_tests); ("Parse Query", OS.parse_query_tests)]
