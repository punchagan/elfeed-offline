module S = Elfeed_offline_web.Selection

let opt = Alcotest.(option int)

let clamp_tests =
  [ 0, None, None
  ; 0, Some 0, None
  ; 0, Some (-1), None
  ; 3, None, Some 0
  ; 3, Some (-1), Some 0
  ; 3, Some 1, Some 1
  ; 3, Some 3, Some 2
  ; 3, Some 7, Some 2
  ]
  |> List.map (fun (n, selected, expected) ->
    let name =
      Printf.sprintf
        "clamp ~n:%d %s"
        n
        (Option.fold ~none:"None" ~some:string_of_int selected)
    in
    Alcotest.test_case name `Quick (fun () ->
      Alcotest.check opt name expected (S.clamp ~n selected)))
;;

let select_tests =
  let case name f expected =
    Alcotest.test_case name `Quick (fun () -> Alcotest.check opt name expected (f ()))
  in
  [ case "j on an empty list" (fun () -> S.select_next ~n:0 None) None
  ; case "k on an empty list" (fun () -> S.select_prev ~n:0 None) None
  ; case "k on an empty list, stale index" (fun () -> S.select_prev ~n:0 (Some 0)) None
  ; case "j moves down" (fun () -> S.select_next ~n:3 (Some 0)) (Some 1)
  ; case "j stops at the end" (fun () -> S.select_next ~n:3 (Some 2)) (Some 2)
  ; case "k moves up" (fun () -> S.select_prev ~n:3 (Some 2)) (Some 1)
  ; case "k stops at the start" (fun () -> S.select_prev ~n:3 (Some 0)) (Some 0)
  ]
;;

let next_prev_tests =
  let results = [ "a"; "b"; "c" ] in
  let case name f expected =
    Alcotest.test_case name `Quick (fun () -> Alcotest.check opt name expected (f ()))
  in
  [ case "next from the first" (fun () -> S.next ~results ~selected:(Some 0) "a") (Some 1)
  ; case "no next from the last" (fun () -> S.next ~results ~selected:(Some 2) "c") None
  ; case
      "no next with the only result open"
      (fun () -> S.next ~results:[ "a" ] ~selected:(Some 0) "a")
      None
  ; case
      "next when opened isn't in the results is the selected one"
      (fun () -> S.next ~results ~selected:(Some 1) "x")
      (Some 1)
  ; case "no next with no results" (fun () -> S.next ~results:[] ~selected:None "x") None
  ; case "prev from the last" (fun () -> S.prev ~results "c") (Some 1)
  ; case "no prev from the first" (fun () -> S.prev ~results "a") None
  ; case "no prev when opened isn't in the results" (fun () -> S.prev ~results "x") None
  ]
;;

let keep_opened_tests =
  let case name ~old_results ~new_results opened expected =
    Alcotest.test_case name `Quick (fun () ->
      Alcotest.(check (list string))
        name
        expected
        (S.keep_opened ~old_results ~new_results opened))
  in
  [ case
      "still there"
      ~old_results:[ "a"; "b"; "c" ]
      ~new_results:[ "a"; "b"; "c" ]
      "b"
      [ "a"; "b"; "c" ]
  ; case
      "dropped: goes before the entry that followed it"
      ~old_results:[ "a"; "b"; "c" ]
      ~new_results:[ "a"; "c" ]
      "b"
      [ "a"; "b"; "c" ]
  ; case
      "dropped, with new entries at the top"
      ~old_results:[ "a"; "b"; "c" ]
      ~new_results:[ "x"; "y"; "a"; "c" ]
      "b"
      [ "x"; "y"; "a"; "b"; "c" ]
  ; case
      "dropped, and so was the entry that followed it"
      ~old_results:[ "a"; "b"; "c"; "d" ]
      ~new_results:[ "a"; "d" ]
      "b"
      [ "a"; "b"; "d" ]
  ; case
      "dropped, and nothing that followed it is left"
      ~old_results:[ "a"; "b"; "c" ]
      ~new_results:[ "a" ]
      "b"
      [ "a"; "b" ]
  ; case
      "dropped, was the last"
      ~old_results:[ "a"; "b" ]
      ~new_results:[ "x"; "a" ]
      "b"
      [ "x"; "a"; "b" ]
  ; case
      "not in the old results either"
      ~old_results:[ "a"; "c" ]
      ~new_results:[ "a"; "c" ]
      "b"
      [ "a"; "c" ]
  ; case "empty new results" ~old_results:[ "a"; "b" ] ~new_results:[] "b" [ "b" ]
  ]
;;
