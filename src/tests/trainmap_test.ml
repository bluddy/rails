open Containers
module R = Rails_lib
module E = Engine
module Trainmap = R.Trainmap
module Train = R.Train
module Train_engine = R.Train_engine
module C = R.Constants

let make_trainmap n =
  let engine = List.hd Train_engine.us_engines in
  let rec loop i tm =
    if i >= n then tm
    else
      let train = Train.make (0, 0) engine [] None ~dir:E.Dir.Right C.player in
      let tm, _ = Trainmap.add train tm in
      loop (i + 1) tm
  in
  loop 0 (Trainmap.empty ())

let print_subrange tm start num =
  let iter, first, last = Trainmap.subrange (Trainmap.Id.of_int start) ~num tm in
  let ids = Iter.to_list iter |> List.map string_of_int |> String.concat "," in
  let first_s = match first with `First -> "First" | `NotFirst -> "NotFirst" in
  let last_s = match last with `Last -> "Last" | `NotLast -> "NotLast" in
  Printf.printf "start=%d num=%d -> [%s] (%s, %s)\n" start num ids first_s last_s

let%expect_test "trainmap subrange empty and small" =
  let tm0 = make_trainmap 0 in
  print_subrange tm0 0 8;
  let tm1 = make_trainmap 1 in
  print_subrange tm1 0 8;
  let tm5 = make_trainmap 5 in
  print_subrange tm5 0 8;
  let tm8 = make_trainmap 8 in
  print_subrange tm8 0 8;
  [%expect {|
    start=0 num=8 -> [] (First, Last)
    start=0 num=8 -> [0] (First, Last)
    start=0 num=8 -> [0,1,2,3,4] (First, Last)
    start=0 num=8 -> [0,1,2,3,4,5,6,7] (First, Last)
  |}]

let%expect_test "trainmap subrange >32 trains across pages" =
  let tm35 = make_trainmap 35 in
  print_subrange tm35 0 8;
  print_subrange tm35 8 8;
  print_subrange tm35 16 8;
  print_subrange tm35 24 8;
  print_subrange tm35 32 8;
  print_subrange tm35 40 8;
  [%expect {|
    start=0 num=8 -> [0,1,2,3,4,5,6,7] (First, NotLast)
    start=8 num=8 -> [8,9,10,11,12,13,14,15] (NotFirst, NotLast)
    start=16 num=8 -> [16,17,18,19,20,21,22,23] (NotFirst, NotLast)
    start=24 num=8 -> [24,25,26,27,28,29,30,31] (NotFirst, NotLast)
    start=32 num=8 -> [32,33,34] (NotFirst, Last)
    start=40 num=8 -> [] (First, Last)
  |}]
