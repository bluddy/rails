open! Containers
module R = Rails_lib
module Backend = R.Backend
module Backend_d = R.Backend_d
module Train = R.Train
module Trainmap = R.Trainmap
module C = R.Constants
module Dir = Engine.Dir

(* Tests of train departures, using a single straight track:
    A----B----C
 *)

let player_idx = C.player
let train = Trainmap.Id.of_int 0
let a, b, c = (4, 5), (9, 5), (14, 5)

let station_name loc =
  List.assoc ~eq:R.Utils.equal_loc loc [a, "A"; b, "B"; c, "C"]

let handle msgs v = Backend.Action.handle_msgs v msgs

let make_backend () =
  let width, height = 20, 10 in
  let map =
    R.Tilemap.update_heightmap
      {seed=0; map=Array.make (width * height) R.Tile.Clear; heightmap=[||]; width; height; region=WestUS}
  in
  let cities = Hashtbl.create 1 in
  Hashtbl.replace cities (R.Utils.calc_offset width 4 4) ("City", 0);
  let tracks = List.map (fun x -> Backend.Action.BuildTrack {x; y=5; dir=Dir.Right; player_idx}) List.(2 -- 16) in
  let stations =
    List.map (fun (x, y) -> Backend.Action.BuildStation {x; y; kind=`Depot; player_idx; sell_stock=false}) [a; b; c]
  in
  (* Backend.default is shared, so all mutable data must be created here *)
  {Backend.default with
    params=R.Params.make ();
    random=R.Utils.Random.State.make [|0|];
    ai=R.Ai.default ();
    map;
    track=R.Trackmap.empty width height;
    graph=R.Track_graph.make ();
    blocks=R.Block_map.make ();
    cities=R.Cities.make cities width height;
    engines=R.Train_engine.us_engines;
    players=R.Owner.Map.singleton player_idx @@ R.Player.default player_idx;
  }
  |> handle (tracks @ stations)

(* New trains start at A, with the automatic route [B; A] *)
let build_train = Backend.Action.BuildTrain {engine=Grasshopper; cars=[]; station=a; player_idx}
let set_stop stop station = Backend.Action.SetStopStation {train; stop; station; player_idx}
let remove_stop i = Backend.Action.RemoveStop {train; stop=`Stop i; player_idx}
let toggle_wait stop = Backend.Action.TrainToggleStopWait {train; stop; player_idx}
let set_signal cmd = Backend.Action.StationSetSignal {x=fst a; y=snd a; dir=Dir.Right; cmd}

let print_train v =
  let t = Backend.get_train train player_idx v in
  let name (stop:Train.stop) = station_name (stop.x, stop.y) in
  let route = Train.get_route t |> R.Utils.Vector.to_list |> List.map (fun (_, stop) -> name stop) in
  Printf.printf "route=[%s] stop=%d priority=%s dest=%s traveling=%b\n"
    (String.concat ";" route) t.stop (Option.map_or ~default:"-" name t.priority_stop)
    (station_name @@ Train.get_dest t) (Train.is_traveling t)

(* Run only the train updates of a number of cycles *)
let run cycles v =
  let update (v:Backend_d.t) _ =
    v.params.cycle <- v.params.cycle + 1;
    let player = R.Player.get player_idx v.players in
    let trains, stations, player, ui_msgs, _ =
      R.Backend_low.Train_update._update_all_trains v player in
    List.iter (function
      | R.Ui_msg.ImpossibleRoute {src; dst; _} ->
          Printf.printf "Impossible route from %s to %s\n" (station_name src) (station_name dst)
      | _ -> ())
      ui_msgs;
    {v with stations; players=R.Owner.Map.add player_idx {player with trains} v.players}
  in
  Iter.fold update v Iter.(1 -- cycles)

let depart msgs =
  let v = make_backend () |> handle (build_train::msgs) in
  print_train v;
  run 1 v |> print_train

let%expect_test "replacing the first destination before departure skips the current station" =
  depart [remove_stop 0; set_stop (`Stop 1) c];
  [%expect {|
    route=[A;C] stop=0 priority=- dest=A traveling=false
    route=[A;C] stop=1 priority=- dest=C traveling=true |}]

let%expect_test "wait setting of the new destination is used when skipping the current station" =
  depart [remove_stop 0; set_stop (`Stop 1) c; toggle_wait 1];
  [%expect {|
    route=[A;C] stop=0 priority=- dest=A traveling=false
    route=[A;C] stop=1 priority=- dest=C traveling=false
    |}];
  (* Waiting at the skipped stop has no effect *)
  depart [remove_stop 0; set_stop (`Stop 1) c; toggle_wait 0];
  [%expect {|
    route=[A;C] stop=0 priority=- dest=A traveling=false
    route=[A;C] stop=1 priority=- dest=C traveling=true
    |}]

let%expect_test "route change while waiting for a full load or at a signal" =
  let depart_after_change ~before ~after =
    let v = make_backend () |> handle (build_train::before) |> run 1 in
    print_train v;
    handle ([remove_stop 0; set_stop (`Stop 1) c] @ after) v |> run 1 |> print_train
  in
  depart_after_change ~before:[toggle_wait 0] ~after:[];
  [%expect {|
    route=[B;A] stop=0 priority=- dest=B traveling=false
    route=[A;C] stop=1 priority=- dest=C traveling=true
    |}];
  depart_after_change ~before:[set_signal `Hold] ~after:[set_signal `Normal];
  [%expect {|
    route=[B;A] stop=0 priority=- dest=B traveling=false
    route=[A;C] stop=1 priority=- dest=C traveling=true
    |}]

let%expect_test "consecutive stops at the current station are all skipped" =
  depart [remove_stop 0; set_stop (`Stop 1) b; set_stop (`Stop 2) a; set_stop (`Stop 3) c; remove_stop 1];
  [%expect {|
    route=[A;A;C] stop=0 priority=- dest=A traveling=false
    route=[A;A;C] stop=2 priority=- dest=C traveling=true
    |}]

let%expect_test "only stops at the current station are still impossible" =
  depart [remove_stop 0; set_stop (`Stop 1) b; set_stop (`Stop 2) a; remove_stop 1];
  [%expect {|
    route=[A;A] stop=0 priority=- dest=A traveling=false
    Impossible route from A to A
    route=[A;A] stop=0 priority=- dest=A traveling=true
    |}]

let%expect_test "single stop at the current station is still impossible" =
  depart [remove_stop 0];
  [%expect {|
    route=[A] stop=0 priority=- dest=A traveling=false
    Impossible route from A to A
    route=[A] stop=0 priority=- dest=A traveling=true
    |}]

let%expect_test "priority stop is kept when the regular stop is the current station" =
  depart [remove_stop 0; set_stop (`Stop 1) c; set_stop `Priority b];
  [%expect {|
    route=[A;C] stop=0 priority=B dest=B traveling=false
    route=[A;C] stop=0 priority=B dest=B traveling=true
    |}]

let%expect_test "priority stop at the current station is still impossible" =
  depart [set_stop `Priority a];
  [%expect {|
    route=[B;A] stop=0 priority=A dest=A traveling=false
    Impossible route from A to A
    route=[B;A] stop=0 priority=A dest=A traveling=true
    |}]

(* Print the train whenever its destination changes *)
let run_and_print_dests cycles v =
  let dest v = Backend.get_train train player_idx v |> Train.get_dest in
  let step v _ =
    let old_dest = dest v in
    let v = run 1 v in
    if not @@ R.Utils.equal_loc old_dest (dest v) then print_train v;
    v
  in
  ignore @@ Iter.fold step v Iter.(1 -- cycles)

let%expect_test "unmodified route alternates between stations" =
  make_backend () |> handle [build_train] |> run_and_print_dests 1000;
  [%expect {|
    route=[B;A] stop=1 priority=- dest=A traveling=false
    route=[B;A] stop=0 priority=- dest=B traveling=false
    route=[B;A] stop=1 priority=- dest=A traveling=false
    |}]

let%expect_test "priority stop that is also on the route" =
  make_backend ()
  |> handle [build_train; remove_stop 0; set_stop (`Stop 1) c; set_stop `Priority c]
  |> run_and_print_dests 1000;
  [%expect {| route=[A;C] stop=0 priority=- dest=A traveling=true |}]

let%expect_test "route that starts and ends at the same station" =
  make_backend ()
  |> handle [build_train; set_stop (`Stop 2) b]
  |> run_and_print_dests 1200;
  [%expect {|
    route=[B;A;B] stop=1 priority=- dest=A traveling=false
    route=[B;A;B] stop=2 priority=- dest=B traveling=false
    route=[B;A;B] stop=1 priority=- dest=A traveling=true
    route=[B;A;B] stop=2 priority=- dest=B traveling=false
    |}]

let%expect_test "route change before the first departure doesn't move the train" =
  let print_location v =
    let t = Backend.get_train train player_idx v in
    Printf.printf "train at (%d,%d) in %s\n" t.x t.y (station_name (t.x / C.tile_w, t.y / C.tile_h))
  in
  let v = make_backend () in
  let station = Backend.get_station a v |> Option.get_exn_or "no station" in
  Printf.printf "engine shop at A: %b\n" (R.Station.has_upgrade station R.Station.EngineShop);
  let v = handle [build_train] v in
  print_location v;
  print_train v;
  let v = handle [set_stop (`Stop 0) c; set_stop (`Stop 1) b] v in
  print_location v;
  print_train v;
  let v = run 1 v in
  print_location v;
  print_train v;
  (* The train continues between the new stops *)
  run_and_print_dests 1000 v;
  [%expect {|
    engine shop at A: true
    train at (72,88) in A
    route=[B;A] stop=0 priority=- dest=B traveling=false
    train at (72,88) in A
    route=[C;B] stop=0 priority=- dest=C traveling=false
    train at (73,88) in A
    route=[C;B] stop=0 priority=- dest=C traveling=true
    route=[C;B] stop=1 priority=- dest=B traveling=false
    route=[C;B] stop=0 priority=- dest=C traveling=false
    |}]
