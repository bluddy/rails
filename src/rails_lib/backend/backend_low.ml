
open Containers
open Backend_d
open Utils.Infix

let src = Logs.Src.create "backend_low" ~doc:"Backend_low"
module Log = (val Logs.src_log src: Logs.LOG)

module G = Track_graph
module C = Constants
module IS = Income_statement
module UIM = Ui_msg
module M = Money
module U = Utils
module Dir = Engine.Dir

(* Low-level backend module. Deals with multiple modules at a time *)

module Train_update = struct
  (* type to return *)
  type train_data = {
    income_stmt: Income_statement_d.t;
    freight_ton_miles: int Freight.Map.t;
    new_goods_delivered: Goods.Set.t;
    new_goods_picked_up: Goods.Set.t;
    max_speed: int;
  }

  let default_train_data = {
    income_stmt=Income_statement_d.default;
    freight_ton_miles=Freight.Map.empty;
    new_goods_delivered=Goods.Set.empty;
    new_goods_picked_up=Goods.Set.empty;
    max_speed=0;
  }

  let train_update_target_speed_and_advance_ (v:t) (train:rw Train.t) (track:Track.t) ~(idx:Train.Id.t) ~cycle loc ~dir =
    (* Speed factor computation from height delta and turn *)
    let height1 = Tilemap.get_tile_height loc v.map in
    let loc2 = Dir.adjust_loc dir loc in
    let track2 = Trackmap.get_exn loc2 v.track in
    let height2 = Tilemap.get_tile_height loc2 v.map in
    let d_height = max 0 (height2 - height1) in
    let d_height = if Dir.is_diagonal dir then d_height else d_height * 3/2 in
    let d_height = if B_options.easy v.params.options.difficulty then d_height/2 else d_height in 
    let height_factor = match track.kind, track2.kind with
      | Bridge _ , _ -> 0
      | _, Tunnel -> 0
      | _ -> d_height
    in
    let turn_factor = Dir.diff dir train.dir in
    let speed_factor = (height_factor * height_factor / 144) + turn_factor in
    Log.debug (fun f -> f "height_factor(%d), turn_factor(%d), speed_factor(%d)" height_factor turn_factor speed_factor);
    (* History lets us reuse the engine orientation for the cars as they cross *)
    Train.History.add train.history train.x train.y dir speed_factor;
    (* Compute and set target speed *)
    let target_speed, speed =
      match Tilemap.get_tile loc v.map with
      | Ocean _ | Harbor _ -> 1, 1 
      | _ -> Train.compute_target_speed train ~idx ~cycle, Train.get_speed train
    in
    (* updates *)
    Train.reset_pixels_from_midtile train;
    if dir =!= train.dir then train.dir <- dir;
    begin match train.state with
    | Traveling s ->
      if target_speed =!= s.target_speed then s.target_speed <- target_speed;
      if speed =!= s.speed then s.speed <- speed;
    | _ -> ()
    end;
    (* Bookkeeping for dist traveled only at midpoints *)
    let dist = if Dir.is_diagonal dir then 2 else 3 in
    let current_period = Params.current_period v.params in
    Train.add_dist_traveled dist current_period train;
    update_player_state v train.player (Player.incr_dist_traveled ~dist current_period);
    Train.advance train

  let _ui_msgs_of_new_goods_picked_up goods_picked_up player train station stations =
    let new_goods = Goods.Set.diff goods_picked_up player.Player.goods_picked_up in
    let ui_msgs = new_goods
      |> Goods.Set.to_list
      |> List.map (fun good ->
        let buying = Station_map.fold (fun station acc ->
           if Station.has_demand_for station good then (Station.get_loc station)::acc else acc)
           stations
          ~init:[]
        in
        UIM.NewGoodPickedUp{
          player_idx=player.Player.idx;
          good;
          engine=(Train.get_engine train).make;
          cars=List.map Train.Car.get_good train.cars;
          station;
          buying;
        })
    in
    ui_msgs, new_goods

  let _ui_msgs_of_speed_record cars_delivered_speed loc train_idx player =
    match cars_delivered_speed with
    | [] -> [], 0
    | x::xs ->
      let (car, _), max_speed =
        List.fold_left (fun ((_, max_speed) as acc) ((_, speed) as curr) ->
          if speed > max_speed then curr else acc)
        x xs
      in
      if Player.check_new_speed_record max_speed player then
        let msg = [
          UIM.SpeedRecord {
            player_idx=player.idx;
            speed=max_speed;
            src=Train.Car.get_source car;
            dst=loc;
            train_idx=train_idx;
          }
        ]
        in
        msg, max_speed
      else [], 0 

  let _ui_msgs_of_new_goods_delivered goods_delivered goods_delivered_map player cars_delivered_speed money_from_goods train station =
    let new_goods = Goods.Set.diff goods_delivered player.Player.goods_delivered in
    let ui_msgs = new_goods
      |> Goods.Set.to_list
      |> List.map (fun good ->
        let (car, _), speed =
          List.find (fun ((car, delivered), _) -> delivered && Goods.equal (Train.Car.get_good car) good) cars_delivered_speed
        in
        let src=Train.Car.get_source car in
        UIM.NewGoodDelivery {
          player_idx=player.idx;
          good;
          src;
          dst=station;
          amount=Goods.Map.find good goods_delivered_map;
          revenue=Goods.Map.find good money_from_goods;
          engine=(Train.get_engine train).make;
          cars=List.map Train.Car.get_good train.cars;
          speed;
        })
    in
    ui_msgs, new_goods

  let _train_station_handle_consist_and_maintenance (v:t) player idx loc (station:Station.t) (train:rw Train.t) =
    let handle_stop () =
      let had_maintenance = Station.can_maintain station || train.had_maintenance in
      (* Priority shipment arriving to station *)
      let station =
        if Train.holds_priority_shipment train && not @@ Station.holds_priority_shipment station then
          Station.set_priority_shipment true station
        else station
      in
      let cars = train.cars in

      let deliver_cargo () =
        let cars_delivered =
          List.map (fun car -> 
            let delivered =
              Train.Car.get_amount car > 0 &&
              (B_options.simple_economy v.params.options || Station.has_demand_for station car.good)
            in
            car, delivered)
          cars
        in
        let money_from_goods, car_speed =
          List.fold_left (fun (money_acc, speed_acc) (car, delivered) ->
            if delivered then
              let money, speed =
                Train.car_delivery_money_and_speed ~loc ~train ~car ~rates:(Station.get_rates station) ~params:v.params
              in
              let money_acc =
                let good = Train.Car.get_good car in
                Goods.Map.incr_cash good money money_acc in
              let speed_acc = speed::speed_acc in
              money_acc, speed_acc
            else
              (money_acc, 0::speed_acc))
          (Goods.Map.empty, [])
          cars_delivered in
        let car_speed = List.rev car_speed in
        let freight_ton_miles =
          List.fold_left (fun acc (car, delivered) ->
            if delivered then
              let ton_miles = Train.car_delivery_ton_miles ~loc ~car ~region:v.params.region in
              let freight = Freight.of_good car.good in
              Freight.Map.incr freight ton_miles acc
            else acc)
          Freight.Map.empty
          cars_delivered
        in
        let other_income =
          let has_rest = Station.has_restaurant station in
          let has_hotel = Station.has_hotel station in
          List.fold_left (fun acc (car, delivered) -> 
            let amount, good = Train.Car.get_amount car, Train.Car.get_good car in
            match good with
            | Passengers when delivered && has_rest && has_hotel ->
                acc + amount / 32 + amount / 16
            | Passengers when delivered && has_rest ->
                acc + amount / 32
            | Passengers when delivered && has_hotel ->
                acc + amount / 16
            | _ -> acc)
          0
          cars_delivered
          |> M.of_int
        in
        cars_delivered, money_from_goods, car_speed, freight_ton_miles, other_income
      in
      let cars_delivered, money_from_goods, car_speed, freight_ton_miles, other_income = deliver_cargo () in

      let station = Station.add_to_goods_revenue money_from_goods station in

      let station_supply = Station.get_supply_exn station in
      let add_converted_goods_to_station cars_delivered =
        let conversion_goods =
          List.map (fun (car, delivered) ->
            if delivered then 
              let conv_good = Station.convert (Train.Car.get_good car) v.params.region station in
              match conv_good with
              | Some good -> Some (good, Train.Car.get_amount car)
              | _ -> None
            else None)
          cars_delivered
        in
        (* Add converted goods to station *)
        List.iter (function
          | Some (good, amount) -> Hashtbl.incr station_supply good ~by:amount
          | _ -> ())
          conversion_goods
      in
      add_converted_goods_to_station cars_delivered;

      let time_for_sold_goods =
        List.fold_left (fun acc (car, delivered) ->
          if delivered then 
            let freight = Train.Car.get_freight car |> Freight.to_enum in
            acc + (freight * (Train.Car.get_amount car) / 32)
          else acc)
        0
        cars_delivered
      in
      (* Refresh cars: empty cars emptied *)
      let cars = List.map (fun (car, delivered) ->
        if delivered then Train.Car.empty car else car)
        cars_delivered
      in
      let _, next_stop = Train.get_next_stop train in
      let car_change_work, car_change_expense, cars =
        Train_station.dump_unused_cars_to_station cars next_stop station_supply
      in
      let time_for_car_change =
        let multiplier = if Station.has_upgrade station Station.SwitchingYard then 16 else 64 in
        car_change_work * multiplier
      in
      let freight = Train.freight_of_cars cars in
      let time_for_pickup, cars, station, goods_picked_up =
        Train_station.train_pickup_and_empty_station cars loc v.params.cycle station
      in
      let pickup_msgs, new_goods_picked_up = _ui_msgs_of_new_goods_picked_up goods_picked_up player train loc v.stations in
      (* Update whether we leave with priority shipment on train *)
      let holds_priority_shipment =
        let player = Player.get train.player v.players in
        match Player.get_priority player with
        | None -> false
        | Some priority_shipment ->
          let freight = Priority_shipment.get_freight priority_shipment in
          Station.holds_priority_shipment station &&
          Train.can_hold_priority_shipment cars freight
      in

      let wait_time = time_for_sold_goods + time_for_car_change + time_for_pickup in
      let economic_activity = time_for_sold_goods > 0 || time_for_pickup > 0 || train.economic_activity in

      (* This function always naively switches to loading at station. Other conditions will be handled elsewhere *)
      let state = Train.LoadingAtStation {wait_time} in

      let goods_revenue = Goods.Map.total_cash money_from_goods in
      let revenue = M.(goods_revenue + other_income - car_change_expense) in

      (* Bugfix: more accurate computation via map *)
      let periodic =
        let ton_miles = Freight.Map.sum (fun _ x -> x) freight_ton_miles in
        Train.update_periodic (Params.current_period v.params) train.periodic
        (fun p -> {p with ton_miles=p.ton_miles + ton_miles; revenue=M.(p.revenue + goods_revenue);})
      in

      let income_stmt =
        IS.default
        |> IS.add_revenues (Income_statement.RevenueMap.of_goods ~merge:(M.add) money_from_goods)
        |> IS.add_revenue `Other other_income
        |> IS.deduct `Train car_change_expense
      in
      let goods_delivered = List.fold_left (fun acc (car, delivered) ->
        if delivered then
          let good, amount = Train.Car.get_good car, Train.Car.get_amount car in
          Goods.Map.incr good amount acc
        else acc)
        Goods.Map.empty
        cars_delivered
      in
      let total_goods = Goods.Map.total goods_delivered in
      let ui_msgs, data =
        if total_goods > 0 then
          let complex_freight = Train.freight_set_of_cars train.cars |> Freight.complex_of_set in
          let goods_delivered_amt = Goods.Map.to_list goods_delivered in
          let goods_delivered_set = Goods.Map.keys goods_delivered |> Goods.Set.of_iter in
          let cars_delivered_speed = List.combine cars_delivered car_speed in
          let deliv_msgs, new_goods_delivered =
            _ui_msgs_of_new_goods_delivered goods_delivered_set goods_delivered player cars_delivered_speed money_from_goods train loc in
          let speed_msgs, max_speed = _ui_msgs_of_speed_record cars_delivered_speed loc idx player in
          let city_name = Station.get_city station |> Option.get_exn_or "no city"
            |> fun loc -> Cities.name_of_loc loc v.cities in
          let msg =
            UIM.TrainArrival {
              player=train.player;
              time=v.params.time;
              freight=complex_freight;
              _type=train.typ;
              train_num=idx;
              train_name = train.name;
              revenue;
              goods_amount=goods_delivered_amt;
              city_name;
            }
          in
          let data = {income_stmt; freight_ton_miles; new_goods_delivered; new_goods_picked_up; max_speed} in
          msg::speed_msgs @ deliv_msgs @ pickup_msgs, Some data
        else
          pickup_msgs, None
      in
      Log.debug (fun f -> f "Wait_time(%d)" wait_time);

      let train = {
        train with cars;
        had_maintenance;
        state;
        freight;
        holds_priority_shipment;
        economic_activity;
        periodic;
        total_revenue=M.(train.total_revenue + goods_revenue);
      }
      in
      train, station, data, ui_msgs
    in
    match station.info with
    | Some _ when Train_station.train_stops_at station train -> handle_stop ()
    | Some _ when not train.had_maintenance && Station.can_maintain station ->
         {train with had_maintenance=true}, station, None, []
    | _ -> train, station, None, []

  let enter_station (v:t) idx (train: rw Train.t) stations player loc  =
    let station' = Station_map.get_exn loc stations in
    let last_station, priority_stop, stop, train, station, data, ui_msgs =
      if Station.is_proper_station station' then (
        let train, station, data, ui_msgs =
          _train_station_handle_consist_and_maintenance v player idx loc station' train in
        let priority_stop, stop = Train.check_increment_stop loc train in
        loc, priority_stop, stop, train, station, data, ui_msgs
      ) else (
        (* Just a signal tower. Keep traveling *)
        train.last_station, train.priority_stop, train.stop, train, station', None, []
      )
    in
    let stations = if station' =!= station then Station_map.add loc station stations else stations
    in
    let train = [%up {train with last_station; priority_stop; stop}] in
    train, stations, data, ui_msgs

  let _exit_station ~(idx:Train.Id.t) ~cycle (v:t) (train: rw Train.t) stations (track:Track.t) loc =
    Log.debug (fun f -> f "exit_station");
    let compute_dir_to_dest graph =
      (* This is expensive *)
      let dest = Train.get_dest train in
      let dir, ui_msgs = match Track_graph.shortest_path graph ~src:loc ~dest with
        | Some dir -> dir, []
        | None ->
          Dir.Set.find_nearest train.dir track.dirs
          |> Option.get_exn_or "Cannot find track for train",
          [Ui_msg.ImpossibleRoute{player_idx=train.player; train_idx=idx; src=Train.get_last_station train; dst=dest}]
      in
      dir, ui_msgs
    in
    let dir, ui_msgs = compute_dir_to_dest v.graph in
    let station = Station_map.get_exn loc stations in
    (* Second check of this. No matter *)
    let dispatcher_ops = B_options.dispatcher_ops v.params.options in
    let can_go, cancel_override = Station.can_train_go ~dispatcher_ops dir station in
    if can_go then (
      let stations = match cancel_override with
        | `Cancel_override ->
          let station = Station.cancel_override dir station in
          Station_map.add loc station stations
        | _ -> stations
      in
      let active_stations = if train.economic_activity then [loc] else [] in

      (* enter block *)
      let locd = (loc, dir) in
      let locu = Utils.locu_of_locd locd in
      let station_locus, signal = Block_map.incr_train_stations_to_update locu v.blocks in
      let stations = Station_map.update_signals station_locus signal stations in
      let train = { train with
          state=Train.start_traveling ~past_station:true;
          economic_activity=false; (* reset *)
        }
      in
      let train = train_update_target_speed_and_advance_ v train track ~idx ~cycle loc ~dir in
      train, stations, active_stations, ui_msgs
    ) else
      {train with state=Train.StoppedAtSignal dir}, stations, [], ui_msgs

  let _check_train_crash loc train_idx tracks player =
    let trainmap = Player.get_trains player in
    let collocated_trains = Trainmap.get_at_loc loc trainmap in
    let double_track = Trackmap.get_exn loc tracks |> Track.acts_like_double in
    let max_num = if double_track then 2 else 1 in
    let crashes =
      if List.length collocated_trains > max_num then
        match collocated_trains with
        | t1::t2::_ -> [`TrainCrash (t1,t2)]
        | _ -> assert false
      else []
    in
    let bridge_crashes = match player.Player.event with
      | Some(BridgeWashout(wash_loc)) when U.equal_loc wash_loc loc -> [`BridgeCrash(train_idx)]
      | _ -> []
    in
    bridge_crashes @ crashes

  let _handle_train_crash crash_info player_idx trainmap stations v params =
    (* Get train set and remove doubles *)
    let crash_info, bridge_crash_info, train_id_set =
      List.fold_left (fun ((acc_crash, acc_bridge, id_set) as a) -> function
          | `BridgeCrash train -> (acc_crash, Train.IdSet.add train acc_bridge, id_set)
          | `TrainCrash ((train1, train2) as trains) ->
          if Train.IdSet.mem train1 id_set || Train.IdSet.mem train2 id_set then a
          else
            let id_set = id_set |> Train.IdSet.add train1 |> Train.IdSet.add train2 in
            (trains::acc_crash, acc_bridge, id_set))
        ([], Train.IdSet.empty, Train.IdSet.empty)
        crash_info
    in
    let dispatcher_ops = B_options.dispatcher_ops params.Params.options in
    let trains_to_remove = if dispatcher_ops
      then Train.IdSet.union bridge_crash_info train_id_set
      else bridge_crash_info
    in
    let remove_trains_and_goods trains_to_remove =
      (* Remove all goods that were on the dead trains *)
      let destroyed_goods = Train.IdSet.fold (fun idx acc ->
        let train = Trainmap.get idx trainmap in
        Goods.Set.union acc (Train.get_goods train))
          trains_to_remove
          Goods.Set.empty
      in
      let trainmap = Trainmap.remove_goods_in_all_trains destroyed_goods trainmap in
      let stations = Station_map.remove_goods destroyed_goods player_idx stations in
      (* Have to sort train ids to make sure indices are valid *)
      let train_ids = Train.IdSet.to_list trains_to_remove |> List.rev in
      let trainmap, stations =
        List.fold_left (fun (trains, stations) train_id ->
          Train_station.remove_train train_id v.track v.blocks v.graph trains stations player_idx)
          (trainmap, stations)
          train_ids
      in
      stations, trainmap
    in
    let stations, trainmap = remove_trains_and_goods trains_to_remove in
    let ui_msgs =
      if not @@ Train.IdSet.is_empty bridge_crash_info
      then
        let train_id = Train.IdSet.choose bridge_crash_info in
        let engine = Trainmap.get train_id trainmap |> Train.get_engine in
        [UIM.TrainBridgeAccident {player_idx; engine}] else []
    in
    let ui_msgs =
      if dispatcher_ops && not @@ Train.IdSet.is_empty train_id_set 
      then (UIM.TrainAccident {player_idx}::ui_msgs) else ui_msgs
    in
    let trainmap =
      if dispatcher_ops then trainmap else
        let stop_one_train_on_side () =
          List.fold_left (fun trainmap ((train1, train2) as train_ids) ->
            let choice, wait_time =
              let train1, train2 = Trainmap.get train1 trainmap, Trainmap.get train2 trainmap in
              Train.find_train_to_stop_no_dispatcher train1 train2 in
            let train_id = Utils.read_pair train_ids choice in
            Trainmap.update train_id trainmap (fun train ->
              match train.state with
              | Traveling _ -> {train with state=WaitingToBePassed{wait_time}}
              (* If we caught the train in a different state, do nothing *)
              | _ -> train))
            trainmap
            crash_info
        in
        stop_one_train_on_side ()
    in
    stations, trainmap, ui_msgs

  let _handle_train_mid_tile ~idx ~cycle (v:t) (train:rw Train.t) stations player loc =
    (* All major computation happens mid-tile *)
    (* Log.debug (fun f -> f "_update_train_mid_tile"); *)
    (* Trains can be stopped by 3 things:
      1. R-click: told to stop at next stop
         Don't process train arrival
      2. Wait timer from first arrival
      3. Prevent from leaving via manual signal hold
    *)
    let track = Trackmap.get_exn loc v.track in
    let default_ret = train, stations, None, [], [] in
    match track.kind with
    | Station _ ->
        let train, stations, data, active_stations, ui_msgs = match train.state with
            (* This is only when we've already processed the train and just
               haven't moved enough yet *)
          | Traveling s when s.traveling_past_station -> default_ret

            (* This is before possibly entering the station *)
          | Traveling _ ->
              let dir = train.dir |> Dir.opposite |> Dir.to_upper in
              let station_locus, signal = Block_map.decr_train_stations_to_update (loc, dir) v.blocks in
              let stations = Station_map.update_signals station_locus signal stations in
              let train, stations, data, ui_msgs =
                if train.hold_at_next_station then
                  {train with state = HoldingAtStation}, stations, None, []
                else
                  enter_station v idx train stations player loc
              in
              if Train.is_traveling train then
                (* No stopping at this station *)
                let train = Train.skip_stops_at loc train in
                let train, stations, active_stations, new_msgs = _exit_station ~idx ~cycle v train stations track loc in
                train, stations, data, active_stations, new_msgs @ ui_msgs
              else
                (* Some kind of stop. Exit later *)
                train, stations, data, [], ui_msgs

            (* Loading/unloading goods at the station *)
          | LoadingAtStation s when s.wait_time > 0 ->
              s.wait_time <- s.wait_time - 1;
              default_ret

          | LoadingAtStation _ ->
              (* Done loading/unloading. Check if we can exit the station *)
              (* Skip stops first, since the wait setting belongs to the next stop *)
              let train = Train.skip_stops_at loc train in
              let wait_at_stop, _ = Train.get_next_stop train in
              let train, stations, active_stations, ui_msgs = match wait_at_stop with
                | `Wait -> {train with state=Train.WaitingForFullLoad}, stations, [], []
                | _ -> _exit_station ~idx ~cycle v train stations track loc
              in
              train, stations, None, active_stations, ui_msgs

          | WaitingForFullLoad when Train.is_full train ->
              (* Done waiting for full load *)
              let train = Train.skip_stops_at loc train in
              let train, stations, active_stations, ui_msgs = _exit_station ~idx ~cycle v train stations track loc in
              train, stations, None, active_stations, ui_msgs

          | WaitingForFullLoad ->
              (* If we're not full, we need to see if we can offload more from the station *)
              let station' = Station_map.get_exn loc stations in
              let wait_time, cars, station, goods_picked_up =
                Train_station.train_pickup_and_empty_station train.cars loc v.params.cycle station' in
              let stations = if station =!= station' then Station_map.add loc station stations else stations in
              let ui_msgs, new_goods_picked_up = _ui_msgs_of_new_goods_picked_up goods_picked_up player train loc v.stations in
              let data =
                if Goods.Set.is_empty new_goods_picked_up then None
                else Some {default_train_data with new_goods_picked_up} in
              if wait_time > 0 then
                (* We found stuff to load *)
                let train = {train with state = LoadingAtStation {wait_time}; cars; economic_activity=true} in
                train, stations, data, [], ui_msgs
              else
                (* Keep waiting for more goods to show up *)
                [%up {train with cars}], stations, data, [], ui_msgs

          | HoldingAtStation when train.hold_at_next_station ->
              (* Don't enter station yet *)
              default_ret

          | HoldingAtStation ->
              (* Hold happens before we enter the station *)
              let train, stations, data, ui_msgs = enter_station v idx train stations player loc in
              train, stations, data, [], ui_msgs

          | StoppedAtSignal dir ->
              (* This happens after we've already 'exited' *)
              let station = Station_map.get_exn loc v.stations in
              (* Check here as well to avoid expensive computation *)
              let dispatcher_ops = B_options.dispatcher_ops v.params.options in
              let can_go, _ = Station.can_train_go ~dispatcher_ops dir station in
              if can_go then
                let train = Train.skip_stops_at loc train in
                let train, stations, active_stations, ui_msgs = _exit_station ~idx ~cycle v train stations track loc in
                train, stations, None, active_stations, ui_msgs
              else
                default_ret

          | WaitingToBePassed s when s.wait_time > 0 ->
              s.wait_time <- s.wait_time - 1;
              default_ret

          | WaitingToBePassed _ ->
              let train = {train with state = Train.start_traveling ~past_station:false} in
              train, stations, None, [], []
        in
        (* Log.debug (fun f -> f "Train at station: %s" (Train.show_state train.state)); *)
        train, stations, data, active_stations, ui_msgs

    (* --- Below this trains cannot stop so must be traveling --- *)

    | Track _ when track.ixn && Dir.Set.num_adjacent train.dir track.dirs > 1 ->
        (* ixn *)
        let dir =
          let dest = Train.get_dest train in
          Track_graph.shortest_path_branch v.graph
            ~ixn:loc ~cur_dir:train.dir ~dest 
            |> Option.get_exn_or "Cannot find route for train" 
        in
        let train = train_update_target_speed_and_advance_ v train track ~idx ~cycle loc ~dir in
        train, stations, None, [], []

    | _ ->
        (* All other track and non-decision ixns *)
        let dir = 
          Dir.Set.find_nearest train.dir track.dirs
          |> Option.get_exn_or "Cannot find track for train"
        in
        let train = train_update_target_speed_and_advance_ v train track ~idx ~cycle loc ~dir in
        train, stations, None, [], []

let _update_player_with_data (player:Player.t) data active_stations fiscal_period random =
    let player = match data with
      | Some data ->
          Player.add_income_stmt data.income_stmt player
          |> Player.add_freight_ton_miles data.freight_ton_miles fiscal_period
          |> Player.add_goods_delivered data.new_goods_delivered
          |> Player.add_goods_picked_up data.new_goods_picked_up
          |> Player.check_update_speed_record data.max_speed
      | _ -> player
    in
    if List.is_empty active_stations then player
    else
      (* Pick just one as our active station to giver a fair chance to all *)
      let active_station = Random.pick_list active_stations random in
      Player.set_active_station active_station player

let _update_train v (idx:Train.Id.t) (train:rw Train.t) stations (player:Player.t) params =
  (* This is the regular update function for trains. Important stuff happens midtile
     The train can be looped over several times as it picks up speed.
   *)

  (* TODO: check if this should be specifically europe for scale *)
  let cycle_check, region_div = if Region.is_us params.Params.region then 16, 1 else 8, 2 in
  let cycle_bit = 1 lsl (params.cycle mod 12) in
  let current_period = Params.current_period v.params in

  (* let priority = (Goods.freight_to_enum train.freight) * 3 - (Train.train_type_to_enum train.typ) + 2 in *)
  begin match train.state with
  | Traveling travel_state ->
    let train = Train.update_speed train ~cycle:params.cycle ~cycle_check ~cycle_bit in

    (* Take care of bookkeeping time train running (for avg speed).
       In OG, we use the same decelerate cycle for keeping track of train time.
       Here we separate it out for clarity.
     *)
    if params.cycle mod 8 = 0 && Train.get_speed train > 0 then (
      Train.incr_time_running current_period train;
      Player.incr_time_running current_period player;
    );

    let rec train_update_loop train speed_bound stations player ui_msg_acc =
      let speed = Train.get_speed train in
      if speed_bound >= speed then
        train, stations, player, ui_msg_acc, []
      else (
        let speed =
          if Dir.is_diagonal train.dir then (speed * 2 + 1) / 3 else speed
        in
        let update_val =
          if speed > 12 then
            if speed_bound = 0 then 12 else speed - 12
          else speed
        in
        (* BUGFIX: original code allowed sampling from random memory *)
        let update_val = update_val / region_div |> min Train.update_array_length in

        let train, stations, data, active_stations, ui_msgs, crash_info =
          if (Train.update_cycle_array.(update_val) land cycle_bit) <> 0 then (
            let is_mid_tile =
              (train.x mod C.tile_w) = C.tile_w / 2 &&
              (train.y mod C.tile_h) = C.tile_h / 2
            in
            (* Make sure we don't double-process mid-tiles *)
            match is_mid_tile, travel_state.traveling_past_station with
            | true, false ->
                let loc = train.x / C.tile_w, train.y / C.tile_h in
                let crash_info = _check_train_crash loc idx v.track player in
                if not @@ List.is_empty crash_info then
                    train, stations, None, [], [], crash_info
                else
                  let a, b, c, d, e =
                    _handle_train_mid_tile ~idx ~cycle:params.cycle v train stations player loc
                  in
                  a, b, c, d, e, []
            | false, true ->
                travel_state.traveling_past_station <- false;
                Train.advance train, stations, None, [], [], []
            | _ ->
                Train.advance train, stations, None, [], [], []
          ) else
              train, stations, None, [], [], []
        in
        let player = _update_player_with_data player data active_stations current_period v.random in
        if not @@ List.is_empty crash_info then
          train, stations, player, (ui_msgs @ ui_msg_acc), crash_info
        else
          train_update_loop train (speed_bound + 12) stations player (ui_msgs @ ui_msg_acc)
      )
    in
    train_update_loop train 0 stations player []

  | _ ->  (* Other train states or time is up *)
    let loc = train.x / C.tile_w, train.y / C.tile_h in
    let train, stations, data, active_stations, ui_msgs =
          _handle_train_mid_tile ~idx ~cycle:params.cycle v train stations player loc in
    let player = _update_player_with_data player data active_stations current_period v.random
    in
    train, stations, player, ui_msgs, []
  end

    (* Run every cycle, updating every train's position and speed *)
  let _update_all_trains (v:t) (player:Player.t) =
    let (stations, player, ui_msgs, crash_info), trains =
      Trainmap.fold_mapi_by_priority (fun idx (stations, player, ui_msg_acc, crash_info_acc) train ->
        let train, stations, player, ui_msgs, crash_info = _update_train v idx train stations player v.params in
        (stations, player, ui_msgs @ ui_msg_acc, crash_info @ crash_info_acc), train)
        player.trains
        ~init:(v.stations, player, [], [])
    in
    trains, stations, player, ui_msgs, crash_info
end

let _try_to_create_priority_shipment ?(force=false) (player:Player.t) stations params random =
  (* Try to create a priority shipment:
     TODO: add condition: only after some track exists
     TODO: for all players? check if AI *)
  match player.priority with
  | None ->
      begin match Priority_shipment.try_to_create random stations params.Params.cycle ~force player.idx with
      | Some (stations, priority) ->
          let player = Player.set_priority (Some priority) player in
          let msgs = [UIM.PriorityShipmentCreated{player_idx=C.player; shipment=priority}] in
          stations, player, msgs
      | None -> stations, player, []
      end
  | _ -> stations, player, []

let _cancel_expired_priority_shipments ?(force=false) players stations params =
  (* Try to cancel and create corresponding messages *)
  (* Cancel priority and let us know which players' were canceled *)
  let cancel_players =
    Owner.Map.fold (fun idx player acc ->
      if Player.has_priority player &&
        (Player.check_cancel_priority_shipment params player || force)
      then idx::acc else acc)
      players
      []
  in
  let clear_player_and_train_priority_shipments players player_list =
    List.fold_left (fun acc idx ->
      Player.update acc idx @@ fun player ->
        let trains = Trainmap.clear_priority_shipment player.Player.trains in
        [%up {player with trains; priority=None}])
      players
      player_list
  in
  let players = clear_player_and_train_priority_shipments players cancel_players in
  if List.is_empty cancel_players then
    players, stations, []
  else
    let stations = Station_map.clear_priority_shipment_for_all stations ~players:cancel_players in
    let ui_msgs = List.map (fun i -> UIM.PriorityShipmentCanceled{player_idx=i}) cancel_players in
    players, stations, ui_msgs

let _check_priority_delivery players stations params =
  (* Check if a priority shipment has been delivered *)
  (* Check for priority delivery completion *)
  let deliver_players =
    Owner.Map.fold (fun idx player acc ->
      if Player.has_priority player && Player.check_priority_delivery stations player 
      then idx::acc else acc)
    players
    []
  in
  let players, ui_msgs =
    List.fold_map (fun players player_idx ->
      let player = Player.get player_idx players in
      let priority = Player.get_priority player |> Option.get_exn_or "Problem with priority" in
      let bonus = Priority_shipment.compute_bonus priority params in
      let trains = Trainmap.clear_priority_shipment player.trains in
      let player = {player with trains; priority=None}
        |> Player.earn `Other bonus in
      let players = Player.set player_idx player players in
      let ui_msg = UIM.PriorityShipmentDelivered {player_idx; shipment=priority; bonus} in
      players, ui_msg)
    players
    deliver_players
  in
  if List.is_empty deliver_players then players, stations, ui_msgs
  else
    let stations = Station_map.clear_priority_shipment_for_all stations ~players:deliver_players in
    players, stations, ui_msgs

let _develop_tiles v (player:Player.t) =
  let age = v.params.year - v.params.year_start in
  (* Originally & with 0x8
     We're already filtering with mod 8 = 0, so this is effectively mod 16 after 25 years
   *)
  if age < 25 || v.params.cycle mod 16 >= 8 then
      let two_devs = Region.is_us v.params.region && age < 40 in
      let dev_state =
      Tile_develop.develop_tiles ~two_devs v.params ~random:v.random ~tilemap:v.map 
        ~active_station:player.active_station ~cities:v.cities
        ~cities_to_ai:v.ai.ai_of_city v.dev_state
      in
      (* Clear active station *)
    dev_state, None, [UIM.UpdateMap]
  else
    v.dev_state, player.active_station, []

let _update_station_supply_demand i player_idx stations map params =
  (* Optimization: use a data structure to jump more efficiently by 32 *)
  let difficulty = params.Params.options.difficulty in
  let ui_msgs =
    snd @@
    Station_map.fold 
      (fun station (n, old_msgs) ->
        if n mod C.Cycles.station_supply_demand_skip <> i then
          (n+1, old_msgs)
        else (
          Station.check_rate_war_lose_supplies station ~difficulty;
          let msgs = Station.update_supply_demand map params station in
          Station.lose_supplies station;
          let msgs =
            List.map (fun (good, add) ->
              UIM.DemandChanged {player_idx; x=fst station.loc; y=snd station.loc; good; add})
              msgs
          in
          (n+1, msgs @ old_msgs)))
    stations
    ~init:(0, [])
  in
  stations, ui_msgs

let _modify_climate params random =
  match Climate.modify random params.Params.climate with
  | `Same -> params, []
  | `Change (climate, reason) ->
      {params with climate}, [Ui_msg.ClimateChange {climate; reason}]

let _year_end_checks player ai engines params =
  let player = player
    |> Player.pay_yearly_interest
    |> Player.add_to_total_difficulty params
    |> Player.update_track_history
  in
  let ai = ai
    |> Ai.end_of_year_maintenance_interest
    |> Ai.update_track_history
  in
  let ui_msgs =
    Train_engine.discovered_at_year engines ~year:params.Params.year
    |> List.map (fun engine -> Ui_msg.EngineDiscovered engine)
  in
  player, ai, ui_msgs


(** Most time-based work happens here **)
(* delayed_fn: function to save if needed for fiscal end *)
let handle_cycle ~delayed_fn v =
  let time_step () =
    v.params.cycle <- v.params.cycle + 1;

    let cycle = v.params.cycle in

    let player_idx = C.player in

    let players, track, stocks, map, ai, params = v.players, v.track, v.stocks, v.map, v.ai, v.params in
    let player = Player.get player_idx players in
    let player_old = player in (* For later comparison *)

    let trains, stations, player, tr_msgs, crash_info = Train_update._update_all_trains v player in
    let stations, trains, crash_msgs =
      Train_update._handle_train_crash crash_info player_idx trains stations v params in

    let player =
      if cycle mod C.Cycles.periodic_maintenance = 0 then
        if ((cycle / C.Cycles.periodic_maintenance) mod 2) = 0 then
          Player.pay_station_maintenance v.stations player
        else
          Player.pay_train_maintenance player
      else
        player
    in
    let params, climate_msgs =
      if cycle mod C.Cycles.climate_change = 0 then
        _modify_climate params v.random
      else params, []
    in
    let player, event_msgs =
      if cycle mod C.Cycles.event_change = 0 then
        Player.handle_bridge_washout track params v.random player
      else
        player, []
    in

    let stations, player, dev_state, active_station, pause, delayed_fn, pr_msgs =
      if cycle mod C.Cycles.rare_bgnd_events = 0 then
        let stations, player, msgs = _try_to_create_priority_shipment player stations params v.random in
        let dev_state, active_station, map_msgs = _develop_tiles v player in
        let msgs = msgs @ map_msgs in

        let msgs, pause, delayed_fn =
          if params.time > C.fin_period_ticks then (
            Log.debug (fun f -> f "End fiscal period. cycle = %d, params.time = %d\n" params.cycle params.time);
            (* We announce here and wait for the response from the UI *)
            (UIM.FiscalPeriodEnd player_idx)::msgs, true, Some delayed_fn
          ) else msgs, v.pause, v.delayed_fn in

        (* Player.fiscal_period_end stations params player in *)
        let player = Player.track_maintenance_random_spot track v.random player in
        stations, player, dev_state, active_station, pause, delayed_fn, msgs
      else
        stations, player, v.dev_state, player.active_station, v.pause, v.delayed_fn, []
    in

    let track, map, stations, stocks, ai, ai_msgs =
      let player_net_worth = Player.get player_idx players |> Player.net_worth in
      if cycle mod C.Cycles.ai_track = 0 then
          Ai.ai_track_routines ~stocks ~params ~player_net_worth
            ~tilemap:map ~tracks:track ~cities:v.cities ~stations v.random ai
      else
        track, map, stations, stocks, ai, []
    in

    let stations, sd_msgs =
      let num = C.Cycles.station_supply_demand in
      if cycle mod num = 0 then (
        let i = (cycle / num) mod C.Cycles.station_supply_demand_skip in
        _update_station_supply_demand i C.player stations map params
      ) else stations, []
    in

    let ai, stocks, cash, fin_msgs =
      let cash = Player.get_cash player in
      let default = ai, stocks, cash, [] in
      if cycle mod C.Cycles.ai_financial = 0 then
        let choice = (cycle / C.Cycles.ai_financial) mod (C.max_ai_players + 1) in
        match Ai.nth_or_none choice ai with
        | None -> default
        | Some ai_idx ->
          Ai.ai_financial_routines ~ai_idx ~stocks ~cycle ~player_cash:cash ~params ai 
      else default
    in

    let player, br_msgs =
      (* Check broker *)
      if Player.has_broker_timer player && cycle mod C.Cycles.broker_timer = 0 then (
        let player, send_msg = Player.incr_broker_timer player in
        player,
          if send_msg then [(UIM.OpenStockBroker{player_idx})] else []
      ) else player, []
    in

    (* NOTE: only this part deals with all players for now *)

    (* Cancel any expired priority shipments *)
    let players, stations, cp_msgs = _cancel_expired_priority_shipments players stations params in

    (* Check if we delivered priority deliveries *)
    let players, stations, del_msgs = _check_priority_delivery players stations params in

    (* adjust time *)
    params.time <- params.time + 1;

    let params, end_of_year = 
      if params.time mod C.year_ticks = 0 then
        let year = params.year + 1 in
        let num_fiscal_periods = (year - params.year_start) / 2 in
        { params with year; num_fiscal_periods }, true
      else params, false
    in

    let player, ai, year_end_msgs =
      if end_of_year then _year_end_checks player ai v.engines params
      else player, ai, []
    in

    (* Combine all data *)
    let m = [%up {player.m with cash}] in
    let player = [%up {player with active_station; trains; m}] in
    let players = if player =!= player_old then Player.set player_idx player players else players in

    let v = [%up {v with players; stations; dev_state; map; track; ai; stocks; params; pause; delayed_fn}] in
    let ui_msgs = del_msgs @ cp_msgs @ br_msgs @ sd_msgs @ pr_msgs @ tr_msgs @ ai_msgs @
      fin_msgs @ climate_msgs @ event_msgs @ year_end_msgs @ crash_msgs
    in

    v, ui_msgs

  in

  if not v.pause then
    time_step ()
  else v, []

