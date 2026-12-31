module C = Constants
module B = Backend

(* Select the original callbacks on all platforms except opted-in Windows
   installations. A single writer owns the pipe. A slow reader can miss a
   snapshot but never stalls the game thread. *)
let program = Filename.concat Engine.Paths.exe_dir "RailsPlus.exe"
let available = Sys.win32 && Sys.file_exists program
let serial = ref 0
let show () = incr serial

let writer () =
  let lock = Mutex.create () and changed = Condition.create () in
  let pending = ref None in
  let publish line =
    Mutex.protect lock (fun () ->
      pending := Some line;
      Condition.signal changed)
  in
  let rec take () =
    match !pending with
    | Some line -> pending := None; line
    | None -> Condition.wait changed lock; take ()
  in
  let serve () =
    let input, output = Unix.pipe ~cloexec:true () in
    let stream = Unix.out_channel_of_descr output in
    Fun.protect ~finally:(fun () -> close_out_noerr stream) (fun () ->
      Fun.protect ~finally:(fun () -> Unix.close input) (fun () ->
        let sink = Unix.openfile "NUL" [Unix.O_WRONLY] 0 in
        Fun.protect ~finally:(fun () -> Unix.close sink) (fun () ->
          ignore (Unix.create_process program [|program; "--rails"|] input sink sink)));
      set_binary_mode_out stream true;
      while true do
        let line = Mutex.protect lock take in
        output_string stream line;
        output_char stream '\n';
        flush stream
      done)
  in
  let alive = Atomic.make true in
  ignore (Thread.create (fun () ->
    try serve () with Unix.Unix_error _ | Sys_error _ -> Atomic.set alive false) ());
  alive, publish

let str s = `String s
let row values = `List (List.map str values)
let table rows = `List (List.map row rows)

let sp = Printf.sprintf
let money ?(ks=true) region amount =
  let symbol = if Region.is_us region then "$" else "£" in
  if Money.to_int amount = 0 then symbol ^ "0"
  else symbol ^ Money.print ~ks amount

let good_name = function Goods.MfgGoods -> "Manufactured goods" | g -> Goods.show g
let join = function [] -> "—" | l -> String.concat ", " l

let engines region models =
  models
  |> List.sort (fun (a:Train_engine.t) b -> compare a.year b.year)
  |> List.map (fun (e:Train_engine.t) ->
    [e.name; string_of_int e.year; string_of_int (e.max_speed*5);
     sp "%d" (e.horsepower*500); money region e.price])

let cargo (s:State.t) =
  let goods = Goods.of_region (B.get_region s.backend) in
  Station_map.fold (fun station acc ->
    if Station.owned_by C.player station && Station.is_proper_station station
    then station :: acc else acc)
    s.backend.stations ~init:[]
  |> List.sort (fun a b -> String.compare (Station.get_name a) (Station.get_name b))
  |> List.map (fun station ->
    let rate = match Station.get_rates station with
      | `Normal -> "Normal" | `Double -> "Double" | `Half -> "Half" in
    let supply = List.filter_map (fun good ->
      let count = Option.value ~default:0 (Hashtbl.find_opt (Station.get_supply_exn station) good) in
      if count <= 0 then None else
      let n = count / C.car_amount in
      let cars = if n = 0 then "<1" else string_of_int n in
      Some (sp "%s × %s" (good_name good) cars)) goods in
    let buys = List.filter (fun g -> Goods.Set.mem g (Station.get_demand_exn station)) goods |> List.map good_name in
    [Station.get_name station; rate; join supply; join buys])

let trains (b:B.t) =
  let station (stop:Train.stop) =
    match B.get_station (stop.x, stop.y) b with
    | None -> "Unknown station"
    | Some station -> Station.get_name station in
  let amount = function None -> "—" | Some v -> money (B.get_region b) v in
  let trains = B.get_trains C.player b in
  List.init (Trainmap.size trains) (fun i ->
    let t = Trainmap.get (Train.Id.of_int i) trains in
    let label = match t.name with None | Some "" -> t.engine.name
      | Some name -> name ^ " · " ^ t.engine.name in
    let stops = List.init (Train.get_route_length t) (fun i ->
      station (snd (Train.get_route_stop t i))) in
    let next = match t.priority_stop with
      | Some stop -> "Priority: " ^ station stop
      | None when t.stop < 0 || t.stop >= List.length stops -> "No destination"
      | None -> "Next: " ^ station (snd (Train.get_route_dest t)) in
    let cars = List.map (fun car ->
      sp "%s %d%%" (good_name (Train.Car.get_good car))
        (Train.Car.get_amount car * 100 / C.car_amount)) t.cars in
    let last, current = Annual_income.amounts t in
    [sp "%d · %s" (i+1) label; amount last; amount current;
     String.concat " → " stops; next; if cars=[] then "Engine only" else join cars])

let companies (b:B.t) =
  let region = B.get_region b and stocks = b.stocks in
  B.players_and_ai b |> Iter.to_list |> List.map (fun id ->
    let who = if Owner.is_human id then "You" else
      Opponent.show (Ai.get_ai_exn id b.ai).opponent in
    [B.get_name id b ^ " · " ^ who;
     money ~ks:false region (Stock_market.share_price id stocks);
     money region (B.get_net_worth id b); money region (B.get_cash id b);
     money region (B.get_bonds id b);
     string_of_int (Stock_market.public_shares id stocks * 1000);
     string_of_int (Stock_market.treasury_shares id stocks * 1000)])

let goals (b:B.t) =
  let job, rank, bonus, factor = B.job_bonus_diff_factor C.player b in
  let owned = Stock_market.other_companies_controlled_by C.player b.stocks in
  let cash v = money (B.get_region b) v in
  [["Years in business"; sp "%d of 100" (Params.age b.params)];
   ["Net worth"; cash (B.get_net_worth C.player b)];
   ["Difficulty factor"; sp "%d%%" factor];
   ["Other railroads controlled"; string_of_int (List.length owned)];
   ["Retirement bonus"; cash bonus];
   ["Career rank"; sp "%d of %d" (rank+1) (Jobs.max+1)];
   ["If you retire now"; Jobs.show job]]

let reports (s:State.t) active =
  let b = s.backend in
  let catalogs = if active then [B.get_region b, b.engines]
    else List.map (fun region -> region, Train_engine.of_region region) Region.regions in
  let groups = List.map (fun (region, models) ->
    `Assoc ["region", str (Region.show region); "rows", table (engines region models)]) catalogs in
  ("engines", `List groups) ::
  if not active then [] else
  let month, year = B.get_date b in
  ["date", str (sp "%s %d" (Utils.str_of_month month) year);
   "year", `Int year;
   "cargo", table (cargo s);
   "trains", table (trains b);
   "companies", table (companies b);
   "goals", table (goals b)]

let keys = table [
  ["Maps and reports"];
  ["F1"; "Regional map"];
  ["F2"; "Area map"];
  ["F3"; "Local map"];
  ["F4"; "Detail map and construction"];
  ["F5"; "Income statement"];
  ["F6"; "Train income by fiscal period"];
  ["F7"; "Build a train"];
  ["F8"; "Build a station on the detail map"];
  ["F9"; "Call the broker"];
  ["F10"; "Show survey heights on the detail map"];
  ["F11"; "Bring the Plus Page forward"];
  ["Alt + Enter"; "Toggle full screen"];
  ["Mouse wheel"; "Zoom the map or scroll the train roster"];
  ["Right click"; "Change map view, or hold or release a train in the roster"];
  ["Construction and orders"];
  ["Arrows"; "Move the construction box one square"];
  ["W"; "Move up"];
  ["A"; "Move left"];
  ["S"; "Move down"];
  ["D"; "Move right"];
  ["Q"; "Move up and left"];
  ["E"; "Move up and right"];
  ["Z"; "Move down and left"];
  ["C"; "Move down and right"];
  ["Number pad"; "Move in the direction of the key from 5"];
  ["Shift + direction"; "Build or remove one section of track"];
  ["Shift + 1"; "Single track"];
  ["Shift + 2"; "Double track"];
  ["Enter"; "Inspect the station or terrain under the box"];
  ["R"; "Remove a stop while editing orders"];
  ["Menus and text"];
  ["G"; "Game"];
  ["I"; "Displays"];
  ["R"; "Reports"];
  ["B"; "Build"];
  ["T"; "Actions"];
  ["Left or Right"; "Change menu or move the text cursor"];
  ["Up or Down"; "Select a menu item"];
  ["Highlighted letter"; "Choose that item"];
  ["Enter"; "Confirm or dismiss a notice"];
  ["Space"; "Enter a space or dismiss a notice"];
  ["Esc"; "Go back or dismiss a notice"];
  ["Letters and numbers"; "Enter text"];
  ["Shift"; "Capital letters"];
  ["Backspace"; "Erase the previous character"];
  ["Game"];
  ["G"; "Game speed"];
  ["T"; "Train messages"];
  ["N"; "News reports"];
  ["F"; "Features"];
  ["R"; "Repeat message"];
  ["S"; "Save game"];
  ["Displays"];
  ["R"; "Regional display"];
  ["A"; "Area display"];
  ["L"; "Local display"];
  ["D"; "Detail display"];
  ["O"; "Options"];
  ["F"; "Find city"];
  ["Reports"];
  ["B"; "Balance sheet"];
  ["I"; "Income statement"];
  ["T"; "Train income"];
  ["P"; "Plus Page"];
  ["S"; "Stocks"];
  ["A"; "Accomplishments"];
  ["E"; "Efficiency"];
  ["H"; "History"];
  ["Build"];
  ["T"; "New train"];
  ["S"; "Build station"];
  ["I"; "Build industry"];
  ["B"; "Build track"];
  ["R"; "Remove track"];
  ["N"; "Single track"];
  ["U"; "Double track"];
  ["P"; "Improve station"];
  ["G"; "Upgrade bridge"];
  ["Actions"];
  ["B"; "Call broker"];
  ["S"; "Survey"];
  ["N"; "Name railroad"];
  ["R"; "Reality levels"];
  ["T"; "Retire"];
]

let snapshot (s:State.t) =
  let active = match s.mode with Game -> true | _ -> false in
  let topic, reason = Plus_context.current s in
  Yojson.Safe.to_string (`Assoc ([
    "raise", `Int !serial;
    "context", str topic;
    "reason", str reason;
    "active", `Bool active;
    "keys", keys;
  ] @ reports s active))

let attach (initial:State.t) (callbacks:State.t Engine.Mainloop.t) =
  if not available then callbacks else (
    let alive, publish = writer () in
    let previous = ref "" and next_poll = ref 0 in
    let handle_event s event time =
      match event with
      | Engine.Event.Key {key=F11; down=true; repeat=0; _} -> show (); s, `Stay
      | _ -> callbacks.handle_event s event time
    in
    let handle_tick (s:State.t) time =
      let year = s.backend.params.year in
      let state, action = callbacks.handle_tick s time in
      if year <> state.backend.params.year then Annual_income.close_year state.backend;
      state, action
    in
    let render s =
      callbacks.render s;
      let now = Utils.get_time () in
      if now >= !next_poll && Atomic.get alive then (
        next_poll := now + 250;
        try
          let line = snapshot s in
          if not (String.equal line !previous) then (
            previous := line;
            publish line
          )
        with exn ->
          Logs.warn (fun m -> m "Plus Page snapshot: %s" (Printexc.to_string exn))
      )
    in
    (match initial.mode with Game -> Annual_income.resume initial.backend | _ -> ());
    Engine.Mainloop.{handle_event; handle_tick; render}
  )
