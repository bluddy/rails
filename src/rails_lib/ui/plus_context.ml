let menu_index (menu:(_,_) Menu.Animated.t) =
  match menu.menu with Global g -> g.open_menu | MsgBox _ -> None

let map (ui:State.t Main_ui_d.t) =
  match menu_index ui.menu with
  | Some 0 -> "maps", "Game menu"
  | Some 1 -> "maps", "Displays menu"
  | Some 2 -> "reports", "Reports menu"
  | Some 3 -> "track", "Build menu"
  | Some _ -> "maps", "Actions menu"
  | None ->
      match ui.view.zoom with
      | Zoom1 -> "maps", "Regional map"
      | Zoom2 _ -> "maps", "Area map"
      | Zoom3 _ -> "maps", "Local map"
      | Zoom4 when ui.view.survey -> "track", "Survey heights"
      | Zoom4 when ui.view.build_mode -> "track", "Detail map · building track"
      | Zoom4 -> "track", "Detail map · removing track"

let rec game ui (mode:State.t Main_ui_d.mode) =
  match mode with
  | Normal -> map ui
  | ModalMsgbox {background;_} -> game ui background
  | Newspaper {state=Fancy {text=("Rate War Declared in",_,_);_};_} ->
      "markets", "Rate war declared"
  | Newspaper {background;_} -> game ui background
  | BuildStation _ -> "stations", "Building a station"
  | BuildBridge _ -> "track", "Choosing a bridge"
  | BuildHighGrade _ -> "track", "Steep grade"
  | BuildTunnel _ -> "track", "Building a tunnel"
  | SignalMenu _ -> "track", "Setting a signal"
  | StationReport _ -> "stations", "Station report"
  | StationUpgrade _ -> "stations", "Improving a station"
  | BuildTrain `ChooseEngine -> "trains", "Choosing a new train"
  | BuildTrain (`AddCars _) -> "trains", "Adding cars"
  | BuildIndustry _ -> "stations", "Building an industry"
  | CityOffersToBuyStockMode _ -> "markets", "City stock offer"
  | TrainReport {car_menu=Some _; _} -> "trains", "Changing cars"
  | TrainReport {screen=TrainRouteOrders {state=`EditPriority;_};_} -> "trains", "Priority orders"
  | TrainReport {screen=TrainRouteOrders {state=`EditStop _;_};_} -> "trains", "Changing a stop"
  | TrainReport {screen=TrainRouteOrders _;_} -> "trains", "Route orders"
  | TrainReport {screen=ChooseEngine;_} -> "trains", "Replacing an engine"
  | TrainReport {screen=EngineInfo _;_} | EngineInfo _ -> "trains", "Engine information"
  | TrainReport _ -> "trains", "Train report"
  | Stock_broker broker ->
      begin match broker.modal, menu_index broker.menu with
      | RR_build _, _ | _, Some 3 -> "markets", "Operating a controlled railroad"
      | _, Some 0 -> "markets", "Broker · cash and bonds"
      | _, Some 1 -> "markets", "Broker · buying shares"
      | _, Some 2 -> "markets", "Broker · selling shares"
      | _ -> "markets", "Broker’s office"
      end
  | Balance_sheet {end_of_year=true;_} -> "reports", "Fiscal close · balance sheet"
  | Balance_sheet _ -> "reports", "Balance sheet"
  | Income_statement _ -> "reports", "Income statement"
  | NewGoodDeliveryPickup _ -> "trains", "Cargo delivery"
  | Speed_record _ -> "trains", "Speed record"
  | Name_rr _ -> "markets", "Naming the railroad"
  | FindCity _ -> "maps", "Finding a city"
  | GenericScreen {report;_} ->
      begin match report with
      | `Fiscal -> "reports", "End of fiscal period"
      | `RateWar -> "markets", "Rate war results"
      | `Council -> "markets", "City council decision"
      | `Career -> "career", "Job offer"
      | `Stocks -> "markets", "Stock price graph"
      | `Awards -> "reports", "Accomplishments"
      | `Efficiency -> "reports", "Efficiency report"
      end
  | FiscalPeriodEndStocks _ -> "markets", "Fiscal close · shareholders"
  | TrainIncome _ -> "reports", "Train income"
  | History _ -> "reports", "Railroad history"
  | EndGame _ | FiredAnimation _ -> "career", "Career results"
  | SaveGame _ -> "maps", "Saving a game"
  | Animation _ -> map ui

let current (s:State.t) =
  match s.mode with
  | Intro _ -> "setup", "Title screen"
  | Menu {mode=Action _;_} -> "setup", "Starting a game"
  | Menu {mode=Region _;_} -> "setup", "Choosing a region"
  | Menu {mode=Difficulty _;_} -> "setup", "Choosing a difficulty"
  | Menu {mode=Reality _;_} -> "setup", "Choosing reality levels"
  | Menu {mode=LoadGame _;_} -> "setup", "Loading a railroad"
  | MapGen _ -> "setup", "Creating the map"
  | Game -> game s.ui s.ui.mode
