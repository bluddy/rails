open! Containers

(* The two saved counters span fiscal periods, each two years long.
   Remember calendar boundaries only in the UI. Train numbers can be
   reassigned, but a train keeps its own movement history. *)
type entry = {
  history: Train.History.t;
  opening: Money.t option;
  last: Money.t option;
}

let entries = ref []

let lookup train =
  List.find_opt (fun e -> Stdlib.(e.history == train.Train.history)) !entries

let amounts train =
  let total = Train.get_total_revenue train in
  match lookup train with
  | Some e -> e.last, Option.map (Money.sub total) e.opening
  | None -> None, Some total

let resume (b:Backend.t) =
  entries := Trainmap.foldi (fun _ acc train ->
    let current = Train.get_revenue (Backend.get_period b) train in
    let opening =
      if b.params.time < Constants.year_ticks || Money.(current = zero) then
        Some (Money.sub (Train.get_total_revenue train) current)
      else None
    in
    {history=train.history; opening; last=None} :: acc)
    ~init:[] (Backend.get_trains Constants.player b)

let close_year (b:Backend.t) =
  entries := Trainmap.foldi (fun _ acc train ->
    let _, last = amounts train in
    {history=train.history; opening=Some (Train.get_total_revenue train); last} :: acc)
    ~init:[] (Backend.get_trains Constants.player b)
