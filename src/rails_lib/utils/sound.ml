open! Containers

include Engine.Sound

module Sound = struct

  type t =
    | Track_remove
    | Station_build
    | Track_build
    | Delivery_bell_very_low
    | Delivery_bell_low
    | Delivery_bell_mid
    | Delivery_bell_high
    | Train_horn
    | Train_horn_double
    | Train_horn_short
    | Train_horn_long
    | Train_horn_very_long
    | Train_woosh
    [@@deriving of_string, to_string, ord]

  let to_string sound = to_string sound |> String.lowercase_ascii

  let of_string str = Utils.upper_first str |> of_string

  let random_delivery_bell r =
    Random.choose_return [Delivery_bell_high; Delivery_bell_low; Delivery_bell_mid; Delivery_bell_very_low] r

  let fx_of_sound = function
    | Delivery_bell_very_low -> 5
    | Delivery_bell_low -> 6
    | Delivery_bell_mid -> 7
    | Delivery_bell_high -> 12
    | Track_build -> 10
    | Track_remove -> 11
    | Station_build -> 14
    | Train_woosh -> 13
    | Train_horn -> 15
    | Train_horn_short -> 22
    | Train_horn_long -> 21
    | Train_horn_very_long -> 15
    | Train_horn_double -> 15

  module Map = Map.Make(struct type nonrec t = t let compare = compare end)

end

module Music = struct
  type t =
    | Anim_bridge_metal
    | Anim_bridge_wood
    | Anim_train_sink
    | Broker
    | End_period_short_1
    | End_period_short_2
    | End_period_short_3
    | End_period_short_4
    | End_period_song_main
    | Main_theme
    [@@deriving of_string, to_string, ord]

  let to_string sound = to_string sound |> String.lowercase_ascii

  let of_string str = Utils.upper_first str |> of_string

  let fx_of_music = function
    | Main_theme -> Some 2
    | End_period_song_main -> Some 8
    | Broker -> Some 16
    | End_period_short_1 | End_period_short_2 | End_period_short_3 | End_period_short_4 -> Some 19
    | Anim_bridge_metal | Anim_bridge_wood | Anim_train_sink -> None

  module Map = Map.Make(struct type nonrec t = t let compare = compare end)
end

let play_sound ?loop ?time sound v =
  if is_synth v then play_fx (Sound.fx_of_sound sound) v
  else play_sound ?loop ?time (Sound.to_string sound) v

let queue_sound ?loop ?time sound v =
  if is_synth v then play_fx (Sound.fx_of_sound sound) v
  else queue_sound ?loop ?time (Sound.to_string sound) v

let play_music music v =
  if is_synth v then Option.iter (fun fx -> play_fx fx v) (Music.fx_of_music music)
  else play_music (Music.to_string music) v

let num_end_year_music = 4

let play_end_year_music num_fiscal_periods v =
  let open Music in
  let i = num_fiscal_periods mod num_end_year_music in
  let music =
    [ End_period_short_1; End_period_short_2; End_period_short_3; End_period_short_4]
  in
  if i >= 0 && i < num_end_year_music then (
    let music = List.nth music i in
    play_music music v
  )

let pani_create ?dump ?debug ?input ?sound sound_engine filename =
  pani_create ?dump ?debug ?input ?sound:(Option.map Music.to_string sound) sound_engine filename

