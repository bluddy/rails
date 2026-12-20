open Containers
open Tsdl

type mouse_button =
  [ `Left | `Right | `Middle | `X1 | `X2 ]
  [@@deriving enum, show, yojson]

module Buttons = Bitset.Make(struct
  type t = mouse_button [@@deriving yojson]
  let of_enum = mouse_button_of_enum
  let to_enum = mouse_button_to_enum
  let last = `Middle
end)

type key =
  | A | B | C | D | E | F | G | H | I | J | K | L | M | N | O | P
  | Q | R | S | T | U | V | W | X | Y | Z
  | K1 | K2 | K3 | K4 | K5 | K6 | K7 | K8 | K9 | K0
  | Kp1 | Kp2 | Kp3 | Kp4 | Kp5 | Kp6 | Kp7 | Kp8 | Kp9 | Kp0
  | F1 | F2 | F3 | F4 | F5 | F6 | F7 | F8 | F9 | F10 | F11 | F12 | Enter | Space | Backspace
  | Left | Right | Up | Down | Escape
  [@@deriving show, eq]

let char_of_key ?(shift=false) key =
  let c = match key with
  | A -> 'A'
  | B -> 'B'
  | C -> 'C'
  | D -> 'D'
  | E -> 'E'
  | F -> 'F'
  | G -> 'G'
  | H -> 'H'
  | I -> 'I'
  | J -> 'J'
  | K -> 'K'
  | L -> 'L'
  | M -> 'M'
  | N -> 'N'
  | O -> 'O'
  | P -> 'P'
  | Q -> 'Q'
  | R -> 'R'
  | S -> 'S'
  | T -> 'T'
  | U -> 'U'
  | V -> 'V'
  | W -> 'W'
  | X -> 'X'
  | Y -> 'Y'
  | Z -> 'Z'
  | K1 | Kp1 -> '1'
  | K2 | Kp2 -> '2'
  | K3 | Kp3 -> '3'
  | K4 | Kp4 -> '4'
  | K5 | Kp5 -> '5'
  | K6 | Kp6 -> '6'
  | K7 when shift -> '&'
  | K7 | Kp7 -> '7'
  | K8 | Kp8 -> '8'
  | K9 | Kp9 -> '9'
  | K0 | Kp0 -> '0'
  | _ -> failwith "Not a letter"
  in
  if not shift then Char.lowercase_ascii c else c

let is_letter = function
  | A | B | C | D | E | F | G | H | I | J | K | L | M | N | O | P
  | Q | R | S | T | U | V | W | X | Y | Z -> true
  | _ -> false

let is_number = function
  | K1 | K2 | K3 | K4 | K5 | K6 | K7 | K8 | K9 | K0
  | Kp1 | Kp2 | Kp3 | Kp4 | Kp5 | Kp6 | Kp7 | Kp8 | Kp9 | Kp0 -> true
  | _ -> false

let is_alphanumeric k = is_letter k || is_number k

type modifier =
  [`Shift | `Ctrl | `Alt | `Lshift | `Rshift | `Lctrl | `Rctrl | `Lalt | `Ralt | `Caps]
  [@@deriving enum, yojson]

module Modifiers = struct
  include Bitset.Make(struct
    type t = modifier [@@deriving yojson]
    let of_enum = modifier_of_enum
    let to_enum = modifier_to_enum
    let last = `Caps
  end)

  let shift v = mem v `Shift
end

type t =
  | MouseMotion of {x: int; y: int; state: Buttons.t}
  | MouseButton of
      {x: int; y: int; clicks: int; button: mouse_button; down: bool}
  | MouseWheel of {x: int; y: int; mouse_x: int; mouse_y: int}
  | Key of {repeat: int; key: key; modifiers: Modifiers.t; down:bool}
  | Quit
  | EventNotRelevant
  | NoEvent
  | Tick
  [@@deriving show]

let is_tick = function
  | Tick -> true
  | _ -> false

let handle_key event (event_typ:Sdl.Event.enum) =
  let open Sdl.Event in
  let open Sdl.Kmod in
  let repeat = get event keyboard_repeat in
  let keymod = get event keyboard_keymod in
  let mod_set test v set =
    if ((test land keymod) <> 0) then Modifiers.add v set else set
  in
  let modifiers =
    Modifiers.empty
    |> mod_set lshift `Lshift
    |> mod_set rshift `Rshift
    |> mod_set lalt `Lalt
    |> mod_set ralt `Ralt
    |> mod_set lctrl `Lctrl
    |> mod_set rctrl `Rctrl
    |> mod_set ctrl `Ctrl
    |> mod_set alt `Alt
    |> mod_set shift `Shift
  in
  let down = match event_typ with
    | `Key_up -> false
    | `Key_down -> true
    | _ -> failwith "key"
  in
  let exception UnhandledKey in
  let key = Sdl.Scancode.enum (get event keyboard_scancode) in
  try
    let key =
      match key with
      | `A -> A
      | `B -> B
      | `C -> C
      | `D -> D
      | `E -> E
      | `F -> F
      | `G -> G
      | `H -> H
      | `I -> I
      | `J -> J
      | `K -> K
      | `L -> L
      | `M -> M
      | `N -> N
      | `O -> O
      | `P -> P
      | `Q -> Q
      | `R -> R
      | `S -> S
      | `T -> T
      | `U -> U
      | `V -> V
      | `W -> W
      | `X -> X
      | `Y -> Y
      | `Z -> Z
      | `K1 -> K1
      | `K2 -> K2
      | `K3 -> K3
      | `K4 -> K4
      | `K5 -> K5
      | `K6 -> K6
      | `K7 -> K7
      | `K8 -> K8
      | `K9 -> K9
      | `K0 -> K0
      | `Kp_1 -> Kp1
      | `Kp_2 -> Kp2
      | `Kp_3 -> Kp3
      | `Kp_4 -> Kp4
      | `Kp_5 -> Kp5
      | `Kp_6 -> Kp6
      | `Kp_7 -> Kp7
      | `Kp_8 -> Kp8
      | `Kp_9 -> Kp9
      | `Kp_0 -> Kp0
      | `F1 -> F1
      | `F2 -> F2
      | `F3 -> F3
      | `F4 -> F4
      | `F5 -> F5
      | `F6 -> F6
      | `F7 -> F7
      | `F8 -> F8
      | `F9 -> F9
      | `F10 -> F10
      | `F11 -> F11
      | `F12 -> F12
      | `Return | `Kp_enter -> Enter
      | `Space -> Space
      | `Backspace -> Backspace
      | `Left -> Left
      | `Right -> Right
      | `Up -> Up
      | `Down -> Down
      | `Escape -> Escape
      | _ -> raise_notrace UnhandledKey
    in
    Key {repeat; down; modifiers; key}
  with
  | UnhandledKey -> NoEvent

let handle_zoom x ~zoom =
  (float_of_int x) /. zoom |> int_of_float

let mouse_motion event ~zoom_x ~zoom_y =
  let open Sdl.Event in
  let x = get event mouse_motion_x |> handle_zoom ~zoom:zoom_x in
  let y = get event mouse_motion_y |> handle_zoom ~zoom:zoom_y in
  let state = get event mouse_motion_state in
  let state =
    let mod_set test v set =
      if Int32.((test land state) <> 0l) then Buttons.add v set else set
    in
    Buttons.empty
    |> mod_set Sdl.Button.lmask `Left
    |> mod_set Sdl.Button.mmask `Middle
    |> mod_set Sdl.Button.rmask `Right
    |> mod_set Sdl.Button.x1mask `X1
    |> mod_set Sdl.Button.x2mask `X2
  in
  MouseMotion{x; y; state}

let mouse_button event (event_typ:Sdl.Event.enum) ~zoom_x ~zoom_y =
  let open Sdl.Event in
  let x = get event mouse_button_x |> handle_zoom ~zoom:zoom_x in
  let y = get event mouse_button_y |> handle_zoom ~zoom:zoom_y in
  let clicks = get event mouse_button_clicks in
  (* let state = get event mouse_button_state in *)
  let button = get event mouse_button_button in
  let button =
    if button = Sdl.Button.left then `Left else
    if button = Sdl.Button.right then `Right else
    if button = Sdl.Button.middle then `Middle else
    if button = Sdl.Button.x1 then `X1 else
    if button = Sdl.Button.x2 then `X2 else
    failwith "Unexpected button value"
  in
  let down = match event_typ with
  | `Mouse_button_up -> false
  | `Mouse_button_down -> true
  | _ -> failwith "Mouse_button"
  in
  MouseButton {x; y; clicks; button; down}

let mouse_wheel event ~zoom_x ~zoom_y =
  let open Sdl.Event in
  let x = get event mouse_wheel_x in
  let y = get event mouse_wheel_y in
  let dir = get event mouse_wheel_direction in
  let x, y =
    if Stdlib.(dir = mouse_wheel_flipped) then -x, -y else x, y
  in
  let _, (mx, my) = Sdl.get_mouse_state () in
  let mouse_x = handle_zoom mx ~zoom:zoom_x in
  let mouse_y = handle_zoom my ~zoom:zoom_y in
  MouseWheel {x; y; mouse_x; mouse_y}

let of_sdl event ~zoom_x ~zoom_y =
  let t = Sdl.Event.(enum (get event typ)) in
  match t with
  | `Mouse_button_up | `Mouse_button_down ->
      mouse_button event t ~zoom_x ~zoom_y
  | `Mouse_motion ->
      mouse_motion event ~zoom_x ~zoom_y
  | `Mouse_wheel ->
      mouse_wheel event ~zoom_x ~zoom_y
  | `Key_down | `Key_up ->
      handle_key event t
  | `Quit -> Quit
  | _ -> EventNotRelevant

let pressed_esc = function
  | Key {down=true; key=Escape; _} -> true
  | _ -> false

let key_modal_dismiss = function
  | Key {down=true; key=Escape|Enter|Space; _} -> true
  | _ -> false

let is_left_click = function
  | MouseButton {button=`Left; down=true; _} -> true
  | _ -> false

let modal_dismiss event = key_modal_dismiss event || is_left_click event

