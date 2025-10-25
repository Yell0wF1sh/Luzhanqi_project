open! Core
open Bonsai_web
open Bonsai.Let_syntax
open Luzhanqi_logic_library
open Luzhanqi_logic

module V = Vdom
module A = V.Attr
module C = Css_gen
module GS = Game_state

(* --- Helpers for display --- *)
let side_tag = function
  | Side.Black -> "B"
  | Side.Red -> "R"

let piece_text (p : Piece.t) =
  if p.revealed then Rank.to_string p.rank else side_tag p.side

let width  = GS.Testing_var.width
let height = GS.Testing_var.height

(* Initialize a fresh randomized game *)
let init_game () =
  match GS.create () with
  | Ok t -> GS.initialize_both_sides t
  | Error _ -> failwith "Game_state.create failed"

type model =
  { game : GS.t
  ; selected : (int * int) option  (* (x,y) *)
  ; status : string
  }
[@@deriving sexp, equal]

let init_model =
  let g = init_game () in
  { game = g; selected = None; status = "Ready." }

let status_of_move_result = function
  | Move_result.Moved -> "Moved."
  | Move_result.Captured Combat.Win -> "Captured (win)."
  | Move_result.Captured Combat.Loss -> "Attacked and lost."
  | Move_result.Captured Combat.Draw -> "Both removed (draw)."
  | Move_result.Captured Combat.CaptureFlag -> "Flag captured! Game over."

let status_of_error (e : GS.Move_error.t) =
  (* Human-friendly labels; concise for now *)
  match e with
  | Game_is_over -> "Game is over."
  | Out_of_bounds -> "Out of bounds."
  | No_piece_at_source -> "No piece at source."
  | Not_your_turn -> "Not your turn."
  | Piece_is_immobile -> "That piece cannot move."
  | Source_is_headquarters -> "Cannot move from HQ."
  | Destination_is_nonstop -> "Cannot stop on pass-through vertex."
  | Adjacent_move_must_stay_on_rail -> "Adjacent move must stay on rail."
  | Path_invalid -> "Invalid path."
  | Passes_through_occupied_nonstop -> "Path crosses an occupied pass-through."
  | Destination_occupied_by_ally -> "Destination occupied by ally."
  | Cannot_attack_occupied_campsite -> "Cannot attack a piece in a campsite."

(*
  Style helpers for cell colors:
  - Black side: black background, white text
  - Red side: red background, black text
  Empty cell: default background/text
  Selection highlighting uses an outline so it doesn't fight with background color.
*)
let attrs_for_piece (p_opt : Piece.t option) : V.Attr.t list =
  match p_opt with
  | None -> []
  | Some p ->
    (match p.side with
     | Side.Black ->
       [ A.style (C.create ~field:"background-color" ~value:"black")
       ; A.style (C.create ~field:"color" ~value:"white")
       ]
     | Side.Red ->
       [ A.style (C.create ~field:"background-color" ~value:"red")
       ; A.style (C.create ~field:"color" ~value:"black")
       ])

let board_component : V.Node.t Bonsai.Computation.t =
  let%sub model, set_model =
    Bonsai.state
      (module struct
        type t = model [@@deriving sexp, equal]
      end)
      ~default_model:init_model
  in
  let%arr model = model
  and set_model = set_model
  in
  let on_start _ev =
    let g = init_game () in
    set_model { game = g; selected = None; status = "New game started." }
  in

  let whose =
    match GS.whose_turn model.game with
    | None -> "—"
    | Some s -> (match s with Side.Black -> "Black" | Red -> "Red")
  in

  let cell_view ~x ~y =
    let cell = model.game.board.(y).(x) in
    let selection_outline =
      match model.selected with
      | Some (xs, ys) when xs = x && ys = y ->
        [ A.style (C.create ~field:"outline" ~value:"2px solid gold")
        ; A.style (C.create ~field:"outline-offset" ~value:"-2px")
        ]
      | _ -> []
    in
    let content =
      match cell with
      | None -> ""
      | Some p -> piece_text p
    in
    let on_click _ev =
      match model.selected with
      | None ->
        (* First click: select a source *)
        set_model { model with selected = Some (x, y); status = "Select destination." }
      | Some (sx, sy) ->
        (* Second click: attempt move from (sx,sy) to (x,y) *)
        let src = Cell_position.{ row = sy; column = sx } in
        let dst = Cell_position.{ row = y; column = x } in
        let mv = Move.make ~src ~dst in
        begin
          match GS.make_move model.game mv with
          | Ok (next, result) ->
            set_model
              { game = next
              ; selected = None
              ; status = status_of_move_result result
              }
          | Error e ->
            (* If user clicked another friendly piece, switch selection; else clear selection *)
            let new_selected =
              match model.game.board.(y).(x), GS.whose_turn model.game with
              | Some p, Some turn when Side.equal p.side turn -> Some (x, y)
              | _ -> None
            in
            set_model { model with selected = new_selected; status = status_of_error e }
        end
    in
    V.Node.td
      ~attrs:
        ( [ A.style (C.create ~field:"border" ~value:"1px solid #333")
          ; A.style (C.create ~field:"width" ~value:"40px")
          ; A.style (C.create ~field:"height" ~value:"40px")
          ; A.style (C.create ~field:"text-align" ~value:"center")
          ; A.style (C.create ~field:"font" ~value:"14px/40px system-ui, sans-serif")
          ; A.style (C.create ~field:"user-select" ~value:"none")
          ; A.on_click on_click
          ]
          @ selection_outline
          @ attrs_for_piece cell )
      [ V.Node.text content ]
  in

  let header =
    V.Node.div
      ~attrs:[ A.style (C.margin_bottom (`Px 8)) ]
      [ V.Node.button
          ~attrs:
            [ A.on_click on_start
            ; A.style (C.margin_right (`Px 8))
            ]
          [ V.Node.text "Start / Reset" ]
      ; V.Node.span
          [ V.Node.text ("Turn: " ^ whose) ]
      ]
  in

  let rows =
    List.init height ~f:(fun y ->
      let cells = List.init width ~f:(fun x -> cell_view ~x ~y) in
      V.Node.tr cells)
  in
  let table =
    V.Node.table
      ~attrs:
        [ A.style (C.create ~field:"border-collapse" ~value:"collapse")
        ; A.style (C.create ~field:"border" ~value:"2px solid #333")
        ; A.style (C.margin_bottom (`Px 8))
        ]
      rows
  in

  let status_bar =
    V.Node.div
      ~attrs:
        [ A.style (C.create ~field:"font" ~value:"13px system-ui, sans-serif")
        ; A.style (C.create ~field:"color" ~value:"#444")
        ]
      [ V.Node.text ("Status: " ^ model.status) ]
  in

  V.Node.div
    ~attrs:[ A.id "luzhanqi-root" ]
    [ header; table; status_bar ]

let () =
  Start.start
    ~bind_to_element_with_id:"app"
    board_component
