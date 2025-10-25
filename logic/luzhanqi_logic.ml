open! Core

(* -------------------------
   Basic domain definitions
   ------------------------- *)

module Side = struct
  type t = Black | Red
  [@@deriving sexp, compare, equal]

  let opposite = function
    | Black -> Red
    | Red -> Black
  ;;
end

module Rank = struct
  type t =
    | Flag | Mine | Bomb | Mar | Gen | MajG | Brig | Col | Maj | Capt | Lt | Eng
  [@@deriving sexp, compare, equal]

  let is_immobile = function
    | Flag | Mine | Bomb -> true
    | _ -> false
  ;;

  (* Higher number = stronger *)
  let priority = function
    | Mar -> 9 | Gen -> 8 | MajG -> 7 | Brig -> 6
    | Col -> 5 | Maj -> 4 | Capt -> 3 | Lt -> 2 | Eng -> 1
    | Flag | Mine | Bomb -> -1
  ;;

  let to_string = function
    | Flag -> "Flag" | Mine -> "Mine" | Bomb -> "Bomb"
    | Mar -> "Mar"  | Gen  -> "Gen"  | MajG -> "MajG"
    | Brig -> "Brig"| Col  -> "Col"  | Maj  -> "Maj"
    | Capt -> "Capt"| Lt   -> "Lt"   | Eng  -> "Eng"
  ;;
end

module Piece = struct
  type t =
    { side : Side.t
    ; rank : Rank.t
    ; mutable revealed : bool
    }
  [@@deriving sexp, compare, equal]
end

type cell = Piece.t option [@@deriving sexp, compare, equal]

module Cell_position = struct
  module T = struct
    type t = { row : int; column : int }
    [@@deriving sexp, compare]
  end
  include T
  include Comparable.Make (T)

  let make ~row ~column = { row; column }
end

module Move = struct
  type t = { src : Cell_position.t; dst : Cell_position.t }
  [@@deriving sexp, compare, equal]

  let make ~src ~dst = { src; dst }
end

module Decision = struct
  type t =
    | In_progress of { whose_turn : Side.t }
    | Winner of Side.t
  [@@deriving sexp, compare, equal]

  let is_game_over = function
    | Winner _ -> true
    | In_progress _ -> false
  ;;
end

module Combat = struct
  type t = Win | Loss | Draw | CaptureFlag
  [@@deriving sexp, compare, equal]
end

module Move_result = struct
  type t =
    | Moved
    | Captured of Combat.t
  [@@deriving sexp, compare, equal]
end


module Game_state = struct
  let width  = 5
  let height = 13

  let in_bounds_xy (x, y) =
    0 <= x && x < width && 0 <= y && y < height
  ;;

  let neighbors_orthogonal_one_step (x1, y1) (x2, y2) =
    Int.abs (x1 - x2) + Int.abs (y1 - y2) = 1
  ;;

  let straight_line (x1, y1) (x2, y2) = x1 = x2 || y1 = y2

  let cells_between (x1, y1) (x2, y2) : (int * int) list =
    if x1 = x2 then
      let y0, y1' = if y1 < y2 then y1 + 1, y2 - 1 else y2 + 1, y1 - 1 in
      if y0 > y1' then [] else List.init (y1' - y0 + 1) ~f:(fun i -> (x1, y0 + i))
    else if y1 = y2 then
      let x0, x1' = if x1 < x2 then x1 + 1, x2 - 1 else x2 + 1, x1 - 1 in
      if x0 > x1' then [] else List.init (x1' - x0 + 1) ~f:(fun i -> (x0 + i, y1))
    else
      []
  ;;

  let on_rail_vertical (x, y) =
    let spans = [ (0, 1, 11); (4, 1, 11); (2, 5, 7) ] in
    List.exists spans ~f:(fun (xx, ymin, ymax) -> x = xx && ymin <= y && y <= ymax)
  ;;

  let on_rail_horizontal (x, y) =
    let spans = [ (11, 0, 4); (7, 0, 4); (5, 0, 4) ] in
    List.exists spans ~f:(fun (yy, xmin, xmax) -> y = yy && xmin <= x && x <= xmax)
  ;;

  let on_rail (x, y) =
    in_bounds_xy (x, y) && (on_rail_vertical (x, y) || on_rail_horizontal (x, y))
  ;;

  let rail_intersection (x, y) =
    on_rail_vertical (x, y) && on_rail_horizontal (x, y)
  ;;

  let non_stop_vertices = [ (0, 6); (2, 6); (4, 6) ]

  let is_nonstop v = List.exists non_stop_vertices ~f:(fun u -> Poly.(u = v))

  let campsites =
    [ (1, 1); (3, 1); (2, 2); (1, 3); (3, 3)
    ; (1, 11); (2, 10); (3, 11); (1, 9); (3, 9)
    ]
  ;;

  let is_campsite v = List.exists campsites ~f:(fun u -> Poly.(u = v))

  let hq_black = [ (1, 0); (3, 0) ]
  let hq_red   = [ (1, 12); (3, 12) ]

  let is_headquarters v =
    List.exists (hq_black @ hq_red) ~f:(fun u -> Poly.(u = v))
  ;;

  let is_middle_row (_, y) = y = 6

  (* Public state *)
  type t =
    { board : cell array array
    ; decision : Decision.t
    }
  [@@deriving sexp, compare, equal]

  module Create_error = struct
    type t = Geometry_fixed_to_5x13
    [@@deriving sexp, compare]
  end

  let empty_board () = Array.init height ~f:(fun _ -> Array.create ~len:width None)

  let pool (side : Side.t) : Piece.t list =
    let mk r n = List.init n ~f:(fun _ -> { Piece.side = side; rank = r; revealed = false }) in
    List.concat
      [ mk Mar 1; mk Gen 1; mk MajG 2; mk Brig 2; mk Col 2; mk Maj 2
      ; mk Capt 3; mk Lt 3; mk Eng 3
      ; mk Bomb 2; mk Mine 3; mk Flag 1
      ]
  ;;

  let shuffle list =
    let a = Array.of_list list in
    for i = Array.length a - 1 downto 1 do
      let j = Random.int (i + 1) in
      let t = a.(i) in
      a.(i) <- a.(j); a.(j) <- t
    done;
    Array.to_list a
  ;;

  let set_xy b (x, y) v = b.(y).(x) <- v
  let get_xy b (x, y) = b.(y).(x)

  let eat b (x1, y1) (x2, y2) =
    let src = get_xy b (x1, y1) in
    set_xy b (x2, y2) src;
    set_xy b (x1, y1) None
  ;;

  (* Rail movement helpers *)
  let rail_path_clear_straight
      (b : Piece.t option array array)
      (src : int * int)
      (dst : int * int)
    =
    if not (on_rail src && on_rail dst && straight_line src dst) then false
    else
      cells_between src dst
      |> List.for_all ~f:(fun c ->
          on_rail c && (is_nonstop c || Poly.(get_xy b c = None)))
  ;;

  let l_turn_candidates (src : int * int) (dst : int * int) =
    let (x1, y1) = src and (x2, y2) = dst in
    if x1 = x2 || y1 = y2 then [] else [ (x1, y2); (x2, y1) ]
  ;;

  let occupied_nonstop_on_segment
      (b : Piece.t option array array)
      (src : int * int)
      (dst : int * int)
    =
    cells_between src dst
    |> List.exists ~f:(fun v -> is_nonstop v && not (Poly.(get_xy b v = None)))
  ;;

  let passes_through_occupied_nonstop_rail
      (b : Piece.t option array array)
      (a : Piece.t)
      (src : int * int)
      (dst : int * int)
    =
    if straight_line src dst && on_rail src && on_rail dst
    then occupied_nonstop_on_segment b src dst
    else if Rank.equal a.rank Eng then
      let is_empty v = in_bounds_xy v && Poly.(get_xy b v = None) in
      l_turn_candidates src dst
      |> List.exists ~f:(fun c ->
          rail_intersection c
          && rail_path_clear_straight b src c
          && rail_path_clear_straight b c dst
          && is_empty c
          && ( occupied_nonstop_on_segment b src c
              || occupied_nonstop_on_segment b c dst ))
    else
      false
  ;;

  let perform_displacement (b : cell array array) (x1, y1) (x2, y2) =
    if not (in_bounds_xy (x1, y1) && in_bounds_xy (x2, y2)) then invalid_arg "out of bounds";
    if is_nonstop (x2, y2) then invalid_arg "cannot stop on pass-through";
    let tmp = get_xy b (x1, y1) in
    set_xy b (x1, y1) None;
    set_xy b (x2, y2) tmp
  ;;

  let can_move_with_structured_rail
      (b : cell array array)
      ((x1, y1) as src)
      (dst : int * int)
    =
    if not (in_bounds_xy src && in_bounds_xy dst) then false
    else if is_nonstop src || is_nonstop dst then false
    else
      match get_xy b (x1, y1) with
      | None -> false
      | Some p when Rank.is_immobile p.rank -> false
      | Some p ->
        let helper (b : cell array array) src dst =
          let is_empty v = in_bounds_xy v && Poly.(get_xy b v = None) in
          l_turn_candidates src dst
          |> List.exists ~f:(fun c ->
               rail_intersection c
               && rail_path_clear_straight b src c
               && rail_path_clear_straight b c dst
               && is_empty c)
        in
        if neighbors_orthogonal_one_step src dst then true
        else if rail_path_clear_straight b src dst then true
        else if Rank.equal p.rank Eng && helper b src dst then true
        else false
  ;;

  module Move_error = struct
    type t =
      | Game_is_over
      | Out_of_bounds
      | No_piece_at_source
      | Not_your_turn
      | Piece_is_immobile
      | Source_is_headquarters
      | Destination_is_nonstop
      | Adjacent_move_must_stay_on_rail
      | Path_invalid
      | Passes_through_occupied_nonstop
      | Destination_occupied_by_ally
      | Cannot_attack_occupied_campsite
    [@@deriving sexp, compare, equal]
  end

  (* Create & initialize *)
  let create () : (t, Create_error.t list) Result.t =
    Ok { board = empty_board (); decision = In_progress { whose_turn = Side.Black } }
  ;;

  let initialize_board_for_side b (side : Side.t) ~(top : bool) =
    let my_hqs = match side with Black -> hq_black | Red -> hq_red in
    let (fx, fy) = List.random_element_exn my_hqs in
    let pieces = Array.of_list (shuffle (pool side)) in

    let flag_idx =
      let rec find i =
        if i >= Array.length pieces then failwith "flag not found"
        else if Rank.equal pieces.(i).rank Flag then i else find (i + 1)
      in
      find 0
    in
    let flag_piece = pieces.(flag_idx) in
    set_xy b (fx, fy) (Some flag_piece);

    let ys = if top then List.init height ~f:Fn.id else List.init height ~f:(fun i -> height - 1 - i) in
    let coords =
      ys
      |> List.concat_map ~f:(fun y -> List.init width ~f:(fun x -> (x, y)))
      |> List.filter ~f:(fun (x, y) -> not (is_campsite (x, y)) && not (is_middle_row (x, y)) && not (x = fx && y = fy))
    in
    let k = ref 0 in
    List.iter coords ~f:(fun (x, y) ->
      if !k = flag_idx then Int.incr k;
      if !k < Array.length pieces && Poly.(get_xy b (x, y) = None) then (
        set_xy b (x, y) (Some pieces.(!k));
        Int.incr k
      ))
  ;;

  let initialize_both_sides t =
    initialize_board_for_side t.board Black ~top:true;
    initialize_board_for_side t.board Red   ~top:false;
    (* Ensure pass-through vertices are empty. *)
    List.iter non_stop_vertices ~f:(fun v -> if in_bounds_xy v then set_xy t.board v None);
    { t with decision = In_progress { whose_turn = Black } }
  ;;

  let whose_turn = function
    | { decision = In_progress { whose_turn }; _ } -> Some whose_turn
    | _ -> None
  ;;

  let get t (pos : Cell_position.t) : cell option =
    if 0 <= pos.row && pos.row < height && 0 <= pos.column && pos.column < width
    then Some t.board.(pos.row).(pos.column)
    else None
  ;;

  let make_move
      (t : t)
      ({ Move.src = { row = y1; column = x1 }
       ; dst = { row = y2; column = x2 }
       } as _mv)
    : ((t * Move_result.t), Move_error.t) Result.t
    =
    match t.decision with
    | Winner _ -> Error Move_error.Game_is_over
    | In_progress { whose_turn } ->
      let src = (x1, y1) and dst = (x2, y2) in
      if not (in_bounds_xy src && in_bounds_xy dst) then Error Move_error.Out_of_bounds else
      match get_xy t.board src with
      | None -> Error Move_error.No_piece_at_source
      | Some a when not (Side.equal a.side whose_turn) -> 
        printf "\n[NOT_YOUR_TURN]\n";
        printf "  whose_turn : %s\n" (Sexp.to_string_hum [%sexp (whose_turn : Side.t)]);
        printf "  src        : (%d,%d)\n" x1 y1;
        printf "  piece.side : %s\n" (Sexp.to_string_hum [%sexp (a.side : Side.t)]);
        printf "  piece.rank : %s\n" (Sexp.to_string_hum [%sexp (a.rank : Rank.t)]);
        printf "  revealed   : %b\n%!" a.revealed;
        Error Move_error.Not_your_turn
      | Some a when Rank.is_immobile a.rank -> Error Move_error.Piece_is_immobile
      | Some _ when is_headquarters src -> Error Move_error.Source_is_headquarters
      | Some a ->
        let dst_piece = get_xy t.board dst in
        printf "\n[LOG] whose_turn: %s\n"
          (Sexp.to_string_hum [%sexp (whose_turn : Side.t)]);
        printf "[LOG] Attacker (src=%d,%d): %s\n"
          x1 y1 (Sexp.to_string_hum [%sexp (a : Piece.t)]);
        printf "[LOG] Defender (dst=%d,%d): %s\n"
          x2 y2 (Sexp.to_string_hum [%sexp (dst_piece : cell)]);
        printf "----------------------------------------\n%!";
        if is_nonstop dst then Error Move_error.Destination_is_nonstop
        else
          let rails_ok_for_one_step =
            if neighbors_orthogonal_one_step src dst then on_rail src && on_rail dst else true
          in
          if not rails_ok_for_one_step then Error Move_error.Adjacent_move_must_stay_on_rail
          else if not (can_move_with_structured_rail t.board src dst) then Error Move_error.Path_invalid
          else if passes_through_occupied_nonstop_rail t.board a src dst
          then Error Move_error.Passes_through_occupied_nonstop
          else
            match get_xy t.board dst with
            | None ->
              perform_displacement t.board src dst;
              (match get_xy t.board dst with
               | Some p -> p.revealed <- true
               | None -> ());
              let next =
                { t with decision = In_progress { whose_turn = Side.opposite whose_turn } }
              in
              Ok (next, Move_result.Moved)
            | Some d when Side.equal d.side a.side ->
              Error Move_error.Destination_occupied_by_ally
            | Some _ when is_campsite dst ->
              Error Move_error.Cannot_attack_occupied_campsite
            | Some d ->
              if is_nonstop dst then Error Move_error.Destination_is_nonstop
              else (
                a.revealed <- true; d.revealed <- true;
                match a.rank, d.rank with
                | _, Flag ->
                  eat t.board src dst;
                  let next = { t with decision = Winner whose_turn } in
                  Ok (next, Move_result.Captured Combat.CaptureFlag)
                | Bomb, _ | _, Bomb ->
                  set_xy t.board src None;
                  set_xy t.board dst None;
                  let next =
                    { t with decision = In_progress { whose_turn = Side.opposite whose_turn } }
                  in
                  Ok (next, Move_result.Captured Combat.Draw)
                | Eng, Mine ->
                  eat t.board src dst;
                  let next =
                    { t with decision = In_progress { whose_turn = Side.opposite whose_turn } }
                  in
                  Ok (next, Move_result.Captured Combat.Win)
                | _, Mine ->
                  set_xy t.board src None;
                  let next =
                    { t with decision = In_progress { whose_turn = Side.opposite whose_turn } }
                  in
                  Ok (next, Move_result.Captured Combat.Loss)
                | _ ->
                  let sa = Rank.priority a.rank and sd = Rank.priority d.rank in
                  if sa > sd then (
                    eat t.board src dst;
                    let next =
                      { t with decision = In_progress { whose_turn = Side.opposite whose_turn } }
                    in
                    Ok (next, Move_result.Captured Combat.Win)
                  ) else if sa = sd then (
                    set_xy t.board src None;
                    set_xy t.board dst None;
                    let next =
                      { t with decision = In_progress { whose_turn = Side.opposite whose_turn } }
                    in
                    Ok (next, Move_result.Captured Combat.Draw)
                  ) else (
                    set_xy t.board src None;
                    let next =
                      { t with decision = In_progress { whose_turn = Side.opposite whose_turn } }
                    in
                    Ok (next, Move_result.Captured Combat.Loss)
                  )
              )
  ;;

  module Testing_var = struct
    let width = width
    let height = height
    let on_rail = on_rail
    let rail_intersection = rail_intersection
    let non_stop_vertices = non_stop_vertices
    let is_campsite = is_campsite
    let is_headquarters = is_headquarters
    let cells_between = cells_between
  end
end
