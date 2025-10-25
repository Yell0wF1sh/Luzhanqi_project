open! Core
open Luzhanqi_logic_library
open Luzhanqi_logic

let ok_exn result = Result.ok result |> Option.value_exn


(* --- Sanity checks on creation/initialization ---------------------------- *)

let%test "Game_state.create initializes whose_turn = Black (in_progress)" =
  let t = Game_state.create () |> ok_exn in
  match t.decision with
  | Decision.In_progress { whose_turn = Side.Black } -> true
  | _ -> false
;;

let count_flags (b : cell array array) =
  Array.fold b ~init:0 ~f:(fun acc row ->
    acc
    + Array.count row ~f:(function
        | Some { Piece.rank = Rank.Flag; _ } -> true
        | _ -> false))
;;

let%expect_test "initialize_both_sides: HQ flags placed; pass-through vertices cleared" =
  Random.init 42;
  let t = Game_state.create () |> ok_exn |> Game_state.initialize_both_sides in
  let flags = count_flags t.board in
  let pass_through_are_empty =
    List.for_all Game_state.Testing_var.non_stop_vertices ~f:(fun (x,y) ->
      Poly.(t.board.(y).(x) = None))
  in
  print_s [%sexp
    { flags = (flags : int)
    ; pass_through_are_empty = (pass_through_are_empty : bool)
    }];
  [%expect {| ((flags 2) (pass_through_are_empty true)) |}]
;;

(* --- Helpers to build small deterministic positions ---------------------- *)

let empty_board () =
  Array.init Game_state.Testing_var.height ~f:(fun _ ->
    Array.create ~len:Game_state.Testing_var.width None)
;;

let set (b : cell array array) (x,y) v = b.(y).(x) <- v
let get (b : cell array array) (x,y) = b.(y).(x)

let p side rank = Some { Piece.side = side; rank; revealed = false }

let fresh_state_with_board (b : cell array array) : Game_state.t =
  { board = b; decision = Decision.In_progress { whose_turn = Side.Black } }
;;

let make ~src ~dst =
  Move.make
    ~src:(Cell_position.make ~row:(snd src) ~column:(fst src))
    ~dst:(Cell_position.make ~row:(snd dst) ~column:(fst dst))
;;

let run_move t ~src ~dst =
  Game_state.make_move t (make ~src ~dst)
;;

let show_move_result = function
  | Ok (_t', mr) -> Sexp.to_string (Move_result.sexp_of_t mr)
  | Error e -> Sexp.to_string (Game_state.Move_error.sexp_of_t e)
;;

(* --- Rule tests ---------------------------------------------------------- *)

let%expect_test "Adjacent move must stay on rail" =
  (* Place a movable piece at (1,6) which is NOT on a rail; try to move to (1,7) (rail). *)
  let b = empty_board () in
  set b (1,6) (p Side.Black Rank.Maj);
  let t = fresh_state_with_board b in
  let res = run_move t ~src:(1,6) ~dst:(1,7) in
  print_endline (show_move_result res);
  [%expect {| Adjacent_move_must_stay_on_rail |}]
;;

let%expect_test "Cannot stop on a non-stop vertex" =
  (* Non-stop vertices are (0,6), (2,6), (4,6). Try to move onto (2,6). *)
  let b = empty_board () in
  set b (2,5) (p Side.Black Rank.Maj);
  (* (2,5) is on a rail; moving down to (2,6) would land on a non-stop vertex *)
  let t = fresh_state_with_board b in
  let res = run_move t ~src:(2,5) ~dst:(2,6) in
  print_endline (show_move_result res);
  [%expect {| Destination_is_nonstop |}]
;;

let%expect_test "Immobile pieces cannot move" =
  let b = empty_board () in
  set b (0,5) (p Side.Black Rank.Bomb);
  let t = fresh_state_with_board b in
  let res = run_move t ~src:(0,5) ~dst:(0,7) in
  print_endline (show_move_result res);
  [%expect {| Piece_is_immobile |}]
;;

let%expect_test "Cannot move a piece out of HQ" =
  let b = empty_board () in
  (* (1,0) is a Black HQ *)
  set b (1,0) (p Side.Black Rank.Maj);
  let t = fresh_state_with_board b in
  let res = run_move t ~src:(1,0) ~dst:(1,1) in
  print_endline (show_move_result res);
  [%expect {| Source_is_headquarters |}]
;;

let%expect_test "Cannot move into a campsite" =
  let b = empty_board () in
  set b (1,0) (p Side.Black Rank.Gen);
  (* (1,1) is a campsite *)
  let t = fresh_state_with_board b in
  let res = run_move t ~src:(1,0) ~dst:(1,1) in
  print_endline (show_move_result res);
  [%expect {| Destination_is_campsite |}]
;;

let%expect_test "Engineer can L-turn through a rail intersection; non-engineer cannot" =
  (* Layout uses rail intersections at (0,7) and (2,5)/(2,7). *)
  let b1 = empty_board () in
  (* Engineer at (0,5) trying to go to (2,7) via an intersection. *)
  set b1 (0,5) (p Side.Black Rank.Eng);
  let t1 = fresh_state_with_board b1 in
  let r1 = run_move t1 ~src:(0,5) ~dst:(2,7) in
  print_endline (show_move_result r1);
  (* Now same with a Major (not engineer) *)
  let b2 = empty_board () in
  set b2 (0,5) (p Side.Black Rank.Maj);
  let t2 = fresh_state_with_board b2 in
  let r2 = run_move t2 ~src:(0,5) ~dst:(2,7) in
  print_endline (show_move_result r2);
  [%expect {|
    (Captured Win)|Path_invalid
  |}]
;;

let%expect_test "Passing through an occupied non-stop vertex is illegal" =
  (* Non-stop (0,6). Move along x=0 from (0,5) to (0,7); block at (0,6). *)
  let b = empty_board () in
  set b (0,5) (p Side.Black Rank.Maj);
  set b (0,6) (p Side.Red Rank.Lt);  (* occupant on non-stop *)
  let t = fresh_state_with_board b in
  let r = run_move t ~src:(0,5) ~dst:(0,7) in
  print_endline (show_move_result r);
  [%expect {| Passes_through_occupied_nonstop |}]
;;

let%expect_test "Capture flag ends the game" =
  let b = empty_board () in
  set b (0,5) (p Side.Black Rank.Col);
  set b (0,7) (p Side.Red Rank.Flag);
  let t = fresh_state_with_board b in
  let r = run_move t ~src:(0,5) ~dst:(0,7) in
  (match r with
   | Ok (t', mr) ->
     print_s [%sexp
       { outcome = (mr : Move_result.t)
       ; decision = (t'.decision : Decision.t) }];
   | Error e ->
     print_s [%sexp { error = (e : Game_state.Move_error.t) }]);
  [%expect {|
    ((outcome (Captured CaptureFlag)) (decision (Winner Black)))
  |}]
;;
