open Geometry
open Iterator

(* Constantes*)
let width = 800.
let height = 600.
let gravity = vec 0. (-150.) 
let dt = 1. /. 60.

(* Types*)
(* On rajoute des types de briques pour varier les couleurs/scores *)
type brick_kind = Normal | Hard | Bonus

type brick = {
  pos : vec;
  w : float;
  h : float;
  kind : brick_kind;
  mutable alive : bool;
}

type ball = {
  pos : vec;
  vel : vec;
  radius : float;
}

type paddle = {
  x : float;
  y : float;
  w : float;
  h : float;
  last_x : float;
}

type state = {
  ball : ball;
  paddle : paddle;
  bricks : brick Quadtree.t;
  score : int;
  lives : int; (* un bonus ajouté qui sert comme compteur de vies, pour pouvoir jouer plusieurs fois*)
  game_over : bool;
}

(* Initialisation*)
let init_bricks () =
  Random.self_init (); (* initialise le générateur aléatoire *)
  let rows = 5 in
  let cols = 10 in
  let bw = 60. and bh = 20. in
  let start_x = 50. and start_y = 400. in
  let bricks_list = ref [] in
  for i = 0 to rows - 1 do
    for j = 0 to cols - 1 do
      (* 20% de chance d'avoir une brique "Dure", 10% "Bonus", le reste "Normal" *)
      let rand = Random.int 100 in
      let k = if rand < 20 then Hard else if rand < 30 then Bonus else Normal in
      
      bricks_list := {
        pos = vec (start_x +. float j *. (bw +. 10.)) (start_y +. float i *. (bh +. 10.));
        w = bw; h = bh;
        kind = k; alive = true
      } :: !bricks_list
    done
  done;
  let world_box = box_of_rect 0. 0. width height in
  let f_box (b : brick) = box_of_rect b.pos.x b.pos.y b.w b.h in
  List.fold_left (fun tree b -> Quadtree.insert f_box world_box b tree) Quadtree.Empty !bricks_list

(* Fonction utilitaire pour remettre la balle au centre *)
let reset_ball_and_paddle () = 
  ({ 
     pos = vec 400. 200.;
     vel = vec 150. 450.; 
     radius = 6. 
   },
   { x = 350.; y = 20.; w = 100.; h = 15.; last_x = 350. })

let initial_state = 
  let (b, p) = reset_ball_and_paddle () in
  {
  ball = b;
  paddle = p;
  bricks = init_bricks ();
  score = 0;
  lives = 3; (* On commence avec 3 vies *)
  game_over = false;
}

(* Physique & Collisions *)
let check_collision ball (rx, ry, rw, rh) =
  let r_box = box_of_rect rx ry rw rh in
  let closest = clamp_point_to_box ball.pos r_box in
  let dist_v = sub ball.pos closest in
  let d_sq = norm_sq dist_v in
  if d_sq < (ball.radius *. ball.radius) then
    Some (closest, dist_v)
  else
    None

let update_state current_state (mouse_x_input, mouse_down) =
  if current_state.game_over then current_state else

  (* 1- Raquette *)
  let new_paddle_x = 
    max 0. (min (width -. current_state.paddle.w) mouse_x_input) 
  in
  let paddle_velocity = (new_paddle_x -. current_state.paddle.last_x) /. dt in
  let next_paddle = { current_state.paddle with x = new_paddle_x; last_x = new_paddle_x } in

  (* 2- Balle *)
  let acc = gravity in
  let next_vel = add current_state.ball.vel (mult acc dt) in
  let next_vel = mult next_vel 1.0005 in 
  let next_pos = add current_state.ball.pos (mult next_vel dt) in
  let temp_ball = { current_state.ball with pos = next_pos; vel = next_vel } in

  let final_ball = ref temp_ball in
  let final_score = ref current_state.score in
  (* On garde une référence locale pour les vies et le game over *)
  let final_lives = ref current_state.lives in
  let final_game_over = ref false in

  (* a- Murs *)
  if !final_ball.pos.x < !final_ball.radius then 
    final_ball := { !final_ball with vel = vec (abs_float !final_ball.vel.x) !final_ball.vel.y };
  if !final_ball.pos.x > width -. !final_ball.radius then 
    final_ball := { !final_ball with vel = vec (-. abs_float !final_ball.vel.x) !final_ball.vel.y };
  if !final_ball.pos.y > height -. !final_ball.radius then 
    final_ball := { !final_ball with vel = vec !final_ball.vel.x (-. abs_float !final_ball.vel.y) };

  (* b- Raquette *)
  begin match check_collision !final_ball (next_paddle.x, next_paddle.y, next_paddle.w, next_paddle.h) with
  | Some (_, _) ->
      let impulse = paddle_velocity *. 0.3 in
      let new_vx = !final_ball.vel.x +. impulse in
      let new_vy = abs_float !final_ball.vel.y in 
      final_ball := { !final_ball with vel = vec new_vx new_vy }
  | None -> ()
  end; 

  (* c- Briques *)
  let ball_box = box_of_rect (!final_ball.pos.x -. !final_ball.radius) 
                             (!final_ball.pos.y -. !final_ball.radius) 
                             (2. *. !final_ball.radius) (2. *. !final_ball.radius) in
  
  let f_box_query (b : brick) = box_of_rect b.pos.x b.pos.y b.w b.h in
  let candidates = Quadtree.query f_box_query ball_box current_state.bricks in
  
  let rec process_bricks = function
    | [] -> ()
    | b :: rest ->
      if b.alive then (
        match check_collision !final_ball (b.pos.x, b.pos.y, b.w, b.h) with
        | Some (closest, _) ->
             b.alive <- false; 
             (* scores différents selon la couleur *)
             let points = match b.kind with Normal -> 10 | Hard -> 30 | Bonus -> 50 in
             final_score := !final_score + points;
             
             let dx = !final_ball.pos.x -. closest.x in
             let dy = !final_ball.pos.y -. closest.y in
             if abs_float dx > abs_float dy then
                final_ball := { !final_ball with vel = vec (-. !final_ball.vel.x) !final_ball.vel.y }
             else
                final_ball := { !final_ball with vel = vec !final_ball.vel.x (-. !final_ball.vel.y) }
        | None -> process_bricks rest
      ) else process_bricks rest
  in
  process_bricks candidates;

  (* Gestion des vies *)
  let next_paddle_final = ref next_paddle in
  
  if !final_ball.pos.y < 0. then (
    final_lives := !final_lives - 1;
    if !final_lives > 0 then (
       (* si on a encore des vies, on réinitialise la balle et la raquette *)
       let (b, p) = reset_ball_and_paddle () in
       final_ball := b;
       next_paddle_final := p;
    ) else (
       (* plus de vies -> Game Over *)
       final_game_over := true;
    )
  );

  { ball = !final_ball; paddle = !next_paddle_final; bricks = current_state.bricks; score = !final_score; lives = !final_lives; game_over = !final_game_over }

(* Flux *)
let run inputs =
  Flux.unfold (fun (state, input_flux) ->
    match Flux.uncons input_flux with
    | None -> None
    | Some (input, next_inputs) ->
        let next_state = update_state state input in
        Some (next_state, (next_state, next_inputs))
  ) (initial_state, inputs)