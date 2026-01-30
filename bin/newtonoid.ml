open Libnewtonoid
open Iterator
open Game (* ouvre les types *)

module Init = struct
  let dt = 1. /. 60.
end

module Box = struct
  let supx = 800.
  let supy = 600.
end

let graphic_format = 
  Format.sprintf " %dx%d" (int_of_float Box.supx) (int_of_float Box.supy)

let draw_rect x y w h color =
  Graphics.set_color color;
  Graphics.fill_rect (int_of_float x) (int_of_float y) (int_of_float w) (int_of_float h)

let draw_circle x y r color =
  Graphics.set_color color;
  Graphics.fill_circle (int_of_float x) (int_of_float y) (int_of_float r)

let draw_state (etat : Game.state) =
  Graphics.set_color Graphics.white;
  Graphics.fill_rect 0 0 (int_of_float Box.supx) (int_of_float Box.supy);

  (* Dessin Raquette *)
  draw_rect etat.paddle.x etat.paddle.y etat.paddle.w etat.paddle.h Graphics.black;
  
  (* Dessin Balle *)
  draw_circle etat.ball.pos.x etat.ball.pos.y etat.ball.radius Graphics.yellow;

  (* Dessin Briques avec couleurs *)
  let all_bricks = Quadtree.query 
    (fun (b : Game.brick) -> Geometry.box_of_rect b.pos.x b.pos.y b.w b.h) 
    (Geometry.box_of_rect 0. 0. Box.supx Box.supy) 
    etat.bricks 
  in
  
  List.iter (fun (b : Game.brick) ->
    if b.alive then
      let color = match b.kind with 
        | Game.Normal -> Graphics.green      (* Vert pour normal *)
        | Game.Hard -> Graphics.red          (* Rouge pour dur *)
        | Game.Bonus -> Graphics.cyan        (* Cyan pour bonus *)
      in
      draw_rect b.pos.x b.pos.y b.w b.h color
  ) all_bricks;

  (* Affichage du score et Vies *)
  Graphics.moveto 10 10;
  Graphics.set_color Graphics.black;
  Graphics.draw_string (Format.sprintf "Score: %d   Vies: %d" etat.score etat.lives);

  if etat.game_over then (
    Graphics.moveto 350 300;
    Graphics.set_color Graphics.red;
    (* On augmente artificiellement la taille en dessinant plusieurs fois décalé *)
    Graphics.draw_string "GAME OVER";
    Graphics.moveto 351 300; Graphics.draw_string "GAME OVER";
    Graphics.moveto 350 301; Graphics.draw_string "GAME OVER";
  )

let draw flux_etat =
  let rec loop flux_etat last_score =
    match Flux.uncons flux_etat with
    | None -> last_score
    | Some (etat, flux_etat') ->
        Graphics.auto_synchronize false; 
        Graphics.clear_graph ();
        draw_state etat;
        Graphics.synchronize ();
        Unix.sleepf Init.dt;
        (* On continue de boucler même en Game Over pour voir l'écran de fin *)
        if etat.game_over then loop flux_etat' etat.score
        else loop flux_etat' etat.score
  in
  Graphics.open_graph graphic_format;
  let final_score = loop flux_etat 0 in
  Format.printf "Score final : %d@\n" final_score;
  Graphics.close_graph ()

let () =
  let input_flux = Input.mouse in
  let game_flux = Game.run input_flux in
  draw game_flux