type vec = { x : float; y : float }
type box = { min : vec; max : vec }

let vec x y = { x; y }
let zero = { x = 0.; y = 0. }

let add v1 v2 = { x = v1.x +. v2.x; y = v1.y +. v2.y }
let sub v1 v2 = { x = v1.x -. v2.x; y = v1.y -. v2.y }
let mult v s = { x = v.x *. s; y = v.y *. s }
let dot v1 v2 = v1.x *. v2.x +. v1.y *. v2.y
let norm_sq v = dot v v
let norm v = sqrt (norm_sq v)

(* Création d'une boite à partir de x, y, largeur, hauteur *)
let box_of_rect x y w h = 
  { min = { x; y }; max = { x = x +. w; y = y +. h } }

(* Vérifie si deux boites s'intersectent *)
let box_intersect b1 b2 =
  not (b1.max.x < b2.min.x || b1.min.x > b2.max.x ||
       b1.max.y < b2.min.y || b1.min.y > b2.max.y)

(* Point le plus proche dans une boite pour un point P *)
let clamp_point_to_box p box =
  let clamp val_ min_ max_ = max min_ (min val_ max_) in
  { x = clamp p.x box.min.x box.max.x;
    y = clamp p.y box.min.y box.max.y }