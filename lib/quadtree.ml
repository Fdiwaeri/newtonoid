open Geometry

type 'a t =
  | Empty
  | Leaf of box * 'a list
  | Node of box * 'a t * 'a t * 'a t * 'a t (* box, ne, nw, se, sw *)

(* Capacité max avant de diviser un noeud *)
let capacity = 4 

let make_node box ne nw se sw = Node (box, ne, nw, se, sw)

(* Divise une boite en 4 sous-boites *)
let split_box box =
  let center_x = (box.min.x +. box.max.x) /. 2. in
  let center_y = (box.min.y +. box.max.y) /. 2. in
  let mk_box x0 y0 x1 y1 = { min = {x=x0; y=y0}; max = {x=x1; y=y1} } in
  (mk_box center_x center_y box.max.x box.max.y,       (* NE *)
   mk_box box.min.x center_y center_x box.max.y,       (* NW *)
   mk_box center_x box.min.y box.max.x center_y,       (* SE *)
   mk_box box.min.x box.min.y center_x center_y)       (* SW *)

let rec insert f_box box obj tree =
  let obj_box = f_box obj in
  if not (box_intersect box obj_box) then tree
  else match tree with
    | Empty -> Leaf (box, [obj])
    
    | Leaf (b, objs) ->
        if List.length objs < capacity then Leaf (b, obj :: objs)
        else
          let (b1, b2, b3, b4) = split_box b in
          let all_objs = obj :: objs in
          let ne = List.fold_left (fun t o -> insert f_box b1 o t) Empty all_objs in
          let nw = List.fold_left (fun t o -> insert f_box b2 o t) Empty all_objs in
          let se = List.fold_left (fun t o -> insert f_box b3 o t) Empty all_objs in
          let sw = List.fold_left (fun t o -> insert f_box b4 o t) Empty all_objs in
          make_node b ne nw se sw

    | Node (b, ne, nw, se, sw) ->
        let (b1, b2, b3, b4) = split_box b in
        make_node b 
          (insert f_box b1 obj ne)
          (insert f_box b2 obj nw)
          (insert f_box b3 obj se)
          (insert f_box b4 obj sw)

let rec query f_box range tree =
  match tree with
  | Empty -> []
  | Leaf (b, objs) -> 
      if box_intersect range b then objs else []
  | Node (b, ne, nw, se, sw) ->
      if not (box_intersect range b) then []
      else
        (query f_box range ne) @ (query f_box range nw) @
        (query f_box range se) @ (query f_box range sw)