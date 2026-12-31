(*

#use"lib/Text_editing/Pgfmath_writer/pgfmath_alternative_environment.ml";;

*)

open Pgfmath_types ;;

exception Unassigned_variables of variable_name list;;
exception Unassigned_point_name_exn of string ;;

type constructor_argument = {
   letter_name : string ;
   recipient : Absolute_path.t ;
   value_definitions : ((axis_coordinate * int) * variable_definition) list;
   points : (int * ((axis_coordinate * int) * (axis_coordinate * int))) list ;
   arcs : (string * (string * string * string)) list;
   paths : (string * string * string list * string) list ;
} ;;


module type INTERFACE = sig    

val collect : constructor_argument -> unit    

val constructor : constructor_argument -> internal_environment

val empty_constructor : string -> Absolute_path.t -> constructor_argument

val write_to_latex_file : internal_environment -> unit   


end ;;    




module Private = struct 

module Angle_related = struct 
    
let sq x = x*.x ;;

let cb x = x*.x*.x ;;

let fo x = sq(sq(x)) ;;

let no (x,y) = sq(x)+.sq(y) ;;

let no2 (x,y) = sq(no(x,y)) ;;

let tf1 (xa,ya,xb,yb) = (no2(xa,ya)*.no(xb,yb)-.2.*.(xa*.no(xa,ya)*.cb(xb)+.ya*.no(ya,xa)*.cb(yb))-.2.*.(xa*.no(xa,ya)*.xb*.sq(yb)+.ya*.no(ya,xa)*.sq(xb)*.yb)+.no(xa,ya)*.no2(xb,yb)) ;;

let tf2 (xa,ya,xb,yb) = ((-.2.)*.no2(xa,ya)*.xb+.2.*.xa*.no(xa,ya)*.sq(xb)-.2.*.xa*.no(xa,ya)*.sq(yb)+.4.*.ya*.no(xa,ya)*.xb*.yb+.2.*.(sq(xa)-.sq(ya))*.xb*.no(xb,yb)+.4.*.xa*.ya*.yb*.no(xb,yb)-.2.*.xa*.no2(xb,yb)) ;;

let tf3 (xa,ya,xb,yb) = no2(xa,ya)+.2.*.no(xa,ya)*.(xa*.xb-.ya*.yb)+.2.*.(-.3.*.sq(xa)+.sq(ya))*.sq(xb)-.8.*.xa*.ya*.xb*.yb+.2.*.no(xa,ya)*.sq(yb)+.2.*.xa*.xb*.no(xb,yb)-.2.*.ya*.yb*.no(xb,yb)+.no2(xb,yb) ;;

let tf4 (xa,ya,xb,yb) = 4.*.(no(xa,ya)+.no(xb,yb))*.(xa*.yb+.xb*.ya)-.8.*.xa*.ya*.no(xb,yb)-.8.*.no(xa,ya)*.xb*.yb ;;

let tf5 (xa,ya,xb,yb) = (-.2.)*.xa*.no(xa,ya)+.2.*.(sq(xa)-.sq(ya))*.xb+.4.*.(xa+.xb)*.ya*.yb+.2.*.(sq(xb)-.sq(yb))*.xa-.2.*.xb*.no(xb,yb) ;;

let tf6 (xa,ya,xb,yb) = (-.2.)*.ya*.no(xa,ya)-.2.*.yb*.no(xb,yb)+.2.*.(-.sq(xa)+.sq(ya))*.yb+.4.*.xa*.xb*.(ya+.yb)-.2.*.ya*.no(xb,yb)+.4.*.ya*.sq(yb) ;;

let tf7 (xa,ya,xb,yb) = sq(xa-.xb)+.sq(ya-.yb) ;;

let dee (xa,ya,xb,yb,xc,yc) = tf1(xa,ya,xb,yb)+.tf2(xa,ya,xb,yb)*.xc+.tf2(ya,xa,yb,xb)*.yc+.tf3(xa,ya,xb,yb)*.sq(xc)+.tf3(ya,xa,yb,xb)*.sq(yc)+.tf4(xa,ya,xb,yb)*.xc*.yc+.tf5(xa,ya,xb,yb)*.cb(xc)+.tf5(ya,xa,yb,xb)*.cb(yc)+.tf6(xa,ya,xb,yb)*.sq(xc)*.yc+.tf6(ya,xa,yb,xb)*.xc*.sq(yc)+.tf7(xa,ya,xb,yb)*.no2(xc,yc) ;;

let common_denom (xa,ya,xb,yb,xc,yc) =
(xb-.xa)*.yc-.(yb-.ya)*.xc+.(yb*.xa-.xb*.ya) ;;

let num_for_xw (xa,ya,xb,yb,xc,yc) =0.5*.((yb-.yc)*.no(xa,ya)+.(yc-.ya)*.no(xb,yb)+.(ya-.yb)*.no(xc,yc));;

let num_for_yw (xa,ya,xb,yb,xc,yc) =0.5*.((xc-.xb)*.no(xa,ya)+.(xa-.xc)*.no(xb,yb)+.(xb-.xa)*.no(xc,yc)) ;;

let coordinates_of_center_of_circumscribed_circle three_points =
  let dnm= common_denom three_points
  and nx = num_for_xw three_points
  and ny = num_for_yw three_points in 
  (nx/.dnm,ny/.dnm) ;;

let radius_of_circumscribed_circle three_points =
  let dnm= common_denom three_points
  and d = dee three_points in 
  0.5*.(sqrt(d))/.(Float.abs dnm) ;;  

(*
let example = (2.,0.,3.,1.,1.,-2.) ;;

coordinates_of_center_of_circumscribed_circle example ;;

radius_of_circumscribed_circle example ;;

*)

let naive_angle x y = atan (y/.x) *. (180./. Float.pi) ;; 

exception Principal_angle_exn ;;

let principal_angle x y =
  if (x,y)=(0.,0.) then raise(Principal_angle_exn) else 
   if x>0. then naive_angle x y else 
   if x=0. then (if y>0. then 90. else -90.) else 
   let ax = Float.abs x in 
   if y>0. 
   then 90.+.(naive_angle y ax) 
   else -90.+.(naive_angle y ax) ;;

let principal_angle_with_extra_sign sgn x y =
  if sgn<0. 
  then principal_angle (-.x) (-.y)  
  else principal_angle x y ;; 



(*

Image.image (fun (x,y)->principal_angle x y) [(-0.99999,-0.00001);(0.,-1.);(1.,0.);(0.,1.);(-0.99999,0.00001)] ;;

*)

let data_for_circle_arc three_points =
  let (xa,ya,xb,yb,xc,yc) = three_points in 
  let dnm= common_denom three_points
  and nx = num_for_xw three_points
  and ny = num_for_yw three_points 
  and r = radius_of_circumscribed_circle three_points in 
  let naive_a_angle = principal_angle_with_extra_sign dnm (xa*.dnm-.nx) (ya*.dnm-.ny) 
  and b_angle = principal_angle_with_extra_sign dnm (xb*.dnm-.nx) (yb*.dnm-.ny)  
  and c_angle = principal_angle_with_extra_sign dnm (xc*.dnm-.nx) (yc*.dnm-.ny) in 
  let lower_end = min naive_a_angle c_angle
  and upper_end = max naive_a_angle c_angle in 
  let final_a_angle = (
    if (lower_end<=b_angle) && (b_angle<=upper_end)
    then naive_a_angle
    else naive_a_angle+.360.
  ) in 
  (final_a_angle,c_angle,r)
   ;;
(*
let example = (2.,0.,3.,1.,1.,-2.) ;;

data_for_circle_arc example ;;

*)    
    
end ;;    

module Unconstrained = struct 
  

let empty_one lname rcvr= {
    internal_letter_name = lname ;
    internal_receiver = rcvr ;
    internal_values = [] ;
    internal_points = [] ;
    internal_arcs = [] ; 
    internal_paths = [] ; 
} ;; 

let str_order = Total_ordering.lex_for_strings ;;
let str_fold_merge = Ordered.fold_merge str_order ;;
let str_forget_order = Ordered.to_list ;;
let str_insert = Ordered.insert str_order ;;
let str_singleton = Ordered.singleton ;;
let str_sort = Ordered.sort str_order ;;

let i_order = Total_ordering.for_integers ;;
let i_insert = Ordered.insert i_order ;;

let string_of_axis = function X -> "x" | Y -> "y" ;; 

let vname_of_pair env axis k=(string_of_axis axis)^(String.lowercase_ascii(env.internal_letter_name))^(string_of_int k);;

let variable_of_pair env axis k = VN(vname_of_pair env axis k);;

let get_value env vn = 
    match List.assoc_opt vn env.internal_values with 
       None -> raise(Unassigned_variables [vn])
    |Some (_,old_val) -> old_val ;;

let get_value_at_pair env axis k = get_value env (variable_of_pair env axis k) ;;

let get_point env pt_name =
    match List.assoc_opt pt_name env.internal_points with 
     None -> raise(Unassigned_point_name_exn(pt_name))
    |Some pt -> pt ;;

let new_value  env defn = match defn with 
    Leaf(fl) -> fl
   |AbscissaOnNonhorizontalLine((vn_xa,vn_ya),(vn_xb,vn_yb),vn_y) ->
     let xa = get_value env vn_xa and ya = get_value env vn_ya 
     and xb = get_value env vn_xb and yb = get_value env vn_yb
     and y = get_value env vn_y in 
     let rate = (xb-.xa)/.(yb-.ya) in 
     rate*.(y-.ya)+.xa    
   |CompleteParallelogram(vn1,vn2,vn3) ->
     let t1 = get_value env vn1 
     and t2 = get_value env vn2 
     and t3 = get_value env vn3  in 
     t1+.(t3-.t2);;

let point_name_at_index env k = (String.uppercase_ascii env.internal_letter_name)^(string_of_int k) ;; 

let old_style_point_from_compact_form env (point_index,((axis1,k1),(axis2,k2))) =
    let point_name = point_name_at_index env point_index in 
    let vn1 = variable_of_pair env axis1 k1 
    and vn2 = variable_of_pair env axis2 k2 in   
    let fl1 = get_value env vn1 
    and fl2 = get_value env vn2 in   
     (point_name,UPo((vn1,vn2),(fl1,fl2)));; 

 let convert_reunited_to_compact_pair original_pair = function
    Repeat (axis2,k2) -> (axis2,k2) 
    |Non_repeat _ -> original_pair ;;    

 let convert_mixed_point_to_old_style_point env (k,(x_content,y_content)) = 
    old_style_point_from_compact_form env
    (k,(convert_reunited_to_compact_pair (X,k) x_content,
        convert_reunited_to_compact_pair (Y,k) y_content)) ;;     

 module Partially_filled_points = struct 

   type t = {
    used_indices : int Ordered.ordered_list ;
    x_coordinates : (int * reunited_variable_description) list ;
    y_coordinates : (int * reunited_variable_description) list ;
   } ;;

   let empty_one = {
     used_indices = Ordered.empty_set ;
     x_coordinates = [] ;
     y_coordinates = [] ;
   } ;;

   let add_x_coordinate pfp k rvd = {
      pfp with 
      used_indices = i_insert k pfp.used_indices ;
      x_coordinates = (k,rvd) :: pfp.x_coordinates ;
   } ;;

   let add_y_coordinate pfp k rvd = {
      pfp with 
      used_indices = i_insert k pfp.used_indices ;
      y_coordinates = (k,rvd) :: pfp.y_coordinates ;
   } ;;

   let add_coordinate pfp k axis rvd = match axis with 
     X -> add_x_coordinate pfp k rvd 
    |Y -> add_y_coordinate pfp k rvd ;;

   let add_nonrepeat_coordinate pfp k axis nonrep =
       add_coordinate pfp k axis (Non_repeat nonrep) ;;

   let add_repeat_coordinate_perhaps pfp k axis (axis2,k2) =
     if (axis2,k2) = (axis,k)
     then pfp 
     else add_coordinate pfp k axis (Repeat(axis2,k2)) ;;    

  let add_value_definition pfp ((axis,k),vdefn) =
    add_nonrepeat_coordinate pfp k axis vdefn;;

  let add_value_definitions env pairs = List.fold_left add_value_definition env pairs ;;
  
   let add_point pfp (point_index,((axis_x,kx),(axis_y,ky))) = 
    let pfp1 = add_repeat_coordinate_perhaps pfp point_index X (axis_x,kx) in 
    add_repeat_coordinate_perhaps pfp1 point_index Y (axis_y,ky);;

  let add_points env points = List.fold_left add_point env points ;;
  
  exception  Get_coordinate_exn of axis_coordinate * int ;;

  let get_x_coordinate pfp k = match List.assoc_opt k pfp.x_coordinates with 
     Some answer -> answer 
     | None -> raise(Get_coordinate_exn(X,k)) ;;

  let get_y_coordinate pfp k = match List.assoc_opt k pfp.y_coordinates with 
     Some answer -> answer 
     | None -> raise(Get_coordinate_exn(Y,k)) ;; 

  let add_optional_pair_to_intermediate_value_list env l (axis,k) coord = match coord with 
    Repeat _ -> l 
    |Non_repeat nonrep -> 
      let vn = variable_of_pair env axis k in 
      (vn,nonrep) :: l ;;  

  let is_a_deduced_abscissa = function 
    Repeat _ -> false 
    |Non_repeat defn -> match defn with 
      AbscissaOnNonhorizontalLine(_,_,_) -> true 
      |CompleteParallelogram(_,_,_)
      |Leaf(_) ->  false ;;

  let add_mixed_point_to_intermediate_value_list env l (k,(x_content,y_content)) =
    (* subtlety : Yk needs to be computed before Xk, when we have a deduced abscissa *)
    let (first_coord,first_content,second_coord,second_content) = (
      if is_a_deduced_abscissa x_content 
       then ((Y,k),y_content,(X,k),x_content)
       else ((X,k),x_content,(Y,k),y_content)
    ) in 
    let l1 = add_optional_pair_to_intermediate_value_list env l first_coord first_content in
    add_optional_pair_to_intermediate_value_list env l1 second_coord second_content ;;

  let convert_mixed_points_to_intermediate_values_list env mixed_points=
    List.rev(List.fold_left (add_mixed_point_to_intermediate_value_list env) [] mixed_points);;

  let finish env pfp =
     let indices = Ordered.to_list pfp.used_indices in 
     let mixed_points = Image.image (
       fun k->(k,(get_x_coordinate pfp k,get_y_coordinate pfp k))
     ) indices in 
     (
       convert_mixed_points_to_intermediate_values_list env mixed_points,
       mixed_points
     ) ;;



  end ;;  



let add_arc env (arc_name,pt_names) = 
    let (pt_name1,pt_name2,pt_name3) = pt_names in 
    let (UPo(_,(xa,ya))) = get_point env pt_name1 
    and (UPo(_,(xb,yb))) = get_point env pt_name2  
    and (UPo(_,(xc,yc))) = get_point env pt_name3  in 
    let arc_data = Angle_related.data_for_circle_arc (xa,ya,xb,yb,xc,yc) in 
     {
        env with 
        internal_arcs = (arc_name,UA(pt_names,arc_data)):: env.internal_arcs ;
    };;

let add_arcs env arcs = List.fold_left add_arc env arcs ;;

exception Parse_path_move_exn of string ;;

let parse_path_move typed_path_name=
    let (specified_type,bare_name) = String.cut_first 3 typed_path_name in 
    if specified_type = "(p)" then To_point(bare_name) else 
    if specified_type = "(a)" then Along_arc(bare_name) else  
    raise(Parse_path_move_exn typed_path_name) ;;       
        

let add_path env (path_description,starter,path_contents,scolor) =
    let color_opt = (if scolor="" then None else Some scolor) in 
    let path_moves = Image.image parse_path_move path_contents in 
     {
        env with 
        internal_paths = (path_description,{starting_point = starter; moves=path_moves;color=color_opt}):: env.internal_paths ;
    };;

let add_paths env paths = List.fold_left add_path env paths ;;
    

exception Add_intermediate_value_exn of variable_name * variable_definition ;;
   
let add_intermediate_value env (vn,vdefn) =
    try (let new_val = new_value env vdefn  in
    {
        env with 
        internal_values = (vn,(vdefn,new_val)):: env.internal_values ;
    }) with 
    _ -> raise(Add_intermediate_value_exn(vn,vdefn));;

let add_intermediate_values env pairs = List.fold_left add_intermediate_value env pairs ;;  

let constructor arg = 
    let env0 = empty_one arg.letter_name arg.recipient 
    and pfp0 = Partially_filled_points.empty_one in 
    let pfp1 = Partially_filled_points.add_value_definitions pfp0 arg.value_definitions in 
    let pfp2 = Partially_filled_points.add_points pfp1 arg.points in 
    let (intermediate_values,intermediate_points) = Partially_filled_points.finish env0 pfp2 in 
    let env1 = add_intermediate_values env0 intermediate_values in 
    let env2 = {env1 with
     internal_points = List.rev_map (convert_mixed_point_to_old_style_point env1) intermediate_points ;
    } in 
    let env3=  add_arcs env2 arg.arcs in 
    add_paths env3 arg.paths;;


let has_a_digit (VN vn) = String.exists(fun c->let i=int_of_char c in (48<=i)&&(i<=57)) vn ;;     

let write_float fl = Printf.sprintf "%.2f" fl ;;

let write_variable_name  (VN vn) =  
  if has_a_digit(VN vn)
  then "\\macroWithDigits{"^vn^"}"  
  else "\\"^vn ;;

let write_value_defn  defn = match defn with 
    Leaf(fl) -> write_float fl
   |AbscissaOnNonhorizontalLine((vn_xa,vn_ya),(vn_xb,vn_yb),vn_y) ->
     let xa = write_variable_name vn_xa and ya = write_variable_name vn_ya 
     and xb = write_variable_name vn_xb and yb = write_variable_name vn_yb
     and y = write_variable_name vn_y in 
     let rate = "(("^xb^"-"^xa^")/"^"("^yb^"-"^ya^"))"  in 
     rate^" * (" ^ y ^ " - " ^ ya ^ ") + " ^xa^ ")"    
   |CompleteParallelogram(vn1,vn2,vn3) ->
    (write_variable_name vn1) ^ " + ( " ^ (write_variable_name vn3) ^ "-" ^ (write_variable_name vn2) ^ ")"
   ;;

let pgfmath_prelude (VN vn) =
    if has_a_digit(VN vn)
    then  "\\expandafter\\pgfmathsetmacro\\csname "^vn^"\\endcsname"
    else  "\\pgfmathsetmacro{\\"^vn^"}" ;;



let write_value_definition (vn,(vdefn,new_val)) = 
   (pgfmath_prelude vn)^"{"^(write_value_defn vdefn)^"} % "^(write_float new_val) ;;

let write_value_definitions l =
    String.concat "\n" (List.rev_map write_value_definition l) ;; 

let write_point (point_name,UPo((vn1,vn2),(fl1,fl2))) = 
    "\\coordinate ("^point_name^") at ("
    ^(write_variable_name vn1)^","
    ^(write_variable_name vn2)^"); % ("
    ^(write_float fl1)^","     
    ^(write_float fl2)^")" ;;

let write_points l =
    String.concat "\n" (List.rev_map write_point l) ;; 

let write_arc (arc_name,UA((pt_name1,_,pt_name3),(start_angle,end_angle,radius))) = 
    "\\def"^
    (write_variable_name(VN arc_name))
    ^"{"
        ^"("^pt_name1^")"
        ^" arc("
        ^(write_float start_angle)^":"
        ^(write_float end_angle)^":"     
        ^(write_float radius)
        ^") -- ("^pt_name3^") }"
    ;;

let write_arcs l =
    String.concat "\n" (List.rev_map write_arc l) ;; 
  
let write_move = function 
   To_point(pt_name) -> "("^pt_name^")"
   |Along_arc(arc_name) -> "\\"^arc_name  ;;
    
let preamble_for_point pt_name = 
   "\\draw ("^pt_name^") node {$\\bullet$};";;

let nonempty_path_preamble points =
     (String.concat "\n" (Image.image preamble_for_point points)) ^ "\n" ;; 

let points_inside_move arcs = function 
   To_point(pt_name) -> str_sort [pt_name]
   |Along_arc(arc_name) -> 
      let (UA((pt1,pt2,pt3),_)) = List.assoc arc_name arcs in 
      str_sort [pt1;pt2;pt3]
   ;;

let points_inside_moves arcs moves =
     str_fold_merge (Image.image (points_inside_move arcs) moves) ;; 

let points_inside_path arcs path =
     str_forget_order(str_insert path.starting_point (points_inside_moves arcs path.moves)) ;;

let path_preamble arcs path = 
    if path.color =None
    then ""
    else nonempty_path_preamble (points_inside_path arcs path) ;;

let write_path arcs (path_description,path) = 
    let color_slot = (match path.color with None->"" |Some color->"["^color^"]") in
    "% "^path_description^"\n"
    ^(path_preamble arcs path)
    ^"\\filldraw"^color_slot^" ("^path.starting_point^") -- "
    ^(String.concat " -- " (Image.image write_move path.moves))^" ;" ;;

let write_paths arcs l =
    String.concat "\n" (List.rev_map (write_path arcs) l) ;; 
    

let prologue = String.concat "\n" [
  "\\documentclass{article}"; "\\usepackage{tikz}"; "\\usetikzlibrary{calc}";
   "\\usetikzlibrary{hobby}"; "";
   "\\newcommand{\\macroWithDigits}[1]{\\csname #1\\endcsname}"; "";
   "\\pagestyle{empty}"; ""; "\\begin{document}"; "";
   "\\begin{tikzpicture}[scale=1]"; "";
] ;;

let epilogue = String.concat "\n" [
   "\\end{tikzpicture}"; ""; ""; "\\end{document} "
] ;;

let write_environment env = String.concat "\n\n\n"
    [prologue;
      (write_value_definitions env.internal_values);
      (write_points env.internal_points);
      (write_arcs env.internal_arcs);
      (write_paths env.internal_arcs env.internal_paths);epilogue]    ;;

let write_to_latex_file env =
    let text = write_environment env in 
    let old_dir = Sys.getcwd() in 
    Io.overwrite_with env.internal_receiver text;
    let _ = Unix_command.conditional_multiple_uc [
        "cd "^(Sys.getenv "LZH");
        "xelatex lizherenneg.tex";
        "evince lizherenneg.pdf";
        "cd "^old_dir;
    ] in 
    ();;
      
module Collect = struct 

let ocamlname_for_string_list l = 
   "["^(String.concat ";" (Image.image Strung.enclose l))^"]" ;;

let ocamlname_for_value_name (VN n) = "(VN \"" ^ n ^ "\")" ;;

let ocamlname_for_anonymous_value_definition = function 
   Leaf(fl) -> "(Leaf " ^ (write_float fl) ^ " )"
   |AbscissaOnNonhorizontalLine((vn_xa,vn_ya),(vn_xb,vn_yb),vn_y) ->
     let xa = ocamlname_for_value_name vn_xa and ya = ocamlname_for_value_name vn_ya 
     and xb = ocamlname_for_value_name vn_xb and yb = ocamlname_for_value_name vn_yb
     and y = ocamlname_for_value_name vn_y in 
    "(AbscissaOnNonhorizontalLine(("^xa^","^ya^"),("^xb^","^yb^"),"^y^"))"    
   |CompleteParallelogram(vn1,vn2,vn3) ->
     let x1 = ocamlname_for_value_name vn1 
     and x2 = ocamlname_for_value_name vn2
     and x3 = ocamlname_for_value_name vn3 in 
    "(CompleteParallelogram("^x1^","^x2^","^x3^"))"
   ;;

let ocamlname_for_x_or_y  = function  
   X -> "X" | Y -> "Y"  ;;

let ocamlname_for_xyed_integer (xy,i) = 
  "( " ^ (ocamlname_for_x_or_y xy) ^ " , " ^ (string_of_int i) ^ " )"  ;;

let ocamlname_for_value_definition (xyi,vdef) = 
  "( " ^ (ocamlname_for_xyed_integer xyi) ^ " , " ^ (ocamlname_for_anonymous_value_definition vdef) ^ " )"  ;;

let ocamlname_for_point (pt_index,(xyi1,xyi2)) = 
  let x = ocamlname_for_xyed_integer xyi1 
  and y = ocamlname_for_xyed_integer xyi2 in 
  "("^(string_of_int pt_index)^",("^x^","^y^"))" ;;

let ocamlname_for_arc (arc_name,(pt1,pt2,pt3)) = 
  "(\""^arc_name^"\",(\""^pt1^"\",\""^pt2^"\",\""^pt3^"\"))" ;;  

let ocamlname_for_path (path_description,starter,path_contents,scolor) = 
  "(\""^path_description^"\",\""^starter^"\","^(ocamlname_for_string_list path_contents)^",\""^scolor^"\")" ;; 

let ocaml_constructor_call constr= 
 let full_path = Absolute_path.to_string constr.recipient in 
 let subpath_in_home = Cull_string.two_sided_cutting (Sys.getenv "HOME","") full_path in 
 let lowercase = String.lowercase_ascii constr.letter_name in 
  String.concat "\n"
  ([
    "";"";"";
    "let constructor_for_"^lowercase^" = "; 
    "   {";
    "      letter_name = \""^(constr.letter_name)^"\";"; 
    "      recipient = (Absolute_path.of_string \"~"^subpath_in_home^"\") ;";
    "      value_definitions = ["
  ]@
  (Image.image (fun vd->(String.make 9 ' ')^(ocamlname_for_value_definition vd)^" ;") constr.value_definitions)
  @[ 
    "      ];"; 
    "      points = ["; 
  ]@
  (Image.image (fun pt->(String.make 9 ' ')^(ocamlname_for_point pt)^" ;") constr.points)
  @[ 
    "      ];";   
    "      arcs = [";
  ]@
  (Image.image (fun pt->(String.make 9 ' ')^(ocamlname_for_arc pt)^" ;") constr.arcs)
  @[ 
    "      ];";     
    "      paths = ["; 
  ]@
  (Image.image (fun pt->(String.make 9 ' ')^(ocamlname_for_path pt)^" ;") constr.paths)
  @[ 
    "      ];";    
    "   } ;;";
    "";"";
     "let env_for_"^lowercase^" = Pgfmath_alternative_environment.constructor constructor_for_"^lowercase^"  ;;"; 
    "";"";"";
  ]) ;;

let code_markers constr=
  let uppercase_letter = String.uppercase_ascii constr.letter_name in
   ("(* Code for letter "^uppercase_letter^" *)","(* End of code for letter "^uppercase_letter^" *)") ;;

let write_constructor_call_to_ml_file ap constr =
  let text = "\n\n\n"^(ocaml_constructor_call constr)^"\n\n\n"  in 
  Replace_inside.overwrite_between_markers_inside_file 
   ~overwriter:text (code_markers constr) ap;;

let r = Dfa_root.connectable_to_subpath Fw_big_constant.This_World.root ;;
let single_example_ap = Absolute_path.of_string (r^"lib/Text_editing/Pgfmath_writer/pgfmath_example.ml") ;;
let collected_examples_ap = Absolute_path.of_string (r^"lib/Text_editing/Pgfmath_writer/pgfmath_alternative_collected_examples.ml") ;;

let collect constr = 
  (
    write_constructor_call_to_ml_file collected_examples_ap constr;
    Replace_inside.overwrite_and_dump_markers_inside_file 
   ~overwriter:"" (code_markers constr) single_example_ap
  ) ;; 

end ;;    

let collect = Collect.collect ;;

let empty_constructor name ap = {
   letter_name = name ;
   recipient = ap ;
   value_definitions = [];
   points = [] ;
   arcs = [];
   paths = [] ;
} ;;

end ;; 
   
module Constrained = (Unconstrained:INTERFACE) ;;

end ;;

include Private.Constrained ;;