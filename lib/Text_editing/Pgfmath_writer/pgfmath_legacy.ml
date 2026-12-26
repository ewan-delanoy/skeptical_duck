(*

#use"lib/Text_editing/Pgfmath_writer/pgfmath_legacy.ml";;

Temporary module, to check that the current refactoring leaves older values unchanged.

*)

module Private = struct

open Pgfmath_types ;;

module Legacy_environment = struct 

exception Unassigned_variables of variable_name list;;
exception Unassigned_point_name_exn of string ;;

module type INTERFACE = sig 

type t     

val constructor : constructor_argument -> t


val write : t -> unit       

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

type t = { 
   jnternal_letter_name : string ;
   jnternal_receiver : Absolute_path.t ;
   jnternal_values :  (variable_name * (variable_definition * float)) list ;
   jnternal_points : (string * unnamed_point) list ;
   jnternal_arcs : (string * unnamed_arc) list ; 
   jnternal_paths : (string * unnamed_path) list ; 
}  ;; 

let empty_one lname rcvr= {
    jnternal_letter_name = lname ;
    jnternal_receiver = rcvr ;
    jnternal_values = [] ;
    jnternal_points = [] ;
    jnternal_arcs = [] ; 
    jnternal_paths = [] ; 
} ;; 

let str_order = Total_ordering.lex_for_strings ;;
let str_fold_merge = Ordered.fold_merge str_order ;;
let str_forget_order = Ordered.to_list ;;
let str_insert = Ordered.insert str_order ;;
let str_singleton = Ordered.singleton ;;
let str_sort = Ordered.sort str_order ;;

let get_value env vn = 
    match List.assoc_opt vn env.jnternal_values with 
       None -> raise(Unassigned_variables [vn])
    |Some (_,old_val) -> old_val ;;

let get_two_values env vn1 vn2 = 
    let opts = Image.image (fun vn->(vn,List.assoc_opt vn env.jnternal_values)) [vn1;vn2] in 
    let bad_opts = List.filter_map (fun (vn,opt)->if opt=None then Some vn else None) opts in
    if bad_opts<>[]
    then raise(Unassigned_variables bad_opts)
    else
    let vals = Image.image  (fun (_vn,opt)->snd(Option.get opt)) opts in 
    (List.nth vals 0,List.nth vals 1) ;;

let get_three_values env vn1 vn2 vn3 = 
    let opts = Image.image (fun vn->(vn,List.assoc_opt vn env.jnternal_values)) [vn1;vn2;vn3] in 
    let bad_opts = List.filter_map (fun (vn,opt)->if opt=None then Some vn else None) opts in
    if bad_opts<>[]
    then raise(Unassigned_variables bad_opts)
    else
    let vals = Image.image  (fun (_vn,opt)->snd(Option.get opt)) opts in 
    (List.nth vals 0,List.nth vals 1,List.nth vals 2) ;;

let get_several_values env lv = 
    let opts = Image.image (fun vn->(vn,List.assoc_opt vn env.jnternal_values)) lv in 
    let bad_opts = List.filter_map (fun (vn,opt)->if opt=None then Some vn else None) opts in
    if bad_opts<>[]
    then raise(Unassigned_variables bad_opts)
    else
    Image.image  (fun (_vn,opt)->snd(Option.get opt)) opts ;;

let get_point env pt_name =
    match List.assoc_opt pt_name env.jnternal_points with 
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
     let (t1,t2,t3) = get_three_values env vn1 vn2 vn3 in 
     t1+.(t3-.t2);;

let add_value_definition env (vn,vdefn) =
    let new_val = new_value env vdefn  in
    {
        env with 
        jnternal_values = (vn,(vdefn,new_val)):: env.jnternal_values ;
    };;

let add_value_definitions env pairs = List.fold_left add_value_definition env pairs ;;

let add_point env (point_name,(vn1,vn2)) =
    let (fl1,fl2) = get_two_values env vn1 vn2 in 
     {
        env with 
        jnternal_points = (point_name,UPo((vn1,vn2),(fl1,fl2))):: env.jnternal_points ;
    };;

let add_points env points = List.fold_left add_point env points ;;

let add_arc env (arc_name,pt_names) = 
    let (pt_name1,pt_name2,pt_name3) = pt_names in 
    let (UPo(_,(xa,ya))) = get_point env pt_name1 
    and (UPo(_,(xb,yb))) = get_point env pt_name2  
    and (UPo(_,(xc,yc))) = get_point env pt_name3  in 
    let arc_data = Angle_related.data_for_circle_arc (xa,ya,xb,yb,xc,yc) in 
     {
        env with 
        jnternal_arcs = (arc_name,UA(pt_names,arc_data)):: env.jnternal_arcs ;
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
        jnternal_paths = (path_description,{starting_point = starter; moves=path_moves;color=color_opt}):: env.jnternal_paths ;
    };;

let add_paths env paths = List.fold_left add_path env paths ;;
    
let constructor arg = 
    let env1 = add_value_definitions (empty_one arg.letter_name arg.recipient) arg.value_definitions in 
    let env2 = add_points env1 arg.points in 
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
      (write_value_definitions env.jnternal_values);(write_points env.jnternal_points);
      (write_arcs env.jnternal_arcs);(write_paths env.jnternal_arcs env.jnternal_paths);epilogue]    ;;

let write env =
    let text = write_environment env in 
    let old_dir = Sys.getcwd() in 
    Io.overwrite_with env.jnternal_receiver text;
    let _ = Unix_command.conditional_multiple_uc [
        "cd "^(Sys.getenv "LZH");
        "xelatex lizherenneg.tex";
        "evince lizherenneg.pdf";
        "cd "^old_dir;
    ] in 
    ();;
      



end ;; 
   
module Constrained = (Unconstrained:INTERFACE) ;;

end ;;

include Private.Constrained ;;   

end ;;   

let ap = Absolute_path.of_string "~/Teuliou/LaTeX/Skeudennou_gant_Tikz/Brouilhedou/Lizherennou/lizherenneg.tex" ;;


let env_for_b = Legacy_environment.constructor 
{
   letter_name = "B" ;
   recipient = ap ;
   value_definitions =
   [
    (VN"xb1",Leaf 1.8  );
    (VN"yb1",Leaf 11.  );
    (VN"xb2",Leaf 3.9  );
    (VN"xb3",Leaf 4.3  );
    (VN"xb4",Leaf 5.1  );
    (VN"xb5",Leaf 7.4  );
    (VN"xb6",Leaf 2.7  );
    (VN"yb6",Leaf 10.5  );
    (VN"xb7",Leaf 3.4  );
    (VN"xb11",Leaf 6.5  );
    (VN"xb12",Leaf 7.3  );
    (VN"xb13",Leaf 8.7  );
    (VN"yb13",Leaf 8.9  );
    (VN"xb14",Leaf 9.4  );
    (VN"xb15",Leaf 8.  );
    (VN"yb15",Leaf 8.5  );
    (VN"xb16",Leaf 8.5  );
    (VN"yb17",Leaf 6.5  );
    (VN"xb18",Leaf 6.9  );
    (VN"xb19",Leaf 7.6  );
    (VN"yb19",Leaf 6.5  );
    (VN"xb20",Leaf 8.1  );
    (VN"yb20",Leaf 6.3  );
    (VN"yb21",Leaf 6.  );
    (VN"xb22",Leaf 6.8  );
    (VN"xb23",Leaf 7.4  );
    (VN"xb24",Leaf 7.9  );
    (VN"xb25",Leaf 9.4  );
    (VN"yb25",Leaf 3.6  );
    (VN"xb26",Leaf 10.2  );
    (VN"xb27",Leaf 8.4  );
    (VN"yb27",Leaf 2.5  );
    (VN"xb28",Leaf 9.1  );
    (VN"yb28",Leaf 3.6  );
    (VN"yb29",Leaf 1.5  );
    (VN"yb30",Leaf 1.3  );
    (VN"yb32",Leaf 1.6  );
    (VN"xb33",Leaf 8.2  );
    (VN"yb33",Leaf 1.2  );
    (VN"xb34",Leaf 2.2  );
    (VN"yb34",Leaf 1.  );
    (VN"xb35",Leaf 3.  );
    (VN"xb36",Leaf 1.6  );
    (VN"yb36",Leaf 0.7  );
    (VN"xb37",Leaf 3.9  );
    (VN"xb39",Leaf 8.  );
    (VN"xb42",Leaf 7.2  );

   ];
   points= 
    [
      ("B1",(VN"xb1",VN"yb1"));
      ("B2",(VN"xb2",VN"yb1"));
      ("B3",(VN"xb3",VN"yb1"));
      ("B4",(VN"xb4",VN"yb1"));
      ("B5",(VN"xb5",VN"yb1"));
      ("B6",(VN"xb6",VN"yb6"));
      ("B7",(VN"xb7",VN"yb6"));
      ("B8",(VN"xb2",VN"yb6"));
      ("B9",(VN"xb3",VN"yb6"));
      ("B10",(VN"xb4",VN"yb6"));
      ("B11",(VN"xb11",VN"yb6"));
      ("B12",(VN"xb12",VN"yb6"));
      ("B13",(VN"xb13",VN"yb13"));
      ("B14",(VN"xb14",VN"yb13"));
      ("B15",(VN"xb15",VN"yb15"));
      ("B16",(VN"xb16",VN"yb15"));
      ("B17",(VN"xb4",VN"yb17"));
      ("B18",(VN"xb18",VN"yb17"));
      ("B19",(VN"xb19",VN"yb19"));
      ("B20",(VN"xb20",VN"yb20"));
      ("B21",(VN"xb4",VN"yb21"));
      ("B22",(VN"xb22",VN"yb21"));
      ("B23",(VN"xb23",VN"yb21"));
      ("B24",(VN"xb24",VN"yb21"));
      ("B25",(VN"xb25",VN"yb25"));
      ("B26",(VN"xb26",VN"yb25"));
      ("B27",(VN"xb27",VN"yb27"));
      ("B28",(VN"xb28",VN"yb28"));
      ("B29",(VN"xb7",VN"yb29"));
      ("B30",(VN"xb2",VN"yb30"));
      ("B31",(VN"xb3",VN"yb30"));
      ("B32",(VN"xb4",VN"yb32"));
      ("B33",(VN"xb33",VN"yb33"));
      ("B34",(VN"xb34",VN"yb34"));
      ("B35",(VN"xb35",VN"yb34"));
      ("B36",(VN"xb36",VN"yb36"));
      ("B37",(VN"xb37",VN"yb36"));
      ("B38",(VN"xb3",VN"yb36"));
      ("B39",(VN"xb39",VN"yb36"));
      ("B40",(VN"xb4",VN"yb36"));
      ("B41",(VN"xb4",VN"yb33"));
      ("B42",(VN"xb42",VN"yb33"));
      ("B43",(VN"xb42",VN"yb36"));

   ] ;
   arcs = 
    [
     ("leftArcInLeftUpperLune",("B18","B15","B11"));
     ("rightArcInLeftUpperLune",("B12","B16","B19"));
     ("leftArcInRightUpperLune",("B19","B13","B12"));
     ("rightArcInRightUpperLune",("B5","B14","B20"));

     ("leftArcInLeftLowerLune",("B32","B27","B22"));
     ("rightArcInLeftLowerLune",("B23","B28","B42"));
     ("leftArcInRightLowerLune",("B33","B25","B24"));
     ("rightArcInRightLowerLune",("B24","B26","B39"));
   ] ;
   paths = 

   [
      ("The hinge","B36",["(p)B37";"(p)B2";"(p)B1";"(p)B6";"(p)B7";"(p)B29";"(p)B35";"(p)B34"],"");
      ("Lower inter-hinge","B37",["(p)B38";"(p)B31";"(p)B30"],"");
      ("Upper inter-hinge","B8",["(p)B9";"(p)B3";"(p)B2"],"");
      ("Middle hinge","B38",["(p)B40";"(p)B4";"(p)B3"],"");
      ("Upper plank","B10",["(p)B12";"(p)B5";"(p)B4"],"");
      ("Middle plank","B21",["(p)B24";"(p)B20";"(p)B19";"(p)B18";"(p)B17"],"");
      ("Lower plank","B40",["(p)B39";"(p)B33";"(p)B41"],"");
      ("Left upper lune","B18",["(a)leftArcInLeftUpperLune";"(p)B11";"(p)B12";"(a)rightArcInLeftUpperLune";"(p)B19";"(p)B18"],"");
      ("Right upper lune","B19",["(a)leftArcInRightUpperLune";"(p)B12";"(p)B5";"(a)rightArcInRightUpperLune";"(p)B20";"(p)B19"],"");
      ("Left lower lune","B40",["(p)B32";"(a)leftArcInLeftLowerLune";"(p)B22";"(p)B23";"(a)rightArcInLeftLowerLune";"(p)B42";"(p)B43"],"");
      ("Right lower lune","B33",["(a)leftArcInRightLowerLune";"(p)B24";"(a)rightArcInRightLowerLune";"(p)B39";"(p)B33"],"");
   ]
} ;; 
   
  

let env_for_r = Legacy_environment.constructor
   {
      letter_name = "R";
      recipient = ap;
      value_definitions = 
        [
    (VN"xr1",Leaf 0.5  );
    (VN"yr1",Leaf 11.6  );
    (VN"xr2",Leaf 3.8  );
    (VN"xr3",Leaf 5.8  );
    (VN"xr4",Leaf 1.9  );
    (VN"yr4",Leaf 11.2  );
    (VN"xr5",Leaf 2.5  );
    (VN"xr6",Leaf 4.0  );
    (VN"xr8",Leaf 5.4  );
    (VN"xr9",Leaf 6.2  );
    (VN"xr10",Leaf 7.0 );
    (VN"yr10",Leaf 8.4  );
    (VN"xr11",Leaf 7.4  );
    (VN"xr12",Leaf 8.1  );
    (VN"xr13",Leaf 8.8  );
    (VN"yr14",Leaf 5.8   );
    (VN"xr16",Leaf 6.7  );
    (VN"yr16",Leaf 6.0  );
    (VN"xr17",Leaf 6.85  );
    (VN"yr17",Leaf 5.6  );
    (VN"xr18",Leaf 7.2  );
    (VN"yr18",Leaf 5.4  );
    (VN"xr19",Leaf 7.4  );
    (VN"yr19",Leaf 5.1  );
    (VN"xr22",Leaf 6.1  );
    (VN"xr23",Leaf 6.7  );
    (VN"xr24",Leaf 9.4  );
    (VN"yr24",Leaf 1.0  );
    (VN"xr25",Leaf 10.0  );
    (VN"xr26",Leaf 1.8  );
    (VN"yr26",Leaf 0.6  );
    (VN"xr30",Leaf 10.0  );
    (VN"yr30",Leaf 0.4  );
    (VN"xr31",Leaf 10.5  );
    (VN"yr31",Leaf 0.5  );
    (VN"xr32",Leaf 0.5  );
    (VN"yr32",Leaf 0.0  );
    (VN"xr35",Leaf 5.6  );
    (VN"xr36",Leaf 9.4  );
    (VN"xr37",Leaf 11.4  );
    (VN"xr40",Leaf 9.0  );
    (VN"yr40",Leaf 0.8  );
    (VN"xr41",Leaf 8.6  );
    (VN"yr41",Leaf 0.5  );
    (VN"xr42",Leaf 9.4  );
    (VN"xr43",Leaf 8.9  );
    (VN"yr43",Leaf 0.1  );

    ];
      points= 
      [
      
      ("R1",(VN"xr1",VN"yr1"));
      ("R2",(VN"xr2",VN"yr1"));
      ("R3",(VN"xr3",VN"yr1"));
      ("R4",(VN"xr4",VN"yr4"));
      ("R5",(VN"xr5",VN"yr4"));
      ("R6",(VN"xr6",VN"yr4"));
      ("R7",(VN"xr2",VN"yr4"));
      ("R8",(VN"xr8",VN"yr4"));
      ("R9",(VN"xr9",VN"yr4"));
      ("R10",(VN"xr10",VN"yr10"));
      ("R11",(VN"xr11",VN"yr10"));
      ("R12",(VN"xr12",VN"yr10"));
      ("R13",(VN"xr13",VN"yr10"));
      ("R14",(VN"xr2",VN"yr14"));
      ("R15",(VN"xr8",VN"yr14"));
      ("R16",(VN"xr16",VN"yr16"));
      ("R17",(VN"xr17",VN"yr17"));
      ("R18",(VN"xr18",VN"yr18"));
      ("R19",(VN"xr19",VN"yr19"));
      ("R20",(VN"xr2",VN"yr19"));
      ("R21",(VN"xr8",VN"yr19"));
      ("R22",(VN"xr22",VN"yr19"));
      ("R23",(VN"xr23",VN"yr19"));
      ("R24",(VN"xr24",VN"yr24"));
      ("R25",(VN"xr25",VN"yr24"));
      ("R26",(VN"xr26",VN"yr26"));
      ("R27",(VN"xr5",VN"yr26"));
      ("R28",(VN"xr6",VN"yr26"));
      ("R29",(VN"xr2",VN"yr26"));
      ("R30",(VN"xr30",VN"yr30"));
      ("R31",(VN"xr31",VN"yr31"));
      ("R32",(VN"xr32",VN"yr32"));
      ("R33",(VN"xr5",VN"yr32"));
      ("R34",(VN"xr6",VN"yr32"));
      ("R35",(VN"xr35",VN"yr32"));
      ("R36",(VN"xr36",VN"yr32"));
      ("R37",(VN"xr37",VN"yr32"));
      ("R38",(VN"xr5",VN"yr1"));
      ("R39",(VN"xr6",VN"yr1"));
      ("R40",(VN"xr40",VN"yr40"));
      ("R41",(VN"xr41",VN"yr41"));
      ("R42",(VN"xr42",VN"yr41"));
      ("R43",(VN"xr43",VN"yr43"));
      

   ] ;
      arcs = [
     
     ("leftArcInLeftLune",("R15","R10","R8"));
     ("rightArcInLeftLune",("R9","R11","R16"));
     ("leftArcInRightLune",("R16","R12","R9"));
     ("rightArcInRightLune",("R3","R13","R17"));

     ("lowerFootOnThinLeg",("R36","R43","R41"));
     ("upperFootOnThinLeg",("R40","R42","R30"));

     ("shoulderOnThickLeg",("R17","R18","R19"));
     ("lowerFootOnThickLeg",("R37","R30","R24"));
     ("upperFootOnThickLeg",("R25","R31","R37"));
     
   ];
      paths = [
      
      ("Left hinge","R1",["(p)R38";"(p)R33";"(p)R32";"(p)R26";"(p)R4"],"");
      ("Lower inter-hinge","R28",["(p)R27";"(p)R33";"(p)R34"],"");
      ("Upper inter-hinge","R5",["(p)R6";"(p)R39";"(p)R38"],"");
      ("Middle hinge","R2",["(p)R29";"(p)R35";"(p)R34";"(p)R39"],"");
      ("Upper plank","R2",["(p)R3";"(p)R8";"(p)R7"],"");
      ("Middle plank","R14",["(p)R15";"(p)R21";"(p)R20"],"");
      
      ("Thick leg","R15",["(a)shoulderOnThickLeg";"(p)R19";"(p)R25";"(a)upperFootOnThickLeg";"(p)R37";
      "(a)lowerFootOnThickLeg";"(p)R24";"(p)R23";"(p)R22";"(p)R21";"(p)R15"],"");
      ("Thin leg","R21",["(p)R22";"(p)R40";"(a)upperFootOnThinLeg";"(p)R30";"(p)R37";"(p)R36";"(a)lowerFootOnThinLeg";"(p)R41";
      "(p)R21"],"");
      ("Left lune","R15",["(a)leftArcInLeftLune";"(p)R8";"(p)R3";"(p)R9";"(a)rightArcInLeftLune";"(p)R16";"(p)R15"],"");
      ("Right lune","R16",["(a)leftArcInRightLune";"(p)R9";"(p)R3";"(a)rightArcInRightLune";"(p)R17";"(p)R15";"(p)R16"],""); 

   ];
   };;   


let env_for_ir = Legacy_environment.constructor 
   {
      letter_name = "IR";
      recipient = ap;
      value_definitions = [
    (VN"xir1",Leaf   4.6 );
    (VN"yir1",Leaf   13.5 );
    (VN"xir2",Leaf   5.1 );
    (VN"xir3",Leaf   5.7 );
    (VN"xir4",Leaf   7.1 );
    (VN"xir5",Leaf   2.2 );
    (VN"yir5",Leaf   1.1 );
    (VN"xir6",CompleteParallelogram(VN"xir2",VN("xir1"),VN("xir5"))   );
    (VN"xir7",CompleteParallelogram(VN"xir3",VN("xir1"),VN("xir5"))   );
    (VN"xir8",CompleteParallelogram(VN"xir4",VN("xir1"),VN("xir5"))   );
    (VN"xir9",Leaf 3.0   );
    (VN"yir9",Leaf 14.1  );
    (VN"xir10",AbscissaOnNonhorizontalLine((VN"xir1",VN"yir1"),(VN"xir5",VN"yir5"),VN"yir9")   );
    (VN"xir11",AbscissaOnNonhorizontalLine((VN"xir2",VN"yir1"),(VN"xir6",VN"yir5"),VN"yir9")   );
    (VN"xir12",AbscissaOnNonhorizontalLine((VN"xir3",VN"yir1"),(VN"xir7",VN"yir5"),VN"yir9")   );
    (VN"xir13",AbscissaOnNonhorizontalLine((VN"xir4",VN"yir1"),(VN"xir8",VN"yir5"),VN"yir9")   );
    (VN"xir14",Leaf 10.4  );
    (VN"xir15",Leaf  8.9 );
    (VN"xir16",Leaf 9.4  );
    (VN"xir17",Leaf 10.4  );
    (VN"yir17",Leaf 10.3  );
    (VN"xir18",Leaf 10.9  );
    (VN"xir19",Leaf 11.5  );
    (VN"xir20",Leaf 12.5  );
    (VN"xir21",Leaf 9.4  );
    (VN"yir21",Leaf 7.5  );
    (VN"yir22",Leaf 7.3  );
    (VN"xir22",AbscissaOnNonhorizontalLine((VN"xir4",VN"yir1"),(VN"xir8",VN"yir5"),VN"yir22")   );
    (VN"xir23",Leaf 8.4  );
    (VN"xir24",Leaf 9.4  );
    (VN"yir24",Leaf 7.1  );
    (VN"xir25",Leaf 9.9  );
    (VN"yir25",Leaf 6.8  );
    (VN"xir26",Leaf 10.2  );
    (VN"yir26",Leaf 6.5  );
    (VN"yir27",Leaf 6.6  );
    (VN"xir27",AbscissaOnNonhorizontalLine((VN"xir4",VN"yir1"),(VN"xir8",VN"yir5"),VN"yir27")   );
    (VN"xir28",Leaf 7.5  );
    (VN"xir29",Leaf 7.9  );
    (VN"yir29",Leaf 6.2  );
    (VN"xir30",Leaf 0.2  );
    (VN"yir30",Leaf 0.7  );
    (VN"xir31",AbscissaOnNonhorizontalLine((VN"xir1",VN"yir1"),(VN"xir5",VN"yir5"),VN"yir30")   );
    (VN"xir32",AbscissaOnNonhorizontalLine((VN"xir2",VN"yir1"),(VN"xir6",VN"yir5"),VN"yir30")   );
    (VN"xir33",AbscissaOnNonhorizontalLine((VN"xir3",VN"yir1"),(VN"xir7",VN"yir5"),VN"yir30")   );
    (VN"xir34",AbscissaOnNonhorizontalLine((VN"xir4",VN"yir1"),(VN"xir8",VN"yir5"),VN"yir30")   ); 
    (VN"xir35",Leaf 6.4  );
    (VN"xir36",Leaf 12.3  );
    (VN"yir36",Leaf 1.8  );
    (VN"xir37",Leaf 12.7  );
    (VN"yir37",Leaf 1.2  );
    (VN"xir38",Leaf 13.6  );
    (VN"yir38",Leaf 0.9  );
    (VN"xir39",Leaf 10.4  );
    (VN"yir39",Leaf 1.0  );
    (VN"xir40",Leaf 11.1  );
    (VN"yir40",Leaf 0.8  );
    (VN"xir41",Leaf 11.7  );
    (VN"xir42",Leaf 13.7  );
    (VN"xir43",Leaf 8.0  );
    (VN"yir43",Leaf 6.7  );
    (VN"xir44",Leaf 8.6  );
    (VN"yir44",Leaf 6.4  );
    (VN"xir45",Leaf 9.0  );
    (VN"yir45",Leaf 6.0  );
    (VN"xir46",Leaf 8.3  );
    (VN"yir46",Leaf 6.5  );
    (VN"xir47",Leaf 8.5  );
    (VN"yir47",Leaf 6.0  );
    (VN"xir48",Leaf 11.2  );
    (VN"yir48",Leaf 1.7  );
    (VN"xir49",Leaf 11.7  );
    (VN"yir49",Leaf 1.2  );
    (VN"xir50",Leaf 12.0  );
    (VN"yir50",Leaf 1.0  );
    (VN"xir51",Leaf 11.6  );
    (VN"xir52",Leaf 11.0  );
    (VN"yir52",Leaf 1.2  );
    (VN"xir53",Leaf 10.8  );
    (VN"yir53",Leaf 1.5  );
    ]
      ;
      points=  [
      ("IR1",(VN"xir1",VN"yir1"));
      ("IR2",(VN"xir2",VN"yir1"));
      ("IR3",(VN"xir3",VN"yir1"));
      ("IR4",(VN"xir4",VN"yir1"));
      ("IR5",(VN"xir5",VN"yir5"));
      ("IR6",(VN"xir6",VN"yir5"));
      ("IR7",(VN"xir7",VN"yir5"));
      ("IR8",(VN"xir8",VN"yir5"));
      ("IR9",(VN"xir9",VN"yir9"));
      ("IR10",(VN"xir10",VN"yir9"));
      ("IR11",(VN"xir11",VN"yir9"));
      ("IR12",(VN"xir12",VN"yir9"));
      ("IR13",(VN"xir13",VN"yir9"));
      ("IR14",(VN"xir14",VN"yir9"));
      ("IR15",(VN"xir15",VN"yir1"));
      ("IR16",(VN"xir16",VN"yir1"));
      ("IR17",(VN"xir17",VN"yir17"));
      ("IR18",(VN"xir18",VN"yir17"));
      ("IR19",(VN"xir19",VN"yir17"));
      ("IR20",(VN"xir20",VN"yir17"));
      ("IR21",(VN"xir21",VN"yir21"));
      ("IR22",(VN"xir22",VN"yir22"));
      ("IR23",(VN"xir23",VN"yir22"));
      ("IR24",(VN"xir24",VN"yir24"));
      ("IR25",(VN"xir25",VN"yir25"));
      ("IR26",(VN"xir26",VN"yir26"));
      ("IR27",(VN"xir27",VN"yir27"));
      ("IR28",(VN"xir28",VN"yir27"));
      ("IR29",(VN"xir29",VN"yir29"));
      ("IR30",(VN"xir30",VN"yir30"));
      ("IR31",(VN"xir31",VN"yir30"));
      ("IR32",(VN"xir32",VN"yir30"));
      ("IR33",(VN"xir33",VN"yir30"));
      ("IR34",(VN"xir34",VN"yir30"));
      ("IR35",(VN"xir35",VN"yir30"));
      ("IR36",(VN"xir36",VN"yir36"));
      ("IR37",(VN"xir37",VN"yir37"));
      ("IR38",(VN"xir38",VN"yir38"));
      ("IR39",(VN"xir39",VN"yir39"));
      ("IR40",(VN"xir40",VN"yir40"));
      ("IR41",(VN"xir41",VN"yir30"));
      ("IR42",(VN"xir42",VN"yir30"));
      ("IR43",(VN"xir43",VN"yir43"));
      ("IR44",(VN"xir44",VN"yir44"));
      ("IR45",(VN"xir45",VN"yir45"));
      ("IR46",(VN"xir46",VN"yir46"));
      ("IR47",(VN"xir47",VN"yir47"));
      ("IR48",(VN"xir48",VN"yir48"));
      ("IR49",(VN"xir49",VN"yir49"));
      ("IR50",(VN"xir50",VN"yir50"));
      ("IR51",(VN"xir51",VN"yir50"));
      ("IR52",(VN"xir52",VN"yir52"));
      ("IR53",(VN"xir53",VN"yir53"));

      
      

   ] ;
      arcs =  [
     
     ("leftArcInLeftLune",("IR23","IR17","IR15"));
     ("rightArcInLeftLune",("IR16","IR18","IR21"));
     ("leftArcInRightLune",("IR21","IR19","IR16"));
     ("rightArcInRightLune",("IR14","IR20","IR24"));

     ("shoulderOnThinLeg",("IR43","IR46","IR47"));
     ("lowerFootOnThinLeg",("IR41","IR40","IR39"));
     ("upperFootOnThinLeg",("IR53","IR52","IR51"));

     ("lowerShoulderOnThickLeg",("IR45","IR44","IR43"));
     ("upperShoulderOnThickLeg",("IR24","IR25","IR26"));
     ("lowerFootOnThickLeg",("IR50","IR49","IR48"));
     ("upperFootOnThickLeg",("IR36","IR37","IR42"));
     
   ];
      paths = [
   ("Left hinge","IR1",["(p)IR9";"(p)IR11";"(p)IR32";"(p)IR30";"(p)IR5"],"");

   ("Lower inter-hinge","IR6",["(p)IR7";"(p)IR33";"(p)IR32"],"");
    ("Upper inter-hinge","IR2",["(p)IR3";"(p)IR12";"(p)IR11"],"");

    ("Middle hinge","IR12",["(p)IR14";"(p)IR16";"(p)IR4";"(p)IR22";"(p)IR23";
                            "(p)IR28";"(p)IR27";"(p)IR8";"(p)IR35";"(p)IR33";
    ],"");

    ("Left lune","IR23",["(a)leftArcInLeftLune";"(p)IR15";"(p)IR16";"(a)rightArcInLeftLune";"(p)IR21";"(p)IR23"],"");
    ("Right lune","IR21",["(a)leftArcInRightLune";"(p)IR16";"(p)IR14";"(a)rightArcInRightLune";"(p)IR24";"(p)IR21"],"");
    ("Filler","IR21",["(p)IR24";"(p)IR43";"(p)IR28";"(p)IR23"],"");

     ("Thin leg","IR28",[
        "(p)IR43";"(a)shoulderOnThinLeg";"(p)IR47";"(p)IR53";"(a)upperFootOnThinLeg";"(p)IR51";"(p)IR50";
        "(p)IR41";"(a)lowerFootOnThinLeg";"(p)IR39";"(p)IR29";"(p)IR28"],"");

     ("Thick leg","IR43",[
        "(p)IR24";"(a)upperShoulderOnThickLeg";"(p)IR26";"(p)IR36";"(a)upperFootOnThickLeg";"(p)IR42";"(p)IR41";
        "(p)IR50";"(a)lowerFootOnThickLeg";"(p)IR48";"(p)IR45";"(a)lowerShoulderOnThickLeg";"(p)IR43"],"");
      

 ];
   } ;;

let all = [env_for_b;env_for_r;env_for_ir] ;;
let env_for_nl = Legacy_environment.constructor 
   {
      letter_name = "";
      recipient = ap;
      value_definitions = [];
      points= [];
      arcs = [];
      paths = [];
   } ;;

(*


Legacy_environment.write env_for_a ;;

*)

end ;;

let all = Private.all ;;