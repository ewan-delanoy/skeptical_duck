(*

#use"lib/Text_editing/Pgfmath_writer/pgfmath_types.ml";;

*)

type variable_name = VN of string ;;

type variable_definition =
    Leaf of float 
   |AbscissaOnNonhorizontalLine of (variable_name * variable_name) * (variable_name * variable_name) * variable_name
   |CompleteParallelogram of variable_name * variable_name * variable_name ;;

type mover_in_path = To_point of string |Along_arc of string;;

type unnamed_point = UPo of (variable_name * variable_name) * (float * float) ;;
type unnamed_arc = UA of (string * string * string) * (float * float *float);; 
type unnamed_path = {starting_point: string; moves: mover_in_path list; color: string option} ;;
    
type internal_environment = { 
   internal_letter_name : string ;
   internal_receiver : Absolute_path.t ;
   internal_values :  (variable_name * (variable_definition * float)) list ;
   internal_points : (string * unnamed_point) list ;
   internal_arcs : (string * unnamed_arc) list ; 
   internal_paths : (string * unnamed_path) list ; 
}  ;; 

type axis_coordinate = X | Y ;;

type medium_variable_definition =
    Loaf of float 
   |Ab of int * int * int (* for a deduced Abscissa on a non-horizontal line*)
   |Pa of axis_coordinate * int * int * int (* for a completed Parallelogram *)
   |Re of axis_coordinate * int (* for a repeated coordinate *);;
