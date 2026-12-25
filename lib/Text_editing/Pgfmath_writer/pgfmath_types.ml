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
    
type constructor_argument = {
   name_of_letter : string ;
   recipient : Absolute_path.t ;
   value_definitions : (variable_name * variable_definition) list;
   pooints : (string * (variable_name * variable_name)) list ;
   aarcs : (string * (string * string * string)) list;
   paaths : (string * string * string list * string) list ;
} ;;

type axis_coordinate = X | Y ;;

type constructor_alternative_argument = {
   alt_name_of_letter : string ;
   alt_recipient : Absolute_path.t ;
   alt_value_definitions : ((axis_coordinate * int) * variable_definition) list;
   alt_pooints : (string * (variable_name * variable_name)) list ;
   alt_aarcs : (string * (string * string * string)) list;
   alt_paaths : (string * string * string list * string) list ;
} ;;