(*

#use"lib/Text_editing/Pgfmath_writer/pgfmath_types.ml";;

*)

type variable_name = VN of string ;;

type variable_definition =
    Leaf of float 
   |Sum of variable_name list 
   |Substract of variable_name * variable_name
   |Dot of float * variable_name 
   |OrdinateOnNonhorizontalLine of (variable_name * variable_name) * (variable_name * variable_name) * variable_name
   |CompleteParallelogram of variable_name * variable_name * variable_name ;;

type mover_in_path = To_point of string |Along_arc of string;;

type unnamed_point = UPo of (variable_name * variable_name) * (float * float) ;;
type unnamed_arc = UA of (string * string * string) * (float * float *float);; 
type unnamed_path = {starting_point: string; moves: mover_in_path list; color: string option} ;;
    