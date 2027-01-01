(*

#use"lib/Text_editing/Pgfmath_writer/pgfmath_collected_examples.ml";;

*)



open Pgfmath_types ;;

type constructor_argument = Pgfmath_environment.constructor_argument = {
   letter_name : string ;
   recipient : Absolute_path.t ;
   total_number_of_points : int ;
   unified_points : ((axis_coordinate * int) * reunited_variable_description) list ;
   arcs : (string * (string * string * string)) list;
   paths : (string * string * string list * string) list ;
} ;;

let all_constructors = [] ;;
let all_environments = [] ;;

let ap = Absolute_path.of_string "~/Teuliou/LaTeX/Skeudennou_gant_Tikz/Brouilhedou/Lizherennou/lizherenneg.tex" ;;


(* Code for letter B *)





let constructor_for_b = 
   {
      letter_name = "B";
      recipient = (Absolute_path.of_string "~/Teuliou/LaTeX/Skeudennou_gant_Tikz/Brouilhedou/Lizherennou/lizherenneg.tex") ;
      total_number_of_points = 43;
      unified_points = [
         (( X , 1 ),( Non_repeat (Leaf 1.80 ))) ;
         (( Y , 1 ),( Non_repeat (Leaf 11.00 ))) ;
         (( X , 2 ),( Non_repeat (Leaf 3.90 ))) ;
         (( X , 3 ),( Non_repeat (Leaf 4.30 ))) ;
         (( X , 4 ),( Non_repeat (Leaf 5.10 ))) ;
         (( X , 5 ),( Non_repeat (Leaf 7.40 ))) ;
         (( X , 6 ),( Non_repeat (Leaf 2.70 ))) ;
         (( Y , 6 ),( Non_repeat (Leaf 10.50 ))) ;
         (( X , 7 ),( Non_repeat (Leaf 3.40 ))) ;
         (( X , 11 ),( Non_repeat (Leaf 6.50 ))) ;
         (( X , 12 ),( Non_repeat (Leaf 7.30 ))) ;
         (( X , 13 ),( Non_repeat (Leaf 8.70 ))) ;
         (( Y , 13 ),( Non_repeat (Leaf 8.90 ))) ;
         (( X , 14 ),( Non_repeat (Leaf 9.40 ))) ;
         (( X , 15 ),( Non_repeat (Leaf 8.00 ))) ;
         (( Y , 15 ),( Non_repeat (Leaf 8.50 ))) ;
         (( X , 16 ),( Non_repeat (Leaf 8.50 ))) ;
         (( Y , 17 ),( Non_repeat (Leaf 6.50 ))) ;
         (( X , 18 ),( Non_repeat (Leaf 6.90 ))) ;
         (( X , 19 ),( Non_repeat (Leaf 7.60 ))) ;
         (( Y , 19 ),( Non_repeat (Leaf 6.50 ))) ;
         (( X , 20 ),( Non_repeat (Leaf 8.10 ))) ;
         (( Y , 20 ),( Non_repeat (Leaf 6.30 ))) ;
         (( Y , 21 ),( Non_repeat (Leaf 6.00 ))) ;
         (( X , 22 ),( Non_repeat (Leaf 6.80 ))) ;
         (( X , 23 ),( Non_repeat (Leaf 7.40 ))) ;
         (( X , 24 ),( Non_repeat (Leaf 7.90 ))) ;
         (( X , 25 ),( Non_repeat (Leaf 9.40 ))) ;
         (( Y , 25 ),( Non_repeat (Leaf 3.60 ))) ;
         (( X , 26 ),( Non_repeat (Leaf 10.20 ))) ;
         (( X , 27 ),( Non_repeat (Leaf 8.40 ))) ;
         (( Y , 27 ),( Non_repeat (Leaf 2.50 ))) ;
         (( X , 28 ),( Non_repeat (Leaf 9.10 ))) ;
         (( Y , 28 ),( Non_repeat (Leaf 3.60 ))) ;
         (( Y , 29 ),( Non_repeat (Leaf 1.50 ))) ;
         (( Y , 30 ),( Non_repeat (Leaf 1.30 ))) ;
         (( Y , 32 ),( Non_repeat (Leaf 1.60 ))) ;
         (( X , 33 ),( Non_repeat (Leaf 8.20 ))) ;
         (( Y , 33 ),( Non_repeat (Leaf 1.20 ))) ;
         (( X , 34 ),( Non_repeat (Leaf 2.20 ))) ;
         (( Y , 34 ),( Non_repeat (Leaf 1.00 ))) ;
         (( X , 35 ),( Non_repeat (Leaf 3.00 ))) ;
         (( X , 36 ),( Non_repeat (Leaf 1.60 ))) ;
         (( Y , 36 ),( Non_repeat (Leaf 0.70 ))) ;
         (( X , 37 ),( Non_repeat (Leaf 3.90 ))) ;
         (( X , 39 ),( Non_repeat (Leaf 8.00 ))) ;
         (( X , 42 ),( Non_repeat (Leaf 7.20 ))) ;
         (( Y , 2 ),( Repeat ( Y , 1 ))) ;
         (( Y , 3 ),( Repeat ( Y , 1 ))) ;
         (( Y , 4 ),( Repeat ( Y , 1 ))) ;
         (( Y , 5 ),( Repeat ( Y , 1 ))) ;
         (( Y , 7 ),( Repeat ( Y , 6 ))) ;
         (( X , 8 ),( Repeat ( X , 2 ))) ;
         (( Y , 8 ),( Repeat ( Y , 6 ))) ;
         (( X , 9 ),( Repeat ( X , 3 ))) ;
         (( Y , 9 ),( Repeat ( Y , 6 ))) ;
         (( X , 10 ),( Repeat ( X , 4 ))) ;
         (( Y , 10 ),( Repeat ( Y , 6 ))) ;
         (( Y , 11 ),( Repeat ( Y , 6 ))) ;
         (( Y , 12 ),( Repeat ( Y , 6 ))) ;
         (( Y , 14 ),( Repeat ( Y , 13 ))) ;
         (( Y , 16 ),( Repeat ( Y , 15 ))) ;
         (( X , 17 ),( Repeat ( X , 4 ))) ;
         (( Y , 18 ),( Repeat ( Y , 17 ))) ;
         (( X , 21 ),( Repeat ( X , 4 ))) ;
         (( Y , 22 ),( Repeat ( Y , 21 ))) ;
         (( Y , 23 ),( Repeat ( Y , 21 ))) ;
         (( Y , 24 ),( Repeat ( Y , 21 ))) ;
         (( Y , 26 ),( Repeat ( Y , 25 ))) ;
         (( X , 29 ),( Repeat ( X , 7 ))) ;
         (( X , 30 ),( Repeat ( X , 2 ))) ;
         (( X , 31 ),( Repeat ( X , 3 ))) ;
         (( Y , 31 ),( Repeat ( Y , 30 ))) ;
         (( X , 32 ),( Repeat ( X , 4 ))) ;
         (( Y , 35 ),( Repeat ( Y , 34 ))) ;
         (( Y , 37 ),( Repeat ( Y , 36 ))) ;
         (( X , 38 ),( Repeat ( X , 3 ))) ;
         (( Y , 38 ),( Repeat ( Y , 36 ))) ;
         (( Y , 39 ),( Repeat ( Y , 36 ))) ;
         (( X , 40 ),( Repeat ( X , 4 ))) ;
         (( Y , 40 ),( Repeat ( Y , 36 ))) ;
         (( X , 41 ),( Repeat ( X , 4 ))) ;
         (( Y , 41 ),( Repeat ( Y , 33 ))) ;
         (( Y , 42 ),( Repeat ( Y , 33 ))) ;
         (( X , 43 ),( Repeat ( X , 42 ))) ;
         (( Y , 43 ),( Repeat ( Y , 36 ))) ;
      ];
      arcs = [
         ("leftArcInLeftUpperLune",("B18","B15","B11")) ;
         ("rightArcInLeftUpperLune",("B12","B16","B19")) ;
         ("leftArcInRightUpperLune",("B19","B13","B12")) ;
         ("rightArcInRightUpperLune",("B5","B14","B20")) ;
         ("leftArcInLeftLowerLune",("B32","B27","B22")) ;
         ("rightArcInLeftLowerLune",("B23","B28","B42")) ;
         ("leftArcInRightLowerLune",("B33","B25","B24")) ;
         ("rightArcInRightLowerLune",("B24","B26","B39")) ;
      ];
      paths = [
         ("The hinge","B36",["(p)B37";"(p)B2";"(p)B1";"(p)B6";"(p)B7";"(p)B29";"(p)B35";"(p)B34"],"") ;
         ("Lower inter-hinge","B37",["(p)B38";"(p)B31";"(p)B30"],"") ;
         ("Upper inter-hinge","B8",["(p)B9";"(p)B3";"(p)B2"],"") ;
         ("Middle hinge","B38",["(p)B40";"(p)B4";"(p)B3"],"") ;
         ("Upper plank","B10",["(p)B12";"(p)B5";"(p)B4"],"") ;
         ("Middle plank","B21",["(p)B24";"(p)B20";"(p)B19";"(p)B18";"(p)B17"],"") ;
         ("Lower plank","B40",["(p)B39";"(p)B33";"(p)B41"],"") ;
         ("Left upper lune","B18",["(a)leftArcInLeftUpperLune";"(p)B11";"(p)B12";"(a)rightArcInLeftUpperLune";"(p)B19";"(p)B18"],"") ;
         ("Right upper lune","B19",["(a)leftArcInRightUpperLune";"(p)B12";"(p)B5";"(a)rightArcInRightUpperLune";"(p)B20";"(p)B19"],"") ;
         ("Left lower lune","B40",["(p)B32";"(a)leftArcInLeftLowerLune";"(p)B22";"(p)B23";"(a)rightArcInLeftLowerLune";"(p)B42";"(p)B43"],"") ;
         ("Right lower lune","B33",["(a)leftArcInRightLowerLune";"(p)B24";"(a)rightArcInRightLowerLune";"(p)B39";"(p)B33"],"") ;
      ];
   } ;;


let env_for_b = Pgfmath_environment.constructor constructor_for_b  ;;





(* End of code for letter B *)

(* Code for letter R *)





let constructor_for_r = 
   {
      letter_name = "R";
      recipient = (Absolute_path.of_string "~/Teuliou/LaTeX/Skeudennou_gant_Tikz/Brouilhedou/Lizherennou/lizherenneg.tex") ;
      total_number_of_points = 43;
      unified_points = [
         (( X , 1 ),( Non_repeat (Leaf 0.50 ))) ;
         (( Y , 1 ),( Non_repeat (Leaf 11.60 ))) ;
         (( X , 2 ),( Non_repeat (Leaf 3.80 ))) ;
         (( X , 3 ),( Non_repeat (Leaf 5.80 ))) ;
         (( X , 4 ),( Non_repeat (Leaf 1.90 ))) ;
         (( Y , 4 ),( Non_repeat (Leaf 11.20 ))) ;
         (( X , 5 ),( Non_repeat (Leaf 2.50 ))) ;
         (( X , 6 ),( Non_repeat (Leaf 4.00 ))) ;
         (( X , 8 ),( Non_repeat (Leaf 5.40 ))) ;
         (( X , 9 ),( Non_repeat (Leaf 6.20 ))) ;
         (( X , 10 ),( Non_repeat (Leaf 7.00 ))) ;
         (( Y , 10 ),( Non_repeat (Leaf 8.40 ))) ;
         (( X , 11 ),( Non_repeat (Leaf 7.40 ))) ;
         (( X , 12 ),( Non_repeat (Leaf 8.10 ))) ;
         (( X , 13 ),( Non_repeat (Leaf 8.80 ))) ;
         (( Y , 14 ),( Non_repeat (Leaf 5.80 ))) ;
         (( X , 16 ),( Non_repeat (Leaf 6.70 ))) ;
         (( Y , 16 ),( Non_repeat (Leaf 6.00 ))) ;
         (( X , 17 ),( Non_repeat (Leaf 6.85 ))) ;
         (( Y , 17 ),( Non_repeat (Leaf 5.60 ))) ;
         (( X , 18 ),( Non_repeat (Leaf 7.20 ))) ;
         (( Y , 18 ),( Non_repeat (Leaf 5.40 ))) ;
         (( X , 19 ),( Non_repeat (Leaf 7.40 ))) ;
         (( Y , 19 ),( Non_repeat (Leaf 5.10 ))) ;
         (( X , 22 ),( Non_repeat (Leaf 6.10 ))) ;
         (( X , 23 ),( Non_repeat (Leaf 6.70 ))) ;
         (( X , 24 ),( Non_repeat (Leaf 9.40 ))) ;
         (( Y , 24 ),( Non_repeat (Leaf 1.00 ))) ;
         (( X , 25 ),( Non_repeat (Leaf 10.00 ))) ;
         (( X , 26 ),( Non_repeat (Leaf 1.80 ))) ;
         (( Y , 26 ),( Non_repeat (Leaf 0.60 ))) ;
         (( X , 30 ),( Non_repeat (Leaf 10.00 ))) ;
         (( Y , 30 ),( Non_repeat (Leaf 0.40 ))) ;
         (( X , 31 ),( Non_repeat (Leaf 10.50 ))) ;
         (( Y , 31 ),( Non_repeat (Leaf 0.50 ))) ;
         (( X , 32 ),( Non_repeat (Leaf 0.50 ))) ;
         (( Y , 32 ),( Non_repeat (Leaf 0.00 ))) ;
         (( X , 35 ),( Non_repeat (Leaf 5.60 ))) ;
         (( X , 36 ),( Non_repeat (Leaf 9.40 ))) ;
         (( X , 37 ),( Non_repeat (Leaf 11.40 ))) ;
         (( X , 40 ),( Non_repeat (Leaf 9.00 ))) ;
         (( Y , 40 ),( Non_repeat (Leaf 0.80 ))) ;
         (( X , 41 ),( Non_repeat (Leaf 8.60 ))) ;
         (( Y , 41 ),( Non_repeat (Leaf 0.50 ))) ;
         (( X , 42 ),( Non_repeat (Leaf 9.40 ))) ;
         (( X , 43 ),( Non_repeat (Leaf 8.90 ))) ;
         (( Y , 43 ),( Non_repeat (Leaf 0.10 ))) ;
         (( Y , 2 ),( Repeat ( Y , 1 ))) ;
         (( Y , 3 ),( Repeat ( Y , 1 ))) ;
         (( Y , 5 ),( Repeat ( Y , 4 ))) ;
         (( Y , 6 ),( Repeat ( Y , 4 ))) ;
         (( X , 7 ),( Repeat ( X , 2 ))) ;
         (( Y , 7 ),( Repeat ( Y , 4 ))) ;
         (( Y , 8 ),( Repeat ( Y , 4 ))) ;
         (( Y , 9 ),( Repeat ( Y , 4 ))) ;
         (( Y , 11 ),( Repeat ( Y , 10 ))) ;
         (( Y , 12 ),( Repeat ( Y , 10 ))) ;
         (( Y , 13 ),( Repeat ( Y , 10 ))) ;
         (( X , 14 ),( Repeat ( X , 2 ))) ;
         (( X , 15 ),( Repeat ( X , 8 ))) ;
         (( Y , 15 ),( Repeat ( Y , 14 ))) ;
         (( X , 20 ),( Repeat ( X , 2 ))) ;
         (( Y , 20 ),( Repeat ( Y , 19 ))) ;
         (( X , 21 ),( Repeat ( X , 8 ))) ;
         (( Y , 21 ),( Repeat ( Y , 19 ))) ;
         (( Y , 22 ),( Repeat ( Y , 19 ))) ;
         (( Y , 23 ),( Repeat ( Y , 19 ))) ;
         (( Y , 25 ),( Repeat ( Y , 24 ))) ;
         (( X , 27 ),( Repeat ( X , 5 ))) ;
         (( Y , 27 ),( Repeat ( Y , 26 ))) ;
         (( X , 28 ),( Repeat ( X , 6 ))) ;
         (( Y , 28 ),( Repeat ( Y , 26 ))) ;
         (( X , 29 ),( Repeat ( X , 2 ))) ;
         (( Y , 29 ),( Repeat ( Y , 26 ))) ;
         (( X , 33 ),( Repeat ( X , 5 ))) ;
         (( Y , 33 ),( Repeat ( Y , 32 ))) ;
         (( X , 34 ),( Repeat ( X , 6 ))) ;
         (( Y , 34 ),( Repeat ( Y , 32 ))) ;
         (( Y , 35 ),( Repeat ( Y , 32 ))) ;
         (( Y , 36 ),( Repeat ( Y , 32 ))) ;
         (( Y , 37 ),( Repeat ( Y , 32 ))) ;
         (( X , 38 ),( Repeat ( X , 5 ))) ;
         (( Y , 38 ),( Repeat ( Y , 1 ))) ;
         (( X , 39 ),( Repeat ( X , 6 ))) ;
         (( Y , 39 ),( Repeat ( Y , 1 ))) ;
         (( Y , 42 ),( Repeat ( Y , 41 ))) ;
      ];
      arcs = [
         ("leftArcInLeftLune",("R15","R10","R8")) ;
         ("rightArcInLeftLune",("R9","R11","R16")) ;
         ("leftArcInRightLune",("R16","R12","R9")) ;
         ("rightArcInRightLune",("R3","R13","R17")) ;
         ("lowerFootOnThinLeg",("R36","R43","R41")) ;
         ("upperFootOnThinLeg",("R40","R42","R30")) ;
         ("shoulderOnThickLeg",("R17","R18","R19")) ;
         ("lowerFootOnThickLeg",("R37","R30","R24")) ;
         ("upperFootOnThickLeg",("R25","R31","R37")) ;
      ];
      paths = [
         ("Left hinge","R1",["(p)R38";"(p)R33";"(p)R32";"(p)R26";"(p)R4"],"") ;
         ("Lower inter-hinge","R28",["(p)R27";"(p)R33";"(p)R34"],"") ;
         ("Upper inter-hinge","R5",["(p)R6";"(p)R39";"(p)R38"],"") ;
         ("Middle hinge","R2",["(p)R29";"(p)R35";"(p)R34";"(p)R39"],"") ;
         ("Upper plank","R2",["(p)R3";"(p)R8";"(p)R7"],"") ;
         ("Middle plank","R14",["(p)R15";"(p)R21";"(p)R20"],"") ;
         ("Thick leg","R15",["(a)shoulderOnThickLeg";"(p)R19";"(p)R25";"(a)upperFootOnThickLeg";"(p)R37";"(a)lowerFootOnThickLeg";"(p)R24";"(p)R23";"(p)R22";"(p)R21";"(p)R15"],"") ;
         ("Thin leg","R21",["(p)R22";"(p)R40";"(a)upperFootOnThinLeg";"(p)R30";"(p)R37";"(p)R36";"(a)lowerFootOnThinLeg";"(p)R41";"(p)R21"],"") ;
         ("Left lune","R15",["(a)leftArcInLeftLune";"(p)R8";"(p)R3";"(p)R9";"(a)rightArcInLeftLune";"(p)R16";"(p)R15"],"") ;
         ("Right lune","R16",["(a)leftArcInRightLune";"(p)R9";"(p)R3";"(a)rightArcInRightLune";"(p)R17";"(p)R15";"(p)R16"],"") ;
      ];
   } ;;


let env_for_r = Pgfmath_environment.constructor constructor_for_r  ;;





(* End of code for letter R *)


(* Code for letter IR *)





let constructor_for_ir = 
   {
      letter_name = "IR";
      recipient = (Absolute_path.of_string "~/Teuliou/LaTeX/Skeudennou_gant_Tikz/Brouilhedou/Lizherennou/lizherenneg.tex") ;
      total_number_of_points = 53;
      unified_points = [
         (( X , 1 ),( Non_repeat (Leaf 4.60 ))) ;
         (( Y , 1 ),( Non_repeat (Leaf 13.50 ))) ;
         (( X , 2 ),( Non_repeat (Leaf 5.10 ))) ;
         (( X , 3 ),( Non_repeat (Leaf 5.70 ))) ;
         (( X , 4 ),( Non_repeat (Leaf 7.10 ))) ;
         (( X , 5 ),( Non_repeat (Leaf 2.20 ))) ;
         (( Y , 5 ),( Non_repeat (Leaf 1.10 ))) ;
         (( X , 6 ),( Non_repeat (CompleteParallelogram((VN "xir2"),(VN "xir1"),(VN "xir5"))))) ;
         (( X , 7 ),( Non_repeat (CompleteParallelogram((VN "xir3"),(VN "xir1"),(VN "xir5"))))) ;
         (( X , 8 ),( Non_repeat (CompleteParallelogram((VN "xir4"),(VN "xir1"),(VN "xir5"))))) ;
         (( X , 9 ),( Non_repeat (Leaf 3.00 ))) ;
         (( Y , 9 ),( Non_repeat (Leaf 14.10 ))) ;
         (( X , 10 ),( Non_repeat (AbscissaOnNonhorizontalLine(((VN "xir1"),(VN "yir1")),((VN "xir5"),(VN "yir5")),(VN "yir9"))))) ;
         (( X , 11 ),( Non_repeat (AbscissaOnNonhorizontalLine(((VN "xir2"),(VN "yir1")),((VN "xir6"),(VN "yir5")),(VN "yir9"))))) ;
         (( X , 12 ),( Non_repeat (AbscissaOnNonhorizontalLine(((VN "xir3"),(VN "yir1")),((VN "xir7"),(VN "yir5")),(VN "yir9"))))) ;
         (( X , 13 ),( Non_repeat (AbscissaOnNonhorizontalLine(((VN "xir4"),(VN "yir1")),((VN "xir8"),(VN "yir5")),(VN "yir9"))))) ;
         (( X , 14 ),( Non_repeat (Leaf 10.40 ))) ;
         (( X , 15 ),( Non_repeat (Leaf 8.90 ))) ;
         (( X , 16 ),( Non_repeat (Leaf 9.40 ))) ;
         (( X , 17 ),( Non_repeat (Leaf 10.40 ))) ;
         (( Y , 17 ),( Non_repeat (Leaf 10.30 ))) ;
         (( X , 18 ),( Non_repeat (Leaf 10.90 ))) ;
         (( X , 19 ),( Non_repeat (Leaf 11.50 ))) ;
         (( X , 20 ),( Non_repeat (Leaf 12.50 ))) ;
         (( X , 21 ),( Non_repeat (Leaf 9.40 ))) ;
         (( Y , 21 ),( Non_repeat (Leaf 7.50 ))) ;
         (( Y , 22 ),( Non_repeat (Leaf 7.30 ))) ;
         (( X , 22 ),( Non_repeat (AbscissaOnNonhorizontalLine(((VN "xir4"),(VN "yir1")),((VN "xir8"),(VN "yir5")),(VN "yir22"))))) ;
         (( X , 23 ),( Non_repeat (Leaf 8.40 ))) ;
         (( X , 24 ),( Non_repeat (Leaf 9.40 ))) ;
         (( Y , 24 ),( Non_repeat (Leaf 7.10 ))) ;
         (( X , 25 ),( Non_repeat (Leaf 9.90 ))) ;
         (( Y , 25 ),( Non_repeat (Leaf 6.80 ))) ;
         (( X , 26 ),( Non_repeat (Leaf 10.20 ))) ;
         (( Y , 26 ),( Non_repeat (Leaf 6.50 ))) ;
         (( Y , 27 ),( Non_repeat (Leaf 6.60 ))) ;
         (( X , 27 ),( Non_repeat (AbscissaOnNonhorizontalLine(((VN "xir4"),(VN "yir1")),((VN "xir8"),(VN "yir5")),(VN "yir27"))))) ;
         (( X , 28 ),( Non_repeat (Leaf 7.50 ))) ;
         (( X , 29 ),( Non_repeat (Leaf 7.90 ))) ;
         (( Y , 29 ),( Non_repeat (Leaf 6.20 ))) ;
         (( X , 30 ),( Non_repeat (Leaf 0.20 ))) ;
         (( Y , 30 ),( Non_repeat (Leaf 0.70 ))) ;
         (( X , 31 ),( Non_repeat (AbscissaOnNonhorizontalLine(((VN "xir1"),(VN "yir1")),((VN "xir5"),(VN "yir5")),(VN "yir30"))))) ;
         (( X , 32 ),( Non_repeat (AbscissaOnNonhorizontalLine(((VN "xir2"),(VN "yir1")),((VN "xir6"),(VN "yir5")),(VN "yir30"))))) ;
         (( X , 33 ),( Non_repeat (AbscissaOnNonhorizontalLine(((VN "xir3"),(VN "yir1")),((VN "xir7"),(VN "yir5")),(VN "yir30"))))) ;
         (( X , 34 ),( Non_repeat (AbscissaOnNonhorizontalLine(((VN "xir4"),(VN "yir1")),((VN "xir8"),(VN "yir5")),(VN "yir30"))))) ;
         (( X , 35 ),( Non_repeat (Leaf 6.40 ))) ;
         (( X , 36 ),( Non_repeat (Leaf 12.30 ))) ;
         (( Y , 36 ),( Non_repeat (Leaf 1.80 ))) ;
         (( X , 37 ),( Non_repeat (Leaf 12.70 ))) ;
         (( Y , 37 ),( Non_repeat (Leaf 1.20 ))) ;
         (( X , 38 ),( Non_repeat (Leaf 13.60 ))) ;
         (( Y , 38 ),( Non_repeat (Leaf 0.90 ))) ;
         (( X , 39 ),( Non_repeat (Leaf 10.40 ))) ;
         (( Y , 39 ),( Non_repeat (Leaf 1.00 ))) ;
         (( X , 40 ),( Non_repeat (Leaf 11.10 ))) ;
         (( Y , 40 ),( Non_repeat (Leaf 0.80 ))) ;
         (( X , 41 ),( Non_repeat (Leaf 11.70 ))) ;
         (( X , 42 ),( Non_repeat (Leaf 13.70 ))) ;
         (( X , 43 ),( Non_repeat (Leaf 8.00 ))) ;
         (( Y , 43 ),( Non_repeat (Leaf 6.70 ))) ;
         (( X , 44 ),( Non_repeat (Leaf 8.60 ))) ;
         (( Y , 44 ),( Non_repeat (Leaf 6.40 ))) ;
         (( X , 45 ),( Non_repeat (Leaf 9.00 ))) ;
         (( Y , 45 ),( Non_repeat (Leaf 6.00 ))) ;
         (( X , 46 ),( Non_repeat (Leaf 8.30 ))) ;
         (( Y , 46 ),( Non_repeat (Leaf 6.50 ))) ;
         (( X , 47 ),( Non_repeat (Leaf 8.50 ))) ;
         (( Y , 47 ),( Non_repeat (Leaf 6.00 ))) ;
         (( X , 48 ),( Non_repeat (Leaf 11.20 ))) ;
         (( Y , 48 ),( Non_repeat (Leaf 1.70 ))) ;
         (( X , 49 ),( Non_repeat (Leaf 11.70 ))) ;
         (( Y , 49 ),( Non_repeat (Leaf 1.20 ))) ;
         (( X , 50 ),( Non_repeat (Leaf 12.00 ))) ;
         (( Y , 50 ),( Non_repeat (Leaf 1.00 ))) ;
         (( X , 51 ),( Non_repeat (Leaf 11.60 ))) ;
         (( X , 52 ),( Non_repeat (Leaf 11.00 ))) ;
         (( Y , 52 ),( Non_repeat (Leaf 1.20 ))) ;
         (( X , 53 ),( Non_repeat (Leaf 10.80 ))) ;
         (( Y , 53 ),( Non_repeat (Leaf 1.50 ))) ;
         (( Y , 2 ),( Repeat ( Y , 1 ))) ;
         (( Y , 3 ),( Repeat ( Y , 1 ))) ;
         (( Y , 4 ),( Repeat ( Y , 1 ))) ;
         (( Y , 6 ),( Repeat ( Y , 5 ))) ;
         (( Y , 7 ),( Repeat ( Y , 5 ))) ;
         (( Y , 8 ),( Repeat ( Y , 5 ))) ;
         (( Y , 10 ),( Repeat ( Y , 9 ))) ;
         (( Y , 11 ),( Repeat ( Y , 9 ))) ;
         (( Y , 12 ),( Repeat ( Y , 9 ))) ;
         (( Y , 13 ),( Repeat ( Y , 9 ))) ;
         (( Y , 14 ),( Repeat ( Y , 9 ))) ;
         (( Y , 15 ),( Repeat ( Y , 1 ))) ;
         (( Y , 16 ),( Repeat ( Y , 1 ))) ;
         (( Y , 18 ),( Repeat ( Y , 17 ))) ;
         (( Y , 19 ),( Repeat ( Y , 17 ))) ;
         (( Y , 20 ),( Repeat ( Y , 17 ))) ;
         (( Y , 23 ),( Repeat ( Y , 22 ))) ;
         (( Y , 28 ),( Repeat ( Y , 27 ))) ;
         (( Y , 31 ),( Repeat ( Y , 30 ))) ;
         (( Y , 32 ),( Repeat ( Y , 30 ))) ;
         (( Y , 33 ),( Repeat ( Y , 30 ))) ;
         (( Y , 34 ),( Repeat ( Y , 30 ))) ;
         (( Y , 35 ),( Repeat ( Y , 30 ))) ;
         (( Y , 41 ),( Repeat ( Y , 30 ))) ;
         (( Y , 42 ),( Repeat ( Y , 30 ))) ;
         (( Y , 51 ),( Repeat ( Y , 50 ))) ;
      ];
      arcs = [
         ("leftArcInLeftLune",("IR23","IR17","IR15")) ;
         ("rightArcInLeftLune",("IR16","IR18","IR21")) ;
         ("leftArcInRightLune",("IR21","IR19","IR16")) ;
         ("rightArcInRightLune",("IR14","IR20","IR24")) ;
         ("shoulderOnThinLeg",("IR43","IR46","IR47")) ;
         ("lowerFootOnThinLeg",("IR41","IR40","IR39")) ;
         ("upperFootOnThinLeg",("IR53","IR52","IR51")) ;
         ("lowerShoulderOnThickLeg",("IR45","IR44","IR43")) ;
         ("upperShoulderOnThickLeg",("IR24","IR25","IR26")) ;
         ("lowerFootOnThickLeg",("IR50","IR49","IR48")) ;
         ("upperFootOnThickLeg",("IR36","IR37","IR42")) ;
      ];
      paths = [
         ("Left hinge","IR1",["(p)IR9";"(p)IR11";"(p)IR32";"(p)IR30";"(p)IR5"],"") ;
         ("Lower inter-hinge","IR6",["(p)IR7";"(p)IR33";"(p)IR32"],"") ;
         ("Upper inter-hinge","IR2",["(p)IR3";"(p)IR12";"(p)IR11"],"") ;
         ("Middle hinge","IR12",["(p)IR14";"(p)IR16";"(p)IR4";"(p)IR22";"(p)IR23";"(p)IR28";"(p)IR27";"(p)IR8";"(p)IR35";"(p)IR33"],"") ;
         ("Left lune","IR23",["(a)leftArcInLeftLune";"(p)IR15";"(p)IR16";"(a)rightArcInLeftLune";"(p)IR21";"(p)IR23"],"") ;
         ("Right lune","IR21",["(a)leftArcInRightLune";"(p)IR16";"(p)IR14";"(a)rightArcInRightLune";"(p)IR24";"(p)IR21"],"") ;
         ("Filler","IR21",["(p)IR24";"(p)IR43";"(p)IR28";"(p)IR23"],"") ;
         ("Thin leg","IR28",["(p)IR43";"(a)shoulderOnThinLeg";"(p)IR47";"(p)IR53";"(a)upperFootOnThinLeg";"(p)IR51";"(p)IR50";"(p)IR41";"(a)lowerFootOnThinLeg";"(p)IR39";"(p)IR29";"(p)IR28"],"") ;
         ("Thick leg","IR43",["(p)IR24";"(a)upperShoulderOnThickLeg";"(p)IR26";"(p)IR36";"(a)upperFootOnThickLeg";"(p)IR42";"(p)IR41";"(p)IR50";"(a)lowerFootOnThickLeg";"(p)IR48";"(p)IR45";"(a)lowerShoulderOnThickLeg";"(p)IR43"],"") ;
      ];
   } ;;


let env_for_ir = Pgfmath_environment.constructor constructor_for_ir  ;;





(* End of code for letter IR *)   

let env_for_b = Pgfmath_environment.constructor constructor_for_b ;;   

let env_for_r = Pgfmath_environment.constructor constructor_for_r ;;   

let env_for_ir =Pgfmath_environment.constructor constructor_for_ir ;;   

let all_constructors = [constructor_for_b;constructor_for_r;constructor_for_ir] ;;
let all_environments = [env_for_b;env_for_r;env_for_ir] ;;

(* Code for letter NL *)
let constructor_for_nl = Pgfmath_environment.constructor 
   {
      letter_name = "NL";
      recipient = ap;
      total_number_of_points=0;
      unified_points= [];
      arcs = [];
      paths = [];
   } ;;

(* End of code for letter NL *)

(* This comment might be the end of a commented out code paragraph *)   