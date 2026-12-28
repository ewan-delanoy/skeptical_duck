(*

#use"lib/Text_editing/Pgfmath_writer/pgfmath_collected_examples.ml";;

*)



open Pgfmath_types ;;

type constructor_argument = Pgfmath_environment.constructor_argument = {
   letter_name : string ;
   recipient : Absolute_path.t ;
   value_definitions : ((axis_coordinate * int) * variable_definition) list;
   points : (int * ((axis_coordinate * int) * (axis_coordinate * int))) list ;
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
      value_definitions = [
         ( ( X , 1 ) , (Leaf 1.80 ) ) ;
         ( ( Y , 1 ) , (Leaf 11.00 ) ) ;
         ( ( X , 2 ) , (Leaf 3.90 ) ) ;
         ( ( X , 3 ) , (Leaf 4.30 ) ) ;
         ( ( X , 4 ) , (Leaf 5.10 ) ) ;
         ( ( X , 5 ) , (Leaf 7.40 ) ) ;
         ( ( X , 6 ) , (Leaf 2.70 ) ) ;
         ( ( Y , 6 ) , (Leaf 10.50 ) ) ;
         ( ( X , 7 ) , (Leaf 3.40 ) ) ;
         ( ( X , 11 ) , (Leaf 6.50 ) ) ;
         ( ( X , 12 ) , (Leaf 7.30 ) ) ;
         ( ( X , 13 ) , (Leaf 8.70 ) ) ;
         ( ( Y , 13 ) , (Leaf 8.90 ) ) ;
         ( ( X , 14 ) , (Leaf 9.40 ) ) ;
         ( ( X , 15 ) , (Leaf 8.00 ) ) ;
         ( ( Y , 15 ) , (Leaf 8.50 ) ) ;
         ( ( X , 16 ) , (Leaf 8.50 ) ) ;
         ( ( Y , 17 ) , (Leaf 6.50 ) ) ;
         ( ( X , 18 ) , (Leaf 6.90 ) ) ;
         ( ( X , 19 ) , (Leaf 7.60 ) ) ;
         ( ( Y , 19 ) , (Leaf 6.50 ) ) ;
         ( ( X , 20 ) , (Leaf 8.10 ) ) ;
         ( ( Y , 20 ) , (Leaf 6.30 ) ) ;
         ( ( Y , 21 ) , (Leaf 6.00 ) ) ;
         ( ( X , 22 ) , (Leaf 6.80 ) ) ;
         ( ( X , 23 ) , (Leaf 7.40 ) ) ;
         ( ( X , 24 ) , (Leaf 7.90 ) ) ;
         ( ( X , 25 ) , (Leaf 9.40 ) ) ;
         ( ( Y , 25 ) , (Leaf 3.60 ) ) ;
         ( ( X , 26 ) , (Leaf 10.20 ) ) ;
         ( ( X , 27 ) , (Leaf 8.40 ) ) ;
         ( ( Y , 27 ) , (Leaf 2.50 ) ) ;
         ( ( X , 28 ) , (Leaf 9.10 ) ) ;
         ( ( Y , 28 ) , (Leaf 3.60 ) ) ;
         ( ( Y , 29 ) , (Leaf 1.50 ) ) ;
         ( ( Y , 30 ) , (Leaf 1.30 ) ) ;
         ( ( Y , 32 ) , (Leaf 1.60 ) ) ;
         ( ( X , 33 ) , (Leaf 8.20 ) ) ;
         ( ( Y , 33 ) , (Leaf 1.20 ) ) ;
         ( ( X , 34 ) , (Leaf 2.20 ) ) ;
         ( ( Y , 34 ) , (Leaf 1.00 ) ) ;
         ( ( X , 35 ) , (Leaf 3.00 ) ) ;
         ( ( X , 36 ) , (Leaf 1.60 ) ) ;
         ( ( Y , 36 ) , (Leaf 0.70 ) ) ;
         ( ( X , 37 ) , (Leaf 3.90 ) ) ;
         ( ( X , 39 ) , (Leaf 8.00 ) ) ;
         ( ( X , 42 ) , (Leaf 7.20 ) ) ;
      ];
      points = [
         (1,(( X , 1 ),( Y , 1 ))) ;
         (2,(( X , 2 ),( Y , 1 ))) ;
         (3,(( X , 3 ),( Y , 1 ))) ;
         (4,(( X , 4 ),( Y , 1 ))) ;
         (5,(( X , 5 ),( Y , 1 ))) ;
         (6,(( X , 6 ),( Y , 6 ))) ;
         (7,(( X , 7 ),( Y , 6 ))) ;
         (8,(( X , 2 ),( Y , 6 ))) ;
         (9,(( X , 3 ),( Y , 6 ))) ;
         (10,(( X , 4 ),( Y , 6 ))) ;
         (11,(( X , 11 ),( Y , 6 ))) ;
         (12,(( X , 12 ),( Y , 6 ))) ;
         (13,(( X , 13 ),( Y , 13 ))) ;
         (14,(( X , 14 ),( Y , 13 ))) ;
         (15,(( X , 15 ),( Y , 15 ))) ;
         (16,(( X , 16 ),( Y , 15 ))) ;
         (17,(( X , 4 ),( Y , 17 ))) ;
         (18,(( X , 18 ),( Y , 17 ))) ;
         (19,(( X , 19 ),( Y , 19 ))) ;
         (20,(( X , 20 ),( Y , 20 ))) ;
         (21,(( X , 4 ),( Y , 21 ))) ;
         (22,(( X , 22 ),( Y , 21 ))) ;
         (23,(( X , 23 ),( Y , 21 ))) ;
         (24,(( X , 24 ),( Y , 21 ))) ;
         (25,(( X , 25 ),( Y , 25 ))) ;
         (26,(( X , 26 ),( Y , 25 ))) ;
         (27,(( X , 27 ),( Y , 27 ))) ;
         (28,(( X , 28 ),( Y , 28 ))) ;
         (29,(( X , 7 ),( Y , 29 ))) ;
         (30,(( X , 2 ),( Y , 30 ))) ;
         (31,(( X , 3 ),( Y , 30 ))) ;
         (32,(( X , 4 ),( Y , 32 ))) ;
         (33,(( X , 33 ),( Y , 33 ))) ;
         (34,(( X , 34 ),( Y , 34 ))) ;
         (35,(( X , 35 ),( Y , 34 ))) ;
         (36,(( X , 36 ),( Y , 36 ))) ;
         (37,(( X , 37 ),( Y , 36 ))) ;
         (38,(( X , 3 ),( Y , 36 ))) ;
         (39,(( X , 39 ),( Y , 36 ))) ;
         (40,(( X , 4 ),( Y , 36 ))) ;
         (41,(( X , 4 ),( Y , 33 ))) ;
         (42,(( X , 42 ),( Y , 33 ))) ;
         (43,(( X , 42 ),( Y , 36 ))) ;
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
      value_definitions = [
         ( ( X , 1 ) , (Leaf 0.50 ) ) ;
         ( ( Y , 1 ) , (Leaf 11.60 ) ) ;
         ( ( X , 2 ) , (Leaf 3.80 ) ) ;
         ( ( X , 3 ) , (Leaf 5.80 ) ) ;
         ( ( X , 4 ) , (Leaf 1.90 ) ) ;
         ( ( Y , 4 ) , (Leaf 11.20 ) ) ;
         ( ( X , 5 ) , (Leaf 2.50 ) ) ;
         ( ( X , 6 ) , (Leaf 4.00 ) ) ;
         ( ( X , 8 ) , (Leaf 5.40 ) ) ;
         ( ( X , 9 ) , (Leaf 6.20 ) ) ;
         ( ( X , 10 ) , (Leaf 7.00 ) ) ;
         ( ( Y , 10 ) , (Leaf 8.40 ) ) ;
         ( ( X , 11 ) , (Leaf 7.40 ) ) ;
         ( ( X , 12 ) , (Leaf 8.10 ) ) ;
         ( ( X , 13 ) , (Leaf 8.80 ) ) ;
         ( ( Y , 14 ) , (Leaf 5.80 ) ) ;
         ( ( X , 16 ) , (Leaf 6.70 ) ) ;
         ( ( Y , 16 ) , (Leaf 6.00 ) ) ;
         ( ( X , 17 ) , (Leaf 6.85 ) ) ;
         ( ( Y , 17 ) , (Leaf 5.60 ) ) ;
         ( ( X , 18 ) , (Leaf 7.20 ) ) ;
         ( ( Y , 18 ) , (Leaf 5.40 ) ) ;
         ( ( X , 19 ) , (Leaf 7.40 ) ) ;
         ( ( Y , 19 ) , (Leaf 5.10 ) ) ;
         ( ( X , 22 ) , (Leaf 6.10 ) ) ;
         ( ( X , 23 ) , (Leaf 6.70 ) ) ;
         ( ( X , 24 ) , (Leaf 9.40 ) ) ;
         ( ( Y , 24 ) , (Leaf 1.00 ) ) ;
         ( ( X , 25 ) , (Leaf 10.00 ) ) ;
         ( ( X , 26 ) , (Leaf 1.80 ) ) ;
         ( ( Y , 26 ) , (Leaf 0.60 ) ) ;
         ( ( X , 30 ) , (Leaf 10.00 ) ) ;
         ( ( Y , 30 ) , (Leaf 0.40 ) ) ;
         ( ( X , 31 ) , (Leaf 10.50 ) ) ;
         ( ( Y , 31 ) , (Leaf 0.50 ) ) ;
         ( ( X , 32 ) , (Leaf 0.50 ) ) ;
         ( ( Y , 32 ) , (Leaf 0.00 ) ) ;
         ( ( X , 35 ) , (Leaf 5.60 ) ) ;
         ( ( X , 36 ) , (Leaf 9.40 ) ) ;
         ( ( X , 37 ) , (Leaf 11.40 ) ) ;
         ( ( X , 40 ) , (Leaf 9.00 ) ) ;
         ( ( Y , 40 ) , (Leaf 0.80 ) ) ;
         ( ( X , 41 ) , (Leaf 8.60 ) ) ;
         ( ( Y , 41 ) , (Leaf 0.50 ) ) ;
         ( ( X , 42 ) , (Leaf 9.40 ) ) ;
         ( ( X , 43 ) , (Leaf 8.90 ) ) ;
         ( ( Y , 43 ) , (Leaf 0.10 ) ) ;
      ];
      points = [
         (1,(( X , 1 ),( Y , 1 ))) ;
         (2,(( X , 2 ),( Y , 1 ))) ;
         (3,(( X , 3 ),( Y , 1 ))) ;
         (4,(( X , 4 ),( Y , 4 ))) ;
         (5,(( X , 5 ),( Y , 4 ))) ;
         (6,(( X , 6 ),( Y , 4 ))) ;
         (7,(( X , 2 ),( Y , 4 ))) ;
         (8,(( X , 8 ),( Y , 4 ))) ;
         (9,(( X , 9 ),( Y , 4 ))) ;
         (10,(( X , 10 ),( Y , 10 ))) ;
         (11,(( X , 11 ),( Y , 10 ))) ;
         (12,(( X , 12 ),( Y , 10 ))) ;
         (13,(( X , 13 ),( Y , 10 ))) ;
         (14,(( X , 2 ),( Y , 14 ))) ;
         (15,(( X , 8 ),( Y , 14 ))) ;
         (16,(( X , 16 ),( Y , 16 ))) ;
         (17,(( X , 17 ),( Y , 17 ))) ;
         (18,(( X , 18 ),( Y , 18 ))) ;
         (19,(( X , 19 ),( Y , 19 ))) ;
         (20,(( X , 2 ),( Y , 19 ))) ;
         (21,(( X , 8 ),( Y , 19 ))) ;
         (22,(( X , 22 ),( Y , 19 ))) ;
         (23,(( X , 23 ),( Y , 19 ))) ;
         (24,(( X , 24 ),( Y , 24 ))) ;
         (25,(( X , 25 ),( Y , 24 ))) ;
         (26,(( X , 26 ),( Y , 26 ))) ;
         (27,(( X , 5 ),( Y , 26 ))) ;
         (28,(( X , 6 ),( Y , 26 ))) ;
         (29,(( X , 2 ),( Y , 26 ))) ;
         (30,(( X , 30 ),( Y , 30 ))) ;
         (31,(( X , 31 ),( Y , 31 ))) ;
         (32,(( X , 32 ),( Y , 32 ))) ;
         (33,(( X , 5 ),( Y , 32 ))) ;
         (34,(( X , 6 ),( Y , 32 ))) ;
         (35,(( X , 35 ),( Y , 32 ))) ;
         (36,(( X , 36 ),( Y , 32 ))) ;
         (37,(( X , 37 ),( Y , 32 ))) ;
         (38,(( X , 5 ),( Y , 1 ))) ;
         (39,(( X , 6 ),( Y , 1 ))) ;
         (40,(( X , 40 ),( Y , 40 ))) ;
         (41,(( X , 41 ),( Y , 41 ))) ;
         (42,(( X , 42 ),( Y , 41 ))) ;
         (43,(( X , 43 ),( Y , 43 ))) ;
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
      value_definitions = [
         ( ( X , 1 ) , (Leaf 4.60 ) ) ;
         ( ( Y , 1 ) , (Leaf 13.50 ) ) ;
         ( ( X , 2 ) , (Leaf 5.10 ) ) ;
         ( ( X , 3 ) , (Leaf 5.70 ) ) ;
         ( ( X , 4 ) , (Leaf 7.10 ) ) ;
         ( ( X , 5 ) , (Leaf 2.20 ) ) ;
         ( ( Y , 5 ) , (Leaf 1.10 ) ) ;
         ( ( X , 6 ) , (CompleteParallelogram((VN "xir2"),(VN "xir1"),(VN "xir5"))) ) ;
         ( ( X , 7 ) , (CompleteParallelogram((VN "xir3"),(VN "xir1"),(VN "xir5"))) ) ;
         ( ( X , 8 ) , (CompleteParallelogram((VN "xir4"),(VN "xir1"),(VN "xir5"))) ) ;
         ( ( X , 9 ) , (Leaf 3.00 ) ) ;
         ( ( Y , 9 ) , (Leaf 14.10 ) ) ;
         ( ( X , 10 ) , (AbscissaOnNonhorizontalLine(((VN "xir1"),(VN "yir1")),((VN "xir5"),(VN "yir5")),(VN "yir9"))) ) ;
         ( ( X , 11 ) , (AbscissaOnNonhorizontalLine(((VN "xir2"),(VN "yir1")),((VN "xir6"),(VN "yir5")),(VN "yir9"))) ) ;
         ( ( X , 12 ) , (AbscissaOnNonhorizontalLine(((VN "xir3"),(VN "yir1")),((VN "xir7"),(VN "yir5")),(VN "yir9"))) ) ;
         ( ( X , 13 ) , (AbscissaOnNonhorizontalLine(((VN "xir4"),(VN "yir1")),((VN "xir8"),(VN "yir5")),(VN "yir9"))) ) ;
         ( ( X , 14 ) , (Leaf 10.40 ) ) ;
         ( ( X , 15 ) , (Leaf 8.90 ) ) ;
         ( ( X , 16 ) , (Leaf 9.40 ) ) ;
         ( ( X , 17 ) , (Leaf 10.40 ) ) ;
         ( ( Y , 17 ) , (Leaf 10.30 ) ) ;
         ( ( X , 18 ) , (Leaf 10.90 ) ) ;
         ( ( X , 19 ) , (Leaf 11.50 ) ) ;
         ( ( X , 20 ) , (Leaf 12.50 ) ) ;
         ( ( X , 21 ) , (Leaf 9.40 ) ) ;
         ( ( Y , 21 ) , (Leaf 7.50 ) ) ;
         ( ( Y , 22 ) , (Leaf 7.30 ) ) ;
         ( ( X , 22 ) , (AbscissaOnNonhorizontalLine(((VN "xir4"),(VN "yir1")),((VN "xir8"),(VN "yir5")),(VN "yir22"))) ) ;
         ( ( X , 23 ) , (Leaf 8.40 ) ) ;
         ( ( X , 24 ) , (Leaf 9.40 ) ) ;
         ( ( Y , 24 ) , (Leaf 7.10 ) ) ;
         ( ( X , 25 ) , (Leaf 9.90 ) ) ;
         ( ( Y , 25 ) , (Leaf 6.80 ) ) ;
         ( ( X , 26 ) , (Leaf 10.20 ) ) ;
         ( ( Y , 26 ) , (Leaf 6.50 ) ) ;
         ( ( Y , 27 ) , (Leaf 6.60 ) ) ;
         ( ( X , 27 ) , (AbscissaOnNonhorizontalLine(((VN "xir4"),(VN "yir1")),((VN "xir8"),(VN "yir5")),(VN "yir27"))) ) ;
         ( ( X , 28 ) , (Leaf 7.50 ) ) ;
         ( ( X , 29 ) , (Leaf 7.90 ) ) ;
         ( ( Y , 29 ) , (Leaf 6.20 ) ) ;
         ( ( X , 30 ) , (Leaf 0.20 ) ) ;
         ( ( Y , 30 ) , (Leaf 0.70 ) ) ;
         ( ( X , 31 ) , (AbscissaOnNonhorizontalLine(((VN "xir1"),(VN "yir1")),((VN "xir5"),(VN "yir5")),(VN "yir30"))) ) ;
         ( ( X , 32 ) , (AbscissaOnNonhorizontalLine(((VN "xir2"),(VN "yir1")),((VN "xir6"),(VN "yir5")),(VN "yir30"))) ) ;
         ( ( X , 33 ) , (AbscissaOnNonhorizontalLine(((VN "xir3"),(VN "yir1")),((VN "xir7"),(VN "yir5")),(VN "yir30"))) ) ;
         ( ( X , 34 ) , (AbscissaOnNonhorizontalLine(((VN "xir4"),(VN "yir1")),((VN "xir8"),(VN "yir5")),(VN "yir30"))) ) ;
         ( ( X , 35 ) , (Leaf 6.40 ) ) ;
         ( ( X , 36 ) , (Leaf 12.30 ) ) ;
         ( ( Y , 36 ) , (Leaf 1.80 ) ) ;
         ( ( X , 37 ) , (Leaf 12.70 ) ) ;
         ( ( Y , 37 ) , (Leaf 1.20 ) ) ;
         ( ( X , 38 ) , (Leaf 13.60 ) ) ;
         ( ( Y , 38 ) , (Leaf 0.90 ) ) ;
         ( ( X , 39 ) , (Leaf 10.40 ) ) ;
         ( ( Y , 39 ) , (Leaf 1.00 ) ) ;
         ( ( X , 40 ) , (Leaf 11.10 ) ) ;
         ( ( Y , 40 ) , (Leaf 0.80 ) ) ;
         ( ( X , 41 ) , (Leaf 11.70 ) ) ;
         ( ( X , 42 ) , (Leaf 13.70 ) ) ;
         ( ( X , 43 ) , (Leaf 8.00 ) ) ;
         ( ( Y , 43 ) , (Leaf 6.70 ) ) ;
         ( ( X , 44 ) , (Leaf 8.60 ) ) ;
         ( ( Y , 44 ) , (Leaf 6.40 ) ) ;
         ( ( X , 45 ) , (Leaf 9.00 ) ) ;
         ( ( Y , 45 ) , (Leaf 6.00 ) ) ;
         ( ( X , 46 ) , (Leaf 8.30 ) ) ;
         ( ( Y , 46 ) , (Leaf 6.50 ) ) ;
         ( ( X , 47 ) , (Leaf 8.50 ) ) ;
         ( ( Y , 47 ) , (Leaf 6.00 ) ) ;
         ( ( X , 48 ) , (Leaf 11.20 ) ) ;
         ( ( Y , 48 ) , (Leaf 1.70 ) ) ;
         ( ( X , 49 ) , (Leaf 11.70 ) ) ;
         ( ( Y , 49 ) , (Leaf 1.20 ) ) ;
         ( ( X , 50 ) , (Leaf 12.00 ) ) ;
         ( ( Y , 50 ) , (Leaf 1.00 ) ) ;
         ( ( X , 51 ) , (Leaf 11.60 ) ) ;
         ( ( X , 52 ) , (Leaf 11.00 ) ) ;
         ( ( Y , 52 ) , (Leaf 1.20 ) ) ;
         ( ( X , 53 ) , (Leaf 10.80 ) ) ;
         ( ( Y , 53 ) , (Leaf 1.50 ) ) ;
      ];
      points = [
         (1,(( X , 1 ),( Y , 1 ))) ;
         (2,(( X , 2 ),( Y , 1 ))) ;
         (3,(( X , 3 ),( Y , 1 ))) ;
         (4,(( X , 4 ),( Y , 1 ))) ;
         (5,(( X , 5 ),( Y , 5 ))) ;
         (6,(( X , 6 ),( Y , 5 ))) ;
         (7,(( X , 7 ),( Y , 5 ))) ;
         (8,(( X , 8 ),( Y , 5 ))) ;
         (9,(( X , 9 ),( Y , 9 ))) ;
         (10,(( X , 10 ),( Y , 9 ))) ;
         (11,(( X , 11 ),( Y , 9 ))) ;
         (12,(( X , 12 ),( Y , 9 ))) ;
         (13,(( X , 13 ),( Y , 9 ))) ;
         (14,(( X , 14 ),( Y , 9 ))) ;
         (15,(( X , 15 ),( Y , 1 ))) ;
         (16,(( X , 16 ),( Y , 1 ))) ;
         (17,(( X , 17 ),( Y , 17 ))) ;
         (18,(( X , 18 ),( Y , 17 ))) ;
         (19,(( X , 19 ),( Y , 17 ))) ;
         (20,(( X , 20 ),( Y , 17 ))) ;
         (21,(( X , 21 ),( Y , 21 ))) ;
         (22,(( X , 22 ),( Y , 22 ))) ;
         (23,(( X , 23 ),( Y , 22 ))) ;
         (24,(( X , 24 ),( Y , 24 ))) ;
         (25,(( X , 25 ),( Y , 25 ))) ;
         (26,(( X , 26 ),( Y , 26 ))) ;
         (27,(( X , 27 ),( Y , 27 ))) ;
         (28,(( X , 28 ),( Y , 27 ))) ;
         (29,(( X , 29 ),( Y , 29 ))) ;
         (30,(( X , 30 ),( Y , 30 ))) ;
         (31,(( X , 31 ),( Y , 30 ))) ;
         (32,(( X , 32 ),( Y , 30 ))) ;
         (33,(( X , 33 ),( Y , 30 ))) ;
         (34,(( X , 34 ),( Y , 30 ))) ;
         (35,(( X , 35 ),( Y , 30 ))) ;
         (36,(( X , 36 ),( Y , 36 ))) ;
         (37,(( X , 37 ),( Y , 37 ))) ;
         (38,(( X , 38 ),( Y , 38 ))) ;
         (39,(( X , 39 ),( Y , 39 ))) ;
         (40,(( X , 40 ),( Y , 40 ))) ;
         (41,(( X , 41 ),( Y , 30 ))) ;
         (42,(( X , 42 ),( Y , 30 ))) ;
         (43,(( X , 43 ),( Y , 43 ))) ;
         (44,(( X , 44 ),( Y , 44 ))) ;
         (45,(( X , 45 ),( Y , 45 ))) ;
         (46,(( X , 46 ),( Y , 46 ))) ;
         (47,(( X , 47 ),( Y , 47 ))) ;
         (48,(( X , 48 ),( Y , 48 ))) ;
         (49,(( X , 49 ),( Y , 49 ))) ;
         (50,(( X , 50 ),( Y , 50 ))) ;
         (51,(( X , 51 ),( Y , 50 ))) ;
         (52,(( X , 52 ),( Y , 52 ))) ;
         (53,(( X , 53 ),( Y , 53 ))) ;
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
let constructor_for_nl = Pgfmath_environment.constructor 
   {
      letter_name = "";
      recipient = ap;
      value_definitions = [];
      points= [];
      arcs = [];
      paths = [];
   } ;;
