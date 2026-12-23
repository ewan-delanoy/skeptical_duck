(*

#use"lib/Text_editing/Pgfmath_writer/pgfmath_example.ml";;

*)

open Pgfmath_types ;;

let ap = Absolute_path.of_string "~/Teuliou/LaTeX/Skeudennou_gant_Tikz/Brouilhedou/Lizherennou/lizherenneg.tex" ;;


let env_for_r = Pgfmath_environment.constructor 
   "R"
   ap 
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

   ]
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
      

   ] 
   [
     
     ("leftArcInLeftLune",("R15","R10","R8"));
     ("rightArcInLeftLune",("R9","R11","R16"));
     ("leftArcInRightLune",("R16","R12","R9"));
     ("rightArcInRightLune",("R3","R13","R17"));

     ("lowerFootOnThinLeg",("R36","R43","R41"));
     ("upperFootOnThinLeg",("R40","R42","R30"));

     ("shoulderOnThickLeg",("R17","R18","R19"));
     ("lowerFootOnThickLeg",("R37","R30","R24"));
     ("upperFootOnThickLeg",("R25","R31","R37"));
     
   ]
 [
      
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

   ];;   



let env_for_nl = Pgfmath_environment.constructor 
   ""
   ap 
   (* variables*)
   [
   ]
   (* points *)
   [
   ] 
   (* arcs *)
   [
   ]
   (* paths *)
   [
   ] ;;

(*


Pgfmath_environment.write env_for_a ;;

*)