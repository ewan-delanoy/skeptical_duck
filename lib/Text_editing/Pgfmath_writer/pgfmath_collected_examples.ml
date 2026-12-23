(*

#use"lib/Text_editing/Pgfmath_writer/pgfmath_collected_examples.ml";;

*)

open Pgfmath_types ;;

let ap = Absolute_path.of_string "~/Teuliou/LaTeX/Skeudennou_gant_Tikz/Brouilhedou/Lizherennou/lizherenneg.tex" ;;

let env_for_a = Pgfmath_environment.constructor 
   "A"
   ap 
   [
      (VN"zero",Leaf 0.);
      (VN"pedestalHeight",Leaf 2.);
      (VN"wingInnerHorizontalDim",Leaf 6.);
      (VN"wingHorizontalMove",Leaf 30.);
      (VN"wingVerticalMove",Leaf 80.);
      (VN"leftPedestalWidth",Leaf 25.);
      (VN"leftStartOfWingOnPedestal",Leaf 8.);
      (VN"leftEndOfWingOnPedestal",Sum[VN"leftStartOfWingOnPedestal";VN"wingInnerHorizontalDim"]);
      (VN"hatStart",Sum[VN"leftStartOfWingOnPedestal";VN"wingHorizontalMove"]);
      (VN"hatEnd",Sum[VN"leftEndOfWingOnPedestal";VN"wingHorizontalMove"]);
      (VN"hatY",Sum[VN"pedestalHeight";VN"wingVerticalMove"]);
      (VN"rightStartOfWingOnPedestal",Sum[VN"hatStart";VN"wingHorizontalMove"]);
      (VN"rightEndOfWingOnPedestal",Sum[VN"rightStartOfWingOnPedestal";VN"wingInnerHorizontalDim"]);
      (VN"rightInnerSpaceOnPedestal",Leaf 3.);
      (VN"shadowInnerHorizontalDim",Leaf 4.);
      (VN"shadowEndOnPedestal",Substract(VN"rightStartOfWingOnPedestal",VN"rightInnerSpaceOnPedestal"));
      (VN"shadowStartOnPedestal",Substract(VN"shadowEndOnPedestal",VN"shadowInnerHorizontalDim"));
      (VN"rightBeforeShadowOnPedestal",Leaf 10.);
      (VN"rightAfterWingOnPedestal",Leaf 9.);
      (VN"rightStartOfPedestal",Substract(VN"shadowStartOnPedestal",VN"rightBeforeShadowOnPedestal"));
      (VN"rightEndOfPedestal",Sum[VN"rightEndOfWingOnPedestal";VN"rightAfterWingOnPedestal"]);
      (VN"rightPedestalWidth",Sum[VN"rightBeforeShadowOnPedestal";VN"shadowInnerHorizontalDim";
                                  VN"rightEndOfWingOnPedestal";VN"wingInnerHorizontalDim";
                                  VN"rightAfterWingOnPedestal"]);
      (VN"shadowHorizontalMove",Dot(0.85,VN"wingHorizontalMove"));  
      (VN"shadowVerticalMove",Dot(0.85,VN"wingVerticalMove"));         
      (VN"shadowHatStart",Substract(VN"shadowStartOnPedestal",VN"shadowHorizontalMove")); 
      (VN"shadowHatEnd",Substract(VN"shadowEndOnPedestal",VN"shadowHorizontalMove"));    
      (VN"shadowY",Sum[VN"pedestalHeight";VN"shadowVerticalMove"]);   
      (VN"subwingHorizontalMove",Dot(0.26,VN"wingHorizontalMove"));     
      (VN"subwingVerticalMove",Dot(0.26,VN"wingVerticalMove"));    
      (VN"lowerBarMinimalX",Sum[VN"leftEndOfWingOnPedestal";VN"subwingHorizontalMove"]); 
      (VN"lowerBarY",Sum[VN"pedestalHeight";VN"subwingVerticalMove"]); 
      (VN"lowerBarMaximalX",Substract(VN"shadowStartOnPedestal",VN"subwingHorizontalMove")); 
      (VN"supwingHorizontalMove",Dot(0.31,VN"wingHorizontalMove"));     
      (VN"supwingVerticalMove",Dot(0.31,VN"wingVerticalMove"));    
      (VN"upperBarMinimalX",Sum[VN"leftEndOfWingOnPedestal";VN"supwingHorizontalMove"]); 
      (VN"upperBarY",Sum[VN"pedestalHeight";VN"supwingVerticalMove"]); 
      (VN"upperBarMaximalX",Substract(VN"shadowStartOnPedestal",VN"supwingHorizontalMove")); 
   ]  
   [
      ("A1",(VN"zero",VN"pedestalHeight"));
      ("A2",(VN"leftStartOfWingOnPedestal",VN"pedestalHeight"));
      ("A3",(VN"leftEndOfWingOnPedestal",VN"pedestalHeight"));
      ("A4",(VN"leftPedestalWidth",VN"pedestalHeight"));
      ("A5",(VN"leftPedestalWidth",VN"zero"));
      ("A6",(VN"zero",VN"zero"));
      ("A8",(VN"hatStart",VN"hatY"));
      ("A9",(VN"hatEnd",VN"hatY"));
      ("A10",(VN"rightStartOfPedestal",VN"pedestalHeight"));
      ("A11",(VN"shadowStartOnPedestal",VN"pedestalHeight"));
      ("A12",(VN"shadowEndOnPedestal",VN"pedestalHeight"));
      ("A13",(VN"rightStartOfWingOnPedestal",VN"pedestalHeight"));
      ("A14",(VN"rightEndOfWingOnPedestal",VN"pedestalHeight"));
      ("A15",(VN"rightEndOfPedestal",VN"pedestalHeight"));
      ("A16",(VN"rightEndOfPedestal",VN"zero"));
      ("A17",(VN"rightStartOfPedestal",VN"zero"));
      ("A18",(VN"shadowHatEnd",VN"shadowY"));
      ("A19",(VN"shadowHatStart",VN"shadowY"));
      ("A20",(VN"lowerBarMinimalX",VN"lowerBarY"));
      ("A21",(VN"lowerBarMaximalX",VN"lowerBarY"));
      ("A22",(VN"upperBarMinimalX",VN"upperBarY"));
      ("A23",(VN"upperBarMaximalX",VN"upperBarY"));

   ] 
   [
      
   ]
   [
      ("Left pedestal","A1",["(p)A4";"(p)A5";"(p)A6"],"");
      ("Left wing","A2",["(p)A3";"(p)A9";"(p)A8"],"");
      ("Right pedestal","A10",["(p)A15";"(p)A16";"(p)A17"],"");
      ("Right wing","A13",["(p)A14";"(p)A9";"(p)A8"],"");
      ("Shadow of right wing","A11",["(p)A12";"(p)A18";"(p)A19"],"");
      ("Bar","A20",["(p)A21";"(p)A23";"(p)A22"],"");
   ]
;;


let env_for_b = Pgfmath_environment.constructor 
   "B"
   ap 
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

   ]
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

   ] 
   [
     ("leftArcInLeftUpperLune",("B18","B15","B11"));
     ("rightArcInLeftUpperLune",("B12","B16","B19"));
     ("leftArcInRightUpperLune",("B19","B13","B12"));
     ("rightArcInRightUpperLune",("B5","B14","B20"));

     ("leftArcInLeftLowerLune",("B32","B27","B22"));
     ("rightArcInLeftLowerLune",("B23","B28","B42"));
     ("leftArcInRightLowerLune",("B33","B25","B24"));
     ("rightArcInRightLowerLune",("B24","B26","B39"));
   ]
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
   ];;   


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


let env_for_ir = Pgfmath_environment.constructor 
   "IR"
   ap 
   [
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

   [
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

      
      

   ] 
   
   [
     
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
     
   ]
 [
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