(*

#use"lib/Text_editing/Pgfmath_writer/pgfmath_example.ml";;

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
      ("Left pedestal","A1",["(p)A4";"(p)A5";"(p)A6"]);
      ("Left wing","A2",["(p)A3";"(p)A9";"(p)A8"]);
      ("Right pedestal","A10",["(p)A15";"(p)A16";"(p)A17"]);
      ("Right wing","A13",["(p)A14";"(p)A9";"(p)A8"]);
      ("Shadow of right wing","A11",["(p)A12";"(p)A18";"(p)A19"]);
      ("Bar","A20",["(p)A21";"(p)A23";"(p)A22"]);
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
    (VN"yb29",Leaf 1.5  );
    (VN"yb30",Leaf 1.3  );
    (VN"xb32",Leaf 5.2  );
    (VN"yb32",Leaf 1.6  );
    (VN"xb33",Leaf 8.1  );
    (VN"yb33",Leaf 1.2  );
    (VN"xb34",Leaf 2.2  );
    (VN"yb34",Leaf 1.  );
    (VN"xb35",Leaf 3.  );
    (VN"xb36",Leaf 1.6  );
    (VN"yb36",Leaf 0.7  );
    (VN"xb37",Leaf 3.9  );
    (VN"xb39",Leaf 8.  );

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
      ("B28",(VN"xb28",VN"yb27"));
      ("B29",(VN"xb7",VN"yb29"));
      ("B30",(VN"xb2",VN"yb30"));
      ("B31",(VN"xb3",VN"yb30"));
      ("B32",(VN"xb32",VN"yb32"));
      ("B33",(VN"xb33",VN"yb33"));
      ("B34",(VN"xb34",VN"yb34"));
      ("B35",(VN"xb35",VN"yb34"));
      ("B36",(VN"xb36",VN"yb36"));
      ("B37",(VN"xb37",VN"yb36"));
      ("B38",(VN"xb3",VN"yb36"));
      ("B39",(VN"xb39",VN"yb36"));


   ] 
   [
     ("leftArcInLeftUpperLune",("B22","B32","B25"));
     ("rightArcInLeftUpperLune",("B25","B33","B22"));
     ("leftArcInRightUpperLune",("B31","B34","B28"));
     ("rightArcInRightUpperLune",("B29","B35","B31"));
   ]
   [
      ("The hinge","B1",["(p)B2";"(p)B3";"(p)B4";"(p)B6";"(p)B7"]);
      ("Lower inter-hinge","B2",["(p)B9";"(p)B10";"(p)B11"]);
      ("Upper inter-hinge","B12",["(p)B13";"(p)B14";"(p)B3"]);
      ("Middle hinge","B9",["(p)B15";"(p)B16";"(p)B14"]);
      ("Left upper lune","B22",["(a)leftArcInLeftUpperLune";"(a)rightArcInLeftUpperLune"]);
      ("Right upper lune","B31",["(a)leftArcInRightUpperLune";"(p)B29";"(a)rightArcInRightUpperLune"]);
      ("Lower plank","B15",["(p)B17";"(p)B18";"(p)B19"]);
      ("Middle plank","B20",["(p)B21";"(p)B22";"(p)B23"]);
      ("Upper plank","B24",["(p)B25";"(p)B26";"(p)B16"]);
      ("Upper inter-scythe","B27",["(p)B28";"(p)B29";"(p)B26"]);
      ("Middle inter-scythe","B21",["(p)B30";"(p)B31";"(p)B22"]);
   ];;   


let env_for_nl = Pgfmath_environment.constructor 
   ""
   ap 
   [
   ]
   [
   ] ;;

(*


Pgfmath_environment.write env_for_a ;;

*)