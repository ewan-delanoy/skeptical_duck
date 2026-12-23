(*

#use"lib/Text_editing/Pgfmath_writer/pgfmath_example.ml";;

*)

open Pgfmath_types ;;

let ap = Absolute_path.of_string "~/Teuliou/LaTeX/Skeudennou_gant_Tikz/Brouilhedou/Lizherennou/lizherenneg.tex" ;;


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