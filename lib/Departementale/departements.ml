(*

#use"lib/Departementale/departements.ml";;

*)

module Private = struct 

(* Corsica is omitted because it is isolated *)

let from_southeast_to_northwest = [
   6;90;68;67;57;   54;88;70;25;
   
   74;73;5;4;83;
   13;84;26;38;1;39;52;55;
   8;91;10;21;71;42;69;7;30;
   34;48;43;63;3;58;89;2;59;
   62;80;60;95;93;92;75;94;78;45;18;15;12;81;11;66;9;
   31;82;46;19;23;36;41;28;27;76;
   14;61;72;37;86;87;24;47;32;65;
   64;40;33;17;79;49;53;50;
   35;44;85;
   56;22;29;
   16;  51; 77
] ;; 

let indexed_names = 
[
(1,"Ain");
(2,"Aisne");
(3,"Allier");
(4,"Alpes-de-Haute-Provence");
(5,"Hautes-Alpes");
(6,"Alpes-Maritimes");
(7,"Ardèche");
(8,"Ardennes");
(9,"Ariège");
(10,"Aube");
(11,"Aude");
(12,"Aveyron");
(13,"Bouches-du-Rhône");
(14,"Calvados");
(15,"Cantal");
(16,"Charente");
(17,"Charente-Maritime");
(18,"Cher");
(19,"Corrèze");
(20,"Corse");
(21,"Côte-d'Or");
(22,"Côtes-d'Armor");
(23,"Creuse");
(24,"Dordogne");
(25,"Doubs");
(26,"Drôme");
(27,"Eure");
(28,"Eure-et-Loir");
(29,"Finistère");
(30,"Gard");
(31,"Haute-Garonne");
(32,"Gers");
(33,"Gironde");
(34,"Hérault");
(35,"Ile-et-Vilaine");
(36,"Indre");
(37,"Indre-et-Loire");
(38,"Isère");
(39,"Jura");
(40,"Landes");
(41,"Loir-et-Cher");
(42,"Loire");
(43,"Haute-Loire");
(44,"Loire-Atlantique");
(45,"Loiret");
(46,"Lot");
(47,"Lot-et-Garonne");
(48,"Lozère");
(49,"Maine-et-Loire");
(50,"Manche");
(51,"Marne");
(52,"Haute-Marne");
(53,"Mayenne");
(54,"Meurthe-et-Moselle");
(55,"Meuse");
(56,"Morbihan");
(57,"Moselle");
(58,"Nièvre");
(59,"Nord");
(60,"Oise");
(61,"Orne");
(62,"Pas-de-Calais");
(63,"Puy-de-Dôme");
(64,"Pyrénées-Atlantiques");
(65,"Hautes-Pyrénées");
(66,"Pyrénées-Orientales");
(67,"Bas-Rhin");
(68,"Haut-Rhin");
(69,"Rhône");
(70,"Haute-Saône");
(71,"Saône-et-Loire");
(72,"Sarthe");
(73,"Savoie");
(74,"Haute-Savoie");
(75,"Paris");
(76,"Seine-Maritime");
(77,"Seine-et-Marne");
(78,"Yvelines");
(79,"Deux-Sèvres");
(80,"Somme");
(81,"Tarn");
(82,"Tarn-et-Garonne");
(83,"Var");
(84,"Vaucluse");
(85,"Vendée");
(86,"Vienne");
(87,"Haute-Vienne");
(88,"Vosges");
(89,"Yonne");
(90,"Territoire de Belfort");
(91,"Essonne");
(92,"Hauts-de-Seine");
(93,"Seine-Saint-Denis");
(94,"Val-de-Marne");
(95,"Val-d'Oise");
(201,"Suisse");
(202,"Deutschland");
(203,"Luxembourg");
(204,"Belgique");
(205,"Mor Atlantel");
(206,"Bro-Spagn");
(207,"Mor Kreizdouarel");
(208,"Italia");
(209,"Andorra");
] ;;

let rotating_neighbors = 
  [
(1,[74;201;39;71;69;38;73]);
(2,[8;204;59;80;60;77;51]);
(3,[71;58;18;23;63;42]);
(4,[6;208;5;26;84;83]);
(5,[208;73;38;26;4]);
(6,[208;4;83;207]);
(7,[26;38;42;43;48;30;84]);
(8,[204;2;51;55]);
(9,[11;31;206;209;66]);
(10,[52;51;77;89;21]);
(11,[207;34;81;31;9;66]);
(12,[30;48;15;46;82;81;34]);
(13,[83;84;30;207]);
(14,[27;76;205;50;61]);
(15,[43;63;19;46;12;48]);
(16,[87;86;79;17;24]);
(17,[16;79;85;205;33;24]);
(18,[58;45;41;36;23;3]);
(19,[63;23;87;24;46;15]);
(20,[207]);
(21,[70;52;10;89;58;71;39]);
(22,[35;205;29;56]);
(23,[3;18;36;87;19;63]);
(24,[19;87;16;17;33;47;46]);
(25,[201;90;70;39]);
(26,[5;38;7;84;4]);
(27,[95;60;76;205;14;61;28;78]);
(28,[91;78;27;61;72;41;45]);
(29,[22;205;56]);
(30,[84;7;48;12;34;207;13]);
(31,[11;81;82;32;65;206;9]);
(32,[31;82;47;40;64;65]);
(33,[24;17;205;40;47]);
(34,[207;30;12;81;11]);
(35,[53;50;205;22;56;44;49]);
(36,[18;41;37;86;87;23]);
(37,[41;72;49;86;36]);
(38,[73;1;69;42;7;26;5]);
(39,[201;25;70;21;71;1]);
(40,[32;47;33;205;64]);
(41,[45;28;72;37;36;18]);
(42,[69;71;3;63;43;7;38]);
(43,[7;42;63;15;48]);
(44,[49;35;56;205;85]);
(45,[89;77;91;28;41;18;58]);
(46,[15;19;24;47;82;12]);
(47,[46;24;33;40;32;82]);
(48,[7;43;15;12;30]);
(49,[37;72;53;35;44;85;79;86]);
(50,[14;205;35;53;61]);
(51,[55;8;2;77;10;52]);
(52,[88;55;51;10;21;70]);
(53,[72;61;50;35;49]);
(54,[57;203;204;55;88;67]);
(55,[54;204;8;51;52;88]);
(56,[35;22;29;205;44]);
(57,[202;203;54;67]);
(58,[21;89;45;18;3;71]);
(59,[204;205;62;80;2]);
(60,[2;80;76;27;95;77]);
(61,[27;14;50;53;72;28]);
(62,[59;205;80]);
(63,[42;3;23;19;15;43]);
(64,[65;32;40;205;206]);
(65,[31;32;64;206]);
(66,[207;11;9;209;206]);
(67,[202;57;54;88;68]);
(68,[202;67;88;90;201]);
(69,[1;71;42;38]);
(70,[90;88;52;21;39;25]);
(71,[39;21;58;3;42;69;1]);
(72,[28;61;53;49;37;41]);
(73,[208;74;1;38;5]);
(74,[201;1;73;208]);
(75,[93;92;94]);
(76,[80;205;14;27;60]);
(77,[51;2;60;95;93;94;91;45;89;10]);
(78,[92;95;27;28;91]);
(79,[86;49;85;17;16]);
(80,[2;59;62;205;76;60]);
(81,[12;82;31;11;34]);
(82,[12;46;47;32;31;81]);
(83,[207;6;4;84;13]);
(84,[4;26;7;30;13;83]);
(85,[79;49;44;205;17]);
(86,[36;37;49;79;16;87]);
(87,[23;36;86;16;24;19]);
(88,[68;67;54;55;52;70;90]);
(89,[10;77;45;58;21]);
(90,[68;88;70;25;201]);
(91,[77;94;92;78;28;45]);
(92,[75;93;95;78;91;94]);
(93,[77;95;92;75;94]);
(94,[77;93;75;92;91]);
(95,[77;60;27;78;92;93]);
(201,[208;74;1;39;25;90;68;202]);
(202,[201;68;67;57;203;204]);
(203,[202;57;54;204]);
(204,[202;203;54;55;8;2;59;205]);
(205,[204;59;62;80;76;27;14;50;35;22;29;56;44;85;17;33;40;64;206]);
(206,[205;64;65;31;9;209;66;207]);
(207,[206;66;11;34;30;13;83;6;208;20]);
(208,[207;6;4;5;73;74;201]);
(209,[66;9;206]);
] ;;

let abbreviations =
   (* distinguish Haute-Saône from Haute-Savoie *)
   [("am", "Alpes-Maritimes"); 
   ("bgq", "Belgique");
   ("br", "Bas-Rhin"); ("bs", "Bro-Spagn");
   ("cm", "Charente-Maritime"); 
   ("dd", "Deutschland");
   ("ds", "Deux-Sèvres"); ("ha", "Hautes-Alpes");
   ("hg", "Haute-Garonne"); ("hl", "Haute-Loire"); ("hm", "Haute-Marne");
   ("hp", "Hautes-Pyrénées"); ("hr", "Haut-Rhin"); ("hsn", "Haute-Saône");
   ("hsv", "Haute-Savoie"); ("hv", "Haute-Vienne"); 
   ("it", "Italia");
   ("la", "Loire-Atlantique");
   ("lxbg", "Luxembourg");
   ("ma", "Mor Atlantel"); ("mk", "Mor Kreizdouarel");
   ("pa", "Pyrénées-Atlantiques"); ("po", "Pyrénées-Orientales");
   ("sm", "Seine-Maritime"); ("bdr", "Bouches-du-Rhône");
   ("cda", "Côtes-d'Armor"); ("cdo", "Côte-d'Or"); ("eel", "Eure-et-Loir");
   ("hds", "Hauts-de-Seine"); ("iel", "Indre-et-Loire");
   ("iev", "Ile-et-Vilaine"); ("lec", "Loir-et-Cher");
   ("leg", "Lot-et-Garonne"); ("mel", "Maine-et-Loire");
   ("mem", "Meurthe-et-Moselle"); ("pdc", "Pas-de-Calais");
   ("pdd", "Puy-de-Dôme"); ("sel", "Saône-et-Loire");
   ("sem", "Seine-et-Marne"); ("ssd", "Seine-Saint-Denis");
   ("sz", "Suisse");
   ("tdb", "Territoire de Belfort"); ("teg", "Tarn-et-Garonne");
   ("vdm", "Val-de-Marne"); ("vdo", "Val-d'Oise");
   ("adhp", "Alpes-de-Haute-Provence")] ;;

let abbreviated_name k = 
  let full_name = List.assoc k indexed_names in 
   match List_again.assoc_right_opt full_name abbreviations with 
   Some(aname) -> aname 
   | _ -> full_name ;;

let possible_names k =
     let full_name = List.assoc k indexed_names in 
   match List_again.assoc_right_opt full_name abbreviations with 
   Some(aname) -> [full_name;aname] 
   | _ -> [full_name] ;;


let data_for_rotated_drawing = ref(
  
(* List for rotated drawing starts here *)


[

 (1,[
  ("                   ", [ ("sel", 1); ("sel", 5); ("Jura", 9); ("Suisse", 14) ]);
  ("               ", [ ("Rh\195\180ne", 1); ("Ain", 8); ("hsv", 13) ]);
  ("               ", [ ("Is\195\168re", 3); ("Savoie", 10) ]);
 ]);



 (2,[
  ("                  ", [ ("Nord", 6); ("Belgique", 11) ]);
  ("                     ", [ ("Somme", 1); ("Ardennes", 14) ]);
  ("             ", [ ("Oise", 1); ("Aisne", 7) ]);
  ("               ", [ ("sem", 5); ("Marne", 11) ]);
 ]);



 (3,[
  ("                   ", [ ("Cher", 3); ("Ni\195\168vre", 8); ("sel", 17) ]);
  (" ----         ----", [ ("Allier", 8) ]);
  ("                   ", [ ("Creuse", 1); ("pdd", 9); ("Loire", 15) ]);
 ]);



 (4,[
  ("                      ", [ ("Dr\195\180me", 2); ("ha", 13); ("Italia", 17) ]);
  ("                 ", [ ("Vaucluse", 2); ("adhp", 11); ("am", 16) ]);
  ("              ", [ ("Var", 12) ]);
 ]);



 (5,[
  ("                 ", [ ("Savoie", 4); ("Italia", 12) ]);
  ("                  ", [ ("Is\195\168re", 1); ("ha", 10); ("Italia", 13) ]);
  ("                  ", [ ("Dr\195\180me", 1); ("adhp", 8); ("Italia", 13) ]);
 ]);



 (6,[
  ("              ", [ ("adhp", 1); ("am", 6); ("Italia", 9) ]);
  ("          ", [ ("Var", 2); ("mk", 6); ("mk", 9) ]);
 ]);



 (7,[
  ("                  ", [ ("Loire", 6); ("Is\195\168re", 13) ]);
  ("                       ", [ ("hl", 4); ("Ard\195\168che", 8); ("Dr\195\180me", 18) ]);
  ("                           ", [ ("Loz\195\168re", 1); ("Gard", 10); ("Vaucluse", 19) ]);
 ]);



 (8,[
  ("                       ", [ ("Aisne", 1); ("Ardennes", 7); ("Belgique", 16) ]);
  ("                     ", [ ("Aisne", 1); ("Marne", 7); ("Meuse", 16) ]);
 ]);



 (9,[
  ("     ", [ ("hg", 1); ("hg", 4) ]);
  ("               ", [ ("hg", 1); ("Ari\195\168ge", 4); ("Aude", 12) ]);
  ("               ", [ ("bs", 1); ("Andorra", 4); ("po", 12) ]);
 ]);



 (10,[
  ("            /", [ ("sem", 3); ("Marne", 7) ]);
  ("             ", [ ("sem", 3); ("Aube", 7); ("hm", 12) ]);
  ("                 ", [ ("Yonne", 1); ("Aube", 7); ("hm", 12) ]);
  ("            \\", [ ("Yonne", 3); ("cdo", 9) ]);
 ]);



 (11,[
  ("                    ", [ ("hg", 4); ("Tarn", 7); ("H\195\169rault", 12) ]);
  ("                    ", [ ("Ari\195\168ge", 1); ("Aude", 9); ("Aude", 14); ("mk", 19) ]);
  ("                            ", [ ("po", 6); ("po", 9); ("po", 12); ("po", 15); ("mk", 18) ]);
 ]);



 (12,[
  ("\\               /", [ ("Cantal", 3); ("Cantal", 10) ]);
  ("                   ", [ ("Lot", 1); ("Aveyron", 5); ("Loz\195\168re", 13) ]);
  ("                ", [ ("teg", 1); ("Aveyron", 5); ("Gard", 13) ]);
  (" /               \\", [ ("Tarn", 4); ("H\195\169rault", 9) ]);
 ]);



 (13,[
  ("              ", [ ("Gard", 2); ("Vaucluse", 7) ]);
  ("            ", [ ("Gard", 1); ("bdr", 6); ("Var", 10) ]);
  ("           ", [ ("mk", 3); ("mk", 6); ("mk", 9) ]);
 ]);



 (14,[
  ("               ~   ", [ ("ma", 1); ("ma", 4); ("ma", 7); ("ma", 10); ("ma", 13); ("sm", 18) ]);
  ("                     ", [ ("Manche", 1); ("Calvados", 8); ("Eure", 17) ]);
  ("                 \\", [ ("Manche", 1); ("Orne", 8); ("Orne", 13) ]);
 ]);



 (15,[
  ("                         ", [ ("Corr\195\168ze", 6); ("pdd", 15); ("pdd", 19); ("pdd", 23) ]);
  ("                         ", [ ("Corr\195\168ze", 1); ("Cantal", 10); ("Cantal", 17); ("hl", 24) ]);
  ("                        ", [ ("Lot", 5); ("Cantal", 9); ("Cantal", 16); ("hl", 23) ]);
  ("     /                  \\", [ ("Aveyron", 9); ("Loz\195\168re", 17) ]);
 ]);



 (16,[
  (" \\           /", [ ("ds", 4); ("Vienne", 7) ]);
  ("              ", [ ("cm", 1); ("Charente", 4); ("hv", 13) ]);
  ("                    ", [ ("cm", 1); ("Charente", 4); ("Dordogne", 13) ]);
  ("              ", [ ("cm", 3); ("Dordogne", 6) ]);
 ]);



 (17,[
  ("            /", [ ("Vend\195\169e", 2); ("ds", 10) ]);
  ("                 ", [ ("ma", 1); ("cm", 4); ("cm", 7); ("Charente", 10) ]);
  ("           <         ", [ ("ma", 1); ("Gironde", 4); ("Dordogne", 14) ]);
 ]);



 (18,[
  ("   \\        /", [ ("Loiret", 6) ]);
  ("                  ", [ ("lec", 3); ("Cher", 7); ("Ni\195\168vre", 12) ]);
  ("                  ", [ ("Indre", 1); ("Cher", 7); ("Ni\195\168vre", 12) ]);
  ("        >       ", [ ("Creuse", 2); ("Allier", 11) ]);
 ]);



 (19,[
  ("     \\              ", [ ("hv", 8); ("Creuse", 11); ("pdd", 18) ]);
  ("                     ", [ ("Dordogne", 1); ("Corr\195\168ze", 10); ("pdd", 19) ]);
  ("                        ", [ ("Dordogne", 1); ("Corr\195\168ze", 10); ("Cantal", 19) ]);
  ("       /               ", [ ("Lot", 10); ("Lot", 14); ("Cantal", 18) ]);
 ]);



 (21,[
  ("              ", [ ("Aube", 6); ("hm", 11) ]);
  ("              ", [ ("Yonne", 1); ("cdo", 8); ("hsn", 12) ]);
  ("------         ", [ ("cdo", 8); ("hsn", 12) ]);
  ("                ", [ ("Ni\195\168vre", 1); ("cdo", 9); ("Jura", 13) ]);
  ("     /         ", [ ("sel", 8); ("Jura", 12) ]);
 ]);



 (22,[
  ("               ", [ ("ma", 14) ]);
  ("                       ", [ ("Finist\195\168re", 1); ("cda", 15); ("iev", 21) ]);
  ("                       ", [ ("Finist\195\168re", 1); ("Morbihan", 12); ("iev", 21) ]);
 ]);



 (23,[
  ("          ", [ ("Indre", 1); ("Cher", 7) ]);
  ("                 ", [ ("hv", 1); ("Creuse", 5); ("Allier", 12) ]);
  ("              ", [ ("Corr\195\168ze", 3); ("pdd", 12) ]);
 ]);



 (24,[
  ("               ", [ ("Charente", 5); ("hv", 14) ]);
  ("                      ", [ ("cm", 2); ("Corr\195\168ze", 15) ]);
  ("             ", [ ("Dordogne", 6) ]);
  ("               ", [ ("Gironde", 1); ("Lot", 13) ]);
  ("                 ", [ ("leg", 9) ]);
  ("", [  ]);
 ]);



 (25,[
  ("          ", [ ("hsn", 1); ("tdb", 8) ]);
  ("               ", [ ("Doubs", 4); ("Suisse", 10) ]);
  ("       ", [ ("Jura", 4) ]);
 ]);



 (26,[
  ("                     ", [ ("Is\195\168re", 9); ("Is\195\168re", 16) ]);
  ("                   ", [ ("Ard\195\168che", 1); ("Dr\195\180me", 10); ("ha", 18) ]);
  ("                    ", [ ("Vaucluse", 8); ("adhp", 17) ]);
 ]);



 (27,[
  ("       >        ", [ ("ma", 5); ("sm", 10); ("sm", 13) ]);
  ("                   ", [ ("Calvados", 1); ("Eure", 10); ("Oise", 15) ]);
  ("                 ", [ ("Calvados", 1); ("Eure", 10); ("vdo", 15) ]);
  ("                      ", [ ("Orne", 5); ("Eure", 10); ("Yvelines", 15) ]);
  ("               ", [ ("Orne", 8); ("eel", 13) ]);
 ]);



 (28,[
  ("   \\      / ", [ ("Eure", 6) ]);
  ("                     ", [ ("Orne", 1); ("eel", 6); ("eel", 10); ("Yvelines", 14) ]);
  ("                    ", [ ("Orne", 1); ("eel", 6); ("eel", 10); ("Essonne", 14) ]);
  ("                    ", [ ("Orne", 1); ("eel", 6); ("eel", 10); ("Loiret", 14) ]);
  ("       >           ", [ ("Sarthe", 1); ("lec", 10); ("Loiret", 14) ]);
 ]);



 (29,[
  ("                ", [ ("ma", 1); ("cda", 14) ]);
  ("             ", [ ("Finist\195\168re", 4) ]);
  ("                     ", [ ("ma", 1); ("Morbihan", 14) ]);
 ]);



 (30,[
  ("                     ", [ ("Loz\195\168re", 6); ("Ard\195\168che", 14) ]);
  ("                         ", [ ("Aveyron", 1); ("Gard", 11); ("Vaucluse", 18) ]);
  ("                   ", [ ("H\195\169rault", 5); ("mk", 14); ("bdr", 17) ]);
 ]);



 (31,[
  ("         ", [ ("teg", 7) ]);
  ("               ", [ ("Gers", 2); ("Tarn", 12) ]);
  ("                ", [ ("hg", 8); ("Aude", 12) ]);
  ("                  ", [ ("hp", 3); ("Ari\195\168ge", 12) ]);
  ("         ", [ ("bs", 8) ]);
 ]);



 (32,[
  ("              ", [ ("Landes", 1); ("leg", 8); ("teg", 12) ]);
  ("             ", [ ("Gers", 7); ("hg", 12) ]);
  ("             ", [ ("pa", 4); ("hp", 8); ("hg", 12) ]);
 ]);



 (33,[
  ("        ", [ ("ma", 1); ("cm", 7) ]);
  ("                    ", [ ("ma", 1); ("Dordogne", 13) ]);
  ("            ", [ ("ma", 1); ("Gironde", 5) ]);
  ("               ", [ ("ma", 1); ("leg", 13) ]);
  ("            ", [ ("ma", 1); ("Landes", 5) ]);
  ("", [  ]);
  ("", [  ]);
  ("", [  ]);
 ]);



 (34,[
  ("               ", [ ("Aveyron", 4); ("Gard", 12) ]);
  ("                  ", [ ("Tarn", 1); ("H\195\169rault", 6); ("mk", 16) ]);
  ("              ", [ ("Aude", 1); ("mk", 8); ("mk", 13) ]);
 ]);



 (35,[
  ("                    ", [ ("Manche", 15) ]);
  ("   ", [ ("cda", 1) ]);
  ("                     ", [ ("iev", 10); ("Mayenne", 15) ]);
  ("                ", [ ("Morbihan", 1); ("mel", 14) ]);
  ("              ", [ ("la", 11) ]);
 ]);



 (36,[
  ("     \\         /", [ ("lec", 8); ("lec", 12) ]);
  ("                 ", [ ("iel", 4); ("Indre", 8); ("Cher", 14) ]);
  ("                 ", [ ("Vienne", 1); ("Indre", 8); ("Cher", 14) ]);
  ("     /          ", [ ("hv", 8); ("Creuse", 11) ]);
 ]);



 (37,[
  (" \\        /", [ ("Sarthe", 4) ]);
  ("                ", [ ("mel", 1); ("iel", 5); ("lec", 9) ]);
  ("             ", [ ("mel", 1); ("iel", 5); ("Indre", 9) ]);
  ("/             ", [ ("Vienne", 3); ("Indre", 10) ]);
 ]);



 (38,[
  ("                       ", [ ("Rh\195\180ne", 1); ("Ain", 13); ("Savoie", 18) ]);
  ("                 ", [ ("Loire", 1) ]);
  ("                 ", [ ("Ard\195\168che", 1); ("Is\195\168re", 11) ]);
  ("                ", [ ("Dr\195\180me", 4); ("ha", 13) ]);
 ]);



 (39,[
  ("       ", [ ("hsn", 5) ]);
  ("               ", [ ("cdo", 1); ("Doubs", 11) ]);
  ("        ", [ ("Jura", 5) ]);
  ("                 ", [ ("sel", 1); ("Suisse", 12) ]);
  ("          ", [ ("Ain", 6) ]);
  ("    ", [  ]);
  ("", [  ]);
 ]);



 (40,[
  ("           /", [ ("ma", 1); ("Gironde", 4) ]);
  ("             ", [ ("ma", 1); ("Landes", 4); ("leg", 11) ]);
  ("              ", [ ("ma", 1); ("Landes", 4); ("Gers", 11) ]);
  ("           ", [ ("ma", 1); ("pa", 4); ("pa", 7); ("pa", 10) ]);
 ]);



 (41,[
  ("   \\         /", [ ("eel", 6); ("eel", 10) ]);
  ("                 ", [ ("Sarthe", 1); ("lec", 8); ("Loiret", 12) ]);
  ("               ", [ ("iel", 4); ("lec", 8); ("Cher", 12) ]);
  ("    /       \\", [ ("Indre", 7) ]);
 ]);



 (42,[
  ("              ", [ ("Allier", 5); ("sel", 12) ]);
  ("                   ", [ ("Allier", 1); ("Loire", 8); ("Rh\195\180ne", 14) ]);
  ("                   ", [ ("pdd", 4); ("Loire", 8); ("Rh\195\180ne", 14) ]);
  ("               <       ", [ ("hl", 4); ("Ard\195\168che", 7); ("Is\195\168re", 18) ]);
 ]);



 (43,[
  ("             ", [ ("pdd", 5); ("Loire", 9) ]);
  ("                  ", [ ("Cantal", 1); ("hl", 8); ("Ard\195\168che", 11) ]);
  ("  /                 ", [ ("Loz\195\168re", 5); ("Ard\195\168che", 13) ]);
 ]);



 (44,[
  ("                  /", [ ("Morbihan", 2); ("iev", 11); ("iev", 15) ]);
  ("                      ", [ ("ma", 1); ("la", 4); ("la", 7); ("la", 10); ("la", 13); ("mel", 16); ("mel", 20) ]);
  ("                   \\  ", [ ("ma", 1); ("Vend\195\169e", 4); ("Vend\195\169e", 12) ]);
 ]);



 (45,[
  ("                /", [ ("eel", 1); ("Essonne", 5); ("sem", 13) ]);
  ("                ", [ ("eel", 1); ("Loiret", 5); ("Yonne", 12) ]);
  ("                ", [ ("lec", 1); ("Loiret", 5); ("Yonne", 12) ]);
  (" /      <        ", [ ("Cher", 4); ("Ni\195\168vre", 11) ]);
 ]);



 (46,[
  ("       \\          /", [ ("Corr\195\168ze", 10) ]);
  ("                   ", [ ("Dordogne", 1); ("Lot", 10); ("Cantal", 14) ]);
  ("                    ", [ ("leg", 6); ("Lot", 10); ("Aveyron", 14) ]);
  ("       /     \\", [ ("teg", 10) ]);
 ]);



 (47,[
  ("   \\          /", [ ("Dordogne", 6) ]);
  ("               ", [ ("Gironde", 1); ("leg", 9); ("Lot", 13) ]);
  ("              ", [ ("Landes", 1); ("leg", 8); ("teg", 12) ]);
  ("    /      \\", [ ("Gers", 7) ]);
 ]);



 (48,[
  ("                  ", [ ("Cantal", 4); ("hl", 11); ("hl", 14); ("hl", 17) ]);
  ("                        ", [ ("Aveyron", 1); ("Loz\195\168re", 9); ("Ard\195\168che", 17) ]);
  ("                 ", [ ("Aveyron", 1); ("Gard", 9); ("Gard", 14) ]);
  ("    ", [  ]);
  ("     ", [  ]);
 ]);



 (49,[
  ("    >                /", [ ("iev", 1); ("Mayenne", 7); ("Sarthe", 15) ]);
  ("                      ", [ ("la", 1); ("mel", 4); ("mel", 8); ("mel", 12); ("mel", 16); ("iel", 20) ]);
  ("                     \\", [ ("Vend\195\169e", 1); ("ds", 9); ("ds", 12); ("Vienne", 15) ]);
 ]);



 (50,[
  ("            ", [ ("ma", 1); ("ma", 4); ("ma", 7); ("ma", 10) ]);
  ("            ", [ ("ma", 1); ("Manche", 4); ("ma", 11) ]);
  ("                   ", [ ("ma", 1); ("Manche", 4); ("Calvados", 11) ]);
  ("              ", [ ("ma", 1); ("Manche", 4); ("Orne", 11) ]);
  ("            ", [ ("iev", 2); ("Mayenne", 6) ]);
 ]);



 (51,[
  ("                   /", [ ("Aisne", 5); ("Ardennes", 11) ]);
  ("                       ", [ ("Aisne", 1); ("Marne", 7); ("Marne", 13); ("Meuse", 19) ]);
  ("                       ", [ ("sem", 3); ("Marne", 7); ("Marne", 13); ("Meuse", 19) ]);
  ("    /              \\ ", [ ("Aube", 7); ("Aube", 12); ("hm", 17) ]);
 ]);



 (52,[
  ("            ", [ ("Marne", 2); ("Meuse", 8) ]);
  ("              ", [ ("Aube", 1); ("hm", 6); ("Vosges", 9) ]);
  ("           ", [ ("cdo", 2); ("hm", 6); ("hsn", 9) ]);
  ("         ", [ ("cdo", 3); ("hsn", 7) ]);
 ]);



 (53,[
  ("            ", [ ("Manche", 2); ("Orne", 9) ]);
  ("                  ", [ ("iev", 1); ("Mayenne", 5); ("Sarthe", 13) ]);
  ("/             \\", [ ("mel", 3); ("mel", 7); ("mel", 11) ]);
 ]);



 (54,[
  ("                    ", [ ("Belgique", 1); ("Luxembourg", 10) ]);
  ("                         ", [ ("Meuse", 1); ("mem", 7); ("mem", 11); ("Moselle", 15); ("br", 23) ]);
  ("             <               ", [ ("Meuse", 1); ("Vosges", 7); ("br", 16); ("br", 19); ("br", 22) ]);
 ]);



 (55,[
  ("       \\         ", [ ("Belgique", 10) ]);
  ("                  ", [ ("Ardennes", 1); ("Meuse", 10); ("mem", 16) ]);
  ("                   ", [ ("Marne", 4); ("Meuse", 10); ("mem", 16) ]);
  ("       /          ", [ ("hm", 10); ("Vosges", 13) ]);
 ]);



 (56,[
  ("                   /", [ ("Finist\195\168re", 1); ("cda", 12); ("cda", 16) ]);
  ("                       ", [ ("Finist\195\168re", 1); ("Morbihan", 12); ("iev", 21) ]);
  ("                     ", [ ("ma", 8); ("ma", 11); ("ma", 14); ("ma", 17); ("la", 20) ]);
 ]);



 (57,[
  ("                      ", [ ("Luxembourg", 1); ("Deutschland", 12) ]);
  ("                       ", [ ("mem", 1); ("Moselle", 5); ("Deutschland", 13) ]);
  ("              ", [ ("mem", 1); ("Moselle", 5); ("br", 13) ]);
  ("             ", [ ("mem", 1); ("mem", 5); ("br", 9); ("br", 12) ]);
 ]);



 (58,[
  ("       >          ", [ ("Loiret", 1); ("Yonne", 10); ("cdo", 16) ]);
  ("                  ", [ ("Cher", 3); ("Ni\195\168vre", 8); ("cdo", 16) ]);
  ("                  ", [ ("Cher", 3); ("Ni\195\168vre", 8); ("sel", 16) ]);
  ("    /           ", [ ("Allier", 7); ("sel", 14) ]);
 ]);



 (59,[
  ("                   ", [ ("ma", 3); ("ma", 6); ("ma", 9); ("Belgique", 12) ]);
  ("                   ", [ ("pdc", 3); ("Nord", 7); ("Belgique", 12) ]);
  ("      >       \\", [ ("Somme", 1); ("Aisne", 9) ]);
 ]);



 (60,[
  ("               ", [ ("Somme", 5); ("Aisne", 11) ]);
  ("                ", [ ("sm", 4); ("Oise", 7); ("Aisne", 12) ]);
  ("                ", [ ("Eure", 2); ("Oise", 7); ("Aisne", 12) ]);
  ("              \\", [ ("Eure", 2); ("vdo", 7); ("sem", 11) ]);
 ]);



 (61,[
  ("                    ", [ ("Manche", 1); ("Calvados", 8); ("Eure", 17) ]);
  ("                     ", [ ("Manche", 1); ("Orne", 8); ("Orne", 13); ("Eure", 18) ]);
  ("                    ", [ ("Manche", 1); ("Orne", 8); ("Orne", 13); ("eel", 18) ]);
  ("                  \\", [ ("Mayenne", 4); ("Sarthe", 12) ]);
 ]);



 (62,[
  ("        ", [ ("ma", 1); ("ma", 4); ("ma", 7) ]);
  ("            ", [ ("ma", 1); ("pdc", 4); ("Nord", 8) ]);
  ("       \\", [ ("Somme", 2) ]);
 ]);



 (63,[
  ("     \\        /", [ ("Allier", 8) ]);
  ("                 ", [ ("Creuse", 2); ("pdd", 9); ("Loire", 13) ]);
  ("                  ", [ ("Corr\195\168ze", 1); ("pdd", 10); ("Loire", 14) ]);
  ("  /          ", [ ("Cantal", 5); ("hl", 12) ]);
 ]);



 (64,[
  ("          <      ", [ ("ma", 1); ("Landes", 4); ("Gers", 13) ]);
  ("              ", [ ("ma", 1); ("pa", 4); ("pa", 7); ("pa", 10); ("hp", 13) ]);
  ("              ", [ ("bs", 1); ("bs", 4); ("bs", 7); ("bs", 10); ("bs", 13) ]);
 ]);



 (65,[
  ("\\      /", [ ("Gers", 3) ]);
  ("        ", [ ("pa", 1); ("hp", 4); ("hg", 7) ]);
  ("       ", [ ("bs", 2); ("bs", 5) ]);
 ]);



 (66,[
  ("                     ", [ ("Ari\195\168ge", 7); ("Aude", 15); ("mk", 20) ]);
  ("                   ", [ ("Andorra", 1); ("po", 9); ("po", 12); ("po", 15); ("mk", 18) ]);
  ("                          ", [ ("bs", 7); ("bs", 10); ("bs", 13); ("bs", 16); ("mk", 19) ]);
 ]);



 (67,[
  ("                 ", [ ("Deutschland", 7) ]);
  ("                          ", [ ("Moselle", 1); ("br", 9); ("br", 12); ("Deutschland", 15) ]);
  ("      >                   ", [ ("mem", 3); ("br", 9); ("br", 12); ("Deutschland", 15) ]);
  ("                            ", [ ("Vosges", 2); ("br", 9); ("br", 12); ("Deutschland", 15) ]);
  ("                        ", [ ("Vosges", 4); ("hr", 11); ("Deutschland", 14) ]);
 ]);



 (68,[
  ("     \\               ", [ ("br", 8); ("Deutschland", 11) ]);
  ("                     ", [ ("Vosges", 1); ("hr", 8); ("Deutschland", 11) ]);
  ("              ", [ ("tdb", 5); ("Suisse", 9) ]);
 ]);



 (69,[
  ("            /  ", [ ("sel", 5); ("sel", 9) ]);
  ("                 ", [ ("Loire", 1); ("Rh\195\180ne", 7); ("Ain", 14) ]);
  ("              ", [ ("Loire", 3); ("Is\195\168re", 9) ]);
 ]);



 (70,[
  ("  \\           /", [ ("hm", 5); ("Vosges", 8) ]);
  ("               ", [ ("cdo", 1); ("hsn", 5); ("hsn", 9); ("tdb", 13) ]);
  ("  /            \\", [ ("Jura", 5); ("Doubs", 10) ]);
 ]);



 (71,[
  ("    \\             /", [ ("cdo", 7); ("cdo", 11); ("cdo", 15) ]);
  ("                    ", [ ("Ni\195\168vre", 1); ("sel", 9); ("sel", 13); ("Jura", 17) ]);
  ("                   ", [ ("Allier", 1); ("sel", 8); ("sel", 12); ("Jura", 16) ]);
  ("   /                 ", [ ("Loire", 6); ("Rh\195\180ne", 12); ("Ain", 19) ]);
 ]);



 (72,[
  ("                   ", [ ("Orne", 7); ("Orne", 12); ("eel", 17) ]);
  ("               <    ", [ ("Mayenne", 1); ("Sarthe", 9); ("eel", 18) ]);
  ("                  ", [ ("Mayenne", 1); ("Sarthe", 9); ("lec", 16) ]);
  ("                \\", [ ("mel", 5); ("mel", 9); ("iel", 13) ]);
 ]);



 (73,[
  ("                     ", [ ("Ain", 4); ("hsv", 8); ("hsv", 12); ("Italia", 16) ]);
  ("                    ", [ ("Is\195\168re", 1); ("Savoie", 8); ("Italia", 15) ]);
  ("                ", [ ("Is\195\168re", 1); ("ha", 8); ("Italia", 11) ]);
 ]);



 (74,[
  ("                 ", [ ("Ain", 1); ("Suisse", 5); ("Suisse", 12) ]);
  ("                  ", [ ("Ain", 1); ("hsv", 5); ("hsv", 9); ("Suisse", 13) ]);
  (" /              ", [ ("Savoie", 4); ("Italia", 11) ]);
 ]);



 (75,[
  ("          ", [ ("hds", 4); ("ssd", 8) ]);
  ("             ", [ ("hds", 1); ("Paris", 5); ("ssd", 11) ]);
  ("             ", [ ("hds", 1); ("Paris", 5); ("vdm", 11) ]);
  ("           ", [ ("hds", 4); ("vdm", 8) ]);
 ]);



 (76,[
  ("                    ", [ ("ma", 7); ("ma", 10); ("ma", 13); ("Somme", 16) ]);
  ("                   ", [ ("ma", 7); ("sm", 10); ("sm", 13); ("Oise", 16) ]);
  ("         ~          ", [ ("Calvados", 1); ("Eure", 12); ("Oise", 17) ]);
 ]);



 (77,[
  ("                 /", [ ("Oise", 6); ("Aisne", 11) ]);
  ("                     ", [ ("vdo", 5); ("sem", 9); ("sem", 13); ("Marne", 17) ]);
  ("                      ", [ ("ssd", 5); ("sem", 9); ("sem", 13); ("Marne", 17) ]);
  ("                             ", [ ("vdm", 5); ("sem", 9); ("sem", 13); ("Aube", 17) ]);
  ("                     ", [ ("Essonne", 1); ("sem", 9); ("sem", 13); ("Aube", 17) ]);
  ("                 \\", [ ("Loiret", 5); ("Yonne", 12) ]);
 ]);



 (78,[
  ("                ", [ ("Eure", 1); ("vdo", 6); ("vdo", 10); ("vdo", 14) ]);
  ("                 ", [ ("Eure", 1); ("Yvelines", 6); ("hds", 15) ]);
  ("                 ", [ ("eel", 2); ("Yvelines", 6); ("hds", 15) ]);
  ("                ", [ ("eel", 4); ("Essonne", 8) ]);
 ]);



 (79,[
  ("  \\         /", [ ("mel", 5); ("mel", 9) ]);
  ("                 ", [ ("Vend\195\169e", 1); ("ds", 9); ("Vienne", 12) ]);
  ("                ", [ ("cm", 5); ("ds", 8); ("Vienne", 11) ]);
  ("               ", [ ("cm", 5); ("Charente", 8) ]);
 ]);



 (80,[
  ("               ", [ ("ma", 3); ("pdc", 7); ("Nord", 12) ]);
  ("                ", [ ("ma", 3); ("Somme", 6); ("Aisne", 12) ]);
  ("                 ", [ ("sm", 3); ("Oise", 7); ("Aisne", 12) ]);
 ]);



 (81,[
  ("             ", [ ("teg", 2); ("Aveyron", 6) ]);
  ("                ", [ ("teg", 1); ("Tarn", 5); ("Aveyron", 10) ]);
  ("                 ", [ ("hg", 2); ("Tarn", 5); ("H\195\169rault", 10) ]);
  ("  /      \\", [ ("Aude", 5) ]);
 ]);



 (82,[
  ("   \\     /", [ ("Lot", 6) ]);
  ("                ", [ ("leg", 2); ("teg", 6); ("Aveyron", 10) ]);
  ("             ", [ ("Gers", 1); ("teg", 6); ("Tarn", 10) ]);
  ("             ", [ ("Gers", 2); ("hg", 7); ("Tarn", 10) ]);
 ]);



 (83,[
  ("                 ", [ ("Vaucluse", 1); ("adhp", 10); ("am", 15) ]);
  ("                 ", [ ("bdr", 6); ("Var", 10); ("mk", 15) ]);
  ("                ", [ ("mk", 7); ("mk", 11); ("mk", 15) ]);
 ]);



 (84,[
  ("         >        /", [ ("Ard\195\168che", 1); ("Dr\195\180me", 12) ]);
  ("                     ", [ ("Gard", 3); ("Vaucluse", 9); ("adhp", 18) ]);
  ("     /             <    ", [ ("bdr", 8); ("bdr", 12); ("bdr", 16); ("Var", 22) ]);
 ]);



 (85,[
  ("              ", [ ("la", 2); ("la", 5); ("mel", 8); ("mel", 12) ]);
  ("             ", [ ("ma", 1); ("Vend\195\169e", 4); ("ds", 12) ]);
  ("           ", [ ("ma", 1); ("ma", 4); ("cm", 7); ("cm", 10) ]);
 ]);



 (86,[
  ("     >     /", [ ("mel", 2); ("iel", 8) ]);
  ("               ", [ ("ds", 1); ("Vienne", 4); ("Indre", 11) ]);
  ("                  ", [ ("Charente", 2); ("hv", 11) ]);
 ]);



 (87,[
  ("                ", [ ("Vienne", 5); ("Indre", 12) ]);
  ("                   ", [ ("Charente", 2); ("hv", 11); ("Creuse", 14) ]);
  ("/                   ", [ ("Dordogne", 3); ("Corr\195\168ze", 12) ]);
 ]);



 (88,[
  ("            ", [ ("Meuse", 1); ("mem", 7); ("br", 11) ]);
  ("            ", [ ("hm", 1); ("Vosges", 4); ("hr", 11) ]);
  ("      <    ", [ ("hsn", 3); ("tdb", 9) ]);
 ]);



 (89,[
  ("             ", [ ("sem", 6); ("Aube", 10) ]);
  ("                 ", [ ("Loiret", 1); ("Yonne", 8); ("Aube", 14) ]);
  ("                ", [ ("Loiret", 1); ("Yonne", 8); ("cdo", 14) ]);
  ("    /         \\", [ ("Ni\195\168vre", 7) ]);
 ]);



 (90,[
  ("         ", [ ("Vosges", 1); ("hr", 8) ]);
  ("          ", [ ("hsn", 1); ("tdb", 5); ("hr", 9) ]);
  ("             ", [ ("Doubs", 2); ("Suisse", 8) ]);
 ]);



 (91,[
  ("                    ", [ ("Yvelines", 1); ("hds", 10); ("vdm", 14); ("sem", 18) ]);
  ("                    ", [ ("Yvelines", 1); ("Essonne", 10); ("sem", 18) ]);
  ("                    ", [ ("eel", 6); ("Essonne", 10); ("sem", 18) ]);
  ("       /         \\  ", [ ("Loiret", 10) ]);
 ]);



 (92,[
  ("              ", [ ("vdo", 8); ("vdo", 12) ]);
  ("                ", [ ("Yvelines", 1); ("hds", 10); ("ssd", 14) ]);
  ("                  ", [ ("Yvelines", 1); ("hds", 10); ("Paris", 14) ]);
  ("                ", [ ("Yvelines", 1); ("hds", 10); ("vdm", 14) ]);
  ("                  ", [ ("Essonne", 8) ]);
 ]);



 (93,[
  ("                 ", [ ("vdo", 5); ("vdo", 9) ]);
  ("             ", [ ("hds", 3); ("ssd", 7); ("sem", 11) ]);
  ("             ", [ ("Paris", 1); ("ssd", 7); ("sem", 11) ]);
  ("              ", [ ("Paris", 2); ("vdm", 8) ]);
 ]);



 (94,[
  ("         ", [ ("Paris", 1); ("ssd", 7) ]);
  ("            ", [ ("hds", 1); ("vdm", 5); ("sem", 9) ]);
  ("         ", [ ("Essonne", 3) ]);
 ]);



 (95,[
  ("              ", [ ("Eure", 1); ("Oise", 6); ("Oise", 11) ]);
  ("            ", [ ("Eure", 1); ("vdo", 6); ("sem", 10) ]);
  ("                    ", [ ("Yvelines", 1); ("hds", 10); ("ssd", 14) ]);
 ]);]


(* List for rotated drawing ends here *)
);;

let get_data_for_rotated_drawing k =
   match List.assoc_opt k (!data_for_rotated_drawing) with 
   None -> []
   |Some data -> data ;;

let stars = String.make 100 '*' ;;

let partial_drawing dep_nbr k = 
    let neighbors_numbers = List.assoc dep_nbr rotating_neighbors in 
    let kept_neighbors_numbers = dep_nbr::(List.take k neighbors_numbers) in 
    let kept_names = List.flatten( Image.image possible_names kept_neighbors_numbers) in 
    let tester = (fun (nei_name,_idx)->
       List.mem nei_name kept_names
    ) in 
    let original_data = get_data_for_rotated_drawing dep_nbr  in 
    let adapted_data = Image.image (fun (line,all_modifiers)->
        let kept_modifiers = List.filter tester all_modifiers in 
        Strung.put_words_on_line line kept_modifiers 
    ) original_data in 
    stars :: (adapted_data @ [stars]) ;;

let content_of_full_drawing dep_nbr = 
    let original_data = get_data_for_rotated_drawing dep_nbr  in 
    let adapted_data = Image.image (fun (line,all_modifiers)->
        Strung.put_words_on_line line all_modifiers 
    ) original_data in 
    String.concat "\n" adapted_data  ;;

let display_full_drawing dep_nbr = 
   let text = content_of_full_drawing dep_nbr in 
    print_string("\n\n\n"^stars^"\n"^text^"\n"^stars^"\n\n\n") ;;

let table1_for_nn = Image.image (fun (k,n)->(n,k)) indexed_names ;;

let table2_for_nn = Image.image (fun (abbreviated_n,n)->(abbreviated_n,List.assoc n table1_for_nn)) abbreviations ;;

let table_for_nn = table1_for_nn @ table2_for_nn ;;

let number_for_name_opt name = List.assoc_opt name table_for_nn ;;

let number_for_name name = Option.get(number_for_name_opt name);;

let get_name k = List.assoc k indexed_names ;; 

let visualize x = 
  let vx = List.assoc x rotating_neighbors in 
  (get_name x,Image.image get_name vx) ;;


module Change_drawing = struct

let string_of_inner_pair (name,i)=
"("^(Strung.enclose name)^", "^(string_of_int i)^")";;

let string_of_medium_pair (background,l)=
 "("^(Strung.enclose background)^", [ "^
 (String.concat "; " (Image.image string_of_inner_pair  l))^
 " ])" ;;

let offset1 = String.make 1 ' ';;
let offset2 = String.make 1 ' ';;



let string_of_final_pair (i,l)=
offset1^"("^(string_of_int i)^",[\n"^
 (String.concat "\n" (Image.image(fun mpair->offset1^offset2^(string_of_medium_pair mpair)^";") l))^"\n"^
 offset1^"])" ;;

  

let string_of_final_pairs_list l=
   "[\n\n"^
   (String.concat "\n\n\n\n" (Image.image (fun fpair->(string_of_final_pair fpair)^";") l))^
   "]";;

let write_final_pairs_list l markers ap =
  let text = "\n\n\n" ^ (string_of_final_pairs_list l) ^ "\n\n\n" in 
  Replace_inside.overwrite_between_markers_inside_file 
    ~overwriter:text markers ap ;;

let order_on_final_pairs = 
  ((Total_ordering.product Total_ordering.for_integers Total_ordering.standard): 
    ( int * (string * (string * int) list) list) Total_ordering_t.t
  );;

let is_a_white_string s = (Cull_string.trim_spaces s="") ;;

let remove_silly_pairs_at_the_beginning l = 
   List.drop_while (fun (s,l)->
    (is_a_white_string s)&&(l=[])) l ;;

let remove_silly_pairs_at_the_end l = 
   List.rev (remove_silly_pairs_at_the_beginning(List.rev l)) ;;     

let drawing_ap = Absolute_path.of_string "nonml_files/nongithubbed_nonml_files/drawing.txt" ;;

let compute_and_register_new_data_for_departement departement_nbr = 
  let drawing1 = Io.read_whole_file drawing_ap  in 
  let lines1 = Lines_in_text.lines drawing1 in 
  let decomposed_lines1 = Image.image Strung.extract_words_from_line lines1 in 
  let decomposed_lines2 = remove_silly_pairs_at_the_end decomposed_lines1 in 
  let new_data = Image.image (fun pair->
    if (fst pair)=departement_nbr 
    then (departement_nbr,decomposed_lines2)
    else pair) (!data_for_rotated_drawing) in 
    let ordered_new_data = Ordered.to_list (Ordered.sort order_on_final_pairs new_data) in 
  let _ = (data_for_rotated_drawing:=ordered_new_data) in   
  write_final_pairs_list ordered_new_data 
  ("(* List for rotated drawing starts here *)","(* List for rotated drawing ends here *)") 
  (Absolute_path.of_string "lib/Departementale/departements.ml");; 

  end ;;


let change_drawing_for_departement_number dep_nbr = 
  let _ = Change_drawing.compute_and_register_new_data_for_departement dep_nbr in 
  display_full_drawing dep_nbr ;;

let display_full_drawing_and_copy dep_nbr = 
  let text = content_of_full_drawing dep_nbr in 
  (
    Io.overwrite_with Change_drawing.drawing_ap (text^"\n\n\n");
    print_string("\n\n\n"^stars^"\n"^text^"\n"^stars^"\n\n\n"); 
  ) ;;

end ;;  

let abbreviated_name = Private.abbreviated_name ;;
let abbreviations = Private.abbreviations ;;
let from_southeast_to_northwest = Private.from_southeast_to_northwest ;;

let full_drawing = Private.display_full_drawing_and_copy ;;
let get_name = Private.get_name ;;

let graph = Undirected_graph.make_from_indexation_and_neighbors Private.indexed_names Private.rotating_neighbors;;

let indexed_names = Private.indexed_names ;;

let number_for_name  = Private.number_for_name ;;
let number_for_name_opt  = Private.number_for_name_opt ;;
let partial_drawing = Private.partial_drawing ;;
let rotating_neighbors = Private.rotating_neighbors ;;
 
let visualize = Private.visualize ;;