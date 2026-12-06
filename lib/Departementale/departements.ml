(*

#use"lib/Departementale/departements.ml";;

*)

module Private = struct 

let from_southeast_to_northwest = [
   6;90;68;67;57;   54;88;70;25;
   
   74;73;5;4;83;
   13;84;26;38;1;39;52;55;
   8;91;10;21;71;42;69;7;30;
   34;48;43;63;3;58;89;2;59;
   62;80;60;95;93;92;75;94;78;91;45;18;15;12;81;11;66;9;
   31;82;46;19;23;36;41;28;27;76;
   14;61;72;37;86;87;24;47;32;65;
   64;40;33;17;79;49;53;50;
   35;44;85;
   56;22;29;
   16; 20; 51; 77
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
] ;;

let rotating_neighbors = 
  [
(1,[74;201;39;71;69;38;73]);
(2,[8;204;59;80;60;77;51]);
(3,[71;58;18;23;63;42]);
(4,[6;208;5;26;84;83]);
(5,[73;38;26;4;208]);
(6,[4;83;207;208]);
(7,[26;38;42;43;48;30;84]);
(8,[59;2;51;55;204]);
(9,[11;31;206;66]);
(10,[52;51;77;89;21]);
(11,[34;81;31;9;66;207]);
(12,[48;15;46;82;81;34;30]);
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
(31,[81;82;32;65;206;9;11]);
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
(59,[204;205;62;80;2;8]);
(60,[2;80;76;27;95;77]);
(61,[27;14;50;53;72;28]);
(62,[59;205;80]);
(63,[42;3;23;19;15;43]);
(64,[65;32;40;205;206]);
(65,[31;32;64;206]);
(66,[207;11;9;206]);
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
(88,[67;54;55;52;70;90;68]);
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
(206,[205;64;65;31;9;66;207]);
(207,[206;66;11;34;30;13;83;6;208;20]);
(208,[207;6;4;5;73;74;201]);
] ;;

let abbreviations =
   (* distinguish Haute-Saône from Haute-Savoie *)
   [("am", "Alpes-Maritimes"); ("br", "Bas-Rhin"); ("bs", "Bro-Spagn");
   ("cm", "Charente-Maritime"); ("ds", "Deux-Sèvres"); ("ha", "Hautes-Alpes");
   ("hg", "Haute-Garonne"); ("hl", "Haute-Loire"); ("hm", "Haute-Marne");
   ("hp", "Hautes-Pyrénées"); ("hr", "Haut-Rhin"); ("hsn", "Haute-Saône");
   ("hsv", "Haute-Savoie"); ("hv", "Haute-Vienne"); ("la", "Loire-Atlantique");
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
   ("tdb", "Territoire de Belfort"); ("teg", "Tarn-et-Garonne");
   ("vdm", "Val-de-Marne"); ("vdo", "Val-d'Oise");
   ("adhp", "Alpes-de-Haute-Provence")] ;;

let abbreviated_name k = 
  let full_name = List.assoc k indexed_names in 
   match List_again.assoc_right_opt full_name abbreviations with 
   Some(aname) -> aname 
   | _ -> full_name ;;

let data_for_rotated_drawing = [
  (27,[("                     ", [("ma", 7); ("sm", 12); ("Oise", 18)]);
   ("                     ", [("Calvados", 1); ("vdo", 18)]);
   ("               ", [("Eure", 12)]);
   ("                          ", [("Orne", 5); ("eel", 13); ("Yvelines", 19)]);
   ("", [])]
   );
   (28,
 [("                 ", [("Eure", 3); ("Yvelines", 10)]);
  ("                   ", [("Orne", 1); ("eel", 8); ("Essonne", 13)]);
  ("                  ", [("Sarthe", 1); ("lec", 8); ("Loiret", 13)])]);
   (45,
 [("               ", [("eel", 1); ("Essonne", 5); ("sem", 13)]);
  ("                 ", [("lec", 1); ("Loiret", 5); ("Yonne", 13)]);
  ("          è    ", [("Cher", 3); ("Ni", 9); ("vre", 13)])]);


     (49,
   [("                    ", [("iev", 1); ("Mayenne", 7); ("Sarthe", 15)]);
    ("                 ", [("la", 1); ("mel", 8); ("iel", 15)]);
    ("    é               ",
     [("Vend", 1); ("e", 7); ("ds", 9); ("Vienne", 16)])]);



   (77,[
   ("                   ", [("Oise", 6); ("Aisne", 13)]);
   ("       ", [("vdo", 5)]);
   ("                      ", [("ssd", 5); ("Marne", 18)]);
   ("             ", [("sem", 11)]); ("                 ", [("vdm", 5)]);
   ("                      ", [("Essonne", 1); ("Aube", 19)]);
   ("                 ", [("Loiret", 5); ("Yonne", 13)])
   ]); 
] ;;

let get_data_for_rotated_drawing k =
   match List.assoc_opt k data_for_rotated_drawing with 
   None -> []
   |Some data -> data ;;

let stars = String.make 100 '*' ;;

let partial_drawing dep_nbr k = 
    let neighbors_numbers = List.assoc dep_nbr rotating_neighbors in 
    let neighbors = Image.image abbreviated_name neighbors_numbers in 
    let tester = (fun (nei_name,_idx)->
       (List_again.index_of_in nei_name neighbors)<=k  
    ) in 
    let original_data = get_data_for_rotated_drawing dep_nbr  in 
    let adapted_data = Image.image (fun (line,all_modifiers)->
        let kept_modifiers = List.filter tester all_modifiers in 
        Strung.put_words_on_line line kept_modifiers 
    ) original_data in 
    stars :: (adapted_data @ [stars]) ;;

end ;;  

let abbreviated_name = Private.abbreviated_name ;;
let abbreviations = Private.abbreviations ;;
let from_southeast_to_northwest = Private.from_southeast_to_northwest ;;
let graph = Undirected_graph.make_from_indexation_and_neighbors Private.indexed_names Private.rotating_neighbors;;

let indexed_names = Private.indexed_names ;;

let partial_drawing = Private.partial_drawing ;;
let rotating_neighbors = Private.rotating_neighbors ;;
 