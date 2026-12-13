(*

#use"lib/Departementale/executable_dupa.ml";;

*)

module Private = struct

exception Empty_plan ;;

type data_for_incompletely_mastered_deps = {
   number_of_days_before_next_rare_visit : int ;
   number_of_rare_visits_already_made : int ;
} ;;

type mastering_status = 
     Fully_mastered 
    |Not_mastered_yet of data_for_incompletely_mastered_deps ;;

type departement = Dep of int * string ;;

type visit = Vi of departement * bool ;;

type pftf_element = Pftfe of (departement * int);;

type plan_for_the_future = Pftf of pftf_element list ;;

type visit_result =
    Downfall_after_full_mastery 
   |Downfall_after_incomplete_mastery 
   |Next_rare_visit_is_now_possible of int 
   |Effective_repetitive_visit_made of bool * int
   |Effective_rare_visit_made of int
   |Familiarity_reached 
   |Full_mastery_reached;; 

type mastering_item = Msti of departement * mastering_status;; 

type mastering_manager = Mama of mastering_item list ;;

type status_manager = {
  i_mastering_data : mastering_manager ;
  i_plan : plan_for_the_future ; 
} ;;

type world = {
  mastering_data : mastering_manager ;
  plan : plan_for_the_future ; 
  manager : status_manager ;
  timer : int ;
  news_archive : (departement * visit_result) list;
  cursor_in_pseudorandom_list : int ;
} ;;

let required_number_of_days_between_rare_visits = 15 ;;

let required_number_of_rare_visits_for_mastery = 5 ;; 

module Pseudorandom = struct 

let pseudorandom_list = 
[
1;68;78;94;45;38;37;71;59;57;22;40;87;9;42;74;52;56;36;44;94;88;8;78;40;71;3;86;92;42;13;73;59;8;89;26;94;33;74;17;30;63;79;53;48;6;9;91;70;90;
54;40;61;68;79;44;71;51;35;25;21;63;13;21;48;85;69;51;57;21;4;25;8;90;53;74;63;53;87;30;61;7;15;37;35;33;31;75;10;78;21;2;39;69;13;16;64;57;95;4;
14;48;27;41;92;46;75;7;4;18;11;27;29;49;39;30;70;79;74;90;64;12;41;69;92;75;6;83;93;72;75;60;9;22;68;21;45;92;95;67;61;33;5;88;65;6;6;24;31;21;
81;84;19;3;31;18;52;46;84;53;84;52;79;1;36;25;5;13;7;46;35;71;71;73;91;83;86;87;70;51;89;24;68;15;66;37;6;3;90;81;25;49;93;6;65;94;1;90;70;67;
77;31;47;85;67;86;4;46;41;70;15;38;16;10;2;66;36;17;14;12;23;70;1;70;70;12;50;10;71;32;95;94;64;16;47;60;22;44;66;38;92;3;84;15;67;92;91;39;50;61;
3;76;10;13;34;67;91;66;83;25;91;8;53;50;43;91;93;69;78;62;86;77;52;93;52;32;66;89;10;85;73;28;83;95;80;37;65;41;94;37;51;60;80;32;74;44;27;17;64;90;
88;49;83;65;86;43;33;35;34;70;27;9;30;30;82;10;18;53;28;59;35;89;65;22;92;54;42;36;28;90;15;45;19;74;62;77;95;68;18;82;86;12;12;28;2;76;8;73;84;8;
22;62;43;87;56;73;88;81;78;52;74;95;5;68;72;79;10;16;24;62;39;56;43;77;65;8;26;53;13;78;34;82;81;63;61;57;57;64;41;1;89;38;75;43;26;40;68;28;94;63;
70;45;8;24;7;8;63;80;58;38;44;89;90;7;42;93;18;3;59;48;35;86;32;34;26;74;93;37;69;67;17;11;64;55;72;45;14;37;26;66;12;11;21;41;13;44;63;68;46;26;
69;50;28;95;86;13;50;25;71;4;44;52;52;68;66;62;41;43;16;4;31;7;21;88;45;54;61;1;2;6;91;22;94;36;71;53;73;34;75;65;39;64;15;52;76;66;43;27;36;94;
58;72;30;39;65;87;1;81;89;68;93;54;63;17;67;22;90;59;22;65;88;70;92;83;5;78;27;91;58;13;49;27;93;57;28;50;71;49;80;64;66;72;12;18;31;91;88;18;26;8;
82;7;51;21;9;47;41;2;50;58;52;57;4;35;55;1;72;17;22;27;40;37;32;7;47;21;69;70;76;22;24;57;68;4;52;18;81;5;69;64;53;80;1;3;43;4;6;16;48;88;
19;14;40;4;3;35;9;52;73;45;76;48;14;3;27;1;71;15;95;34;51;67;90;41;49;62;70;81;82;57;56;71;5;35;50;88;25;23;29;2;88;71;12;80;70;86;72;92;88;61;
2;31;10;44;11;1;5;23;83;15;64;24;94;72;94;81;65;36;85;15;28;85;55;53;32;84;11;15;69;40;38;90;31;42;8;70;80;62;4;2;83;34;89;66;33;7;39;48;37;80;
38;77;84;88;27;69;72;69;15;92;71;84;43;45;12;52;27;74;35;5;54;75;42;5;80;36;2;86;53;24;47;52;92;27;86;44;79;43;42;12;91;86;60;89;55;26;73;56;25;83;
7;61;69;24;22;86;93;59;61;83;73;65;11;49;60;70;4;45;80;94;47;61;34;88;35;54;21;10;82;61;77;36;89;74;40;39;88;78;55;73;49;26;58;47;74;57;17;57;77;62;
84;68;70;59;44;48;18;69;65;76;74;11;79;6;73;3;54;78;65;83;72;57;63;28;26;9;63;34;61;44;23;38;87;58;40;2;85;64;87;44;61;6;79;28;12;51;31;86;18;79;
46;80;40;84;37;2;15;94;75;52;7;77;4;13;37;61;89;63;63;42;76;79;23;52;34;45;94;87;6;34;25;36;36;42;77;39;95;60;32;44;35;58;53;29;81;39;18;47;22;16;
60;50;91;25;60;55;35;74;85;9;5;25;92;57;53;7;18;67;52;85;22;13;40;93;46;83;56;22;34;8;23;90;36;14;36;93;48;43;68;56;23;78;68;59;71;85;75;19;5;4;
30;15;33;34;64;35;32;53;27;43;52;23;4;58;94;56;84;33;62;62;54;49;65;65;50;8;72;48;61;13;69;80;31;69;46;71;78;76;88;74;43;40;9;94;52;83;41;75;29;14;
2;33;49;25;42;6;58;92;82;69;4;50;45;24;53;58;86;74;69;89;36;88;73;2;28;30;86;68;64;80;75;79;77;29;82;76;76;27;75;71;35;10;26;3;18;91;94;80;86;26;
22;91;46;2;48;26;35;46;30;23;18;38;49;78;81;71;69;47;91;63;66;73;16;69;27;81;27;33;16;91;2;29;16;77;82;37;83;94;27;18;61;22;50;49;18;45;41;66;23;65;
55;91;7;69;6;33;94;48;56;48;87;85;35;77;15;8;81;45;69;58;74;49;21;40;60;64;45;46;76;25;31;61;93;60;76;34;71;63;35;84;91;18;55;68;13;41;72;31;26;42;
16;90;75;11;86;81;73;39;53;21;47;66;75;27;66;18;2;21;5;2;70;89;53;37;42;51;40;36;29;15;90;50;34;31;57;37;68;86;91;29;13;81;76;90;62;26;81;14;39;82;
56;55;89;11;87;12;74;92;84;48;75;85;56;72;14;17;74;65;70;41;35;17;31;56;69;34;48;73;75;26;24;54;70;50;85;31;94;57;51;23;74;48;84;40;33;33;59;31;9;53;
3;72;35;3;88;40;66;34;57;84;70;46;90;33;95;28;43;71;28;25;7;60;40;55;4;10;24;95;72;65;84;50;86;86;39;6;77;41;65;72;21;75;88;7;22;33;41;59;21;30;
12;67;9;95;11;46;81;88;34;28;54;46;38;70;26;61;91;23;22;31;40;50;50;44;15;16;35;56;19;88;57;8;55;57;47;34;46;31;81;3;17;13;48;80;35;19;70;64;2;93;
21;77;50;56;74;72;62;27;14;4;28;58;60;60;72;53;72;90;44;77;27;76;18;83;58;2;73;85;28;60;21;44;45;22;1;87;89;13;9;29;30;37;90;65;53;46;9;83;64;85;
47;88;28;71;87;65;34;93;35;73;36;35;43;17;27;16;65;61;60;71;10;94;91;59;83;68;61;94;70;19;67;45;18;14;70;5;65;32;91;54;81;22;49;52;38;52;35;64;28;3;
15;35;47;67;16;57;12;47;23;44;88;43;7;50;47;7;27;22;25;75;90;11;33;58;90;56;28;64;81;72;46;85;80;13;33;17;75;12;84;14;42;3;28;87;55;77;18;48;66;74;
28;34;78;80;67;94;44;81;67;33;29;42;43;35;92;33;67;55;33;42;81;55;32;32;73;17;60;13;84;76;41;78;45;28;81;30;45;21;1;7;83;8;88;89;7;66;67;23;51;27;
51;58;80;15;6;50;77;92;63;45;45;95;81;46;36;41;91;77;83;90;37;53;9;14;38;78;75;24;23;37;31;13;35;93;81;1;65;59;76;51;4;90;48;33;19;12;66;60;39;74;
71;30;59;84;7;76;70;31;16;39;72;33;15;88;53;4;57;32;49;41;5;79;70;40;17;86;90;22;45;10;38;71;37;1;30;40;69;88;36;4;86;45;47;89;78;6;71;19;50;40;
23;10;36;12;92;92;13;31;54;57;45;63;69;23;28;53;78;54;14;56;33;1;21;58;88;76;23;42;71;94;14;33;46;29;10;75;68;67;43;13;2;43;84;75;87;43;81;29;29;60;
52;42;19;7;59;60;65;17;73;93;47;26;45;68;90;23;8;39;22;51;46;56;56;14;92;69;68;34;76;60;1;64;13;75;39;77;75;72;54;23;71;36;59;25;38;85;72;32;12;85;
87;76;84;49;51;24;35;63;94;43;28;33;32;56;51;3;29;78;51;76;49;13;29;26;5;75;30;53;90;79;91;16;46;12;25;41;7;7;25;19;49;42;64;23;48;62;89;89;58;31;
5;6;30;25;69;93;3;93;82;84;69;5;86;6;92;30;38;8;2;19;18;23;54;35;75;1;88;83;42;47;48;58;84;1;61;12;33;73;80;27;8;3;66;27;95;30;75;82;21;25;
68;37;8;46;66;35;81;81;13;72;82;38;74;79;82;55;48;8;43;34;35;90;26;75;2;18;12;6;94;10;27;37;50;3;6;2;49;29;92;70;17;41;33;76;72;22;70;53;44;41;
86;82;9;85;95;48;5;50;38;76;47;33;47;40;18;7;45;27;35;48;51;17;56;32;55;10;68;38;35;91;34;16;29;19;77;44;19;28;36;48;44;43;79;66;10;25;45;9;23;89;
28;63;29;70;55;62;71;25;94;71;14;62;78;71;79;4;38;80;51;95;83;28;78;17;9;89;93;87;88;85;85;82;23;92;87;15;43;82;89;82;59;7;29;63;56;45;30;51;63;75;
4;23;2;61;27;83;27;63;87;22;66;49;75;89;51;5;81;32;13;27;12;70;3;48;24;76;56;5;94;95;6;54;51;47;78;38;46;77;68;50;76;11;88;84;45;39;61;10;28;77;
12;62;22;52;8;35;51;48;90;57;80;57;44;24;19;62;49;53;35;66;1;93;62;33;9;57;54;8;68;30;73;50;78;50;36;49;50;94;92;14;22;80;91;17;43;31;51;70;84;82;
70;35;4;71;88;3;78;8;69;35;26;88;44;8;38;68;43;70;18;25;39;68;32;9;36;56;92;48;23;86;17;71;2;62;21;73;7;88;5;22;47;90;35;61;76;14;94;17;89;15;
87;79;72;24;69;86;40;82;67;46;89;27;68;35;57;30;65;46;15;17;58;21;92;80;22;89;59;1;16;42;33;70;82;22;38;53;53;91;73;31;92;64;52;41;74;15;60;87;4;62;
17;65;54;32;42;59;42;31;55;42;29;12;24;11;94;82;5;66;85;25;13;93;22;11;95;53;18;85;58;76;40;88;75;15;13;28;62;94;15;89;54;41;56;59;28;1;43;95;23;27;
3;50;41;42;22;46;47;54;34;30;91;55;83;35;22;72;39;54;83;66;29;37;37;13;39;45;88;9;46;70;11;82;52;2;74;58;69;25;95;79;17;2;84;17;46;7;23;77;3;89;
42;21;21;13;6;14;7;80;69;37;84;31;31;80;79;54;24;28;44;6;48;82;75;91;31;48;32;68;2;94;25;11;75;49;70;88;14;44;83;52;39;80;81;85;16;52;65;74;56;29;
89;45;40;85;48;77;69;71;91;71;77;60;47;71;17;39;36;77;28;41;44;44;30;4;69;87;37;47;5;43;62;47;73;30;14;69;28;9;77;66;82;85;57;50;52;69;63;77;23;67;
27;42;40;26;2;37;19;65;40;5;46;51;9;15;71;9;33;36;80;95;62;57;31;79;22;2;1;85;49;31;27;70;7;79;69;79;50;75;61;67;18;43;14;83;29;75;18;51;93;27;
92;4;9;93;75;58;15;1;19;36;38;19;2;44;49;3;41;50;64;63;21;51;92;59;39;76;87;73;52;16;93;12;48;7;43;78;83;80;73;53;52;15;62;88;86;41;89;22;7;87;
66;25;53;15;12;81;4;34;40;76;93;31;76;38;9;25;4;70;75;28;19;24;86;64;29;36;26;79;49;5;34;42;69;83;16;45;90;90;19;52;72;84;6;25;17;37;4;37;16;66;
48;79;2;82;68;27;57;23;46;53;5;48;53;12;83;50;29;27;53;17;84;72;64;40;31;36;72;43;41;39;12;4;93;1;22;56;91;4;77;34;27;84;54;13;51;62;18;93;34;36;
18;41;80;52;82;60;67;35;45;25;61;51;39;1;94;73;18;64;4;47;16;34;94;78;72;60;59;70;10;4;72;40;48;19;63;9;73;58;57;85;29;25;1;41;87;78;18;49;92;86;
24;59;82;18;16;74;3;19;37;85;8;48;55;87;36;31;41;76;32;16;89;87;46;94;34;24;74;34;37;44;87;17;93;80;80;85;46;72;34;19;89;69;56;70;32;46;63;93;38;10;
12;94;55;3;64;51;84;16;15;53;31;1;39;40;89;8;92;73;72;8;18;39;3;94;94;24;43;66;16;30;44;7;44;50;48;28;80;61;23;25;14;35;24;49;89;84;9;9;82;27;
82;12;95;9;35;41;60;33;88;22;73;57;69;10;84;62;8;34;6;45;16;85;77;7;84;28;52;44;60;46;60;36;90;91;13;71;11;68;88;66;3;57;5;10;46;22;37;43;86;94;
16;55;27;11;78;37;30;1;80;47;30;6;43;49;55;13;30;93;51;2;63;36;73;90;10;69;77;64;58;9;84;36;24;25;24;37;9;62;61;16;82;87;31;58;19;93;44;70;66;30;
8;7;58;6;69;59;15;15;21;16;16;83;49;85;93;66;77;26;39;17;91;26;13;3;74;64;31;53;65;63;83;18;24;48;68;60;94;38;64;6;53;57;78;32;61;58;8;25;58;50;
79;68;11;61;80;49;66;57;34;38;27;19;46;37;82;62;65;58;87;45;34;4;40;74;6;19;94;67;14;59;13;62;12;19;57;39;5;17;53;64;91;44;65;92;38;32;38;69;12;15;
3;42;24;41;31;8;54;48;74;51;73;21;53;26;91;41;22;22;75;37;63;85;17;51;26;10;90;47;18;15;61;50;30;57;82;49;8;33;26;52;51;64;3;12;17;83;6;62;80;9;
37;81;51;38;12;8;85;89;57;25;78;46;6;35;72;7;78;92;18;56;31;49;82;54;64;43;48;22;39;71;26;50;9;79;56;47;94;21;38;55;86;88;42;2;27;26;44;92;55;94;
49;90;95;16;63;22;64;39;91;33;63;32;4;63;84;94;86;52;64;64;65;47;56;39;49;94;9;72;93;53;55;37;49;76;3;67;66;88;4;67;28;70;39;92;90;14;53;75;94;32;
81;54;89;30;85;68;57;67;15;5;57;13;86;19;31;65;12;82;78;42;52;90;60;95;78;78;53;79;57;81;36;57;49;74;9;21;85;37;22;17;36;64;47;84;41;37;89;85;88;41;
81;7;2;34;50;87;5;53;88;38;43;12;49;22;6;37;74;16;44;78;61;14;50;57;75;38;51;68;74;2;40;21;82;39;8;29;1;76;13;74;41;18;35;37;86;61;53;61;39;87;
50;82;43;53;41;85;18;33;24;79;80;87;63;15;81;93;17;70;95;59;49;23;73;6;67;84;79;38;88;39;43;38;54;88;68;71;34;63;30;5;91;67;56;37;33;13;47;43;65;73;
13;43;58;65;2;52;77;45;61;36;70;29;8;40;12;3;91;95;2;56;52;21;91;62;29;43;67;71;93;78;93;29;44;32;82;95;45;74;91;6;51;28;61;87;32;94;54;90;86;36;
22;9;61;26;65;66;22;54;7;52;88;63;2;64;8;5;31;2;13;79;89;5;93;73;83;30;56;4;78;95;25;85;33;40;16;49;49;46;58;33;69;91;28;11;34;86;42;57;87;49;
56;27;85;38;36;7;5;16;27;60;14;32;69;36;15;76;73;11;47;72;80;28;13;4;8;52;47;28;35;42;4;88;55;47;87;40;1;18;60;57;10;40;80;65;21;15;18;28;73;44;
10;67;67;57;65;26;14;54;71;1;6;10;91;24;85;53;6;1;4;1;11;29;39;4;64;44;18;13;65;67;31;44;76;94;76;4;89;91;38;42;46;5;32;60;34;17;81;64;54;74;
39;23;12;59;63;71;60;15;93;49;10;55;36;23;66;26;95;61;72;5;24;75;31;35;29;18;54;59;67;80;76;24;44;53;68;47;75;81;18;70;47;93;28;39;14;52;45;1;33;83;
75;3;51;52;28;15;47;2;30;42;30;72;61;19;41;79;63;23;1;44;54;39;60;43;63;12;75;78;13;67;34;9;26;51;66;47;83;21;65;14;49;69;53;25;80;18;92;15;31;74;
31;84;5;82;82;72;68;81;44;55;82;80;5;56;13;32;27;6;56;8;95;7;13;89;83;63;86;25;67;72;18;95;37;45;37;55;49;95;47;70;63;72;1;15;32;2;35;62;14;46;
43;60;56;54;6;13;11;31;46;46;54;80;44;90;94;85;83;40;73;1;62;1;82;42;94;5;73;23;32;90;84;86;78;7;73;78;29;76;42;84;74;10;21;6;75;45;71;6;57;7;
19;81;80;59;51;54;11;9;66;63;51;85;43;46;65;48;72;27;54;66;39;37;34;29;61;85;86;16;72;10;88;80;63;37;7;9;59;80;23;15;27;24;91;60;42;88;60;82;46;87;
94;30;71;21;76;26;4;41;73;46;52;78;15;10;66;21;3;40;27;27;31;78;69;66;64;76;86;83;39;59;75;62;44;68;29;46;61;66;40;46;86;85;26;37;11;43;64;73;64;93;
64;94;31;71;90;71;41;82;32;64;78;84;64;69;55;51;78;67;19;82;29;5;67;81;61;92;8;49;6;22;83;53;81;17;72;16;95;22;67;29;31;43;22;8;60;25;46;69;43;57;
71;70;94;26;64;19;83;13;85;39;94;4;56;42;86;50;42;67;68;40;94;40;35;60;12;42;63;16;37;64;9;67;93;4;49;2;68;75;5;47;59;73;94;19;87;47;4;12;16;5;
9;10;87;74;83;3;37;29;65;1;38;4;79;12;36;81;41;11;85;42;27;62;76;12;86;70;73;82;71;65;38;15;85;11;40;28;92;17;40;56;9;76;55;12;45;83;91;56;6;82;
40;49;35;87;23;24;18;87;92;9;12;44;93;32;41;19;64;26;54;92;34;84;24;30;49;64;14;79;7;64;77;87;71;68;5;62;35;80;50;89;3;60;44;21;26;57;35;94;8;17;
8;93;90;34;60;17;26;34;58;32;87;75;56;89;60;19;85;76;69;82;73;87;19;6;39;10;65;7;16;38;93;70;77;78;36;46;3;95;46;39;44;14;9;64;67;13;24;27;23;84;
27;47;36;60;93;19;53;70;85;10;41;61;56;1;49;12;78;14;67;70;38;59;64;56;21;14;51;90;39;63;5;59;10;48;86;75;67;78;90;55;19;43;21;80;8;9;74;5;60;92;
85;63;64;42;23;55;43;90;17;62;16;21;22;76;2;16;58;95;73;79;73;40;90;27;2;91;81;70;33;60;45;62;3;30;88;54;30;80;33;30;46;62;73;24;13;95;31;15;22;28;
18;34;34;52;60;4;92;16;25;65;85;61;45;89;50;54;29;11;74;50;83;57;24;16;59;62;95;66;70;14;61;78;44;47;69;90;51;8;10;56;46;16;87;62;24;6;88;33;22;43;
19;78;22;87;93;13;5;45;70;72;81;95;50;66;68;45;36;11;62;69;76;30;36;67;49;73;86;79;35;31;89;21;79;58;66;61;38;7;49;59;38;91;72;25;3;10;93;11;84;59;
45;7;30;50;17;1;31;52;70;93;65;42;32;88;59;66;69;3;26;86;58;67;58;37;75;55;52;62;67;48;89;40;62;51;41;38;72;42;82;35;23;47;51;79;34;12;54;43;44;31;
19;44;28;67;30;84;47;14;77;43;32;28;89;41;6;46;78;56;85;32;36;62;66;52;9;8;27;67;2;59;95;87;13;57;62;2;9;48;50;68;49;14;66;79;95;55;64;92;76;45;
93;93;71;75;53;66;59;41;4;76;36;27;21;11;90;52;24;56;64;10;83;51;19;39;67;1;45;84;63;14;89;32;22;26;7;40;11;25;6;64;33;82;45;77;86;56;66;41;12;76;
7;36;83;14;93;85;34;2;4;21;72;49;54;85;41;26;89;1;74;18;27;45;59;18;36;78;59;55;46;79;33;66;2;65;80;4;32;89;47;86;66;65;29;94;6;86;37;57;43;24;
40;24;51;80;71;76;89;25;81;19;45;50;81;66;7;24;77;73;95;89;6;52;49;71;55;44;22;60;79;27;65;18;57;76;67;40;65;49;47;46;33;75;35;83;85;13;38;6;61;82;
90;69;19;23;36;82;53;76;63;10;52;61;47;53;49;72;6;23;81;60;48;4;43;11;5;70;9;51;14;14;65;77;80;21;64;59;33;91;5;3;22;48;21;57;1;51;44;95;71;7;
31;60;41;30;76;91;45;42;39;90;5;52;4;91;61;79;3;70;22;3;34;73;47;15;70;8;11;92;24;38;73;43;36;75;36;86;55;39;26;62;6;47;81;69;45;2;47;10;30;69;
26;92;29;71;23;72;77;77;70;68;26;28;93;76;59;88;72;85;45;49;37;66;31;12;9;45;26;23;53;92;49;24;81;37;27;73;12;38;1;67;54;77;21;39;55;95;29;34;81;34;
22;77;30;83;1;58;62;13;54;52;55;25;51;32;25;66;78;70;58;85;1;23;13;91;78;10;31;88;30;62;81;35;6;70;25;79;65;31;4;19;92;62;74;73;61;40;8;13;55;65;
93;58;42;83;31;37;52;33;50;67;65;37;72;55;38;86;49;4;15;40;3;46;8;66;58;54;1;10;33;72;56;60;63;88;16;86;84;44;13;83;82;44;2;10;74;88;26;32;23;49;
40;52;25;47;45;13;70;34;33;18;78;77;13;61;90;58;61;32;57;90;85;14;5;14;18;10;23;57;52;19;60;73;71;95;52;66;11;6;76;5;8;62;9;27;52;1;73;67;21;17;
50;53;82;63;50;93;42;17;54;53;22;93;26;29;57;19;42;1;79;71;13;58;4;66;42;55;45;32;51;72;87;60;81;12;90;21;50;69;95;3;69;61;29;66;95;74;76;52;3;80;
74;75;57;92;39;16;76;82;34;90;2;67;60;75;86;28;48;17;18;9;81;59;17;16;17;66;54;54;16;81;9;49;34;13;88;62;87;91;42;65;78;33;25;22;29;3;77;58;56;86;
80;41;57;70;56;57;36;53;19;11;26;36;16;28;65;33;39;84;73;4;81;62;11;28;46;92;37;59;52;89;33;8;56;81;42;89;19;10;6;38;45;35;39;79;93;30;89;17;5;40;
7;56;41;55;11;77;14;10;34;83;23;79;94;77;10;86;67;7;92;52;31;29;58;82;93;92;78;2;8;83;79;18;46;11;41;10;50;22;82;30;67;50;33;38;95;8;91;79;67;39;
11;17;10;3;33;21;32;70;61;24;87;25;63;92;23;94;28;84;66;19;80;46;93;5;77;91;40;51;94;41;90;67;89;94;79;19;79;29;28;37;62;64;25;73;27;39;13;64;17;15;
36;69;31;45;82;6;85;92;19;56;44;59;14;82;79;52;43;43;25;87;10;51;61;17;3;32;18;71;66;56;11;66;45;81;52;75;63;8;64;11;14;19;73;51;36;40;29;88;21;28;
8;45;52;30;24;17;33;53;85;65;60;16;31;90;13;87;18;68;89;48;31;34;66;53;33;86;8;21;12;77;72;67;69;18;37;36;61;5;29;47;68;22;55;79;78;31;11;67;42;68;
19;51;88;31;83;55;55;54;72;23;5;95;39;21;49;57;74;54;73;14;1;26;16;23;69;49;33;45;85;52;54;76;54;47;64;18;58;24;70;83;60;27;72;58;49;84;55;15;79;90;
9;1;13;63;4;84;83;83;61;18;42;78;41;95;21;66;14;74;37;94;66;17;80;56;50;26;11;50;62;34;18;63;18;76;15;57;55;66;84;21;94;83;54;33;10;92;61;86;15;68;
39;89;71;24;83;84;38;60;90;8;65;30;21;23;95;90;30;9;58;63;62;19;55;2;71;62;82;48;95;36;66;4;48;15;34;21;33;84;30;77;33;6;55;9;41;52;14;47;63;59;
53;86;71;42;44;26;38;21;87;29;33;56;62;28;31;22;5;26;25;90;1;56;30;64;22;74;26;12;10;8;41;40;6;81;83;78;79;87;24;73;35;95;82;17;7;26;1;1;9;28;
47;24;45;75;48;11;91;14;75;25;89;75;76;85;44;25;32;21;43;2;77;59;68;92;94;2;53;47;80;6;78;64;48;83;48;13;77;38;23;41;8;57;79;81;8;74;66;91;35;67;
24;93;63;81;31;85;79;84;26;56;77;6;27;64;46;21;78;26;15;84;78;89;23;58;41;63;55;93;88;93;2;57;26;84;34;55;5;42;95;56;87;27;80;45;43;37;17;32;30;81;
50;84;95;17;88;24;3;8;67;3;63;38;25;26;90;4;53;23;34;85;51;86;76;33;57;2;14;29;62;31;72;73;32;26;27;90;12;71;89;43;54;68;1;66;93;14;58;18;62;79;
25;9;3;7;53;14;87;34;87;83;71;54;19;32;10;9;6;7;90;40;47;62;59;91;89;76;19;84;60;23;35;35;30;28;10;22;95;12;7;12;68;55;85;81;21;67;26;87;54;79;
64;34;80;17;79;75;84;58;27;59;46;91;84;4;73;41;25;10;10;70;28;82;31;39;29;86;14;86;69;39;42;61;62;72;44;91;47;82;47;58;77;42;49;44;3;23;63;91;85;24;
8;30;31;64;82;15;9;43;30;16;68;44;86;57;33;37;39;32;43;73;89;35;82;33;43;94;22;59;32;58;5;51;11;48;42;7;93;61;8;32;14;78;82;14;34;53;60;51;10;45;
58;68;82;91;82;64;74;25;28;42;53;40;57;11;53;1;55;81;53;83;11;38;94;53;95;13;18;90;29;79;40;70;13;80;10;73;19;27;4;16;79;14;90;46;49;91;87;84;18;44;
57;60;88;50;31;67;41;47;19;17;35;15;72;9;90;49;68;87;3;56;63;40;95;40;63;74;81;87;77;9;50;14;88;95;10;29;87;81;38;18;65;15;77;11;54;18;59;9;69;33;
11;22;32;83;46;24;15;46;27;55;22;42;87;67;38;22;36;1;63;26;72;78;57;94;13;45;64;89;67;83;81;47;92;7;57;73;25;62;90;25;44;39;47;3;87;16;51;59;81;15;
4;54;56;35;1;86;65;62;40;67;76;65;25;72;4;55;58;22;69;42;37;88;15;44;42;48;54;84;65;45;53;8;84;10;59;50;95;43;1;46;74;80;68;80;14;43;88;23;91;68;
24;1;92;50;16;40;13;59;6;40;14;30;68;8;8;58;70;87;14;25;86;1;91;48;3;75;17;28;51;71;39;19;91;57;48;40;59;69;94;51;77;61;41;3;82;8;15;65;90;24;
90;72;3;4;87;28;22;19;90;87;72;19;33;48;16;3;13;56;3;14;64;21;46;57;38;63;46;25;82;2;23;31;70;44;56;7;41;93;25;55;75;44;1;95;32;35;52;10;14;21;
34;47;65;35;68;69;85;71;57;46;40;91;92;12;53;51;34;79;11;10;35;38;17;21;37;10;43;61;64;7;82;11;69;62;75;40;15;78;43;18;73;68;76;58;16;36;37;76;80;30;
60;37;92;32;5;1;60;91;91;21;68;84;85;91;52;13;23;11;57;29;24;36;33;93;8;87;11;63;82;1;77;35;36;51;30;11;45;78;12;14;80;83;77;51;50;5;61;88;47;11;
73;37;12;30;94;65;9;56;65;69;7;85;7;48;41;68;17;94;62;63;19;9;87;59;65;68;51;7;70;78;58;23;17;69;74;84;80;92;31;77;85;19;47;25;25;74;12;60;77;67;
62;38;58;29;17;49;61;63;60;24;26;21;61;15;80;19;66;51;1;17;82;24;55;28;32;45;5;39;24;67;37;21;93;41;64;61;9;86;38;62;85;59;58;58;35;76;61;52;50;72;
86;22;79;9;32;17;55;17;61;43;9;75;59;90;83;4;7;75;75;83;62;23;75;16;33;92;53;62;32;78;49;63;76;77;40;25;15;91;36;55;74;46;19;21;27;38;48;63;67;53;
94;35;12;93;33;28;72;59;40;64;71;33;54;27;77;93;40;42;35;21;31;30;66;24;10;5;27;58;39;27;50;80;88;2;45;86;62;56;95;27;28;74;59;94;46;64;70;62;92;43;
5;44;64;32;31;17;52;40;83;87;51;83;10;37;3;81;58;83;89;88;87;21;54;86;23;43;92;66;76;71;48;38;81;94;60;6;41;17;24;34;10;17;47;29;38;33;79;92;58;11;
56;2;26;30;52;12;58;36;87;35;18;88;92;68;33;64;49;16;94;42;75;73;69;17;25;59;54;2;79;24;39;70;65;57;86;33;90;68;36;32;79;85;36;21;52;84;13;46;55;80;
60;26;67;6;95;65;43;6;5;71;81;40;45;11;16;84;77;76;31;24;24;32;52;26;85;21;42;26;46;45;31;33;3;9;68;14;6;44;37;56;17;92;28;79;48;45;56;93;9;13;
12;21;8;12;5;12;13;19;1;75;54;25;12;88;51;75;50;39;52;11;18;18;1;34;68;65;89;79;41;41;67;79;47;79;83;32;67;47;55;61;37;28;4;74;19;61;48;39;81;68;
9;44;46;95;63;89;34;69;54;65;82;58;75;22;84;46;59;30;48;46;44;75;51;56;83;37;70;36;58;45;66;44;73;70;74;74;94;89;81;48;71;31;3;83;26;48;10;15;50;7;
55;84;92;22;81;74;27;30;2;51;53;16;22;57;72;2;42;92;2;41;58;17;95;69;75;47;31;50;24;60;10;42;9;54;50;4;51;69;44;36;43;8;86;10;81;43;74;60;54;87;
95;95;24;71;27;78;4;82;92;10;57;14;81;10;7;34;91;69;73;48;81;26;68;58;79;86;46;23;61;81;77;46;4;85;70;37;60;62;36;10;49;28;6;63;41;45;65;27;25;29;
64;38;13;15;58;64;75;93;86;63;44;38;41;34;62;91;3;65;44;33;61;65;79;62;15;83;43;55;70;23;39;33;12;43;83;17;48;60;84;22;53;30;87;86;2;36;3;44;17;87;
26;55;8;47;42;14;76;81;23;87;38;11;60;11;2;3;3;61;30;54;45;4;68;53;71;64;83;19;68;7;1;12;40;77;8;14;91;30;32;3;1;59;24;50;55;63;31;73;10;72;
11;11;55;59;36;65;28;24;46;17;23;82;66;50;15;82;83;92;36;91;43;72;38;79;30;29;6;42;72;28;76;44;16;1;14;68;48;94;39;86;89;52;59;72;88;90;6;60;29;48;
2;17;76;37;48;25;93;91;1;50;6;49;19;30;26;59;19;25;18;30;78;30;27;5;76;17;34;43;59;43;3;79;31;63;7;71;67;44;74;8;6;26;17;38;14;13;13;66;55;50;
32;63;65;4;26;77;63;43;39;58;43;50;37;5;33;71;47;49;81;75;92;40;43;89;80;72;71;44;69;9;2;12;73;77;90;74;1;47;17;77;5;19;75;95;14;73;26;82;77;49;
1;57;58;3;11;19;8;51;91;74;45;67;63;47;8;61;25;77;56;15;23;50;13;14;57;16;78;3;71;38;30;13;26;78;1;24;80;16;53;63;33;85;30;18;8;59;92;47;35;85;
66;15;48;59;89;72;47;76;64;27;79;39;75;34;41;23;33;78;60;83;22;23;3;85;12;34;72;51;49;30;55;14;11;23;21;83;67;5;28;91;76;68;95;75;9;55;60;30;95;84;
93;36;68;91;51;81;6;31;87;42;10;64;72;50;70;52;29;56;67;51;16;12;35;8;37;95;26;41;51;6;4;61;28;16;26;76;9;4;80;34;11;81;16;6;84;3;45;73;8;36;
47;77;47;9;39;15;30;35;40;92;35;44;40;30;10;80;90;16;75;70;30;90;82;94;93;24;88;1;27;13;8;19;69;52;6;68;85;50;59;59;34;44;72;52;58;73;22;35;53;42;
56;78;73;15;42;18;66;92;60;7;68;94;61;35;49;15;39;83;38;31;59;23;59;27;94;11;8;77;32;6;72;91;12;65;5;36;76;83;9;80;55;71;92;77;71;50;2;92;89;4;
59;16;32;54;10;53;39;28;66;66;87;57;27;48;9;11;7;94;69;22;85;23;26;31;23;23;14;84;89;39;39;35;14;63;3;62;5;74;36;92;11;89;16;92;93;95;15;51;45;29;
50;18;89;95;49;43;47;38;47;13;52;37;38;26;71;56;76;62;46;50;60;86;47;47;95;41;29;55;18;21;24;82;74;24;29;85;60;61;61;55;31;62;50;21;90;93;68;3;39;78;
74;42;50;74;32;48;92;21;18;19;13;42;85;6;59;74;7;89;29;74;61;84;90;38;39;31;6;15;54;28;49;32;24;63;49;58;28;45;44;5;92;26;19;54;93;15;74;22;30;47;
50;51;13;25;2;90;80;66;13;76;35;70;48;57;40;72;70;43;56;49;17;90;77;89;12;69;29;80;25;56;24;4;29;68;62;45;51;74;38;24;64;62;48;49;9;24;66;9;88;88;
48;93;50;73;73;81;91;50;63;57;66;28;69;69;84;61;11;83;2;72;29;53;34;59;37;41;21;86;11;4;83;47;6;17;68;63;1;78;86;54;26;6;32;93;45;17;59;86;5;84;
23;80;93;43;76;57;42;70;54;94;23;56;18;17;44;4;95;93;79;55;69;32;15;29;52;95;70;91;80;84;25;84;35;65;23;85;2;5;72;83;12;79;51;25;40;79;61;73;92;44;
85;5;55;16;11;80;42;80;54;15;2;55;56;82;4;42;90;43;15;24;89;73;9;60;53;43;23;30;34;1;35;88;82;26;70;69;16;13;36;8;28;7;3;58;89;49;7;6;89;14;
8;71;58;7;28;55;88;32;33;81;33;14;45;79;36;79;5;41;48;69;81;28;38;61;42;79;16;19;72;63;95;91;65;3;47;12;87;41;84;12;26;63;39;66;90;28;88;64;1;54;
69;38;82;19;19;40;22;18;72;36;54;12;61;59;56;40;32;1;28;75;77;17;42;91;27;46;67;32;75;64;5;85;90;76;39;93;16;54;67;88;67;75;23;40;58;10;89;64;79;42;
73;55;78;16;80;43;75;32;85;62;42;34;15;59;3;73;66;94;18;4;17;12;56;38;84;57;9;70;2;2;54;44;9;38;2;22;21;84;84;29;72;95;18;74;4;60;8;4;11;58;
78;88;94;7;65;51;22;78;85;4;22;41;9;17;19;71;61;46;88;6;80;77;94;90;92;72;15;63;52;81;2;89;62;93;77;2;11;36;63;6;11;13;53;89;70;21;7;63;90;89;
18;22;4;33;87;53;10;58;71;22;88;17;45;60;31;68;31;95;64;60;85;78;35;16;43;51;42;11;42;45;3;49;86;35;11;3;92;51;82;88;52;63;25;88;13;17;63;11;70;60;
49;45;15;11;44;84;51;87;33;2;25;64;95;85;40;44;12;31;66;8;1;69;1;83;44;80;7;37;15;7;33;80;26;43;69;57;61;70;71;40;54;36;34;49;77;57;89;77;48;30;
92;1;84;87;80;2;38;66;46;18;75;13;1;52;36;13;68;25;70;16;62;30;33;55;24;58;12;29;90;45;23;6;87;7;38;50;65;24;61;71;18;29;91;10;54;91;64;30;79;60;
3;21;35;28;68;10;76;78;25;54;38;34;39;73;74;78;5;58;14;72;89;92;6;36;6;66;5;38;3;38;5;64;88;79;59;93;89;9;71;82;65;10;1;48;67;11;59;87;68;73;
60;35;59;79;21;56;75;69;41;62;83;88;12;27;44;51;12;46;14;28;28;29;45;91;49;36;84;71;8;44;62;37;87;2;32;72;37;46;1;25;48;29;84;32;11;51;29;4;75;21;
95;88;69;60;78;91;19;86;59;26;49;48;48;1;53;45;33;27;61;95;35;78;28;5;5;63;24;14;27;88;29;59;5;37;67;12;22;71;86;51;15;19;95;58;44;34;14;55;40;10;
61;54;55;76;43;93;10;79;15;14;23;7;91;90;42;15;75;66;71;16;7;72;26;47;57;6;93;7;95;42;28;40;19;76;1;8;76;29;40;40;75;14;31;14;41;77;81;24;52;91;
32;92;56;79;45;55;34;77;53;77;24;42;60;69;30;3;2;69;8;75;74;55;23;88;77;22;63;48;65;81;57;59;12;2;81;86;30;74;23;19;26;83;45;72;72;41;15;41;88;91
];;


let total_length = List.length pseudorandom_list;;  

let next_pair cursor_value =
    let putative_next_val = cursor_value + 1 in 
    let next_val = (
      if putative_next_val > total_length  
      then 1
      else putative_next_val 
    ) in 
    (next_val,List.nth pseudorandom_list (next_val-1)) ;;

let rec next_value_occurring_in_list cursor_value dep_nbrs = 
    let new_pair = next_pair cursor_value in 
    let (cursor_value2,new_val) = new_pair in 
    if List.mem new_val dep_nbrs 
    then new_pair
    else next_value_occurring_in_list cursor_value2 dep_nbrs ;; 


end ;;


module Departement = struct 

let of_int k = 
   let name = List.assoc k Departements.indexed_names in 
   Dep(k,name);;

let to_string (Dep(k,name)) = 
  if k>200
  then name  
  else name ^ "(" ^ (string_of_int k) ^ ")" ;; 

let name (Dep(_k,nm)) = nm ;;

module Crobj = struct 

let of_concrete_object ccrt_obj= 
  let (k,nm) = Crobj_converter_combinator.to_pair Crobj_converter.int_of_concrete_object Crobj_converter.string_of_concrete_object ccrt_obj in
  Dep (k,nm);;

let to_concrete_object (Dep (k,nm))= Crobj_converter_combinator.of_pair 
          Crobj_converter.int_to_concrete_object Crobj_converter.string_to_concrete_object (k,nm);;

end ;;   

end ;;  

module Visit_result = struct 

exception Of_standardized_exn ;;  

let of_standardized (v,k)= match v with 
    1 -> Downfall_after_full_mastery 
   |2 -> Downfall_after_incomplete_mastery 
   |3 -> Next_rare_visit_is_now_possible(k) 
   |4 -> Effective_repetitive_visit_made(true,k) 
   |5 -> Effective_repetitive_visit_made(false,k) 
   |6 -> Effective_rare_visit_made(k) 
   |7 -> Familiarity_reached 
   |8 -> Full_mastery_reached 
   | _ -> raise Of_standardized_exn ;; 

let to_standardized = function 
    Downfall_after_full_mastery -> (1,0)
   |Downfall_after_incomplete_mastery -> (2,0)
   |Next_rare_visit_is_now_possible(k) -> (3,k)
   |Effective_repetitive_visit_made(bowl,k)->((if bowl then 4 else 5),k)
   |Effective_rare_visit_made(k) -> (6,k)
   |Familiarity_reached -> (7,0)
   |Full_mastery_reached -> (8,0);; 

module Crobj = struct 

let of_concrete_object ccrt_obj= 
  let (i,j) = Crobj_converter_combinator.to_pair Crobj_converter.int_of_concrete_object 
  Crobj_converter.int_of_concrete_object ccrt_obj in
  of_standardized (i,j);;

let to_concrete_object item =
   let (i,j) = to_standardized item in 
   Crobj_converter_combinator.of_pair 
          Crobj_converter.int_to_concrete_object Crobj_converter.int_to_concrete_object (i,j);;


end ;;   

end ;;  

module News_archive = struct 

module Crobj = struct 

let list_of_concrete_object ccrt_obj= 
  Crobj_converter_combinator.to_pair_list Departement.Crobj.of_concrete_object 
  Visit_result.Crobj.of_concrete_object ccrt_obj ;;

let list_to_concrete_object pair= 
  Crobj_converter_combinator.of_pair_list Departement.Crobj.to_concrete_object 
  Visit_result.Crobj.to_concrete_object pair ;;


end ;;  

let react_to_recent_news older_news recent_news = 
   let recent_deps = Image.image fst recent_news in 
   let retained_old_news = List.filter (
     fun (dep,_) -> not(List.mem dep recent_deps)
   ) older_news in 
   retained_old_news @ recent_news ;;


end ;;  

module Data_for_incompletely_mastered_deps = struct 

  module Crobj = struct 
  let salt = "Data_for_incompletely_mastered_deps." ;;
  let label_for_nod = salt ^ "number_of_days_before_next_rare_visit" ;;
  let label_for_nor  = salt ^ "number_of_rare_visits_already_made" ;;
  
  let of_concrete_object ccrt_obj = 
    let g=Concrete_object.get_record ccrt_obj in 
    {
      number_of_days_before_next_rare_visit =  Crobj_converter.int_of_concrete_object (g label_for_nod);
      number_of_rare_visits_already_made = Crobj_converter.int_of_concrete_object (g label_for_nor) ; 
    } ;;
  
  let to_concrete_object dt = 
   let items =  
   [
     label_for_nod, Crobj_converter.int_to_concrete_object dt.number_of_days_before_next_rare_visit ;
     label_for_nor, Crobj_converter.int_to_concrete_object dt.number_of_rare_visits_already_made ;
   ] in 
   Concrete_object_t.Record items ;;
  
  
end;; 

module Private = struct 

let write_days = function 
  0 -> "today"
  | 1 -> "tomorrow"
  | d -> "in "^(string_of_int d)^" days" ;;

end ;;  

let starter ={number_of_days_before_next_rare_visit=0 ; number_of_rare_visits_already_made=0;} ;;

let to_string dt = 
  let d = required_number_of_rare_visits_for_mastery - dt.number_of_rare_visits_already_made in 
  (string_of_int d)^" rare visits to go before mastery, starting "^(Private.write_days dt.number_of_days_before_next_rare_visit) ;; 

end ;;  

module Mastering_status = struct 

let of_standardized (is_full,data_for_incomplete_mastery) =
    if is_full then Fully_mastered else Not_mastered_yet (data_for_incomplete_mastery) ;;

let to_standardized = function 
    Fully_mastered -> (true,{number_of_days_before_next_rare_visit =0 ; number_of_rare_visits_already_made= 0 ;})
   |Not_mastered_yet (dt) ->  (false,dt);;


module Crobj = struct 

let of_concrete_object ccrt_obj= 
  let (b,dt) = Crobj_converter_combinator.to_pair Crobj_converter.bool_of_concrete_object 
  Data_for_incompletely_mastered_deps.Crobj.of_concrete_object ccrt_obj in
  of_standardized (b,dt);;

let to_concrete_object item =
   let (b,dt) = to_standardized item in 
   Crobj_converter_combinator.of_pair 
          Crobj_converter.bool_to_concrete_object Data_for_incompletely_mastered_deps.Crobj.to_concrete_object (b,dt);;

end ;;   


let to_string = function 
  Fully_mastered -> "mastered"
  |Not_mastered_yet dt ->  Data_for_incompletely_mastered_deps.to_string dt ;;

end ;;  

module Mastering_item = struct 

module Crobj = struct 

let of_concrete_object ccrt_obj= 
  let (dep,status) = Crobj_converter_combinator.to_pair Departement.Crobj.of_concrete_object Mastering_status.Crobj.of_concrete_object ccrt_obj in
  Msti (dep,status);;

let to_concrete_object (Msti (dep,status))= Crobj_converter_combinator.of_pair 
          Departement.Crobj.to_concrete_object Mastering_status.Crobj.to_concrete_object (dep,status);;

end ;;   

end ;;  


module Mastering_manager = struct 

module Crobj = struct 

let of_concrete_object ccrt_obj= Mama(Crobj_converter_combinator.to_list Mastering_item.Crobj.of_concrete_object ccrt_obj);;

let to_concrete_object  (Mama l)= Crobj_converter_combinator.of_list Mastering_item.Crobj.to_concrete_object l;;

end ;;   

let get (Mama l) dep=Option.get(List.find_map (fun(Msti(dep2,status)) ->if dep2=dep then Some status else None ) l) ;; 

let starter = Mama(Image.image ( 
    fun k->let dep=Departement.of_int k in 
    Msti(dep,Not_mastered_yet(Data_for_incompletely_mastered_deps.starter))
  )  Departements.from_southeast_to_northwest) ;;



end ;;   

module Visit = struct 

 let more_visits k =
   if k = 1 
   then "One more visit"
   else (string_of_int k)^" more visits" ;; 

 let more_rare_visits k =
   if k = 1 
   then "One more rare visit"
   else (string_of_int k)^" more rare visits" ;;   

let visited_again is_first_visit = if is_first_visit then "visited" else "revisited" ;;   

let message  = function
    Downfall_after_full_mastery -> "has fallen from heaven. How are the mighty fallen !"
   |Downfall_after_incomplete_mastery -> "has fallen and returned to zero."
   |Effective_repetitive_visit_made(is_first_visit,k) -> "has just been " ^ (visited_again is_first_visit) ^" successfully. "^(more_visits k)^" to go before familiarity."
   |Familiarity_reached -> "is now fully familiar."
   |Next_rare_visit_is_now_possible (k) -> "is now visitable. "^(more_rare_visits k)^" to go before mastery."
   |Effective_rare_visit_made(k) -> "has recently been visited successfully in isolation. "^(more_rare_visits k)^" to go before mastery."
   |Full_mastery_reached -> "is now fully mastered. Congratulations !";; 

let line_for_one (dep,v_result) = (Departement.to_string dep) ^ " " ^ (message v_result) ;;

let lines_for_several l = Image.image line_for_one l ;;
  
end ;;  


module Update_mastering_data = struct 


let start = {
          number_of_days_before_next_rare_visit = 0 ;
          number_of_rare_visits_already_made = 0 ;
        } ;;

let ordinary_day_goes_by dt =    
    let remaining_days = dt.number_of_days_before_next_rare_visit in 
    match remaining_days with 
    0 -> (Not_mastered_yet dt,None)
    | 1 -> (Not_mastered_yet {dt with number_of_days_before_next_rare_visit=0;},Some(Next_rare_visit_is_now_possible(required_number_of_rare_visits_for_mastery-dt.number_of_rare_visits_already_made)))
    |_-> (Not_mastered_yet {dt with number_of_days_before_next_rare_visit=remaining_days-1;},None);; 
   
let register_effective_visit dt = 
  let new_nbr_of_rare_visits = dt.number_of_rare_visits_already_made+1 in
  let remaining=required_number_of_rare_visits_for_mastery-new_nbr_of_rare_visits in  
  if remaining=0 
  then (Fully_mastered,Some Full_mastery_reached) 
  else (Not_mastered_yet({
          number_of_days_before_next_rare_visit = required_number_of_days_between_rare_visits ;
          number_of_rare_visits_already_made = new_nbr_of_rare_visits ;
        }),Some (Effective_rare_visit_made(remaining))) ;;

let react_to_visit_of_self dt visit_was_successful = 
  if not visit_was_successful 
  then let result_opt = (
         if dt = Data_for_incompletely_mastered_deps.starter 
         then None 
         else Some(Downfall_after_incomplete_mastery)
      ) in  
      (Not_mastered_yet start,result_opt)
  else 
  let remaining_days = dt.number_of_days_before_next_rare_visit in 
  if remaining_days > 0 (* the successful visit is too early *) 
  then   ordinary_day_goes_by dt  
  else  register_effective_visit dt ;;

let react_individually_to_visit (Vi(visited_dep,visit_was_successful)) (Msti(dep,mastering_dt))  = 
  match  mastering_dt with 
  Fully_mastered -> 
    if visited_dep <> dep 
    then (Fully_mastered,None)
    else if visit_was_successful 
         then  (Fully_mastered,None)
         else  (Not_mastered_yet(start),Some(Downfall_after_full_mastery))
  |Not_mastered_yet dt ->
    if visited_dep = dep 
    then react_to_visit_of_self dt visit_was_successful
    else ordinary_day_goes_by dt  ;;  

let react_collectively_to_visit visit items  =
  let temp1 = Image.image (fun item->(item,react_individually_to_visit visit item)) items in 
  let new_items = Image.image (fun (Msti(dep,_old_status),(new_status,_result_opt))->
      Msti(dep,new_status)
    ) temp1 
  and news = List.filter_map (fun (Msti(dep,_old_status),(_new_status,result_opt))->Option.map (fun res->(dep,res)) result_opt) temp1 in 
  (new_items,news)  ;;  

end ;;
   




module Pftf_element = struct 

module Crobj = struct 

let of_concrete_object ccrt_obj= 
  let (dep,nm) = Crobj_converter_combinator.to_pair Departement.Crobj.of_concrete_object Crobj_converter.int_of_concrete_object ccrt_obj in
  Pftfe (dep,nm);;

let to_concrete_object (Pftfe (dep,nm))= Crobj_converter_combinator.of_pair 
          Departement.Crobj.to_concrete_object Crobj_converter.int_to_concrete_object (dep,nm);;

end ;;   

end ;;  


module Plan_for_the_future = struct 

let required_number_of_repetitions_for_brainwashing = 5 ;; 

let starter =  Pftf(
  Image.image ( 
    fun k->let dep=Departement.of_int k in 
    Pftfe(dep,required_number_of_repetitions_for_brainwashing)
  )  Departements.from_southeast_to_northwest
) ;;

let react_to_promotion (Pftf l) promoted_dep = 
  Pftf(List.filter(fun (Pftfe(dep,_)) -> dep = promoted_dep) l);;

let react_to_demotion (Pftf l) demoted_dep = 
  let new_l = (
    if List.exists (fun (Pftfe(dep,_remaining_repetitions)) -> dep = demoted_dep) l
    then l 
    else l@[(Pftfe(demoted_dep,required_number_of_repetitions_for_brainwashing))]  
  ) in 
  Pftf(new_l);;

let react_to_visit (Pftf l) (Vi(visited_dep,visit_was_successful)) = 
  match l with 
  [] -> raise Empty_plan
  |(Pftfe(dep,remaining_repetitions))::other_elts ->
     if dep <> visited_dep 
     then (Pftf l,[])  
     else 
     let state_was_initial = (remaining_repetitions=required_number_of_repetitions_for_brainwashing) in 
     if not(visit_was_successful)
     then let new_pftf = Pftf((Pftfe(dep,required_number_of_repetitions_for_brainwashing))::other_elts) in 
          (new_pftf,(if state_was_initial then [] else [dep,Downfall_after_incomplete_mastery]))
     else
     let m=remaining_repetitions-1  in 
     if m=0
     then  (Pftf(other_elts),[dep,Familiarity_reached])
     else  
     let final_pftf = Pftf((Pftfe(dep,m))::other_elts) in  
    (final_pftf,[dep,Effective_repetitive_visit_made(state_was_initial,m)]);; 
   
let next_departement (Pftf l) = let (Pftfe(dep,_))= List.hd l in dep ;; 

let get_status (Pftf l) dep= List.find_map (fun (Pftfe(dep2,k))->if dep2=dep then Some k else None) l ;;

let write_visits = function 1 -> "one visit" |k->(string_of_int k)^" visits" 

let status_to_string = function 
   None -> "familiar"
   |Some k ->(write_visits k)^" before familiarity" ;;
   
let write_status pftf dep = status_to_string(get_status pftf dep) ;;   

module Crobj = struct 

let of_concrete_object ccrt_obj= Pftf (Crobj_converter_combinator.to_list Pftf_element.Crobj.of_concrete_object ccrt_obj);;

let to_concrete_object (Pftf l)= Crobj_converter_combinator.of_list Pftf_element.Crobj.to_concrete_object l;;

end ;;   

end ;;  

let expand_abbreviations text =
    match List.assoc_opt text Departements.abbreviations with 
    None -> text 
    |Some expanded -> expanded ;;   

(*
The "3" below are as follows : 
   number 1 is for the recent news
   number 2 is for the drawing around the current region
   number 3 is for the question & answer session
*)

let main_front_end = Line_based_front_end.make 3 ;;

let rec helper_for_qa_session dep_nbr user_was_always_correct_so_far questions =
  match questions with
  | [] -> let _ = Line_based_front_end.ask main_front_end ~question:"\n Question finished. Press ENTER to go to next question." in 
          let _ = Line_based_front_end.empty_all main_front_end in 
          user_was_always_correct_so_far
  | (question_idx, dep_opt) :: rest ->
      let _ = Line_based_front_end.print_line main_front_end ~update_display:true ("Neighbor " ^ (string_of_int question_idx) ^ " : ") in
      let input_from_user = (flush stdout;read_line ()) in
      let (expected,full_answer) = (match dep_opt with None->("","_(none)") |Some dep ->(Departement.name dep,Departement.to_string dep)) in 
      let user_was_correct = (expand_abbreviations(Cull_string.trim_spaces input_from_user) = expected) in 
      let feedback =(
      if user_was_correct
      then (if dep_opt=None
            then " Correct (the answer is : none)."
            else  "Correct : "^full_answer) 
      else "Wrong, the correct answer is: " ^ expected ^ " ") in   
      Line_based_front_end.print_string main_front_end ~update_display:true (input_from_user^" "^feedback);
      let _ = Line_based_front_end.set_content_at_paragraph main_front_end ~update_display:false 2 (Departements.partial_drawing dep_nbr question_idx) in  
      helper_for_qa_session dep_nbr (user_was_always_correct_so_far && user_was_correct) rest  ;; 

let qa_session (w,dep) =
  let (Dep(dep_nbr,_dep_name)) = dep in   
  let temp1 = List.assoc dep_nbr Departements.rotating_neighbors in 
  let temp2 = Image.image (fun dep_nbr ->
     let dep_name = List.assoc dep_nbr Departements.indexed_names in 
     Some(Dep(dep_nbr,dep_name))  
  ) temp1 in 
  let mstatus = Mastering_manager.get w.mastering_data dep 
  and pstatus = Plan_for_the_future.write_status w.plan dep in   
  let announcement = (string_of_int w.timer) ^ " - " ^ "Current departement : " ^ (Departement.to_string dep) ^ 
  " [ " ^ pstatus ^ ", " ^ (Mastering_status.to_string mstatus) ^ " ]" in 
  let _ = Line_based_front_end.add_lines_to_paragraph main_front_end ~update_display:true 1 [announcement] in 
  helper_for_qa_session  dep_nbr true (Int_range.index_everything (temp2@[None])) ;;





module Status_manager = struct 

module Crobj = struct 
  let salt = "Status_manager." ;;
  let label_for_mastering_data = salt ^ "i_mastering_data" ;;
  let label_for_plan  = salt ^ "i_plan" ;;
  
  let of_concrete_object ccrt_obj = 
    let g=Concrete_object.get_record ccrt_obj in 
    {
    i_mastering_data =  Mastering_manager.Crobj.of_concrete_object (g label_for_mastering_data);
    i_plan = Plan_for_the_future.Crobj.of_concrete_object (g label_for_plan) ; 
   } ;;
  
  let to_concrete_object stm = 
   let items =  
   [
     label_for_mastering_data, Mastering_manager.Crobj.to_concrete_object stm.i_mastering_data ;
     label_for_plan, Plan_for_the_future.Crobj.to_concrete_object stm.i_plan ;
   ] in 
   Concrete_object_t.Record items ;;
  
  
end;; 

let starter = {
    i_mastering_data = Mastering_manager.starter ;
    i_plan =  Plan_for_the_future.starter ; 
   } ;;

let next_random_departement stma current_cursor_value= 
  let (Mama l)= stma.i_mastering_data in 
  let dep_nbrs = Image.image (fun (Msti(Dep(nbr,_),_))->nbr) l in  
  let (next_cursor_value,dep_nbr) = Pseudorandom.next_value_occurring_in_list current_cursor_value dep_nbrs in 
  (next_cursor_value,Departement.of_int dep_nbr);;  

let next_nonrandom_departement stma = 
  Plan_for_the_future.next_departement stma.i_plan ;;    

let react_to_visit stma visit =
   let (Mama old_mastering_data) = stma.i_mastering_data in 
   let (new_mastering_data,news1) = Update_mastering_data.react_collectively_to_visit visit old_mastering_data in
   let (new_plan,news2) = Plan_for_the_future.react_to_visit stma.i_plan visit in 
   ({
    i_mastering_data =  Mama new_mastering_data;
    i_plan = new_plan ; 
   },news1,news2 );;


end ;;  

module World = struct 

  
let next_departement w = 
  if w.timer mod 2 = 1
  then let (next_cursor_value,dep) = Status_manager.next_random_departement w.manager w.cursor_in_pseudorandom_list in 
       (dep,{w with cursor_in_pseudorandom_list = next_cursor_value})
  else (Status_manager.next_nonrandom_departement w.manager,w) ;;  
  
 
module Crobj = struct 
  let salt = "World." ;;
  let label_for_mastering_data = salt ^ "mastering_data" ;;
  let label_for_plan  = salt ^ "plan" ;;
  let label_for_manager  = salt ^ "manager" ;;
  let label_for_timer  = salt ^ "timer" ;;
  let label_for_news_archive  = salt ^ "news_archive" ;;
  let label_for_cursor_in_pseudorandom_list  = salt ^ "cursor_in_pseudorandom_list" ;;
  
  let of_concrete_object ccrt_obj = 
    let g=Concrete_object.get_record ccrt_obj in 
    {
    mastering_data =  Mastering_manager.Crobj.of_concrete_object (g label_for_mastering_data);
    plan = Plan_for_the_future.Crobj.of_concrete_object (g label_for_plan) ; 
    manager = Status_manager.Crobj.of_concrete_object (g label_for_manager) ; 
    timer = Crobj_converter.int_of_concrete_object (g label_for_timer);
    news_archive = News_archive.Crobj.list_of_concrete_object(g label_for_news_archive);
    cursor_in_pseudorandom_list = Crobj_converter.int_of_concrete_object (g label_for_cursor_in_pseudorandom_list);
   } ;;
  
  let to_concrete_object w = 
   let items =  
   [
     label_for_mastering_data, Mastering_manager.Crobj.to_concrete_object w.mastering_data ;
     label_for_plan, Plan_for_the_future.Crobj.to_concrete_object w.plan ;
     label_for_manager, Status_manager.Crobj.to_concrete_object w.manager ;
     label_for_timer, Crobj_converter.int_to_concrete_object ( w.timer ) ;
     label_for_news_archive,News_archive.Crobj.list_to_concrete_object (w.news_archive) ;
     label_for_cursor_in_pseudorandom_list, Crobj_converter.int_to_concrete_object ( w.cursor_in_pseudorandom_list ) ;
   ] in 
   Concrete_object_t.Record items ;;
  
  
end;; 

let ng_nml = (Dfa_root.connectable_to_subpath Fw_big_constant.This_World.root) ^ 
(Dfa_subdirectory.connectable_to_subpath Fw_constant.nongithubbed_nonml_files_subdir) ;; 

let ap_for_persistent_storage = Absolute_path.create_file_if_absent (ng_nml^"departements_q_and_a.txt") ;;

let read () = 
  let text = Io.read_whole_file ap_for_persistent_storage in 
  let answer = Crobj.of_concrete_object(Crobj_parsing.parse(text)) in 
  answer ;;



let default_starter = {
    mastering_data = Mastering_manager.starter ;
    plan =  Plan_for_the_future.starter ; 
    manager = Status_manager.starter ;
    timer = 1;
    news_archive=[];
    cursor_in_pseudorandom_list=0;
   } ;;

let main_ref = ref (try read() with _->default_starter) ;; 


let write () = 
  let text = Crobj_parsing.unparse(Crobj.to_concrete_object (!main_ref)) in 
  Io.overwrite_with ap_for_persistent_storage text;;

let react_to_visit w visit =
   let (new_manager,news1,news2) = Status_manager.react_to_visit w.manager visit in 
   let recent_news = news1 @ news2 in
   let retained_news = News_archive.react_to_recent_news w.news_archive recent_news in  
   let lines_for_retained_news = Visit.lines_for_several retained_news in 
   let _ = Line_based_front_end.add_lines_to_paragraph main_front_end ~update_display:true 1 lines_for_retained_news in 
   ({
    w with
    manager = new_manager;
    timer = w.timer + 1;
    news_archive = retained_news ;
    cursor_in_pseudorandom_list = w.cursor_in_pseudorandom_list;
   },(recent_news,retained_news) );;

let update w =
   let (dep,newer_w) = next_departement w in 
   let visit_was_successful = qa_session (newer_w,dep) in 
   let visit = Vi(dep,visit_was_successful) in 
   react_to_visit newer_w visit;;

let update_main_ref () =
    let (new_w,_) = update (!main_ref) in 
    main_ref:=new_w;
    write();; 

let reset () = (main_ref:=default_starter;write()) ;;


let go () = 
   let _ = (main_ref := read () ) in 
   while true do update_main_ref () done ;;    


end ;;  


let main (_args:string array) = World.go ();;

end ;;

let main = Private.main ;;

