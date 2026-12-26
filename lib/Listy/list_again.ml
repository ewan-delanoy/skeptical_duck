(*

#use"lib/Listy/list_again.ml";;

*)

exception No_leader_found_exn ;; 

module Private = struct

let rec helper_for_common_initial_sublist (treated,to_be_treated1,to_be_treated2) =
  match to_be_treated1 with 
  [] -> (List.rev treated,to_be_treated1,to_be_treated2)
  | a1 :: others1 ->
    (
      match to_be_treated2 with 
      [] -> (List.rev treated,to_be_treated1,to_be_treated2)
      | a2 :: others2 ->
          if a1<>a2
          then (List.rev treated,to_be_treated1,to_be_treated2)
          else helper_for_common_initial_sublist (a1::treated,others1,others2)   
    ) ;;

let common_head_opt lists =
  match lists with 
  [] -> None
  | l1 :: _ ->
   match l1 with 
    [] -> None 
    |a :: _ ->
      if List.exists (function []->true |b::_->b<>a) lists 
      then None 
      else Some a  ;;
      
let rec iterator_for_common_initial_sublist (treated,to_be_treated) = match common_head_opt to_be_treated with 
   None -> (List.rev treated,to_be_treated)
   |Some a -> iterator_for_common_initial_sublist (a::treated, Image.image List.tl to_be_treated)

let common_initial_sublist ll = iterator_for_common_initial_sublist ([],ll) ;;

let common_final_sublist ll =
   let (rev_common,rev_core)= common_initial_sublist (Image.image List.rev ll) in 
   (Image.image List.rev rev_core,List.rev rev_common) ;;

(*

common_final_sublist [[7;1;2;3];[8;9;1;2;3];[10;11;12;1;2;3]] ;;

*)   

let two_sided_common_parts ll=
  let (temp,right) = common_final_sublist ll in 
  let (left,core) = common_initial_sublist temp in 
  (left,core,right) ;; 



let rec iterator_for_finding_and_remembering f (treated,to_be_treated) = 
  match to_be_treated with 
  [] -> None 
  |item :: next_items ->
    if f item 
    then Some(List.rev treated,item,next_items)
    else iterator_for_finding_and_remembering f (item::treated,next_items) ;;

let find_and_remember_opt f items = 
    iterator_for_finding_and_remembering f ([],items) ;;
  
let find_rightmost_and_remember_opt f items = 
  Option.map (fun (rev_right,item,rev_left)->
    (List.rev rev_left,item,List.rev rev_right)) (find_and_remember_opt f (List.rev items))  ;;

let rec helper_for_connected_fibers 
  (treated,start_of_current_fiber,end_of_current_fiber,fiber,fiber_image,to_be_treated) = 
  match to_be_treated with 
  [] -> List.rev (  ((start_of_current_fiber,end_of_current_fiber),List.rev fiber,fiber_image) :: treated)
  |(idx_for_b,b,image_of_b) :: others ->
      if image_of_b<>fiber_image 
     then let newly_treated = ((start_of_current_fiber,end_of_current_fiber),List.rev fiber,fiber_image) :: treated in 
          helper_for_connected_fibers  
          (newly_treated,idx_for_b,idx_for_b,[b],image_of_b,others)  
     else helper_for_connected_fibers 
         (treated,start_of_current_fiber,idx_for_b,b::fiber,fiber_image,others)   ;;

let connected_fibers f l =
   let indexed_l = Int_range.index_everything l in 
   let indexed_l_with_images = Image.image (fun (i,x)->(i,x,f x)) indexed_l in    
   match indexed_l_with_images with 
   [] -> []
   |(idx_for_a,a,image_of_a) :: others ->
      helper_for_connected_fibers  
          ([],idx_for_a,idx_for_a,[a],image_of_a,others)  ;;

let rec helper1_for_interval (accu,b,l) =
  if b =0
  then List.rev accu
  else helper1_for_interval ((List.hd l)::accu,b-1,List.tl l);;          

let rec helper2_for_interval (a,b,l) =
  if a =1
  then helper1_for_interval ([List.hd l],b-1,List.tl l)
  else helper2_for_interval (a-1,b-1,List.tl l);;

let interval l a b =
   let n = List.length l in 
   if (1>a) || (a>b) || (b>n)
   then []
   else helper2_for_interval (a,b,l) ;; 

let replace_if_proposed replacements x =
  match List.assoc_opt x replacements with 
   None -> x 
   |(Some y) -> y ;;

let decompose_using_prefix_opt l pref = 
  let (_common,left,right) = helper_for_common_initial_sublist ([],l,pref) in 
  if right=[]
  then Some left 
  else None ;;

(*

decompose_using_prefix_opt (Int_range.range 1 7) (Int_range.range 1 3);;
decompose_using_prefix_opt (Int_range.range 1 7) (Int_range.range 2 4);;
*)  

let decompose_using_pattern_opt l pattern = 
  List.find_map (fun pref ->Option.map (fun res->(pref,res)) 
  (decompose_using_prefix_opt l pref)) pattern ;;

(*

decompose_using_pattern_opt (Int_range.range 1 7) [[8];(Int_range.range 1 3);[9;10]];;
*)    

let rec iterator_for_finding_interval_sublist_and_remembering itvsub (treated,to_be_treated) = 
  match to_be_treated with 
  [] -> None 
  |item :: next_items ->
    match decompose_using_prefix_opt to_be_treated itvsub with 
    None -> iterator_for_finding_interval_sublist_and_remembering itvsub (item::treated,next_items) 
    |Some right ->Some(List.rev treated,right) ;;

let find_interval_sublist_and_remember_opt itvsub items = 
    iterator_for_finding_interval_sublist_and_remembering itvsub ([],items) ;;

let rec iterator_for_finding_pattern_and_remembering pattern (treated,to_be_treated) = 
  match to_be_treated with 
  [] -> None 
  |item :: next_items ->
    match decompose_using_pattern_opt to_be_treated pattern with 
    None -> iterator_for_finding_pattern_and_remembering pattern (item::treated,next_items) 
    |Some (middle,right) ->Some(List.rev treated,middle,right) ;;

let find_pattern_and_remember_opt pattern items = 
    iterator_for_finding_pattern_and_remembering pattern ([],items) ;;

let find_rightmost_pattern_and_remember_opt f items = 
  Option.map (fun (rev_right,item,rev_left)->
    (List.rev rev_left,item,List.rev rev_right)) (find_pattern_and_remember_opt f (List.rev items))  ;;


let rec helper_for_computing_leaders_and_followers f (treated,current_pair) =
    let (current_leader,after_current_leader) = current_pair in 
    match find_and_remember_opt f after_current_leader with 
    None -> List.rev ( (current_leader,after_current_leader)::treated)
    |Some(before_next_leader,next_leader,after_next_leader) ->
        let next_treated= (current_leader,before_next_leader) :: treated 
        and next_pair = (next_leader,after_next_leader) in 
        helper_for_computing_leaders_and_followers f (next_treated,next_pair) ;;



let leaders_and_followers f l=
   match find_and_remember_opt f l with 
    None -> raise No_leader_found_exn
    |Some(before_first_leader,first_leader,after_first_leader) ->
        (before_first_leader, helper_for_computing_leaders_and_followers f ([],(first_leader,after_first_leader))) ;;

let rec inner_helper_for_filtering_and_remembering f x_false x_true (treated,to_be_treated) = match to_be_treated with 
  []->(List.rev treated,(Some x_false,Some x_true))
  |z::others ->
     if f z 
     then inner_helper_for_filtering_and_remembering f x_false x_true (z::treated,others) 
     else inner_helper_for_filtering_and_remembering f x_false x_true (treated,others) ;;

let rec helper1_for_filtering_and_remembering f x_true (treated,to_be_treated) = match to_be_treated with 
  []->(List.rev treated,(None,Some x_true))
  |y::others ->
     if f y 
     then helper1_for_filtering_and_remembering f x_true (y::treated,others) 
     else inner_helper_for_filtering_and_remembering f y x_true (treated,others) ;;
   

let rec helper2_for_filtering_and_remembering f x_false (treated,to_be_treated) = match to_be_treated with 
  []->(List.rev treated,(Some x_false,None))
  |y::others ->
     if f y 
     then inner_helper_for_filtering_and_remembering f x_false y (y::treated,others)
     else helper2_for_filtering_and_remembering f x_false (treated,others) ;;     


let filter_and_remember f l = match l with 
  [] ->([],(None,None))
  |x::others ->
     if f x 
     then helper1_for_filtering_and_remembering f x ([x],others) 
     else helper2_for_filtering_and_remembering f x ([x],others) ;;
   
let rec helper_for_best_effort_combine (treated,l1,l2)=
  match l1 with 
  [] -> List.rev treated 
  |x1 :: others1 -> 
      match l2 with 
     [] -> List.rev treated 
    |x2 :: others2 -> helper_for_best_effort_combine ((x1,x2)::treated,others1,others2) ;;
    
let walk_list_and_remember_both_sides=function
   []->[]
   |u::v->
     let rec tempf=
    (function
       ((graet,x,da_ober),accu)->
       let accu2=(graet,x,da_ober)::accu in
        match da_ober with
       []->accu2
      |a::b->tempf((x::graet,a,b),accu2)
    ) in
    tempf(([],u,v),[]);;    

end ;;    

let assoc_right_opt y l = 
    Option.map fst (List.find_opt (fun p->snd(p)=y) l);;

(*
assoc_right_opt 3 (Int_range.scale (fun t->(t*t,t)) 1 7) ;;
*)

let best_effort_combine l1 l2= Private.helper_for_best_effort_combine ([],l1,l2) ;;
(*
best_effort_combine [1; 2; 3; 4; 5; 6; 7] [83; 84; 85; 86; 87] ;;

*)
let common_initial_sublist ll = Private.iterator_for_common_initial_sublist ([],ll) ;;

(*
common_initial_sublist [[1;2;3;7;8];[1;2;3;9];[1;2;3;10;11]] ;; 
*)

let connected_fibers = Private.connected_fibers ;;
(*
connected_fibers (fun x->int_of_float(floor(sqrt(float_of_int x)))) (Int_range.range 1 50) ;;
*)

let cut k l = (List.take k l,List.drop k l) ;;
(*
cut 3 [1; 2; 3; 4; 5; 6; 7; 8; 9; 10] ;;
*)


let filter_and_remember = Private.filter_and_remember ;;

(*

filter_and_remember (fun x->x<60) (Int_range.range 1 50) ;;
filter_and_remember (fun x->x>60) (Int_range.range 1 50) ;;
filter_and_remember (fun x->x<10) (Int_range.range 1 50) ;;

*)


let find_and_remember_opt = Private.find_and_remember_opt ;;

(*

find_and_remember_opt (fun x->x=7) [1; 2; 3; 4; 5; 6; 7; 8; 9; 10] ;;

*)


let find_interval_sublist_and_remember_opt = Private.find_interval_sublist_and_remember_opt ;;    

(*

find_interval_sublist_and_remember_opt (Int_range.range 3 7) (Int_range.range 1 10) ;;

*)

let find_pattern_and_remember_opt = Private.find_pattern_and_remember_opt ;;

(*

find_pattern_and_remember_opt [[8];(Int_range.range 4 7);[9]] (Int_range.range 1 30) ;;

*)

let find_rightmost_and_remember_opt = Private.find_rightmost_and_remember_opt ;;

(*

find_rightmost_and_remember_opt (fun x->List.mem x [3;7;20]) (Int_range.range 1 30) ;;

*)

let find_rightmost_pattern_and_remember_opt = Private.find_rightmost_pattern_and_remember_opt ;;

(*


find_pattern_and_remember_opt  [[8];(Int_range.range 4 7);[9]] ([4;5;6;7]@(Int_range.range 1 30)) ;;

find_rightmost_pattern_and_remember_opt  [[8];(Int_range.range 4 7);[9]] ([4;5;6;7]@(Int_range.range 1 30)) ;;

*)

exception Head_with_tail_exn ;; 

let head_with_tail x=match x with
    []->raise(Head_with_tail_exn)
    |a::b->(a,b);;

let index_of_in x ll=
    let rec sub_f=(function (j,l)->match l with
    []->(-1)      
    |u::v->if u=x then j else sub_f(j+1,v)) in
    sub_f(1,ll);;

let index_of_in_opt x ll=
    let rec sub_f=(function (j,l)->match l with
    []->None      
    |u::v->if u=x then Some j else sub_f(j+1,v)) in
    sub_f(1,ll);;


let interval = Private.interval ;;

(* interval (Int_range.range 1 7) 2 5 ;; *)

let leaders_and_followers = Private.leaders_and_followers ;;

(*

leaders_and_followers (fun x->List.mem x [4;9;16;25]) (Int_range.range 1 30) ;;

*)

exception Long_head_with_tail_exn of int*int;;

let long_head_with_tail r l=
       let rec tempf=(function (j,kleiz,dehou)->
        if j=0 
        then (kleiz,dehou) 
        else match dehou with
            []->raise(Long_head_with_tail_exn(r,List.length l))
            |a::others->tempf(j-1,a::kleiz,others)
        ) in
        tempf(r,[],l);;

(*

long_head_with_tail 3 (Int_range.range 1 7);;

*)        
    
let long_head r l=if (r>(List.length l)) then l else List.rev(fst(long_head_with_tail(r)(l)));;
    

let rec next_in_line_opt x0 l =
  match l with 
  [] -> None 
  |x::others ->
     if x<>x0 
     then next_in_line_opt x0 others
     else
     if others=[] 
     then None 
     else Some(List.hd others) ;;

(*

next_in_line_opt 26 [17;26;35;44] ;;

*)     

let nonredundant_version l=
  let rec tempf=(
    fun (treated,to_be_treated)->
      match to_be_treated with
      []->List.rev treated
      |a::others->if List.mem a treated
                    then tempf(treated,others)
                    else tempf(a::treated,others)
  ) in
  tempf([],l);;


let pepper separator l = 
  match l with 
  [] -> []
  |a :: others ->
     a @ (List.flatten(Image.image (fun y->separator@y) others)) ;; 

(*

pepper [800;809] [[1]; [2]; [3]; [4]; [5]; [6]; [7]] ;;

*)     

let power_set l=
  let rec tempf=(function 
     (treated,to_be_treated)->match to_be_treated with
     []->treated
    |a::others->tempf(treated@(Image.image(function y->a::y)(treated)),others)
  ) in
  tempf([[]],List.rev l );;

let replace_if_proposed = Private.replace_if_proposed ;;


let rev_map f l=
  let rec tempf=(
    fun (treated,to_be_treated)->match to_be_treated with
    []->treated
    |a::others->tempf((f a)::treated,others)
  ) in
  tempf([],l);;

 
let rename_according_to_occurrence_rank l =   
  let indexed_l = Int_range.index_everything l in  
  let nonunique_old_names = Image.image snd l in 
  let old_names = nonredundant_version nonunique_old_names in 
  let occurrences_for_old_names = Image.image (fun name ->(name,List.filter_map (fun (idx,pair)->
   if snd(pair)=name then Some idx else None) indexed_l)) old_names in 
  let compute_new_name = (fun (idx,(thing,old_name)) ->
   let occs = List.assoc old_name occurrences_for_old_names in 
   if List.length(occs)=1 then (thing,old_name) else 
   let rank_among_occurrences = index_of_in idx occs in 
   (thing,old_name^(string_of_int rank_among_occurrences))  
   ) in
  Image.image compute_new_name indexed_l ;;
  

(*

rename_according_to_occurrence_rank (Image.image (fun x->(x,x)) ["A";"B";"C";"D";"B";"E";"F";"D";"E"]) ;;


*)  

let starts_with l1 l2 = 
   let (_common,_left,right) = Private.helper_for_common_initial_sublist ([],l1,l2) in 
  right=[];;

(*

starts_with (Int_range.range 1 3) (Int_range.range 1 7) ;;
starts_with (Int_range.range 1 7) (Int_range.range 1 3) ;;

*)

let sublist_with_indices l indices = Image.image (fun k->List.nth l (k-1)) indices ;;

(* sublist_with_indices  ["1"; "2"; "3"; "4"; "5"; "6"; "7"; "8"; "9"; "10"] [2;3;7] ;; *)
  

let two_sided_common_parts = Private.two_sided_common_parts ;;

(*

two_sided_common_parts [[107;24;7;1;2;3];[107;24;8;9;1;2;3];[107;24;10;11;12;1;2;3]] ;;

*)   

let two_sided_cutting (length_before,length_after) l = 
   let (left,temp) = (List.take length_before l,List.drop length_before l) in 
   let m = List.length(temp)-length_after in 
   let (center,right)= (List.take m temp,List.drop m temp) in 
   (left,center,right) ;;
  
(*

two_sided_cutting (2,3) (Int_range.range 1 9);;


*)   

let universal_delta_list l=
  let rec sub_f=(function (accu,a,rl)->match rl with
      []->List.rev(accu)
    |b::x->sub_f((a,b)::accu,b,x)
  ) in
  match l with
  []->[]
  |u::v->sub_f([],u,v);;

let universal_tridelta_list l=
  let rec sub_f=(function (accu,a,b,rl)->match rl with
      []->List.rev(accu)
    |c::others->sub_f((a,b,c)::accu,b,c,others)
  ) in
  match l with
  []->[]
  |u1::others1->
    match others1 with 
     [] -> []
     |u2::others2 ->sub_f([],u1,u2,others2);;


(*

universal_tridelta_list [1; 2; 3; 4; 5; 6; 7] ;;

*)

let walk_list_and_remember_both_sides = Private.walk_list_and_remember_both_sides ;;

(*

walk_list_and_remember_both_sides [1; 2; 3; 4; 5; 6; 7; 8; 9; 10] ;;

*)