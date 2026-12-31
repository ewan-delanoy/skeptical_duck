open Skeptical_duck_lib ;; 
open Needed_values ;;

(************************************************************************************************************************
 Entry 20 : Musings over extra condition on De Bruijn sequences (II)
************************************************************************************************************************)
module Snip20 = struct 

let i_order = Total_ordering.for_integers ;;
let i_forget_order = Ordered.to_list ;;
let i_setminus = Ordered.setminus i_order ;;
let i_sort = Ordered.sort i_order ;;
let i_outsert = Ordered.outsert i_order ;;

let i2_order = Total_ordering.product i_order i_order ;;
let i2_insert = Ordered.insert i2_order ;;
let i2_mem = Ordered.mem i2_order ;;

type walker = {
  sequence : int list ;
  pairs : (int * int) Ordered.ordered_list 
} ;;

type analysis_result = 
  Repeated_pair of int * int 
  |Repeated_value of int 
  |Hedgehog1 of int *int 
  |Too_early of int
  |Hedgehog2 of int *int ;;

let fixed_n = 6 ;;
let all_indices = Int_range.range 1 fixed_n ;;

let seemingly_reachable_neighbors w x =
    List.filter (fun y->not(i2_mem (x,y) w.pairs)) all_indices ;;

let full_indices w = 
  List.filter (fun x->seemingly_reachable_neighbors w x=[]) all_indices ;;

let test1_for_compatibility w candidate =
   if List.length(w.sequence)<1 then None else
   let a = List.hd w.sequence in
   if i2_mem (a,candidate) w.pairs
   then Some(a,candidate)
   else None ;; 

let test2_for_compatibility w candidate =
   if List.length(w.sequence)<2 then None else
   if candidate = (List.nth w.sequence 1)
   then Some candidate 
   else None ;;   

let test3_for_compatibility w candidate =
   if List.length(w.sequence)<1 then None else
   let a1 = List.hd w.sequence in
   if seemingly_reachable_neighbors w candidate = [a1]
   then Some(candidate,a1)
   else None ;;    

let test4_for_compatibility w candidate =
   if (seemingly_reachable_neighbors w candidate = []) && (List.length(w.sequence)<(fixed_n * fixed_n)) 
   then Some(candidate)
   else None ;;

let test5_for_compatibility w candidate =
   if (not(
      ((List.take 1 w.sequence)=[candidate]) && 
      (List.length(w.sequence)<(fixed_n * fixed_n)-1)
   ))
   then None 
   else
   let indices1 = seemingly_reachable_neighbors w candidate in  
   let indices2 = List.filter (fun t->(t<>candidate)&&(seemingly_reachable_neighbors w t)<>[]) indices1 in 
   if List.length(indices2)<>1
   then None 
   else 
   let a1 = List.hd indices2 in 
   if (seemingly_reachable_neighbors w a1=[candidate]) 
   then Some(candidate,a1)
   else None ;; 

let full_test_for_compatibility w candidate=
  match test1_for_compatibility w candidate with 
  (Some(a,b)) -> Some(Repeated_pair(a,b))
  |None -> 
  match test2_for_compatibility w candidate with 
   (Some(v)) -> Some(Repeated_value(v))
  |None -> 
  match test3_for_compatibility w candidate with 
   (Some(a2,b2)) -> Some(Hedgehog1(a2,b2))
  |None -> 
  match test4_for_compatibility w candidate with 
    (Some(v)) -> Some(Too_early(v))
  |None -> 
  match test5_for_compatibility w candidate with 
   (Some(a3,b3)) -> Some(Hedgehog2(a3,b3))
  |None ->   
      None ;;



let effective_son_for_one w candidate =
  match w.sequence with 
  [] -> {sequence=[candidate];pairs=Ordered.empty_set} 
  |a::others ->
    {sequence=candidate::w.sequence;pairs=i2_insert (a,candidate) w.pairs} 
  ;;

let sons_for_one w =
   List.filter_map (
    fun candidate -> match full_test_for_compatibility w candidate with 
    None -> Some(effective_son_for_one w candidate)
    |Some _ -> None
   )  all_indices ;;   

exception No_future of (int * analysis_result) list ;;

let next w = 
  match sons_for_one w with 
  [] -> raise(No_future (Image.image (fun k->(k,Option.get(full_test_for_compatibility w k))) all_indices))
  |h::others -> h ;;
   


let starter = {sequence=[1;1];pairs=Ordered.singleton (1,1)}   ;;

let ff = Memoized.recursive (fun old_f j->
   if j<=2 then starter else
   next(old_f (j-1))   
) ;;

(*
let w0 = ff 32 ;;

let candidate = 6 ;;
let indices1 = seemingly_reachable_neighbors w0 candidate ;;
let check1 = (List.length(w0.sequence)<(fixed_n * fixed_n)-2) ;;
let indices2 = List.filter (fun t->(seemingly_reachable_neighbors w0 t)<>[]) indices1 ;;
let check2 = (List.mem candidate indices2) ;;
let indices3 = List.filter (fun t->(t<>candidate)&&(seemingly_reachable_neighbors w0 t)<>[]) indices1;;
let check3 = (List.length(indices3)=1) ;; 
let a1 = List.hd indices3 ;;

let check4 = seemingly_reachable_neighbors w a1=[candidate]

let test5_for_compatibility w candidate =
   if (not(
      ((List.take 1 w.sequence)=[candidate]) && 
      (List.length(w.sequence)<(fixed_n * fixed_n)-1)
   ))
   then None 
   else
   let indices1_again = seemingly_reachable_neighbors w candidate in  
   let indices3 = List.filter (fun t->(t<>candidate)&&(seemingly_reachable_neighbors w t)<>[]) indices1_again in 
   if List.length(indices3)<>1
   then None 
   else 
   let a1 = List.hd indices3 in 
   if (seemingly_reachable_neighbors w a1=[candidate]) 
   then Some(candidate,a1)
   else None ;; 

*)

(*

#use"watched/watched_not_githubbed/jug.ml";;

*)

end;;

(************************************************************************************************************************
 Entry 19 : Musings over extra condition on De Bruijn sequences
************************************************************************************************************************)
module Snip19 = struct 

let i_order = Total_ordering.for_integers ;;
let i2_order = Total_ordering.product i_order i_order ;;
let i2_insert = Ordered.insert i2_order ;;
let i2_mem = Ordered.mem i2_order ;;

let test1_for_compatibility (li,pairs) candidate =
   if List.length(li)<1 then true else
   let a = List.hd li in 
   not(i2_mem (a,candidate) pairs) ;;

let test2_for_compatibility (li,pairs) candidate =
   if List.length(li)<2 then true else
   (candidate <> (List.nth li 1)) ;;   

let test_for_compatibility data candidate = 
    (test1_for_compatibility data candidate)
    &&
     (test2_for_compatibility data candidate)  ;;

let effective_son_for_one (li,pairs) candidate =
  match li with 
  [] -> ([candidate],Ordered.empty_set) 
  |a::others ->
    (candidate::li,i2_insert (a,candidate) pairs)
  ;;

let sons_for_one n data =
   List.filter_map (
     fun candidate ->
      if not(test_for_compatibility data candidate)
      then None 
      else Some(effective_son_for_one data candidate)   
   )  (Int_range.range 1 n) ;;   

let sons_for_several (n,individuals) =
   (n,List.flatten(Image.image(sons_for_one n) individuals)) ;;   

let starter n = (n,[[1;1],Ordered.singleton (1,1)])   ;;

let uncurried_ff = Memoized.recursive (fun old_f (n,k)->
   if k<3 then snd(starter n) else
   snd(sons_for_several (n,old_f (n,k-1)))   
) ;;

let ff n k = uncurried_ff (n,k) ;;

let gg = Memoized.make(fun n-> ff n (1+n*n)) ;;


let igniter = ([5; 3; 4; 4; 3; 3; 6; 1; 5; 2; 4; 1; 3; 2; 5; 1; 4; 2; 3; 1; 2; 2; 1; 1],
 Ordered.Se
  [(1, 1); (1, 2); (1, 3); (1, 4); (1, 5); (1, 6); (2, 1); (2, 2); (2, 3);
   (2, 4); (2, 5); (3, 1); (3, 2); (3, 3); (3, 4); (3, 5); (4, 1); (4, 2);
   (4, 3); (4, 4); (5, 1); (5, 2); (6, 3)]) ;;

let pp = Memoized.recursive (fun old_f k->
   if k<=24 then [igniter] else
   snd(sons_for_several (6,old_f (k-1)))   
) ;;

(*
let igniter = ([3; 2; 5; 1; 4; 2; 3; 1; 2; 2; 1; 1],
 Ordered.Se
  [(1, 1); (1, 2); (1, 3); (1, 5); (2, 1); (2, 2); (2, 3); (2, 4); (3, 2);
   (4, 1); (5, 2)]) ;;

let pp = Memoized.recursive (fun old_f k->
   if k<=12 then [igniter] else
   snd(sons_for_several (6,old_f (k-1)))   
) ;;

*)

(*
let starter2 = (5,[([4; 1; 3; 2; 5; 1; 4; 2; 3; 1; 2; 2; 1; 1],
 Ordered.Se
  [(1, 1); (1, 2); (1, 3); (1, 4); (1, 5); (2, 1); (2, 2); (2, 3); (2, 4);
   (3, 1); (3, 2); (4, 1); (5, 2)])
])   ;;

let pp = Memoized.recursive (fun old_f k->
   if k<15 then snd(starter2) else
   snd(sons_for_several (5,old_f (k-1)))   
) ;;

*)

let sol4 = 
[1; 1; 2; 2; 1; 3; 2; 4; 3; 1; 4; 2; 3; 3; 4; 4; 1] ;;

let sol5= 
[1; 1; 2; 2; 1; 3; 2; 4; 1; 5; 2; 3; 1; 4; 2; 5; 3; 3; 4; 4; 5; 5; 4; 3; 5; 1] ;; 
end;;

(************************************************************************************************************************
 Entry 18 :    Transfer large paragraph of one file to another
************************************************************************************************************************)
module Snip18 = struct 

let initial_text = Needed_values.rf "lib/Text_editing/Pgfmath_writer/pgfmath_example.ml";;

let excerpt = Lines_in_text.interval initial_text 12 202 ;;

let file_to_be_enlarged = Absolute_path.of_string "lib/Text_editing/Pgfmath_writer/pgfmath_collected_examples.ml";;

let act k = Lines_in_text.insert_after_line_inside_file 
  file_to_be_enlarged ~line_number:k ~inserted_snippet:excerpt ;;  

end;;

(************************************************************************************************************************
 Entry 17 :    Replacement for read_line in debugging mode
************************************************************************************************************************)
module Snip17 = struct 
   
let counter_for_dearline = ref 0 ;;

let dear_line () =
   let c= (!counter_for_dearline)+1 in 
   counter_for_dearline:=c;
   List.nth ["hsv";"Suisse";"Jura";"sel";"Rhône";"Isère";"Savoie";"Ru";"";"";"";""] (c-1) ;; 


end;;

(************************************************************************************************************************
 Entry 16 : Debugging session for Executable_dupa
************************************************************************************************************************)
module Snip16 = struct 

(*

module Snip16 = struct 

(*
Pgfmath_environment.write Pgfmath_example.env_for_a ;;

Pgfmath_environment.write Pgfmath_example.env_for_ir ;; 



let z1 = (!(Line_based_front_end.Private.Unconstrained.ref_for_successive_values)) ;;

let z2 = List.nth z1 0 ;;
let z3 = List.nth z1 1 ;;

Pri.Cursor.next_value_occurring_in_list 4 (Int_range.range 1 95);;

Executable_dupa.main [||];;
*)


module Pri = Executable_dupa.Private ;;
module W = Pri.World ;;
open Pri ;;
open W ;;





let bad1 () = 

   (main_ref:=default_starter;
    update_main_ref(); 
   update_main_ref()) ;;  

(* expand update_main_ref *)

let bad2 () =
  (
    main_ref:=default_starter;
    let (new_w,_) = update (!main_ref) in 
    main_ref:=new_w;
    write();
    update_main_ref()
  );;    

(* expand update *)    

let bad3 () =
  (
    main_ref:=default_starter;
    let w= default_starter in 
    let (dep,newer_w) = next_departement w in 
    let visit_was_successful = qa_session (newer_w,dep) in 
    let visit = Vi(dep,visit_was_successful) in 
    let (new_w,_) =  react_to_visit newer_w visit in 
    main_ref:=new_w;
    write();
    update_main_ref()
  );;    


(* expand qa_session *) 

let bad4 () =
  (
    main_ref:=default_starter;
    let w= default_starter in 
    let (dep,newer_w) = next_departement w in 
    let (Dep(dep_nbr,_dep_name)) = dep in   
    let temp1 = List.assoc dep_nbr Departements.rotating_neighbors in 
    let temp2 = Image.image (fun dep_nbr ->
     let dep_name = List.assoc dep_nbr Departements.indexed_names in 
     Some(Dep(dep_nbr,dep_name))  
    ) temp1 in 
    let mstatus = Mastering_manager.get newer_w.mastering_data dep 
    and pstatus = Plan_for_the_future.write_status newer_w.plan dep in   
    let announcement = (string_of_int newer_w.timer) ^ " - " ^ "Current departement : " ^ (Departement.to_string dep) ^ 
    " [ " ^ pstatus ^ ", " ^ (Mastering_status.to_string mstatus) ^ " ]" in 
    let _ = Line_based_front_end.set_content_at_paragraph main_front_end ~update_display:true 1 [announcement] in
    let visit_was_successful = helper_for_qa_session  dep_nbr true (Int_range.index_everything (temp2@[None])) in 
    let visit = Vi(dep,visit_was_successful) in 
    let (new_w,_) =  react_to_visit newer_w visit in 
    main_ref:=new_w;
    write();
    update_main_ref()
  );;

(* expand helper_for_qa_session *) 

let bad5 () =
  (
    main_ref:=default_starter;
    let w= default_starter in 
    let (dep,newer_w) = next_departement w in 
    let (Dep(dep_nbr,_dep_name)) = dep in   
    let temp1 = List.assoc dep_nbr Departements.rotating_neighbors in 
    let temp2 = Image.image (fun dep_nbr ->
     let dep_name = List.assoc dep_nbr Departements.indexed_names in 
     Some(Dep(dep_nbr,dep_name))  
    ) temp1 in 
    let mstatus = Mastering_manager.get newer_w.mastering_data dep 
    and pstatus = Plan_for_the_future.write_status newer_w.plan dep in   
    let announcement = (string_of_int newer_w.timer) ^ " - " ^ "Current departement : " ^ (Departement.to_string dep) ^ 
    " [ " ^ pstatus ^ ", " ^ (Mastering_status.to_string mstatus) ^ " ]" in 
    let _ = Line_based_front_end.set_content_at_paragraph main_front_end ~update_display:true 1 [announcement] in
    let user_was_always_correct_so_far=true and questions = (Int_range.index_everything (temp2@[None])) in 
    let ((question_idx, dep_opt),rest) = List_again.head_with_tail questions in  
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
    let visit_was_successful = helper_for_qa_session  dep_nbr (user_was_always_correct_so_far && user_was_correct) rest in 
    let visit = Vi(dep,visit_was_successful) in 
    let (new_w,_) =  react_to_visit newer_w visit in 
    main_ref:=new_w;
    write();
    update_main_ref()
  );;  

(* simplify read_line *) 

let bad6 () =
  (
    main_ref:=default_starter;
    let w= default_starter in 
    let (dep,newer_w) = next_departement w in 
    let (Dep(dep_nbr,_dep_name)) = dep in   
    let temp1 = List.assoc dep_nbr Departements.rotating_neighbors in 
    let temp2 = Image.image (fun dep_nbr ->
     let dep_name = List.assoc dep_nbr Departements.indexed_names in 
     Some(Dep(dep_nbr,dep_name))  
    ) temp1 in 
    let mstatus = Mastering_manager.get newer_w.mastering_data dep 
    and pstatus = Plan_for_the_future.write_status newer_w.plan dep in   
    let announcement = (string_of_int newer_w.timer) ^ " - " ^ "Current departement : " ^ (Departement.to_string dep) ^ 
    " [ " ^ pstatus ^ ", " ^ (Mastering_status.to_string mstatus) ^ " ]" in 
    let _ = Line_based_front_end.set_content_at_paragraph main_front_end ~update_display:true 1 [announcement] in

    let user_was_always_correct_so_far=true and questions = (Int_range.index_everything (temp2@[None])) in 
    let ((question_idx, dep_opt),rest) = List_again.head_with_tail questions in  
    let _ = Line_based_front_end.print_line main_front_end ~update_display:true ("Neighbor " ^ (string_of_int question_idx) ^ " : ") in
    let input_from_user = "hsv" in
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
    let visit_was_successful = helper_for_qa_session  dep_nbr (user_was_always_correct_so_far && user_was_correct) rest in 
    let visit = Vi(dep,visit_was_successful) in 
    let (new_w,_) =  react_to_visit newer_w visit in 
    main_ref:=new_w;
    write();
    update_main_ref()
  );;    

(* expand  helper_for_qa_session && simplify readline call*) 

let bad7 () =
  (
    main_ref:=default_starter;
    let w= default_starter in 
    let (dep,newer_w) = next_departement w in 
    let (Dep(dep_nbr,_dep_name)) = dep in   
    let temp1 = List.assoc dep_nbr Departements.rotating_neighbors in 
    let temp2 = Image.image (fun dep_nbr ->
     let dep_name = List.assoc dep_nbr Departements.indexed_names in 
     Some(Dep(dep_nbr,dep_name))  
    ) temp1 in 
    let mstatus = Mastering_manager.get newer_w.mastering_data dep 
    and pstatus = Plan_for_the_future.write_status newer_w.plan dep in   
    let announcement = (string_of_int newer_w.timer) ^ " - " ^ "Current departement : " ^ (Departement.to_string dep) ^ 
    " [ " ^ pstatus ^ ", " ^ (Mastering_status.to_string mstatus) ^ " ]" in 
    let _ = Line_based_front_end.set_content_at_paragraph main_front_end ~update_display:true 1 [announcement] in

    let user_was_always_correct_so_far=true and questions = (Int_range.index_everything (temp2@[None])) in 
    let ((question_idx, dep_opt),rest) = List_again.head_with_tail questions in  
    let _ = Line_based_front_end.print_line main_front_end ~update_display:true ("Neighbor " ^ (string_of_int question_idx) ^ " : ") in
    let input_from_user = "hsv" in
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
    
    let user_was_always_correct_so_far2=(user_was_always_correct_so_far && user_was_correct) and questions2 = rest in 
    let ((question_idx2, dep_opt2),rest2) = List_again.head_with_tail questions2 in  
    let _ = Line_based_front_end.print_line main_front_end ~update_display:true ("Neighbor " ^ (string_of_int question_idx2) ^ " : ") in
    let input_from_user2 = "Suisse" in
    let (expected2,full_answer2) = (match dep_opt2 with None->("","_(none)") |Some dep ->(Departement.name dep,Departement.to_string dep)) in 
    let user_was_correct2 = (expand_abbreviations(Cull_string.trim_spaces input_from_user2) = expected2) in 
    let feedback2 =(
    if user_was_correct2
    then (if dep_opt2=None
            then " Correct (the answer is : none)."
            else  "Correct : "^full_answer2) 
    else "Wrong, the correct answer is: " ^ expected2 ^ " ") in   
    Line_based_front_end.print_string main_front_end ~update_display:true (input_from_user2^" "^feedback2);
    let _ = Line_based_front_end.set_content_at_paragraph main_front_end ~update_display:false 2 (Departements.partial_drawing dep_nbr question_idx2) in  
      
    let visit_was_successful = helper_for_qa_session  dep_nbr (user_was_always_correct_so_far2 && user_was_correct2) rest2  in 
    let visit = Vi(dep,visit_was_successful) in 
    let (new_w,_) =  react_to_visit newer_w visit in 
    main_ref:=new_w;
    write();
    update_main_ref()
  );;    



(* expand  helper_for_qa_session && simplify readline call several times *) 

let bad8 () =
  (
    main_ref:=default_starter;
    let w= default_starter in 
    let (dep,newer_w) = next_departement w in 
    let (Dep(dep_nbr,_dep_name)) = dep in   
    let temp1 = List.assoc dep_nbr Departements.rotating_neighbors in 
    let temp2 = Image.image (fun dep_nbr ->
     let dep_name = List.assoc dep_nbr Departements.indexed_names in 
     Some(Dep(dep_nbr,dep_name))  
    ) temp1 in 
    let mstatus = Mastering_manager.get newer_w.mastering_data dep 
    and pstatus = Plan_for_the_future.write_status newer_w.plan dep in   
    let announcement = (string_of_int newer_w.timer) ^ " - " ^ "Current departement : " ^ (Departement.to_string dep) ^ 
    " [ " ^ pstatus ^ ", " ^ (Mastering_status.to_string mstatus) ^ " ]" in 
    let _ = Line_based_front_end.set_content_at_paragraph main_front_end ~update_display:true 1 [announcement] in

    let user_was_always_correct_so_far=true and questions = (Int_range.index_everything (temp2@[None])) in 
    let ((question_idx, dep_opt),rest) = List_again.head_with_tail questions in  
    let _ = Line_based_front_end.print_line main_front_end ~update_display:true ("Neighbor " ^ (string_of_int question_idx) ^ " : ") in
    let input_from_user = "hsv" in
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
    
    let user_was_always_correct_so_far2=(user_was_always_correct_so_far && user_was_correct) and questions2 = rest in 
    let ((question_idx2, dep_opt2),rest2) = List_again.head_with_tail questions2 in  
    let _ = Line_based_front_end.print_line main_front_end ~update_display:true ("Neighbor " ^ (string_of_int question_idx2) ^ " : ") in
    let input_from_user2 = "Suisse" in
    let (expected2,full_answer2) = (match dep_opt2 with None->("","_(none)") |Some dep ->(Departement.name dep,Departement.to_string dep)) in 
    let user_was_correct2 = (expand_abbreviations(Cull_string.trim_spaces input_from_user2) = expected2) in 
    let feedback2 =(
    if user_was_correct2
    then (if dep_opt2=None
            then " Correct (the answer is : none)."
            else  "Correct : "^full_answer2) 
    else "Wrong, the correct answer is: " ^ expected2 ^ " ") in   
    Line_based_front_end.print_string main_front_end ~update_display:true (input_from_user2^" "^feedback2);
    let _ = Line_based_front_end.set_content_at_paragraph main_front_end ~update_display:false 2 (Departements.partial_drawing dep_nbr question_idx2) in  
      
    let user_was_always_correct_so_far3=(user_was_always_correct_so_far2 && user_was_correct2) and questions3 = rest2 in 
    let ((question_idx3, dep_opt3),rest3) = List_again.head_with_tail questions3 in  
    let _ = Line_based_front_end.print_line main_front_end ~update_display:true ("Neighbor " ^ (string_of_int question_idx3) ^ " : ") in
    let input_from_user3 = "Jura" in
    let (expected3,full_answer3) = (match dep_opt3 with None->("","_(none)") |Some dep ->(Departement.name dep,Departement.to_string dep)) in 
    let user_was_correct3 = (expand_abbreviations(Cull_string.trim_spaces input_from_user3) = expected3) in 
    let feedback3 =(
     if user_was_correct3
     then (if dep_opt3=None
            then " Correct (the answer is : none)."
            else  "Correct : "^full_answer3) 
     else "Wrong, the correct answer is: " ^ expected3 ^ " ") in   
    Line_based_front_end.print_string main_front_end ~update_display:true (input_from_user3^" "^feedback3);
    let _ = Line_based_front_end.set_content_at_paragraph main_front_end ~update_display:false 2 (Departements.partial_drawing dep_nbr question_idx3) in  
  

    let visit_was_successful = helper_for_qa_session  dep_nbr (user_was_always_correct_so_far3 && user_was_correct3) rest3  in 
    let visit = Vi(dep,visit_was_successful) in 
    let (new_w,_) =  react_to_visit newer_w visit in 
    main_ref:=new_w;
    write();
    update_main_ref()
  );;    


let bad9 () =
  (
    main_ref:=default_starter;
    let w= default_starter in 
    let (dep,newer_w) = next_departement w in 
    let visit = Vi(dep,true) in 
    let (new_w,_) =  react_to_visit newer_w visit in 
    main_ref:=new_w;
    update_main_ref()
  ) ;;  
end;;

*)

end;;

(************************************************************************************************************************
 Entry 15 : Create and store a pseudo-random list
************************************************************************************************************************)
module Snip15 = struct 

let i_order = Total_ordering.for_integers ;;

let i2_order = Total_ordering.product i_order i_order ;;

let i2_mem = Ordered.mem i2_order ;;
let i2_insert = Ordered.insert i2_order ;;

type walker = W  of int * (int list) * ((int * int) Ordered.ordered_list) ;;
let add_opt (W(a1,other_as,adjacent_pairs)) x = 
  if i2_mem (a1,x) adjacent_pairs 
  then None 
  else Some(W(x,a1::other_as,i2_insert (a1,x) adjacent_pairs))  ;;

let rec force_add w =
  let r =  (Random.int 94)+1 in 
  match add_opt w r with 
  Some(new_w) -> new_w 
  | None -> force_add w ;; 


let force_add_on_ref w_ref =
   let old_w = !w_ref in 
   let new_w = force_add old_w in 
   (w_ref:=new_w) ;;

let w_starter = W(1,[],Ordered.Se[]) ;;

let main_w_ref = ref w_starter ;;

let act () = List.iter(
  fun k -> 
    let sk = string_of_int k in 
    force_add_on_ref main_w_ref; 
    print_string(sk^" of 8000 done\n");
    flush stdout
)(Int_range.range 1 8000) ;;


let (W(_,unadjusted_rev_list,_)) = (!main_w_ref) ;; 

let adjust x = if x<20 then x else x+1 ;;

let adjusted_list = List.rev_map adjust unadjusted_rev_list ;;

let slice k = Int_range.scale (fun j->List.nth adjusted_list (50*(k-1)+j-1)) 1 50 ;;

let all_slices = Int_range.scale slice 1 160 ;;

let check1 = (adjusted_list = List.flatten all_slices) ;;

let u1 = Image.image (fun l ->String.concat ";" (Image.image string_of_int l)) all_slices ;;

let u2 = "\n\n\n[\n" ^ (String.concat ";\n" u1) ^ "\n];;\n\n\n" ;;

let ap1 = Absolute_path.of_string "lib/Departementale/executable_dupa.ml";;

let act2 () = Replace_inside.overwrite_between_markers_inside_file 
    ~overwriter:u2 ("(* aaa *)","(* bbb *)") ap1 ;;



(*

let check2 = (adjusted_list = Executable_dupa.Private.pseudorandom_list) ;;

let z1 = Departements.from_southeast_to_northwest ;;

let z2 = Ordered.sort Total_ordering.for_integers z1 ;;

let whole = Ordered.Se (Int_range.range 1 95);;

let z3 = Ordered.setminus Total_ordering.for_integers  whole z2 ;;

let z4 = Ordered.image (fun x->(x,List.length(List.filter (fun y->y=x) z1))) z2 ;;

let z5 = Int_range.index_everything z1 ;;

let z6 = List.filter (fun (k,x)->x=91) z5 ;;

*)
end;;

(************************************************************************************************************************
 Entry 14 : produce rotated drawings and put them into Departements
************************************************************************************************************************)
module Snip14 = struct 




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

let u1 = Departements.rotating_neighbors ;;

let haddock_order =((fun tr1 tr2 ->
   let (j1,l1) = tr1 
   and (j2,l2) = tr2 in 
   let trial1 = Total_ordering.silex_for_intlists l2 l1 in 
   if trial1<>Total_ordering_result_t.Equal then trial1 else 
   Total_ordering.for_integers j1 j2 ) : (int * (int list)) Total_ordering_t.t);; 

let u2 = Ordered.to_list(Ordered.sort haddock_order u1) ;;   

let pre_u3 = List.filter (fun (dep,l)->dep<200) u2 ;;

let unordered_treated_indices = Image.image fst (!(Departements.Private.data_for_rotated_drawing)) ;;
let already_treated_indices = Ordered.to_list (Ordered.sort Total_ordering.for_integers unordered_treated_indices) ;;
let check_treated_indices = 
 List.filter (fun k->
   List.length(List.filter(fun j->j=k) unordered_treated_indices)>1 
 )already_treated_indices ;; 

let li1 = (!(Departements.Private.data_for_rotated_drawing)) ;;

let check_li1 = List.filter_map (fun (k,l)->
   let temp = List.flatten(Image.image snd l) in  
   let temp2 = Image.image fst temp in 
   let temp3 = List.filter (fun x->Departements.number_for_name_opt x=None) temp2 in 
   if temp3 = [] then None else Some (k,temp3)
   ) li1 ;;

let li5 = Uple.list_of_pairs (Image.image fst Departements.rotating_neighbors) ;;

let check_li5 = List.filter (
  fun (x,y)->
     let vx = List.assoc x Departements.rotating_neighbors 
     and vy = List.assoc y Departements.rotating_neighbors in 
     (List.mem x vy)<>(List.mem y vx)
) li5 ;;


let u3 = List.filter (fun (dep,l)->not(List.mem dep already_treated_indices)) pre_u3 ;;

let na k = (List.assoc k Departements.indexed_names,Departements.abbreviated_name k) ;;

let ap1 = Absolute_path.of_string "nonml_files/nongithubbed_nonml_files/drawing.txt" ;; 

let ref_for_index_in_u3 = ref (0) ;;
let dep_nbr_current_val () = fst(List.nth u3 ((!ref_for_index_in_u3)-1)) ;;

let departements_ap = Absolute_path.of_string "lib/Departementale/departements.ml";;

let walker = ref (!Departements.Private.data_for_rotated_drawing) ;;



let g () = 
  let drawing1 = Io.read_whole_file ap1  in 
  let lines1 = Lines_in_text.lines drawing1 in 
  let decomposed_lines1 = Image.image Strung.extract_words_from_line lines1 in 
  let new_element = (dep_nbr_current_val(),decomposed_lines1) in 
  let new_walker_state = Ordered.to_list(Ordered.sort order_on_final_pairs (new_element::(!walker))) in 
  let _ = (walker:=new_walker_state) in 
  let _ = write_final_pairs_list new_walker_state ("(* List for rotated drawing starts here *)","(* List for rotated drawing ends here *)") departements_ap in 
  new_element ;; 


let s () =
   let new_val = (!ref_for_index_in_u3)+1 in 
   ref_for_index_in_u3:=new_val ;
   let (current_dep_nbr,current_neighbors) = List.nth u3 (new_val-1) in 
   (current_dep_nbr,na current_dep_nbr, Image.image na current_neighbors) ;;

let gs() = let _ = g() in s () ;;






(*   
let check1 = 
  let u4 = Image.image fst u3 in 
  let unordered = Image.image (fun (k,_)->List_again.index_of_in k u4) (Departements.Private.data_for_rotated_drawing) in 
  Ordered.to_list(Ordered.sort Total_ordering.for_integers unordered);; 




let ap2 = Absolute_path.of_string "watched/watched_not_githubbed/alligator.ml" ;;

let act() = write_final_pairs_list li1 ("(* aaa *)","(* bbb *)") ap2 ;;
*)
end;;

(************************************************************************************************************************
 Entry 13 : generate code to be included in Pgfmath_example
************************************************************************************************************************)
module Snip13 = struct 

let lowercase = "ir" ;;
let uppercase = String.uppercase_ascii lowercase ;; 
let number_of_points = 53 ;;

let atomic k =
   let sk=string_of_int k in 
   ["    (VN\"x"^lowercase^sk^"\",Leaf   );";
    "    (VN\"y"^lowercase^sk^"\",Leaf   );"
   ];;

let range i j =
   "\n\n\n"^
    (String.concat "\n" (List.flatten(Int_range.scale atomic i j)))
   ^"\n\n\n";;

let example_range = range 1 number_of_points ;;

Basic.display_message example_range ;;

let atomic k =
   let sk=string_of_int k in 
   "      (\""^uppercase^sk^"\",(VN\"x"^lowercase^sk^"\",VN\"y"^lowercase^sk^"\"));";;

let range i j =
   "\n\n\n"^
    (String.concat "\n" (Int_range.scale atomic i j))
   ^"\n\n\n";;

let example_range = range 1 number_of_points ;;

end;;

(************************************************************************************************************************
 Entry 12 :    Old text processing code, to adjust output of translate.google.fr
************************************************************************************************************************)
module Snip12 = struct 

  let building_site = home ^ "/Teuliou/html_files/Translations/Building_site/" ;;  
   
  let walker_ap = Absolute_path.of_string (building_site ^ "walker_evmist.txt") ;;

  let temporary_fix2_on_text text =
  let indexed_lines = Lines_in_text.indexed_lines text in 
  let sharp_lines = List.filter (fun (line_idx,line)->String.starts_with line ~prefix:"###") indexed_lines in  
  let s = List.length sharp_lines in 
  if s<>2 then failwith("The number of sharp lines is "^(string_of_int s)^" not 2") else 
  let indices_for_sharp_lines = Image.image fst sharp_lines in 
  let i = List.nth indices_for_sharp_lines 0 and j=List.nth indices_for_sharp_lines 1 in  
  let old_subtext = Lines_in_text.interval text (i+1) (j-1) in 
  let new_subtext = Replace_inside.replace_several_inside_text ["« ","[i]";" »","[/i]"] old_subtext in 
  Lines_in_text.modify_interval_inside_text
  (fun _subtext->new_subtext) text i j  ;;

let temporary_fix2_on_file () = 
  let old_text = Io.read_whole_file walker_ap in 
  let new_text = temporary_fix2_on_text old_text in 
  Io.overwrite_with walker_ap new_text  ;;
   
end;;

(************************************************************************************************************************
 Entry 11 : Basic debugging on Executable_dupa
************************************************************************************************************************)
module Snip11 = struct 

open Executable_dupa.Private ;;
open Executable_dupa.Private.World ;;

let go1 () = 
   let _ = (main_ref := default_starter ) in 
   while true do update_main_ref () done ;; 

let go2 () = 
   let _ = (main_ref := default_starter ) in 
   update_main_ref () ;;    

(* simply removing main_ref:=new_w;write()  *)

let go3 () = 
   let _ = (main_ref := default_starter ) in 
   let _ = update (!main_ref) in  
   () ;;    



end;;

(************************************************************************************************************************
 Entry 10 :   Code using Unix.tcgetattr
************************************************************************************************************************)
module Snip10 = struct 
   
module Prompt = struct 

let read_char fd =
  let buf = Bytes.create 1 in
  let n = Unix.read fd buf 0 1 in
  if n = 0 then None else Some (Bytes.get buf 0) ;;

let prompt question =
  let fd = Unix.stdin in

  (* Save terminal settings *)
  let old = Unix.tcgetattr fd in

  (* Enable character-by-character input *)
  let raw = { old with
    Unix.c_icanon = false;
    c_echo = false;
    c_vmin = 1;
    c_vtime = 0;
  } in

  Unix.tcsetattr fd Unix.TCSANOW raw;

  let buffer = Buffer.create 32 in

  try
    print_string question;
    flush stdout;

    let rec loop () =
      match read_char fd with
      | None -> Buffer.contents buffer

      | Some '\n' | Some '\r' ->
          print_newline ();
          Buffer.contents buffer

      | Some '\127' | Some '\008' ->
          (* Backspace *)
          if Buffer.length buffer > 0 then (
            Buffer.truncate buffer (Buffer.length buffer - 1);
            print_string "\b \b";
            flush stdout
          );
          loop ()

      | Some '\003' ->
          (* Ctrl+C *)
          raise Sys.Break

      | Some c when c >= ' ' && c <= '~' ->
          Buffer.add_char buffer c;
          print_char c;
          flush stdout;
          loop ()

      | Some _ ->
          loop ()
    in

    let result = loop () in
    Unix.tcsetattr fd Unix.TCSANOW old;
    result

  with exn ->
    Unix.tcsetattr fd Unix.TCSANOW old;
    raise exn ;;    

end ;;      
end;;

(************************************************************************************************************************
 Entry 9 : List of abbreviations for departement names
************************************************************************************************************************)
module Snip9 = struct 

let u1 = Departements.indexed_names ;;
let u2 = Image.image (fun (idx,nm)->(nm,Str.split(Str.regexp "[- ']+") nm)) u1 ;;

let u3 = List.filter (fun (dep,l)->List.length(l)>1) u2 ;;
let u4 = Image.image (fun (dep,l)->(dep,String.concat "" (Image.image (fun w->
  String.sub (String.uncapitalize_ascii w) 0 1) l))) u3 ;;

let u5 = Ordered.to_list(Ordered.sort Total_ordering.silex_for_strings (Image.image snd u4)) ;;  

let u6 = Image.image (fun abbr->(abbr,List.filter_map (fun (x,abbr2)->if abbr2=abbr then Some x else None) u4)) u5 ;;

let check1 = List.filter (fun (abbr,reps)->List.length(reps)>1) u6 ;;

let u7 = [] ;;
let u8 = Image.image (fun (abbr,reps)->(abbr,List.hd(reps))) u7 ;;
end;;

(************************************************************************************************************************
 Entry 8 : Careful renaming
************************************************************************************************************************)
module Snip8 = struct 

let example_length = 3 ;;
let example_string = "abcdefghijk" ;;
(*
String.take_first example_length example_string = Cull_string.beginning example_length example_string;;
String.drop_first example_length example_string = Cull_string.cobeginning example_length example_string;;
String.take_last example_length example_string = Cull_string.ending example_length example_string;;
String.drop_last example_length example_string = Cull_string.coending example_length example_string;;
*)
let aps1 = sv "Cull_string.cobeginning";;
let act1 () = List.iter (Replace_inside.replace_inside_file 
                         ("Cull_string.cobeginning","String.drop_first")) aps1 ;;

let aps2 = sv "Cull_string.coending";;
let act2 () = List.iter (Replace_inside.replace_inside_file 
                         ("Cull_string.coending","String.drop_last")) aps2 ;;

let old_name3 = "Cull_string.beginning";;
let aps3 = sv old_name3;;
let act3 () = List.iter (Replace_inside.replace_inside_file 
                         (old_name3,"String.take_first")) aps3 ;;

let old_name4 = "Cull_string.ending";;
let aps4 = sv old_name4;;
let act4 () = List.iter (Replace_inside.replace_inside_file 
                         (old_name4,"String.take_last")) aps4 ;;


let ap1 = Absolute_path.of_string "lib/cull_string.ml" ;; 

Replace_inside.replace_inside_file
("Private.String.drop_first","String.drop_first") ap1 ;; 

Replace_inside.replace_inside_file
("Private.String.take_first","String.take_first") ap1 ;; 
end;;

(************************************************************************************************************************
 Entry 7 : Using Fw_usual_manager.standalone_copy_from_subdirectories
************************************************************************************************************************)
module Snip7 = struct 


let dirs1 = Fw_usual_manager.all_subdirectories () ;;

let sd1 = Dfa_subdirectory_t.SD "lib/Cee_language" ;;

let sd1 = Dfa_subdirectory_t.SD "lib/Lr_parsing" ;;
let z1 = Fw_usual_manager.standalone_copy_from_subdirectories [sd1] ~copy_name:"lr_parsing";;
let u1 = Image.image Dfa_module.to_line (fst z1) ;;
let act1 () = fgs u1 ;;



end;;

(************************************************************************************************************************
 Entry 6 :  Change configuration manually
************************************************************************************************************************)
module Snip6 = struct 
   
let old_fw_git = (!(Fw_usual_manager.Private.main_ref)) ;;

let old_fw_config = Fwc_with_githubbing.Inherited.to_fw_configuration old_fw_git ;;

let new_fw_config = {
   old_fw_config with 
   Fwg_configuration.ignored_subdirectories = 
     Fw_constant.git_ignored_subdirectories
} ;;


let new_fw_git = Fwc_with_githubbing.set_fw_configuration old_fw_git new_fw_config ;;

Fw_persisting.persist new_fw_git ;;


end;;

(************************************************************************************************************************
 Entry 5 : Diary template
************************************************************************************************************************)
module Snip5 = struct 

let text1 = rf "watched/watched_and_githubbed/diary_archive.ml" ;;

let lines1 = Lines_in_text.lines text1 ;;

let snip k =
  let sk = string_of_int k in 
  String.concat "\n"
  [
  "(************************************************************************************************************************";
   " Entry "^sk^" : ";
   "************************************************************************************************************************)";
   "module Snip"^sk^" = struct "; ""; "  let var"^sk^" = "^sk^" ;;"; ""; "end;;\n"
  ]  ;;

let text1 = String.concat "\n" ("open Skeptical_duck_lib ;; "::"open Needed_values ;; "::""::(Int_range.scale (fun j->snip(8-j)) 1 7)) ;;  

Io.overwrite_with Manage_diary.Private.Common.usual_container text1 ;;


end;;

(************************************************************************************************************************
 Entry 4 : Debug Manage_diary module
************************************************************************************************************************)
module Snip4 = struct 

let bad1 = Manage_diary.remove_at_indices [2;3] ;;

let fn = Manage_diary.Private.Common.usual_container ;;

let indices = [2;3] ;;

open Manage_diary.Private ;;
let bad2 = With_container.remove_at_indices fn indices ;;

let old_dy = Parse.parse_whole_diary(Io.read_whole_file fn) ;;

let new_dy = Modify.remove_at_indices old_dy indices ;;

let unindexed_retained_ones = List.filter_map (
    fun ent -> 
       if List.mem ent.index indices 
       then None 
       else Some(Modify.unindexed_version ent) 
  ) old_dy.entries ;;





end;;

(************************************************************************************************************************
 Entry 3 : Compare two files line by line
************************************************************************************************************************)
module Snip3 = struct 

let ap1 = Absolute_path.of_string ((Sys.getenv "HOME")^"/Teuliou/html_files/Text_files/candidatures.txt") ;;

let ap3 = Absolute_path.of_string ((Sys.getenv "HOME")^"/Teuliou/html_files/Text_files/candy3.txt") ;;
let text1 = Io.read_whole_file ap1 ;;
let text3 = Io.read_whole_file ap3 ;;

let lines_in_text1 = Lines_in_text.lines text1 ;;

let lines_in_text3 = Lines_in_text.lines text3 ;;

let paired_lines = List_again.best_effort_combine lines_in_text1 lines_in_text3 ;;

let indexed_paired_lines = Int_range.index_everything paired_lines ;;

let bad_paired_lines = List.drop_while (fun (idx,(line1,line2))->line1=line2) indexed_paired_lines ;;

let v1 = List.take 20 bad_paired_lines ;;

let look1 () = print_string( "\n\n\n" ^(String.concat "\n" (Image.image (fun (idx,(line1,line2))->line1) v1)) ^ "\n\n\n") ;;

let look2 () = print_string( "\n\n\n" ^(String.concat "\n" (Image.image (fun (idx,(line1,line2))->line2) v1)) ^ "\n\n\n") ;;


(*
open Job_hunting.Private ;;

let (chaotic_beginning_of_list,naive_list) = extract_naive_list_of_dated_items text1 ;;

let regular_start_of_list = List.take_while (fun (_date,company_items)->List.length(company_items)<=2) naive_list
and irregular_end_of_list = List.drop_while (fun (_date,company_items)->List.length(company_items)<=2) naive_list ;;


*)



end;;

(************************************************************************************************************************
 Entry 2 : Another failed attempt to simplify the Departement graph
************************************************************************************************************************)
module Snip2 = struct 



let p_order = Total_ordering.product Total_ordering.for_integers Total_ordering.lex_for_strings ;;

let p_forget_order = Ordered.to_list  ;;
let p_intersect = Ordered.intersect p_order ;;

let p_sort = Ordered.sort p_order ;;


let vg1 = Departements.graph ;; 

let vg2 = Undirected_graph.merge_group_of_vertices vg1 
   [ (75, "Paris");(92, "Hauts-de-Seine"); (93, "Seine-Saint-Denis"); (94, "Val-de-Marne")]
    (75, "Paris") ;;

let vg3 = Undirected_graph.rename_vertices vg2 (fun (idx,nm)->(10*idx,nm)) ;; 

let vg4 = Undirected_graph.split_vertex vg3 ~original:(300, "Gard") (301, "Gard1") (302, "Gard2") ;;

let vg5 = Undirected_graph.remove_edges vg4 
  [
    ((301, "Gard1"),(70, "Ardèche"));((301, "Gard1"), (840, "Vaucluse"));
    ((302, "Gard2"),(120, "Aveyron"));((302, "Gard2"),(340, "Hérault"));((302, "Gard2"),(2070, "Mor Kreizdouarel"));
  ] ;;
let check1_on_vg5 =
   let ng = Undirected_graph.neighbors vg5 in 
   (ng (301, "Gard1"),ng (302, "Gard2"))  ;;

let vg6 = Undirected_graph.split_vertex vg5 ~original:(380, "Isère") (381, "Isère1") (382, "Isère2") ;;

let vg7 = Undirected_graph.remove_edges vg6 
  [
    ((381, "Isère1"),(10, "Ain"));((381, "Isère1"),(50, "Hautes-Alpes"));((381, "Isère1"),(730, "Savoie") );
    ((382, "Isère2"),(70, "Ardèche"));((382, "Isère2"),(420, "Loire"));
  ] ;;
let check1_on_vg7 =
   let ng = Undirected_graph.neighbors vg7 in 
   (ng (381, "Isère1"),ng (382, "Isère2"))  ;;   

let vg8 = Undirected_graph.split_vertex vg7 ~original:(840, "Vaucluse") (841, "Vaucluse1") (842, "Vaucluse2") ;;

let vg9 = Undirected_graph.remove_edges vg8 
  [
    ((841, "Vaucluse1"), (40, "Alpes-de-Haute-Provence")); ((841, "Vaucluse1"),(130, "Bouches-du-Rhône") );
    ((842, "Vaucluse2"),(70, "Ardèche"));
  ] ;;
let check1_on_vg9 =
   let ng = Undirected_graph.neighbors vg9 in 
   (ng (841, "Vaucluse1"),ng (842, "Vaucluse2"))  ;;

let vg10 = Undirected_graph.split_vertex vg9 ~original:(40, "Alpes-de-Haute-Provence") (41, "Alpes-de-Haute-Provence1") (42, "Alpes-de-Haute-Provence2") ;;

let vg11 = Undirected_graph.remove_edges vg10 
  [
    ((41, "Alpes-de-Haute-Provence1"),(830, "Var") );
    ((42, "Alpes-de-Haute-Provence2"),(260, "Drôme"));
  ] ;;
let check1_on_vg11 =
   let ng = Undirected_graph.neighbors vg11 in 
   (ng (41, "Alpes-de-Haute-Provence1"),ng (42, "Alpes-de-Haute-Provence2"))  ;;

let vg12 = Undirected_graph.split_vertex vg11 ~original:(270, "Eure") (271, "Eure1") (274, "Eure4") ;;

let vg13 = Undirected_graph.split_vertex vg12 ~original:(274, "Eure4") (272, "Eure2") (273, "Eure3") ;;

let vg14 = Undirected_graph.remove_edges vg13 
  [
    ((271, "Eure1"),(140, "Calvados"));((271, "Eure1"),(280, "Eure-et-Loir"));((271, "Eure1"),(610, "Orne"));
    ((272, "Eure2"),(140, "Calvados"));((272, "Eure2"),(600, "Oise"));((272, "Eure2"),(760, "Seine-Maritime"));((272, "Eure2"),(950, "Val-d'Oise"));
    ((273, "Eure3"),(280, "Eure-et-Loir"));((273, "Eure3"),(600, "Oise"));((273, "Eure3"),(950, "Val-d'Oise"));

    ((271, "Eure1"),(272, "Eure2"));

  ] ;;
let check1_on_vg14 =
   let ng = Undirected_graph.neighbors vg14 in 
   (ng (271, "Eure1"),ng (272, "Eure2"),ng (273, "Eure3"))  ;;

let vg15 = Undirected_graph.split_vertex vg14 ~original:(490, "Maine-et-Loire") (491, "Maine-et-Loire1") (492, "Maine-et-Loire2") ;;

let vg16 = Undirected_graph.remove_edges vg15 
  [
    ((491, "Maine-et-Loire1"),(350, "Ile-et-Vilaine"));((491, "Maine-et-Loire1"),(440, "Loire-Atlantique"));((491, "Maine-et-Loire1"),(530, "Mayenne"));((491, "Maine-et-Loire1"),(720, "Sarthe"));
    ((491, "Maine-et-Loire1"),(850, "Vendée"));
    ((492, "Maine-et-Loire2"),(860, "Vienne"));
  ] ;;
let check1_on_vg16 =
   let ng = Undirected_graph.neighbors vg16 in 
   (ng (491, "Maine-et-Loire1"),ng (492, "Maine-et-Loire2"))  ;;   



let ug1 = vg16 ;;

let mainland_deps  = List.filter (fun (k,nm)->
  not(List.mem nm ["Corse"; "Suisse"; "Deutschland"; "Luxembourg"; "Belgique"; "Mor Atlantel";
 "Bro-Spagn"; "Mor Kreizdouarel"; "Italia"])
  ) (Undirected_graph.all_vertices ug1) ;; 

let ug2 = Undirected_graph.restrict ug1 mainland_deps ;;

let nline7 = ["Ardennes"; "Marne"; "Aube"; "Yonne"; "Nièvre"; "Allier"; "Puy-de-Dôme";
 "Corrèze"; "Lot"; "Tarn-et-Garonne"; "Haute-Garonne"] ;;

let line7 = 
  let vs = Undirected_graph.all_vertices ug2 in 
  Image.image (fun nm->List.find (fun p->snd(p)=nm) vs) nline7 ;;


let ug3 = Undirected_graph.remove_vertices ug2 line7 ;;

let components1 = Undirected_graph.connected_components ug3 ;;

let strict_south_west_departements = List.nth components1 1 ;;
let strict_north_east_departements = List.nth components1 0 ;;

let south_west_departements = p_sort (line7 @ strict_south_west_departements) ;;
let north_east_departements = p_sort (line7 @ strict_north_east_departements) ;;

let south_west_ug = Undirected_graph.restrict ug2 (p_forget_order south_west_departements) ;; 

let north_east_ug = Undirected_graph.restrict ug2 (p_forget_order north_east_departements) ;; 

let pre_line8 = Undirected_graph.set_level_neighborhood north_east_ug line7 ;;

let check1_on_line8 = Undirected_graph.vertices_with_degree_at_least_three north_east_ug pre_line8 ;;

let comps2 = Undirected_graph.decompose_into_cycles north_east_ug pre_line8 ;;

let line8 = List.rev(List.nth comps2 0) ;;

let check2_on_line8 = (List.length line8)=(List.length pre_line8) ;;

let north_east_ug2 = Undirected_graph.remove_vertices north_east_ug line7 ;; 

let pre_line9 = Undirected_graph.set_level_neighborhood north_east_ug2 line8 ;;

let check1_on_line9 = Undirected_graph.vertices_with_degree_at_least_three north_east_ug2 pre_line9 ;;

let comps3 = Undirected_graph.decompose_into_cycles north_east_ug pre_line9 ;;

let line9 = (List.rev(List.nth comps3 0)) @ (List.nth comps3 1) ;;

let check2_on_line9 = (List.length line9)=(List.length pre_line9) ;;

let north_east_ug3 = Undirected_graph.remove_vertices north_east_ug2 line8 ;; 

let pre_line10 = Undirected_graph.set_level_neighborhood north_east_ug3 line9 ;;

let check1_on_line10 = Undirected_graph.vertices_with_degree_at_least_three north_east_ug3 pre_line10 ;;

let comps4 = Undirected_graph.decompose_into_cycles north_east_ug pre_line10 ;;

let line10 = (List.rev(List.nth comps4 1)) @ (List.rev(List.nth comps4 0)) ;;

let check2_on_line10 = (List.length line10)=(List.length pre_line10) ;;

let north_east_ug4 = Undirected_graph.remove_vertices north_east_ug3 line9 ;; 

let pre_line11 = Undirected_graph.set_level_neighborhood north_east_ug4 line10 ;;

let check1_on_line11 = Undirected_graph.vertices_with_degree_at_least_three north_east_ug4 pre_line11 ;;

let comps5 = Undirected_graph.decompose_into_cycles north_east_ug pre_line11 ;;

let line11 = List.nth comps5 0 ;;

let check2_on_line11 = (List.length line11)=(List.length pre_line11) ;;

let north_east_ug5 = Undirected_graph.remove_vertices north_east_ug4 line10 ;; 

let pre_line12 = Undirected_graph.set_level_neighborhood north_east_ug5 line11 ;;

let check1_on_line12 = Undirected_graph.vertices_with_degree_at_least_three north_east_ug5 pre_line12 ;;

let line12 = pre_line12 ;;

let north_east_lines = [line7;line8;line9;line10;line11;line12] ;;

let north_east1 = p_sort(Undirected_graph.all_vertices north_east_ug) ;;

let north_east2 = p_sort(List.flatten north_east_lines) ;;

let check1_north_east = (north_east1=north_east2) ;;
let check2_north_east = (Ordered.length north_east2 = (Basic.fold_sum (Image.image List.length north_east_lines) )) ;;

let pre_line6 = Undirected_graph.set_level_neighborhood south_west_ug line7 ;;

let check1_on_line6 = Undirected_graph.vertices_with_degree_at_least_three south_west_ug pre_line6 ;;

let camps2 = Undirected_graph.decompose_into_cycles south_west_ug pre_line6 ;;

let line6 = (List.nth camps2 0) ;;
let check2_on_line6 = (List.length line6)=(List.length pre_line6) ;;

let south_west_ug2 = Undirected_graph.remove_vertices south_west_ug line7 ;; 

let pre_line5 = Undirected_graph.set_level_neighborhood south_west_ug2 line6 ;;

let check1_on_line5 = Undirected_graph.vertices_with_degree_at_least_three south_west_ug pre_line5 ;;

let camps3 = Undirected_graph.decompose_into_cycles south_west_ug pre_line5 ;;

let line5 = (List.nth camps3 0) ;;
let check2_on_line5 = (List.length line5)=(List.length pre_line5) ;;

let south_west_ug3 = Undirected_graph.remove_vertices south_west_ug2 line6 ;; 

let pre_line4 = Undirected_graph.set_level_neighborhood south_west_ug3 line5 ;;

let check1_on_line4 = Undirected_graph.vertices_with_degree_at_least_three south_west_ug pre_line4 ;;

let camps4 = Undirected_graph.decompose_into_cycles south_west_ug pre_line4 ;;

let line4 = (List.nth camps4 0) ;;
let check2_on_line4 = (List.length line4)=(List.length pre_line4) ;;

let south_west_ug4 = Undirected_graph.remove_vertices south_west_ug3 line5 ;; 

let pre_line3 = Undirected_graph.set_level_neighborhood south_west_ug4 line4 ;;

let check1_on_line3 = Undirected_graph.vertices_with_degree_at_least_three south_west_ug pre_line3 ;;

let camps5 = Undirected_graph.decompose_into_cycles south_west_ug pre_line3 ;;

let line3 = (List.nth camps5 0) ;;
let check2_on_line3 = (List.length line3)=(List.length pre_line3) ;;

let south_west_ug5 = Undirected_graph.remove_vertices south_west_ug4 line4 ;; 

let pre_line2 = Undirected_graph.set_level_neighborhood south_west_ug5 line3 ;;

let check1_on_line2 = Undirected_graph.vertices_with_degree_at_least_three south_west_ug pre_line2 ;;

let camps6 = Undirected_graph.decompose_into_cycles south_west_ug pre_line2 ;;

let line2 = (List.nth camps6 0) ;;
let check2_on_line2 = (List.length line2)=(List.length pre_line2) ;;

let south_west_ug6 = Undirected_graph.remove_vertices south_west_ug5 line3 ;;

let pre_line1 = Undirected_graph.set_level_neighborhood south_west_ug6 line2 ;;

let check1_on_line1 = Undirected_graph.vertices_with_degree_at_least_three south_west_ug pre_line1 ;;

let line1 = List.rev pre_line1 ;;

let camps7 = Undirected_graph.decompose_into_cycles south_west_ug pre_line1 ;;

let line1 = (List.nth camps7 0) ;;
let check2_on_line1 = (List.length line1)=(List.length pre_line1) ;;

let south_west_nigels = [line7;line6;line5;line4;line3;line2;line1] ;;

let south_west1 = p_sort(Undirected_graph.all_vertices south_west_ug) ;;

let south_west2 = p_sort(List.flatten south_west_nigels) ;;

let check1_south_west = (south_west1=south_west2) ;;
let check2_south_west = (Ordered.length south_west2 = (Basic.fold_sum (Image.image List.length south_west_nigels) )) ;;

let all_lines= Image.image (fun l->
   let temp = Undirected_graph.decompose_into_cycles ug2 l in 
   List_again.pepper [0,"Blank"] temp
  )
[line1;line2;line3;line4;line5;line6;line7;line8;line9;line10;line11;line12];;

let w1 = [] :: (all_lines) @ [[]] ;;

let w2 = List_again.universal_tridelta_list w1 ;;

let relative_measure x plank =
  let nes = Undirected_graph.neighbors ug2 x in 
  let m = List.length(List.filter(fun p->List.mem p nes) plank) in 
  if m<2 then 1 else m-1 ;;

let two_sided_analysis left x right =
   (relative_measure x left,x,relative_measure x right) ;;

let w3 = Image.image (fun (left,deps,right)->
  let core =Image.image (fun dep->two_sided_analysis left dep right) deps in 
  (core,(Image.image(fun (x,y,z)->x) core,Image.image(fun (x,y,z)->z) core))
) w2 ;;

let ww k = List.nth w3 (k-1) ;; 

(*

let ap1 = Absolute_path.of_string "watched/watched_not_githubbed/pan.ml";;

let act1 () = Replace_inside.replace_several_inside_file [
   "nigel7","virginia1";
   "nigel6","virginia2";
   "nigel5","virginia3";
   "nigel4","virginia4";
   "nigel3","virginia5";
   "nigel2","virginia6";
   "line1","virginia7";
   "line2","virginia8";
   "line3","virginia9";
   "line4","virginia10";
   "line5","virginia11";
   "line6","virginia12";
] ap1 ;; 

let act2 () = Replace_inside.replace_several_inside_file [
   "virginia","line";
] ap1 ;; 

let u1 = Int_range.scale (fun k->"line"^(string_of_int k)) 1 12 ;;

let u2 = "\n\n\n["^(String.concat ";" u1)^"];;\n\n\n" ;;

let w3 = Image.image (fun (left,deps,right)->
  
  
) w2 ;;

#use"watched/watched_not_githubbed/pan.ml";;

 (Undirected_graph.decompose_into_cycles ug2) 

*)


end;;

(************************************************************************************************************************
 Entry 1 : Mock hash tables for debugging purposes
************************************************************************************************************************)
module Snip1 = struct 

  module Hushtbl = struct 

type ('a,'b) t =  HH of 'a * ((('a* 'b) list) ref) ;;

let create m forb= HH(forb,ref []) ;;

let add (HH (forb,l)) x y = 
  if x=forb
  then failwith("badbadbad !!!")  
  else (l:=(x,y)::(!l))  ;;

let find_opt (HH (_,l)) x = List.assoc_opt x (!l);;

end ;;  


end;;
