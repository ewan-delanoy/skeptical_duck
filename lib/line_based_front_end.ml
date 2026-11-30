(*

#use"lib/line_based_front_end.ml";;


*)

module type INTERFACE = sig 

type t 
       
val make : int -> t ref
val set_content_at_paragraph :
          t ref -> update_display:bool -> int -> string list -> unit
val ask : t ref -> question:string -> string


end ;;    


module Private = struct 

module Unconstrained = struct 
   

type t = {
    paragraphs : (string list) list ;
    total_number_of_lines : int ;
} ;;

module Functional = struct 

let make n = {paragraphs = Int_range.scale (fun _->[]) 1 n; total_number_of_lines=0};;

let set_content_at_paragraph_without_updating_display old_fe k new_content =
    let old_local_length = List.length(List.nth old_fe.paragraphs (k-1))
    and new_local_length = List.length new_content in 
    let new_paragraphs = List.mapi (fun idx old_par->
      if idx<>(k-1) then old_par else new_content    
    ) old_fe.paragraphs 
    and new_total_length = old_fe.total_number_of_lines+ new_local_length -old_local_length  in 
    {paragraphs = new_paragraphs; total_number_of_lines=new_total_length} ;; 

let update_the_display fe = 
   let all_lines = List.flatten fe.paragraphs in 
   let _ = (for _ = 1 to fe.total_number_of_lines do print_string "\027[A\027[2K" done) in 
   List.iter print_endline all_lines ;;

let set_content_at_paragraph old_fe ~update_display k new_content =
    let new_fe = set_content_at_paragraph_without_updating_display old_fe k new_content in 
    let _ =(if update_display then update_the_display new_fe) in 
    new_fe ;; 

let ask old_fe ~question = 
    let _=(print_string question) in 
    let input_from_user = read_line () in
    let column = (String.length question)+(String.length input_from_user)+1 in
    let _ =Printf.printf "\027[1A\027[%dG " column in 
    let n = List.length old_fe.paragraphs in 
    let old_last_par = List.nth old_fe.paragraphs (n-1) in 
    let (last_line,lines_other_than_the_last) = List_again.head_with_tail (List.rev old_last_par) in 
    let new_last_line = last_line ^ input_from_user in 
    let new_last_par = List.rev_append lines_other_than_the_last [new_last_line] in 
    let new_fe = set_content_at_paragraph_without_updating_display old_fe n new_last_par in 
    (input_from_user,new_fe) ;; 

end ;;

let make n = ref (Functional.make n) ;;

let set_content_at_paragraph fe_ref ~update_display k new_content =
    let new_fe = Functional.set_content_at_paragraph (!fe_ref) ~update_display k new_content in 
    fe_ref:=new_fe;; 

let ask fe_ref ~question = 
    let (input_from_user,new_fe) = Functional.ask (!fe_ref) ~question in 
    let _ = (fe_ref:=new_fe) in 
    input_from_user ;;

end ;;    

module Constrained = (Unconstrained:INTERFACE) ;; 

end ;;    

include Private.Constrained ;;
