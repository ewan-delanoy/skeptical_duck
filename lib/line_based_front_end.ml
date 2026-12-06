(*

#use"lib/line_based_front_end.ml";;


*)

module type INTERFACE = sig 

type t 
val add_lines_to_paragraph :
          t ref -> update_display:bool -> int -> string list -> unit       
val ask : t ref -> question:string -> string
val empty_all : t ref -> unit
val make : int -> t ref
val print_line : t ref -> update_display:bool -> string -> unit
val print_string : t ref -> update_display:bool -> string -> unit
val set_content_at_paragraph :
          t ref -> update_display:bool -> int -> string list -> unit
end ;;    


module Private = struct 

module Unconstrained = struct 
   

type unpaired_t = {
    date_of_birth: int;
    paragraphs : (string list) list ;
    total_number_of_lines : int ;
} ;;

type t = {previous: unpaired_t;current: unpaired_t} ;; 

module FunctionalForUnpaired = struct 

let origin n = {date_of_birth=0;paragraphs = Int_range.scale (fun _->[]) 1 n; total_number_of_lines=0};;

let first_born n = {date_of_birth=1;paragraphs = Int_range.scale (fun _->[]) 1 n; total_number_of_lines=0};;

let set_content_at_paragraph old_fe k new_content =
    let old_local_length = List.length(List.nth old_fe.paragraphs (k-1))
    and new_local_length = List.length new_content in 
    let new_paragraphs = List.mapi (fun idx old_par->
      if idx<>(k-1) then old_par else new_content    
    ) old_fe.paragraphs 
    and new_total_length = old_fe.total_number_of_lines+ new_local_length -old_local_length  in 
    {date_of_birth=old_fe.date_of_birth+1;
      paragraphs = new_paragraphs; 
      total_number_of_lines=new_total_length} ;; 

let self_delete _fe = 
    (* for _ = 1 to fe.total_number_of_lines do print_string "\027[A\027[2K" done *)
    print_string "\027[2J\027[H";flush stdout
    ;;


let write fe = 
   (* 
   let original_lines = Int_range.index_everything (List.flatten fe.paragraphs) in 
   let ornamental = (string_of_int fe.date_of_birth)^ " §§ " in 
   let decorated_lines = Image.image (fun (k,line)->ornamental ^ (string_of_int k) ^ " \xe2\x99\xaf\xe2\x99\xaf " ^ line) original_lines in 
   let final_text = String.concat "\n" decorated_lines in 
   *)
   let final_text = String.concat "\n" (List.flatten fe.paragraphs) in 
   print_string(final_text) ;;


end ;;    


module Functional = struct 

let make n = 
    {previous=FunctionalForUnpaired.origin n;current=FunctionalForUnpaired.first_born n};;

let set_content_at_paragraph_without_updating_display old_fe k new_content =
    let last_fe = old_fe.current in 
    {previous=last_fe;
     current=FunctionalForUnpaired.set_content_at_paragraph last_fe k new_content} ;; 

let update_the_display fe = 
    (
    FunctionalForUnpaired.self_delete fe.previous;
    FunctionalForUnpaired.write fe.current
    ) ;;

let set_content_at_paragraph old_fe ~update_display k new_content =
    let new_fe = set_content_at_paragraph_without_updating_display old_fe k new_content in 
    let _ =(if update_display then update_the_display new_fe) in 
    new_fe ;; 

let print_stringg old_fe ~update_display span = 
    let last_fe = old_fe.current in 
    let n = List.length last_fe.paragraphs in 
    let old_last_par = List.nth last_fe.paragraphs (n-1) in 
    let new_last_par = (
        match List.rev old_last_par with 
        [] -> [span] 
        |last_line :: lines_other_than_the_last -> 
        let new_last_line = last_line ^ span in 
        List.rev_append lines_other_than_the_last [new_last_line]
    ) in 
    set_content_at_paragraph old_fe ~update_display n new_last_par ;;

let print_line old_fe ~update_display span = 
    let last_fe = old_fe.current in 
    let n = List.length last_fe.paragraphs in 
    let old_last_par = List.nth last_fe.paragraphs (n-1) in 
    let new_last_par = old_last_par @ [span] in 
    set_content_at_paragraph old_fe ~update_display n new_last_par ;;

let ask old_fe ~question = 
    let _ = (print_string question;flush stdout) in 
    let input_from_user = read_line()  in
    (input_from_user,print_stringg old_fe ~update_display:true (question^input_from_user)) ;; 




end ;;

let ref_for_successive_values = ref [] ;;

let add_value fe_ref explanation new_val = 
     ref_for_successive_values := (!ref_for_successive_values) @ [(!fe_ref,explanation,new_val)];
     fe_ref:=new_val ;;

let add_lines_to_paragraph fe_ref ~update_display k lines =
    let old_content = List.nth (!fe_ref).current.paragraphs (k-1) in 
    let new_content = old_content @ lines in 
    let new_fe = Functional.set_content_at_paragraph (!fe_ref) ~update_display k new_content in 
    let explanation = "add_l_to_p "^(string_of_int k)^" "^(String.concat "\n" lines) in 
    add_value fe_ref explanation new_fe;; 

let ask fe_ref ~question = 
    let (input_from_user,new_fe) = Functional.ask (!fe_ref) ~question in 
    let explanation = "ask "^question in
    let _ = add_value fe_ref explanation new_fe in 
    input_from_user ;;

let empty_all fe_ref = 
    let n = List.length (!fe_ref).current.paragraphs in 
    let explanation = "empty_all" in
    add_value fe_ref explanation (Functional.make n) ;;

let make n = ref (Functional.make n) ;;

let print_line fe_ref ~update_display span = 
    let new_fe =Functional.print_line (!fe_ref) ~update_display span in 
    let explanation = "print_line "^span in
    add_value fe_ref explanation new_fe;;

let print_string fe_ref ~update_display span = 
    let new_fe =Functional.print_stringg (!fe_ref) ~update_display span in 
    let explanation = "print_string "^span in
    add_value fe_ref explanation new_fe;;



let set_content_at_paragraph fe_ref ~update_display k new_content =
    let new_fe = Functional.set_content_at_paragraph (!fe_ref) ~update_display k new_content in 
    let explanation = "set content at paragraph "^(string_of_int k)^" "^(String.concat "\n" new_content) in
    add_value fe_ref explanation new_fe;;



end ;;    

(* module Constrained = (Unconstrained:INTERFACE) ;; *)

module Constrained = Unconstrained ;; 

end ;;    

include Private.Constrained ;;
