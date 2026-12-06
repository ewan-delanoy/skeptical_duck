(*

#use"lib/strung.ml";;

*)


exception Largest_common_prefix_exn;;
exception Missing_opener of string*string;;
exception Started_by_nonopener of int*string;;
exception Put_word_on_line_exn of string * string * int ;;
exception Unfinished_expression of int*string;;
exception Unexpected_case_in_triune_analysis;;

module Private  = struct 

let put_word_on_line line (w,idx)= 
    let lw = String.length w 
    and n=String.length line in
    if idx>n then raise(Put_word_on_line_exn(line,w,idx)) else 
    let rightmost_length = n - idx -lw + 1 in 
    let right = (if rightmost_length>0 then String.sub line (idx+lw-1) rightmost_length else "") in 
    (String.sub line 0 (idx-1)) ^ w ^ right;;

(*

let z1 = put_word_on_line (String.make 20 '*') ("Hello",3) ;;
let z2 = put_word_on_line (String.make 20 '*') ("Hello",18) ;;

*)    

let pusher_inside_nested_parentheses_parsing
    (s,joiners,seeker) state =
     let (opt_result,nbr_of_openers_so_far,items_so_far,current_item_start,world_start,idx)=state in 
     if opt_result<>None then state else 
     let opt = seeker idx in 
     if opt = None 
     then raise(Unfinished_expression(idx,s))
     else 
     let (case,new_idx)=Option.get opt in
     let joiner=List.nth joiners (case-1) in 
     let idx2=new_idx+String.length(joiner) in 
     if case=1
     then (None,nbr_of_openers_so_far+1,items_so_far,current_item_start,world_start,idx2)
     else    
     if case=2
     then (
            if nbr_of_openers_so_far=1
            then let new_item = Cull_string.interval s current_item_start (new_idx-1) in 
                 (None,nbr_of_openers_so_far,new_item::items_so_far,idx2,world_start,idx2)
            else (None,nbr_of_openers_so_far,items_so_far,current_item_start,world_start,idx2)
          )
     else 
     if case=3
     then (
            if nbr_of_openers_so_far=1
            then let whole_interval=(world_start,idx2-1) in 
                 let last_item = Cull_string.interval s current_item_start (new_idx-1) in 
                 let items=List.rev(last_item::items_so_far) in
                 let answer=Some(items,whole_interval) in  
                 (answer,0,[],0,0,0)
            else (None,nbr_of_openers_so_far-1,items_so_far,current_item_start,world_start,idx2)
          )
     else raise(Unexpected_case_in_triune_analysis);;
     
let iterator_inside_nested_parentheses_parsing 
    (s,joiners,seeker) =
     let rec tempf=(fun state ->
     let (opt_result,_nbr_of_openers_so_far,_items_so_far,_current_item_start,_world_start,_idx)=state in 
     match opt_result with 
     Some(result)->result 
     |None -> tempf(pusher_inside_nested_parentheses_parsing (s,joiners,seeker) state )) in 
   tempf;;

let explode s=
    let n=String.length s in
    Int_range.scale (String.get s) 0 (n-1);;
    
let implode l=
   let n=List.length(l) in
   let by=Bytes.make n ' ' in
   let _=(for i=0 to (n-1) do Bytes.set by i (List.nth l i) done;) in
   Bytes.to_string by;;
  

let char_is_lowercase_letter c = let i = int_of_char c in (97<=i) && (i<=122) ;; 
let char_is_uppercase_letter c = let i = int_of_char c in (65<=i) && (i<=90) ;; 
let char_appears_in_accents c = let i = int_of_char c in List.mem i [168;169;180;195] ;; 

let char_is_letter c= 
      (char_is_lowercase_letter c) 
   || (char_is_uppercase_letter c) 
   || (char_appears_in_accents c);;


let extract_words_from_line line = 
   let indexed_chars = Int_range.index_everything (explode line) in 
   let fibers = List_again.connected_fibers (fun (_i,c)->char_is_letter c) indexed_chars in 
   let words_with_their_locations = List.filter_map (
     fun ((start_idx,_),ichars,is_a_word)->
      if is_a_word 
      then  Some(implode (Image.image snd ichars),start_idx)
      else  None 
   ) fibers in 
   let cleaned_line = String.concat "" (Image.image (
    fun ((start_idx,end_idx),ichars,is_a_word)->
      if is_a_word 
      then  String.make (end_idx-start_idx+1) ' '
      else  implode (Image.image snd ichars)
  ) fibers) in 
  (cleaned_line,words_with_their_locations);;



end ;;   


let announce ~trailer ~printer ~items ~separator=
   if items = []
   then ()
   else   
   let temp1 = Image.image printer items in
   let msg = "\n\n"^trailer^"\n\n"^(String.concat separator temp1)^"\n\n" in 
   (print_string msg;flush stdout) ;;    

let enclose s=
  let encloser="\"" in
  encloser^(String.escaped s)^encloser;;   

let escaped_and_quoted text =
   match Str.split (Str.regexp_string "\n") text with 
   [] -> "\"\""
   |first_line :: other_lines ->
    let quoted_lines = (enclose first_line)::
     (Image.image (fun line->enclose("\n"^line)) other_lines) in 
    String.concat "^\n" quoted_lines;;


(*

let z1 = "abc\nde\nfghi\njkl";;
print_string(escaped_and_quoted z1);;



*)  

 


let explode = Private.explode ;;

let extract_words_from_line = Private.extract_words_from_line ;; 

let get s i=String.get s (i-1);;

let implode = Private.implode ;;
  
        

exception Negative_offset_for_string;; 

let insert_repetitive_offset_on_the_left c l_max str=
   let d=l_max-(String.length str) in
   if d<0
   then raise(Negative_offset_for_string)
   else
   (String.make d c)^str;;




let largest_common_prefix l=
   if l=[] then raise(Largest_common_prefix_exn) else
   let lengths=Image.image String.length l in
   let m=Min.list lengths in
   let tester=(fun k->
     let temp1=Image.image (fun s->String.get s k) l in
     let v=List.hd temp1 in
     List.for_all (fun x->x=v) temp1
   ) in
   let rec tempf=(fun j->
     if j=m then j else 
     if tester(j) then tempf(j+1) else j
   ) in
   let j0=tempf 0 in
   String.sub (List.hd l) 0 j0;;

(*

largest_common_prefix ["abby";"abnormal"];;
largest_common_prefix ["";"call"];;
largest_common_prefix ["sad";"again"];;


*)

let leftmost_difference s1 s2=
   let n1=String.length s1 
   and n2=String.length s2 in
   let n=min(n1)(n2) in 
   match List.find_opt(fun j->
      (get s1 j)<>(get s2 j)
   )(Int_range.range 1 n) with 
   None->None 
   |Some(j0)->
      let common_part=String.sub s1 0 (j0-1) 
      and s1_part=String.sub s1 j0 (n1-j0)
      and s2_part=String.sub s2 j0 (n2-j0) in 
      Some(common_part,get s1 j0,get s2 j0,s1_part,s2_part);;

(*
leftmost_difference "abc1def" "abc257";;
*)

let number_of_lines_before s i=
  if i<1 then 0 else
  let m=min i (String.length s) in
  List.length(List.filter(fun j->(String.get s (j-1))='\n')(Int_range.range 1 m));;


let number_of_linebreaks s =
    let n = String.length s 
    and counter = ref 0 in
    for k = 0 to (n-1) 
    do 
       if (String.get s k='\n') then counter:=(!counter)+1
    done; (!counter) ;; 

(* number_of_linebreaks "3\n\n\n4\n\n\n\nhum";; *)    


let of_intlist l=
  let temp1=Image.image string_of_int l in 
  "["^(String.concat ";" temp1)^"]";;

(*


let z1=[2;7;3;51];;
let z2=of_intlist z1;;
let check =(to_intlist(z2)=z1);;

*)  







let parse_nested_parentheses 
  (openr,separatr,closr) s=
    let joiners = [openr;separatr;closr]  in  
    let seeker = Substring.leftmost_index_of_pattern_among_in_from_opt 
       [openr;separatr;closr] s in 
    
    let opt1=seeker 1 in 
    if opt1=None 
    then raise(Missing_opener(openr,s))
    else  
    let (case1,idx1)=Option.get opt1 in
    if case1<>1
    then raise(Started_by_nonopener(case1,s))
    else 
    let idx2=idx1+(String.length openr) in 
    let initial_vals=(None,1,[],idx2,idx1,idx2) in 
    Private.iterator_inside_nested_parentheses_parsing 
    (s,joiners,seeker) initial_vals;;
    
(*

parse_nested_parentheses ("(",",",")") "f(ab,cde,gh)ijk" ;;

parse_nested_parentheses ("(",",",")") "g(1,f(ab,cde,gh)ijk,2,h(k(u(6,7),v)),3)" ;;

*)  


let put_words_on_line line pairs= List.fold_left Private.put_word_on_line line pairs;;

let random chars m=
  let n = List.length chars in    
  let temp = Int_range.scale (fun _->List.nth chars (Random.int n)) 1 m in 
  String.concat "" (Image.image (String.make 1) temp) ;;


let reposition_whole_according_to_separator separator lines =
      let temp1 = Image.image (fun line->(line,Option.get(Substring.leftmost_index_of_in_from_opt separator line 1))) lines in 
      let max_idx = snd(Max.maximize_it snd temp1) in 
      Image.image (fun (line,idx)->
          let offset = max_idx-idx in 
          (String.make offset ' ')^line
      ) temp1;;

let reposition_left_hand_side_according_to_separator separator lines =
         let temp1 = Image.image (fun line->
              let j = Option.get(Substring.leftmost_index_of_in_from_opt separator line 1) in 
              ((String.take_first (j-1) line,String.drop_first (j-1) line),j)) lines in 
         let max_idx = snd(Max.maximize_it snd temp1) in 
         Image.image (fun ((left,right),idx)->
             let offset = max_idx-idx in 
             left^(String.make offset ' ')^right
         ) temp1;;      

let set s i c=Bytes.set s (i-1) c;;




let soak (replacee,replacer) s=
   if String.starts_with ~prefix:replacee s 
   then Some(replacer^(Cull_string.two_sided_cutting (replacee,"") s))
   else None ;;

(*

soak ("abc/def","DEF/GHI") "abc/def/klm/pqr" ;;
soak ("abc/def","DEF/GHI") "azc/def/klm/pqr" ;;
soak ("abc/def","DEF/GHI") "azc/def" ;;

*)

let sophisticated_enclose txt =
  let temp1 = Str.split_delim (Str.regexp_string "\n") txt in 
  let indexed_temp1 = Int_range.index_everything temp1 
  and m=List.length temp1 in 
  let encloser="\"" in
  let temp2 = Image.image (fun (idx,line)->
   let connector1_if_not_finished=(if idx=m then "" else "\\n") in
   (idx,encloser^(String.escaped line)^connector1_if_not_finished^
   encloser) 
  ) indexed_temp1 in
  let cleaned_temp2=List.filter (
    fun pair-> pair<>(m,"\"\"") 
  ) temp2 in 
  let cleaned_m=List.length cleaned_temp2 in 
  let temp3 = Image.image (fun (idx,line)->
   let connector2_if_not_finished=(if idx=cleaned_m then "" else "^") in
   line^connector2_if_not_finished 
  ) cleaned_temp2 in
  String.concat "\n" temp3;;
  
(*

print_string("\n\n\n"^(sophisticated_enclose "12\n\n56")^"\n\n\n") ;;
print_string("\n\n\n"^(sophisticated_enclose "123\n45\n678\n912")^"\n\n\n") ;;
print_string("\n\n\n"^(sophisticated_enclose "\n123\n45\n678\n912\n")^"\n\n\n") ;;

*)


let to_intlist enclosed_s =
   let n=String.length enclosed_s in 
   let s=Cull_string.interval enclosed_s 2 (n-1) in 
   let temp1=String_ranges.split_wrt_separator s ";" in 
   Image.image int_of_string temp1;;


let with_size_limit s ~size_limit =
    if String.length(s)>size_limit 
    then (String.sub s 0 size_limit)^"(...)"
    else s ;;      