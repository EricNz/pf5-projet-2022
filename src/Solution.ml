open Game
open Annexe
open Card
open PArray

type file = {mutable fichier : string ; mutable content : string list list}
let file = {fichier = " "; content = [[]]}


let actualize_file fic =
  try 
    file.fichier <- fic
  with _ -> failwith("Error")



(*Verifie si une carte peut être mis dans le dépot*)
let rec mise_en_depot card1 depot i=
  match depot,i with
  | [],_ -> false
  | x::r,i -> if i = num_of_suit (get_card_suit card1) && get_card_int (card1) = x + 1 then true else mise_en_depot card1 r (i+1)

(*Prends la tête d'une liste de carte et vérifie si elle peut être déplacer vers le dépot*)
let check_depot l depot = 
  let card = List.hd l in
  mise_en_depot card depot 0
(*Vérifie si la valeur de la carte1 est équivalent à la valeur de la carte2 + 1*)
let compare_cardvalues card1 card2 = 
    get_card_int card1 = get_card_int card2 + 1

(*Rajoute une carte dans le dépot donc la supprime du PArray*)
let update_depot state board i card =
 
  let updated_list = delete_first (PArray.get board i) in 
  let new_board = PArray.set board i updated_list in 
  let new_depot = increase_intati Game.state.depot (num_of_suit(get_card_suit(card))) in 
  
  let update = actualize new_board state.register new_depot state.game_mode in ()

(*Vérifie pour chacune des cartes dans le registre si elle peut etre mise dans le dépot*)
let rec check_eachcard l =
  match l with
  | [] -> false
  | x::r -> match x with
            | None -> false
            | Some(y) ->  mise_en_depot y Game.state.depot 0 || check_eachcard r 

(*Met a jour le type state en récupérant la carte du registre pouvant être déplacer vers le dépot*)
let rec get_card l depot =
  match l with
  | [] -> ()
  | x::r -> match x with
            | None -> ()
            | Some(y) ->  ( if mise_en_depot y depot 0 then 
              let new_depot = increase_intati depot (num_of_suit(get_card_suit(y))) in
              let new_register = remove Game.state.register y in
              let update = actualize Game.state.board new_register new_depot Game.state.game_mode in get_card r depot ) 
(*Effectue le procédé de normalisation sur le registre*)           
let rec normalize_register verify depot =         
  match verify with 
  | false -> ()
  | true -> let update = get_card Game.state.register depot in let verify = check_eachcard Game.state.register in normalize_register verify depot
            
(*Vérifie si une carte dans le registre peut être envoyé dans le dépot et commence le processus si c'est possible*)
let check_register depot = 
let check = check_eachcard Game.state.register in normalize_register check depot


(*Permet de normaliser les colonnes met en dépot la carte présent en haut du colonne tant, répète l'opération tant que ce n'est plus possible*)
let rec normalisation state i= 
  
if i < PArray.length state.board - 1 then 
  
    let list = PArray.get state.board i in
    let card_at_head = List.hd list in 
  
    match mise_en_depot card_at_head state.depot 0 with
    | true -> let change = update_depot state state.board i card_at_head in  ()
    | false -> normalisation state (i+1)
  
  else  ()

  
let rec check_normalisation depot = 
    let check = PArray.exists (fun n -> check_depot n depot) Game.state.board in
    match check with
    | true -> let update = normalisation Game.state 0 in check_normalisation Game.state.depot
    | false -> ()
  
(*Effectue la comparaison des cartes par rapport aux règles de SeaHaven*)
let compare_cards_seahaven card1 card2 = 
  compare_cardvalues card1 card2 && get_card_suit card1 = get_card_suit card2
(*Effectue la comparaison de carte pour savoir si une carte peut être déplacer sur une autre en fonction du mode de jeu*)
let compare_cards card1 card2 game_mode = 
  match game_mode with 
  | Freecell -> ( let val1 = get_card_suit card1 and val2 = get_card_suit card2 in 
              if (val1 = Trefle || val1 = Pique && val2 = Coeur || val2 = Carreau ) ||  (val2 = Trefle || val2 = Pique && val1 = Coeur || val1 = Carreau ) 
                then true else false )
  | Seahaven -> compare_cards_seahaven card1 card2
  | Midnight -> compare_cards_seahaven card1 card2
  | Baker -> compare_cardvalues card1 card2

(*Déplace la carte d'une colonne vers le registre ou le dépot*)
let move_card_fromcolumn state x y= 
let card_index = check_columns (state.board) 0 x  in
if card_index <> -1 then
let new_board = (delete_first (PArray.get state.board card_index)) in 
let execute2 = actualize (PArray.set state.board card_index new_board) state.register state.depot state.game_mode in 
let execute3 = y state x card_index in  ()

else ()
(*Déplace la carte d'une colonne vers une autre colonne*)
let move_card_fromcolumn2 state x x2 y = 

let card_index2 = check_columns (state.board) 0 x2 in
if card_index2 <> -1 then 
  let card_index = check_columns (state.board) 0 x  in
    if card_index <> -1 then let execute = actualize (PArray.set state.board card_index (delete_first (PArray.get state.board card_index))) state.register state.depot state.game_mode in y state x card_index card_index2
  else ()
else ()


let move_toregister state x index =
  state.register <- add_register (state.register) x


let move_toemptycolumn state x index =
  let corresponding_list = PArray.get state.board index in
  match state.game_mode with
  | Freecell -> let execute = actualize (PArray.set state.board index (add_tolist2 (corresponding_list) x) ) state.register state.depot state.game_mode in ()
  | Seahaven -> if get_card_int x = 13 then let execute =  actualize (PArray.set state.board  index (add_tolist2 (corresponding_list) x)) state.register state.depot state.game_mode in ()
                      else  let execute2 = actualize (PArray.set state.board index (add_tolist2 (PArray.get state.board index) x)) state.register state.depot state.game_mode in ()
  | Midnight -> let execute = actualize (PArray.set state.board index (add_tolist2 (PArray.get state.board index) x)) state.register state.depot state.game_mode in () (* Rerajouter la carte dans le cas ou la supprimer s'avère inutile*)
  | Baker  -> let execute = actualize (PArray.set state.board index (add_tolist2 (PArray.get state.board index) x)) state.register state.depot state.game_mode in ()

let move_tocolumn state x index index2 =
  let corresponding_list = PArray.get state.board index in 
  let corresponding_list2 = PArray.get state.board index2 in
  let check_rule = compare_cards x (List.hd (PArray.get state.board index2)) state.game_mode in
  if check_rule then let execute = actualize (PArray.set state.board  index (add_tolist2 (corresponding_list) x)) state.register state.depot state.game_mode in () else ()
  
(* Fonction principal de vérification de solution, on va d'abord normaliser le board ensuite effectuer les mouvement récupérer du fichier un à un
   
*)
let solution_seeking state l =
  let register_normal = check_register Game.state.depot in
  let normal = check_normalisation Game.state.depot in 
  match l with
  | [] -> ()
  | x1::x2 :: [] -> ( match x2 with
                  | "V" -> let execute = move_card_fromcolumn state (of_num (int_of_string x1)) (move_toemptycolumn) in ()
                  | "T"->  let execute1 = move_card_fromcolumn state (of_num (int_of_string x1))  (move_toregister) in ()
                  | str -> let execute2 = move_card_fromcolumn2 state (of_num (int_of_string x1)) (of_num (int_of_string str)) (move_tocolumn) in () ) 
  | x' :: r -> failwith("Error")

(*
let interpretline str = Printf.printf  "%s \n" (List. (String.split_on_char ' ' str));;

*)

let rec apply_solution state content =

  match content with
  | [] -> ()
  | x :: r -> let execute = solution_seeking state x in apply_solution state r

let readfichiersolution  state= 
let test = open_in file.fichier in 
let rec read t = 
  let s = input_line test in ();
  file.content <- add_tolist2 file.content (String.split_on_char ' ' s);
  read(); 
  in
  try 
  read();
  with End_of_file -> close_in test 




