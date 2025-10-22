open Annexe

type status = EN COURS | SUCCES | ECHEC

type node = {mutable state : state ; mutable history : string * string list ; mutable status : status ; mutable depth : int  ; mutable score ; int}

(*Compare deux nodes*)
let compare_state node1 node2 = 
  if node1.state = node2.state && node1.history = node2.history && node1.status = node2.status && node1.depth = node2.depth && node1.score = node2.score then true
  else false


module States = Set.Make (struct type t = node let compare = compare_state end)

(*Verifie le status d'une node*)
let check_set status = 
  match status with
  | EN COURS -> false
  | SUCCES -> true
  | ECHEC -> false

(* Verifie le score de la node et change son status *)
let check_score node =
  if node.score = 52 then node.status <- SUCCES
  else ()
(* Verifie si dans le set une node possède succès comme statut*)
let check_solution set = 
  States.exist (fun n -> check_score n) set

let write_solution set = 
  (*let oc = open_in file in
  if check_solution set then 
  let result = States.find (fun n -> check_score n) set in 
  else  *)

let initialize_states state = 
  node.state <- state
  node.history <- []
  node.status <- EN COURS
  node.depth <- 0
  node.score <- 0
  States.add node

let create_node history state status depth score  = 
  node.state <- state
  node.history <- history
  node.status <- status
  node.depth <- depth
  node.score <- score

(*Actualise l'historique d'un noeud*)
let add_tohistory node l =
  let get_tuple l =
    match l with
    | [] -> failwith("error")
    | x1 :: [] -> failwith("error")
    | x1 :: x2 :: r -> (x1,x2)
  in 
  node.history <- node.history @ get_tuple l

(*Essaie chaque mouvement possible, pas fini d'être implémenté*)
let rec try_move node state = 
  let current_state = state in
  let rec try_different node state i =
    if i < PArray.length state.board then 
    (let card_tomove = string_of_int to_num(get_first (PArray.get state.board i)) in 
    let movement1 = card_tomove @ "V" in
    let movement2 = card_tomove @ "T" in 
    let update1 = solution_seeking current_state movement1 in
    let new_card1 =  string_of_int to_num(get_first (PArray.get state.board i)) in 
    if new_card1 <> card_tomove then add_tohistory node movement3 else 
      let update2 = solution_seeking current_state movement2 in
      let new_card2 =  string_of_int to_num(get_first (PArray.get state.board i)) in 
          if new_card2 <> card_tomove then add_tohistory node movement3 else to_column (i+1)
    )
    else () 
    let rec to_column j = 
      if j < PArray.length state.board then 
      ( let card = string_of_int to_num(get_first (PArray.get state.board j)) in
      let movement3 = card_tomove @ card in 
      let update3 = solution_seeking current_state movement3 in 
      let new_card3 =  string_of_int to_num(get_first (PArray.get state.board i)) in 
      if new_card3 <> card_tomove then add_tohistory node movement3 else to_column (j+1) )
     else try_different (i+1) in 
  try_different node 0
  





