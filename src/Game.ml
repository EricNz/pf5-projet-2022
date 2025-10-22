open Card
open PArray

type game = Freecell | Seahaven | Midnight | Baker
type state = { mutable board : card list t; mutable register : card_ornot list ; mutable depot : int list ; mutable game_mode : game}
let state = { board = PArray.of_list []; register = [] ; depot = [] ; game_mode = Freecell }


(* initizialize_register -> prend une liste en argument et si elle comporte autre chose que deux éléments, va renvoyer une liste vide sinon mettre ces deux éléments
dans le registre. (reecell a les registres vides, seaheaven a les 2dernieres cartes et les 2 autres n'ont aucun registres. ) *)
let initizialize_register l=
  match l with
  | [] -> []
  | x :: [] -> []
  | x1 :: x2 :: [] -> Some x1:: Some x2 :: None :: None :: []
  | x' :: r -> []

(*actualize -> prend 4 arguments une liste de carte, un registre, un depot et un mode de jeu et met les arguments à la place de chacun des types présent dans
le but d'actualiser ces derniers. *)
let actualize board register depot game_mode= 
    try
    state.board <- board;
    state.register <- register;
    state.depot <- depot;
    state.game_mode <- game_mode
    with _ -> failwith("Error")

(*actualize_depot -> actualise le depot*)
let actualize_depot depot  =
  try
    state.depot <- depot
  with _ -> failwith("Error")

(*start -> prend en argument une liste de carte et un mode de jeu et va en fonction du mode passé en argument lui associerles bons caractéristiques,
 la liste de carte,le bon registre de ce jeu, le bon depot et le mode de jeu*)
let start board game_mode=
match game_mode with 
 | Freecell -> actualize board [None;None;None;None] [0;0;0;0] game_mode 
 | Seahaven ->   actualize board (initizialize_register (List.flatten ((Annexe.cut (PArray.to_list board) 10) ))) [0;0;0;0] game_mode
 | Midnight -> actualize board [None;None;None;None] [0;0;0;0] game_mode 
 | Baker -> actualize board [None;None;None;None] [0;0;0;0] game_mode 

