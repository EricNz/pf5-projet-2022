
open XpatLib
open Game
open Solution

type game = Freecell | Seahaven | Midnight | Baker

type mode =
  | Check of string (* filename of a solution file to check *)
  | Search of string (* filename where to write the solution *)

type config = { mutable game : game; mutable seed: int; mutable mode: mode }
let config = { game = Freecell; seed = 1; mode = Search "" }



let getgame = function
  | "FreeCell"|"fc" -> Freecell
  | "Seahaven"|"st" -> Seahaven
  | "MidnightOil"|"mo" -> Midnight
  | "BakersDozen"|"bd" -> Baker
  | _ -> raise Not_found

let getgamestring = function
  | Freecell -> "Freecell"
  | Seahaven -> "Seahaven"
  | Midnight -> "MidnightOil"
  | Baker ->"BakersDozen"

let printlist1 l = 
  print_string " [ " ; 
  List.iter (fun n -> Printf.printf "%s " (Card.to_string n)) l ;
  print_string " ] " ;
;;

let rec cut l i = 
  match l,i with
  | [],_ -> []
  | l, 0 -> l 
  | x::r,_ ->cut r (i-1)
;;

let rec to_cardlist l n =
  match l,n with
  | [],_ -> []
  | l,0 -> []
  | x::r,_ -> Card.of_num x :: to_cardlist r (n-1)  ;;
      

let split_on_dot name =
  match String.split_on_char '.' name with
  | [string1;string2] -> (string1,string2)
  | _ -> raise Not_found

let set_game_seed name =
  try
    let (sname,snum) = split_on_dot name in
    config.game <- getgame sname;
    config.seed <- int_of_string snum
  with _ -> failwith ("Error: <game>.<number> expected, with <game> in "^
                      "FreeCell Seahaven MidnightOil BakersDozen")

(* TODO : La fonction suivante est à adapter et continuer *)

(*Fonction permettant de vérifier si le dépot est rempli donc si la partie est gagné*)
let rec check_win depot = 
  match depot with
  | [] -> Printf.printf "SUCCES "
  | x::r -> let value = x in if value = 13 then check_win r else Printf.printf "ECHEC "

(*Fonction permettant l'initialisation des colonnes en fonction du mode de jeu*)
let create_column l game =
  match game with
  | Freecell ->  PArray.of_list (Annexe.create_list_freecell l 7)
  | Seahaven -> PArray.of_list (Annexe.cut2(Annexe.create_list_seahaven l 5) 10)
  | Midnight -> PArray.of_list (Annexe.create_list_midnight l 3)
  | Baker -> PArray.of_list (Annexe.create_list_baker l 4)

let start_game tableau= 
  match config.game with
  | Freecell -> Game.start tableau Freecell
  | Seahaven -> Game.start tableau Seahaven
  | Midnight ->  Game.start tableau Midnight
  | Baker ->  Game.start tableau Baker

let get_file_name mode= 
  match mode with 
  | Check(s) -> s
  | Search(s) -> s
 
let creer() =
  let i= Array.length Sys.argv - 1 in 
  open_out Sys.argv.(i)

let treat_game conf =
  let permut = XpatRandom.shuffle conf.seed in
  Printf.printf "Voici juste la permutation de graine %d:\n" conf.seed;
  List.iter (fun n -> print_int n; print_string " ") permut;
  print_newline ();
  List.iter (fun n -> Printf.printf "%s " (Card.to_string (Card.of_num n)))
  permut;
  print_newline ();
  print_string "C'est tout pour l'instant. TODO: continuer...\n";
  print_newline ();
  let tableau = create_column permut (config.game) in
  start_game tableau;

  (match conf.mode with
  | Check(s) ->( let add_file = Solution.actualize_file (get_file_name config.mode) in
              let add_file_content = Solution.readfichiersolution Game.state in
              let apply_solution =  Solution.apply_solution Game.state Solution.file.content in
              let win = check_win Game.state.depot in ()
              )
  | Search(s) -> ());
 

  exit 0
  
let main () =
  Arg.parse
    [("-check", String (fun filename -> config.mode <- Check filename),
        "<filename>:\tValidate a solution file");
     ("-search", String (fun filename -> config.mode <- Search filename),
        "<filename>:\tSearch a solution and write it to a solution file")]
    set_game_seed (* pour les arguments seuls, sans option devant *)
    "XpatSolver <game>.<number> : search solution for Xpat2 game <number>";
  treat_game config

let _ = if not !Sys.interactive then main () else ();
