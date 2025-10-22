open Card
open PArray


(*cut -> prend 2 arguments une liste et un nombre, 
   elle coupe au début de la liste le nombre d'arguments passé en paramètre et renvoie la liste sans les éléments coupés.*)
let rec cut l i = 
  match l,i with
  | [],_ -> []
  | l, 0 -> l 
  | x::r,_ ->cut r (i-1) 
(*cut2 -> prend 2 arguments, une liste et un nombre, elle va renvoyer la liste des élément que l'on coupe*)
let rec cut2 l i = 
    match l,i with
    | [],_ -> []
    | l, 0 -> []
    | x::r,_ ->x::cut2 r (i-1) 
  
(*to_cardlist -> prends 2 arguments une liste et un nombre,
    elle va renvoyer une liste composer du suit et du rang de chaque élément de la list en gros transforme une liste d'entier en une liste de carte
*)
let rec to_cardlist l n =
  match l,n with
  | [],_ -> []
  | l,0 -> []
  | x::r,_ -> of_num x :: to_cardlist r (n-1)  
      
(*create_list_seahaven -> creer la liste de carte de seaheaven et 
va donc prendre une liste et un nombre va séparer la liste en 10 autres contenant chacune
5 éléments*)
let rec create_list_seahaven l x = 
  match l with 
  | [] -> []
  | _ :: r -> let v = 5 in  to_cardlist l v :: create_list_seahaven (cut l 5) v 
(*create_list_freecell -> creer la liste de carte de freecell c'est a dire sépare la liste en 8 autres avec alternativement 7 puis 6 éléments.*)
let rec create_list_freecell l x= 
  match l with
  | [] -> []
  | _ :: r -> let v = if x = 7 then 6 else 7 in to_cardlist l x :: create_list_freecell (cut l 7) v 
(*create_list_midnight -> creer la liste de carte de midnight  c'est a dire separe la liste en 18 autres chacune contenant 3 éléments*)
let rec create_list_midnight l x =
  match l with 
  | [] -> []
  | _ :: r -> let v = 5 in  to_cardlist l x :: create_list_midnight (cut l 3) v 
(*create_list_baker -> creer la liste de carte de midnight  c'est a dire separe la liste en 13 autres chacune contenant 4 éléments *)
let rec create_list_baker l x =
  match l with 
  | [] -> []
  | _ :: r -> let v = 4 in  to_cardlist l x :: create_list_baker (cut l 4) v 
(*increase_intati -> prends une lsite et un nombre et ajoute à la liste le nombre de fois passé en paramètre*)
let rec increase_intati l i = 
  match l,i with 
  | [],_ -> []
  | x::r,0 ->  x+1:: r
  | x::r,i -> x :: increase_intati r (i-1)

(*remove -> prend une liste et une carte et supprime de la liste la carte en question*)
let rec remove l card = 
    match l with
    | []-> [] 
    | x :: r -> let current = if x <> Some card then x else None in current :: remove r card 
(*add_register-> prend une liste et une carte et ajoute au registre la carte en paramètre au premier endroit vide du registre*)  
let rec add_register l card = 
    match l with 
    |[] -> []
    | x :: r -> if x = None then (Some card) :: r else x :: add_register r card
  
(*get_card_suit -> prend une carte en paramètre et renvoie son suit
*)
let get_card_suit card = 
  match card with 
    | _,x -> x 
(*get_card_int ->prend une carte en paramètre et envoie son rang*)
let get_card_int card = 
    match card with 
      | x,_ -> x 
    
(*prends uen liste et un élément et va ajouter au début de la lise cet élément *)

let add_tolist2 l x  =
    match l with 
    | [] -> [x]
    | y :: r -> x :: y :: r 

(*delete_first l -> prend une liste en arguments et supprime le premier éléments de cette liste*)
let delete_first l = 
    match l with
    | [] -> []
    | x :: r -> r
(*get_first -> prend une liste en arguments et renvoie son premier élément.*)
let get_first l = 
  match l with
  | [] -> []
  | x1:: r -> x1
(*check_win -> prend une liste et si on a pu la remplir de 0 à 13 renvoie true*) 
let rec check_win l =
  match l with 
  | [] -> false
  | x :: [] -> x = 13
  | x :: r -> x = 13 && check_win r

(*check_column -> prends une liste un nombre et un élément, et renvoie l'indice de l'élément passé en paramètre dans la liste*)
let rec check_columns l i x =
    if i < PArray.length l then
      let val1 = PArray.get l i in
      if List.hd val1 = x then i else
        check_columns l (i+1) x
    else -1


  

