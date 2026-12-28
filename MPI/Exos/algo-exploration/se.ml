(*

Exercice 3 : Problème du sous ensemble de somme pré-définie

(-a-) L'approche par force brute est l'approche la plus coûteuse en complexité. Pour tester toutes les parties possible d'un ensemble à n éléments, il faut générer toutes les combinaisons de tout les éléments de l'ensemble. Il faut donc faire 2^n ensemble, avec n = |X|.

(-b-) Quand S = 0, la réponse est vrai ssi 0 ∈ X. Faux Sinon.
      Quand X = ∅, la réponse est toujours fausse

(-c-) Soit x ∈ X. 

On considère alors la partie P(X\{x}).
Ainsi, on regarde la réponse de S'=S-x dans P(X\{x}).

Principe de l'algo "Retour sur trace" :

On prend un élément de l'ensemble, puis on considère l'ensemble P(X\{x}) dans lequel on cherche une solution de S-x. On re itère cela sur les éléments de cet ensemble. Si aucun élément ne vérifie cela, alors on remonte.

*)

type ensemble = int list

let rec sub_ensemble (p : ensemble) (x : int) : ensemble =
  match p with
  | y :: ys -> if y = x then ys else y :: sub_ensemble ys x
  | [] -> []

let rec print_list (p : ensemble) =
  (match p with
  | x :: xs ->
      print_int x;
      print_list xs
  | [] -> print_newline ())
  [@warning "-26"]

let rec sous_ensemble_sum (p : ensemble) (s : int) : bool =
  match (s, p) with
  | 0, _ ->
      print_string "Vrai";
      true
  | _, [] -> false
  | s', x :: xs ->
      if s' - x < 0 then sous_ensemble_sum xs s'
      else sous_ensemble_sum xs (s' - x) || sous_ensemble_sum xs s'
