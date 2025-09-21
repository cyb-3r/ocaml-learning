type 'etat transition = ('etat * char * 'etat)
type 'a automate = {
  (*  ∑  *) alphabet : char list;
  (*  Q  *) etats : 'a list;
  (* q_0 *) initial : 'a;
  (*  F  *) finaux : 'a list;
  (*  T  *) transitions : 'a transition list;
}

let print_transition string_of_etat (src, smb, dst) =
  Printf.sprintf "%s --%c-> %s"
    (string_of_etat src) smb (string_of_etat dst)

(*
  définition d'un automate reconnaissant les mots
  contenant un nombre pair de 'a'
*)
type etat_a = Pair | Impair
let string_of_etat_a = function
  | Pair -> "Pair"
  | Impair -> "Impair"

let a = let s = ['a'; 'b'; 'c']
and t = [
  (Pair, 'a', Impair); (Impair, 'a', Pair);
  (Pair, 'b', Pair); (Impair, 'b', Impair);
  (Pair, 'c', Pair); (Impair, 'c', Impair);
] in {
  alphabet = s;
  etats = [Pair; Impair];
  initial = Pair;
  finaux = [Pair];
  transitions = t;
}

let () =
print_endline "alphabet :";
List.iter (fun c -> Printf.printf "%c " c) a.alphabet;
print_endline "\ntransitions :";
List.iter (fun tr ->
  print_endline @@ print_transition string_of_etat_a tr
) a.transitions
