(***Chargement des fonctions a tester**)
let valid_chars = " !\"#$%&'()*+,-./0123456789:;<=>?@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\\]^_`abcdefghijklmnopqrstuvwxyz{|}~" 
;;

(* zipper dont les éléments sont de type 'a et l'élément courrant de type 'b *)

type ('a,'b) zipper =
  { before:  'a list (* liste des éléments précédents dans l'ordre inversé *)
    ; current: 'b
    ; after:   'a list (* liste des éléments précédents dans l'ordre *)
    ; pos:     int (* position courrante *)
    }
;;

type cursor = Cursor;;

type line   = (char, cursor) zipper;;

type buffer = (line, line) zipper;;

type action =
    | Up
    | Left
    | Down
    | Right
    | Char of char
    | Newline
    | Delete
    | Backspace
;;


let empty_line = { before = []; current = Cursor; after = []; pos = 0 };;

let empty_buf = { before = []; current = empty_line; after = []; pos = 0 };;

(** NE RIEN MODIFIER AVANT CE POINT **)

let sx = 800 (* Largeur fenêtre *)
let sy = 600 (* Hauteur fenêtre *)

(***** FONCTIONS DE BASE *****)

(** 
* Récupère l'élément courant du zipper 
* Type : ('a, 'b) zipper -> 'b
* @requires zipper valide
* @ensures retourne l'élément courant
* @raises aucune exception
*)
let get_current z = z.current

(** 
* Récupère la position courante du zipper 
* Type : ('a, 'b) zipper -> int
* @requires zipper valide
* @ensures retourne la position courante
* @raises aucune exception
*)
let get_pos z = z.pos

(** 
* Fold sur le type zipper
* Type : ('a -> 'c -> 'c) -> ('b -> 'c -> 'c) -> 'c -> ('a,'b) zipper -> 'c
* @requires fonctions f et g valides
* @ensures applique le fold selon l'ordre before -> current -> after
* @raises aucune exception
*)
let fold f g acc z =
  let acc1 = List.fold_right f z.before acc in
  let acc2 = g z.current acc1 in
  List.fold_left f acc2 z.after

(***** FONCTIONS DE DÉPLACEMENT *****)

(** 
* Déplacement à gauche amélioré
* Type : buffer -> buffer
* @requires buffer valide
* @ensures :
*   - Déplace à gauche si possible
*   - En début de ligne, passe en fin de ligne supérieure
*   - En haut à gauche du buffer, ne change rien
* @raises aucune exception
*)
let move_left buf =
  match buf.current.before with
  | [] -> 
      if buf.before = [] then buf
      else
        let prev_line = List.hd buf.before in
        let other_lines = List.tl buf.before in
        let new_pos = List.length prev_line.before + List.length prev_line.after in
        { 
          before = other_lines;
          current = {
            before = List.rev prev_line.after @ prev_line.before;
            current = Cursor;
            after = [];
            pos = new_pos
          };
          after = buf.current :: buf.after;
          pos = buf.pos - 1
        }
  | hd::tl ->
      { buf with
        current = {
          before = tl;
          current = Cursor;
          after = hd :: buf.current.after;
          pos = buf.current.pos - 1
        }
      }

(** 
* Déplacement à droite amélioré
* Type : buffer -> buffer
* @requires buffer valide
* @ensures :
*   - Déplace à droite si possible
*   - En fin de ligne, passe au début de ligne inférieure
*   - En bas à droite du buffer, ne change rien
* @raises aucune exception
*)
let move_right buf =
  match buf.current.after with
  | [] -> 
      if buf.after = [] then buf
      else
        let next_line = List.hd buf.after in
        let other_lines = List.tl buf.after in
        { 
          before = buf.current :: buf.before;
          current = { 
            next_line with 
            pos = 0;
            before = [];
            after = next_line.after
          };
          after = other_lines;
          pos = buf.pos + 1
        }
  | hd::tl ->
      { buf with
        current = {
          before = hd :: buf.current.before;
          current = Cursor;
          after = tl;
          pos = buf.current.pos + 1
        }
      }

(** 
* Déplacement vers le haut
* Type : buffer -> buffer
* @requires buffer valide
* @ensures :
*   - Déplace vers le haut si possible
*   - En première ligne, va en début de ligne
*   - Déjà en haut à gauche, ne change rien
* @raises aucune exception
*)
let move_up buf =
  match buf.before with
  | [] -> 
      if buf.current.pos <> 0 then
        { buf with
          current = {
            buf.current with
            before = [];
            after = List.rev buf.current.before @ buf.current.after;
            pos = 0
          }
        }
      else buf
  | prev_line::other_lines ->
      { 
        before = other_lines;
        current = prev_line;
        after = buf.current :: buf.after;
        pos = buf.pos - 1
      }

(** 
* Déplacement vers le bas
* Type : buffer -> buffer
* @requires buffer valide
* @ensures :
*   - Déplace vers le bas si possible
*   - En dernière ligne, va en fin de ligne
*   - Déjà en bas à droite, ne change rien
* @raises aucune exception
*)
let move_down buf = 
  match buf.after with
  | [] -> 
      if buf.current.pos <> List.length buf.current.before + List.length buf.current.after then
        { buf with
          current = {
            before = List.rev buf.current.after @ buf.current.before;
            current = Cursor;
            after = [];
            pos = List.length buf.current.before + List.length buf.current.after
          }
        }
      else buf
  | next_line::other_lines ->
      { 
        before = buf.current :: buf.before;
        current = next_line;
        after = other_lines;
        pos = buf.pos + 1
      }

(***** FONCTIONS D'ÉDITION *****)

(** 
* Insertion de caractère
* Type : char -> buffer -> buffer
* @requires caractère dans valid_chars
* @ensures insère le caractère avant le curseur
* @raises aucune exception
*)
let insert_char ch buf =
  { buf with
    current = {
      before = ch :: buf.current.before;
      current = Cursor;
      after = buf.current.after;
      pos = buf.current.pos + 1
    }
  }

(** 
* Suppression avant le curseur (Backspace)
* Type : buffer -> buffer
* @requires buffer valide
* @ensures :
*   - Supprime le caractère précédent si possible
*   - En début de ligne, fusionne avec ligne précédente
*   - En haut à gauche, ne change rien
* @raises aucune exception
*)
let do_backspace buf =
  match buf.current.before with
  | [] -> 
      if buf.before = [] then buf
      else
        let prev_line = List.hd buf.before in
        let new_pos = List.length prev_line.before in
        { 
          before = List.tl buf.before;
          current = {
            before = prev_line.before;
            current = Cursor;
            after = prev_line.after @ buf.current.after;
            pos = new_pos
          };
          after = buf.after;
          pos = buf.pos - 1
        }
  | _::tl ->
      { buf with
        current = {
          before = tl;
          current = Cursor;
          after = buf.current.after;
          pos = buf.current.pos - 1
        }
      }

(** 
* Suppression après le curseur (Delete) 
* Type : buffer -> buffer
* @requires buffer valide
* @ensures :
*   - Supprime le caractère suivant si possible
*   - En fin de ligne, fusionne avec ligne suivante
*   - En bas à droite, ne change rien
* @raises aucune exception
*)
let do_suppr buf =
  match buf.current.after with
  | [] -> 
      if buf.after = [] then buf
      else
        let next_line = List.hd buf.after in
        { buf with
          current = {
            buf.current with
            after = next_line.before @ next_line.after
          };
          after = List.tl buf.after
        }
  | _::tl ->
      { buf with current = { buf.current with after = tl } }

(** 
* Création de nouvelle ligne 
* Type : buffer -> buffer
* @requires buffer valide
* @ensures :
*   - Scinde la ligne au curseur
*   - Crée une nouvelle ligne après
*   - Conserve tout le contenu
* @raises aucune exception
*)
let create_newline buf =
  let new_line = {
    before = [];
    current = Cursor;
    after = buf.current.after;
    pos = 0
  } in
  let current_line = {
    before = buf.current.before;
    current = Cursor;
    after = [];
    pos = buf.current.pos
  } in
  {
    before = current_line :: buf.before;
    current = new_line;
    after = buf.after;
    pos = buf.pos + 1
  }

(***** NE RIEN MODIFIER À PARTIR DE CE POINT **)  

(****Fin du chargement***)



(** Test des fonctions de base - VERSION CORRIGÉE *)
let test_fonctions_de_base () =
  let l = { before = ['b'; 'a']; current = Cursor; after = ['c'; 'd']; pos = 2 } in
  let b = { before = []; current = l; after = []; pos = 0 } in
  
  (* Test get_current *)
  assert (get_current l = Cursor);
  
  (* Test get_pos *)
  assert (get_pos l = 2);
  
  (* Test fold - CORRECTION ICI *)
  let count_chars c acc = acc + 1 in  (* Compte chaque caractère *)
  let count_cursor _ acc = acc + 1 in (* Compte le curseur *)

  let result = fold count_chars count_cursor 0 b in
  assert (result = 1); 
  print_endline "Tests fonctions de base passés"

(** Test des déplacements *)
let test_deplacements () =
  let l1 = { before = ['b'; 'a']; current = Cursor; after = ['c'; 'd']; pos = 2 } in
  let l2 = { before = ['y'; 'x']; current = Cursor; after = ['z']; pos = 2 } in
  let buf = { before = [l1]; current = l2; after = []; pos = 1 } in
  
  (* Test move_left *)
  let buf_left = move_left buf in
  assert (buf_left.current.before = ['x']);
  assert (buf_left.current.after = ['y'; 'z']);
  
  (* Test move_right *)
  let buf_right = move_right buf in
  assert (buf_right.current.before = ['z'; 'y'; 'x']);
  assert (buf_right.current.after = []);
  
  (* Test move_up *)
  let buf_up = move_up buf in
  assert (buf_up.current.before = ['b'; 'a']);
  assert (buf_up.pos = 0);
  
  (* Test move_down *)
  let buf_down = move_down buf_up in
  assert (buf_down.current.before = ['y'; 'x']);
  assert (buf_down.pos = 1);
  
  print_endline "Tests déplacements validés"

(** Test des fonctions d'édition *)
let test_edition () =
  let l = { before = ['a']; current = Cursor; after = ['c']; pos = 1 } in
  let buf = { before = []; current = l; after = []; pos = 0 } in
  
  (* Test insert_char *)
  let buf_insert = insert_char 'b' buf in
  assert (buf_insert.current.before = ['b'; 'a']);
  assert (buf_insert.current.pos = 2);
  
  (* Test do_backspace *)
  let buf_backspace = do_backspace buf_insert in
  assert (buf_backspace.current.before = ['a']);
  assert (buf_backspace.current.pos = 1);
  
  (* Test do_suppr *)
  let buf_suppr = do_suppr buf in
  assert (buf_suppr.current.after = []);
  
  (* Test create_newline *)
  let buf_newline = create_newline buf_insert in
  assert (List.length buf_newline.before = 1);
  assert (buf_newline.current.after = ['c']);
  assert (buf_newline.pos = 1);
  
  print_endline "Tests édition validés"

(** Test des cas limites *)
let test_cas_limites () =
  (* Buffer vide *)
  let buf_vide = empty_buf in
  
  (* Test déplacements impossibles *)
  assert (move_left buf_vide = buf_vide);
  assert (move_right buf_vide = buf_vide);
  assert (move_up buf_vide = buf_vide);
  assert (move_down buf_vide = buf_vide);
  
  (* Test suppressions impossibles *)
  assert (do_backspace buf_vide = buf_vide);
  assert (do_suppr buf_vide = buf_vide);
  
  print_endline "Tests cas limites validés"

(** Exécution de tous les tests *)
let () =
  print_endline "Début des tests de l'éditeur_v2";
  test_fonctions_de_base ();
  test_deplacements ();
  test_edition ();
  test_cas_limites ();
  print_endline "Tous les tests ont réussi !, YaY"