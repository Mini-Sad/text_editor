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
      (* Cas 1 : On est au début de la ligne courante *)
      if buf.before = [] then 
        (* Cas 1.1 : Première ligne du buffer -> aucun changement *)
        buf
      else
        (* Cas 1.2 : On remonte à la ligne précédente *)
        let prev_line = List.hd buf.before in  (* Récupère la ligne du dessus *)
        let other_lines = List.tl buf.before in  (* Lignes restantes au dessus *)
        
        (* Calcule la position en fin de ligne précédente *)
        let new_pos = List.length prev_line.before + List.length prev_line.after in
        
        (* Construit le nouveau buffer *)
        { 
          before = other_lines;  (* Lignes au dessus moins la première *)
          current = {
            before = List.rev prev_line.after @ prev_line.before;  (* Tous les caractères inversés *)
            current = Cursor;
            after = [];  (* Curseur en fin de ligne *)
            pos = new_pos  (* Position = longueur totale *)
          };
          after = buf.current :: buf.after;  (* Ligne courante devient suivante *)
          pos = buf.pos - 1  (* Décrémente la position verticale *)
        }
  | hd::tl ->
      (* Cas 2 : Déplacement normal dans la ligne *)
      { buf with
        current = {
          before = tl;  (* Avance dans les caractères before *)
          current = Cursor;
          after = hd :: buf.current.after;  (* Déplace le caractère vers after *)
          pos = buf.current.pos - 1  (* Décrémente la position horizontale *)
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
      (* Cas 1 : On est en fin de ligne courante *)
      if buf.after = [] then 
        (* Cas 1.1 : Dernière ligne du buffer -> aucun changement *)
        buf 
      else
        (* Cas 1.2 : On descend à la ligne suivante *)
        let next_line = List.hd buf.after in     (* Récupère la ligne du dessous *)
        let other_lines = List.tl buf.after in   (* Lignes restantes en dessous *)
        
        (* Construit le nouveau buffer *)
        { 
          before = buf.current :: buf.before;    (* Ligne courante devient précédente *)
          current = { 
            next_line with                       (* Conserve les données de la ligne suivante *)
            pos = 0;                             (* Positionne en début de ligne *)
            before = [];                         (* Aucun caractère avant *)
            after = next_line.after              (* Garde les caractères après *)
          };
          after = other_lines;                   (* Lignes restantes en dessous *)
          pos = buf.pos + 1                      (* Incrémente la position verticale *)
        }
  | hd::tl ->
      (* Cas 2 : Déplacement normal dans la ligne *)
      { buf with
        current = {
          before = hd :: buf.current.before;     (* Ajoute le caractère à before *)
          current = Cursor;                      (* Maintient le curseur *)
          after = tl;                            (* Avance dans after *)
          pos = buf.current.pos + 1              (* Incrémente la position horizontale *)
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
      (* Cas 1 : On est sur la première ligne du buffer *)
      if buf.current.pos <> 0 then
        (* Cas 1.1 : Pas en tout début de ligne -> on va au début *)
        { buf with
          current = {
            buf.current with
            before = [];  (* Vide la partie before *)
            after = List.rev buf.current.before @ buf.current.after;  (* Concatène before et after *)
            pos = 0  (* Positionne en début de ligne *)
          }
        }
      else 
        (* Cas 1.2 : Déjà en haut à gauche -> aucun changement *)
        buf
  
  | prev_line::other_lines ->
      (* Cas 2 : Il y a une ligne au-dessus -> déplacement normal *)
      { 
        before = other_lines;  (* Enlève la ligne qu'on va atteindre *)
        current = prev_line;   (* La ligne précédente devient courante *)
        after = buf.current :: buf.after;  (* Ligne actuelle va dans after *)
        pos = buf.pos - 1  (* Décrémente la position verticale *)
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
      (* Cas 1 : On est sur la dernière ligne du buffer *)
      if buf.current.pos <> List.length buf.current.before + List.length buf.current.after then
        (* Cas 1.1 : Pas en tout fin de ligne -> on va à la fin *)
        { buf with
          current = {
            before = List.rev buf.current.after @ buf.current.before;  (* Inverse et concatène les caractères *)
            current = Cursor;
            after = [];  (* Vide la partie after *)
            pos = List.length buf.current.before + List.length buf.current.after  (* Positionne en fin de ligne *)
          }
        }
      else 
        (* Cas 1.2 : Déjà en bas à droite -> aucun changement *)
        buf
  
  | next_line::other_lines ->
      (* Cas 2 : Il y a une ligne en dessous -> déplacement normal *)
      { 
        before = buf.current :: buf.before;  (* Ajoute la ligne actuelle à l'historique *)
        current = next_line;                 (* La ligne suivante devient courante *)
        after = other_lines;                 (* Conserve les autres lignes suivantes *)
        pos = buf.pos + 1                    (* Incrémente la position verticale *)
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
  { buf with  (* Crée une nouvelle version du buffer *)
    current = {  (* Met à jour la ligne courante *)
      before = ch :: buf.current.before;  (* Ajoute le caractère à gauche du curseur *)
      current = Cursor;  (* Maintient la position du curseur *)
      after = buf.current.after;  (* Conserve la partie droite inchangée *)
      pos = buf.current.pos + 1  (* Incrémente la position horizontale *)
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
      (* Cas 1 : Curseur en début de ligne courante *)
      if buf.before = [] then 
        (* Cas 1.1 : Déjà sur la première ligne -> aucune modification *)
        buf 
      else
        (* Cas 1.2 : Fusion avec la ligne précédente *)
        let prev_line = List.hd buf.before in  (* Récupère la ligne du dessus *)
        let new_pos = List.length prev_line.before in  (* Position en fin de ligne fusionnée *)
        
        (* Construction du nouveau buffer *)
        { 
          before = List.tl buf.before;  (* Supprime la ligne fusionnée *)
          current = {
            before = prev_line.before;  (* Garde la partie gauche de la ligne précédente *)
            current = Cursor;
            after = prev_line.after @ buf.current.after;  (* Fusionne les parties droites *)
            pos = new_pos  (* Nouvelle position = longueur de la partie gauche *)
          };
          after = buf.after;  (* Lignes suivantes inchangées *)
          pos = buf.pos - 1  (* Décrémente le numéro de ligne *)
        }
  
  | _::tl ->
      (* Cas 2 : Suppression normale dans la ligne *)
      { buf with
        current = {
          before = tl;  (* Supprime le dernier caractère avant le curseur *)
          current = Cursor;
          after = buf.current.after;  (* Partie droite inchangée *)
          pos = buf.current.pos - 1  (* Décrémente la position horizontale *)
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
      (* Cas 1 : Curseur en fin de ligne courante *)
      if buf.after = [] then 
        (* Cas 1.1 : Dernière ligne du buffer -> aucune modification *)
        buf 
      else
        (* Cas 1.2 : Fusion avec la ligne suivante *)
        let next_line = List.hd buf.after in  (* Récupère la ligne du dessous *)
        
        (* Construction du nouveau buffer *)
        { buf with
          current = {
            buf.current with  (* Conserve les caractéristiques actuelles *)
            after = next_line.before @ next_line.after  (* Fusionne les parties de la ligne suivante *)
          };
          after = List.tl buf.after  (* Supprime la ligne fusionnée *)
        }
  
  | _::tl ->
      (* Cas 2 : Suppression normale dans la ligne *)
      { buf with 
        current = { 
          buf.current with 
          after = tl  (* Supprime le premier caractère après le curseur *)
        } 
      }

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
  (* Création de la nouvelle ligne (vide au départ) *)
  let new_line = {
    before = [];               (* Pas de caractères à gauche du curseur *)
    current = Cursor;          (* Curseur positionné au début *)
    after = buf.current.after; (* Reprend la partie droite de la ligne originale *)
    pos = 0                    (* Positionné en début de ligne *)
  } in
  
  (* Modification de la ligne courante *)
  let current_line = {
    before = buf.current.before; (* Garde la partie gauche originale *)
    current = Cursor;            (* Maintient le curseur *)
    after = [];                  (* Vide la partie droite *)
    pos = buf.current.pos        (* Conserve la position originale *)
  } in
  
  (* Construction du nouveau buffer *)
  {
    before = current_line :: buf.before;  (* Ajoute l'ancienne ligne modifiée à l'historique *)
    current = new_line;                   (* La nouvelle ligne devient courante *)
    after = buf.after;                    (* Lignes suivantes inchangées *)
    pos = buf.pos + 1                     (* Incrémente le numéro de ligne *)
  }

(***** NE RIEN MODIFIER À PARTIR DE CE POINT **)      

let apply_action a buf =
    match a with
    | Up        -> move_up    buf
    | Left      -> move_left  buf
    | Down      -> move_down  buf
    | Right     -> move_right buf
    | Char ch   -> insert_char ch buf
    | Newline   -> create_newline buf
    | Delete    -> do_suppr buf
    | Backspace -> do_backspace buf
;;
let wopen () =
  let args = Printf.sprintf " %dx%d" sx sy in
  let _ = Graphics.open_graph args in
  let _ = Graphics.set_window_title "test" in
  ()

let font_width,font_height = 18,18

let line_height = font_height + 4

let line_width = font_width + 4
             
let default_char = Char.chr 167 



                 
let draw_square col row color c =
  let _ =
    Graphics.moveto (col*line_width+4) (Graphics.size_y () - row * line_height +2) in
  let _ = Graphics.set_color color in
  let _ = Graphics.fill_rect (col*(line_width)) (Graphics.size_y () - row * (line_width)) (line_width) (line_height) in
  let _ = Graphics.set_color Graphics.black in
  let _ = Graphics.draw_rect (col*(line_width)) (Graphics.size_y () - row * (line_width)) (line_width) (line_height)
  in
  Graphics.draw_char c



let draw_line is_current row l =
  let print i c =
    let _ = draw_square i row Graphics.white c in
    i+1
  in
  let col = List.fold_right (fun c i -> print i c) l.before 0 in
  let _ = List.fold_left print col l.after in 
  let _ =
    if is_current
    then
    let _ = Graphics.set_color Graphics.red in
      let _ = Graphics.fill_rect (col*(line_width)-2) (Graphics.size_y () - row * (line_width)) (4) (line_height) in
      Graphics.set_color Graphics.black
    else ()
  in
  ()

let draw_buffer buf =
  let print b j l =
    let _ = Format.printf "line : %d@." j in
    let _ = draw_line b j l in
    j+1
  in
  let row = List.fold_right (fun l j -> print false j l) buf.before 1 in
  let _ = print true row buf.current in
  List.fold_left (print false) (row+1) buf.after
  
  
let rec loop  buf =
  let _ = Graphics.clear_graph () in 
  let _ = draw_buffer buf in 
  let ev = Graphics.wait_next_event [Graphics.Key_pressed] in
  let ch = ev.Graphics.key in
  if Char.code ch = 27 (* esc *) 
  then ()
  else 
    let laction = [
        Char.chr 26,Up;
        Char.chr 19,Down;
        Char.chr 17,Left;
        Char.chr 4,Right;
        Char.chr 13,Newline;
        Char.chr 127,Delete;
        Char.chr 8,Backspace
      ]
    in
    let buf1 = 
      match List.assoc_opt ch laction with
      | Some a -> apply_action a buf
      | None ->
                  if String.contains valid_chars ch
         then apply_action  (Char ch) buf
         else
           let code = Char.code ch in
           let msg = if code >= 1 && code <= 26
                     then Format.sprintf " (CTRL + %c)" (Char.chr (Char.code 'A' + code -1 ))
                     else ""
           in
           let _ = 
             Format.fprintf Format.err_formatter
               "Invalid char : ascii code %d %s@."
               code
               msg
           in 
           buf
    in
    loop buf1
  
let main () =
  let _ = wopen () in
  let _ = loop empty_buf in 
  let _ = Graphics.close_graph () in
  ()

let _ = main  ()
