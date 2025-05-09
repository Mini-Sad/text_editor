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
