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

(** 
* Récupère l'élément courant du zipper 
* @requires zipper valide
* @ensures retourne l'élément courant
* @raises aucune exception
*)
let get_current z = z.current

(** 
* Récupère la position courante du zipper
* @requires zipper valide
* @ensures retourne la position courante
* @raises aucune exception
*)
let get_pos z = z.pos

(** 
* Applique une fonction sur tous les éléments du zipper
* @requires fonctions f et g valides
* @ensures traite d'abord les éléments avant, puis courant, puis après
* @raises aucune exception
*)
let fold f g acc z =
  let acc1 = List.fold_right f z.before acc in   (* Éléments avant *)
  let acc2 = g z.current acc1 in                (* Élément courant *)
  List.fold_left f acc2 z.after                 (* Éléments après *)

(** 
* Déplace le curseur à gauche
* @requires buffer valide
* @ensures déplace à gauche si possible, sinon ne change rien
* @raises aucune exception
*)
let move_left buf =
  match buf.current.before with
  | [] -> buf (* Début de ligne - on ne bouge pas *)
  | hd::tl -> (* On déplace le curseur à gauche *)
      { buf with
        current = {
          before = tl;
          current = Cursor;
          after = hd :: buf.current.after;
          pos = buf.current.pos - 1
        }
      }

(** 
* Déplace le curseur à droite 
* @requires buffer valide
* @ensures déplace à droite si possible, sinon ne change rien
* @raises aucune exception
*)
let move_right buf = 
  match buf.current.after with
  | [] -> buf (* Fin de ligne - on ne bouge pas *)
  | hd::tl -> (* On déplace le curseur à droite *)
      { buf with
        current = {
          before = hd :: buf.current.before;
          current = Cursor;
          after = tl;
          pos = buf.current.pos + 1
        }
      }

(** 
* Déplace le curseur vers le haut 
* @requires buffer valide
* @ensures déplace vers le haut si possible, sinon ne change rien
* @raises aucune exception
*)
let move_up buf = 
  match buf.before with
  | [] -> buf (* Première ligne - on ne bouge pas *)
  | prev_line::other_lines -> (* On monte d'une ligne *)
      { 
        before = other_lines;
        current = prev_line;
        after = buf.current :: buf.after;
        pos = buf.pos - 1
      }

(** 
* Déplace le curseur vers le bas
* @requires buffer valide
* @ensures déplace vers le bas si possible, sinon ne change rien
* @raises aucune exception
*)
let move_down buf = 
  match buf.after with
  | [] -> buf (* Dernière ligne - on ne bouge pas *)
  | next_line::other_lines -> (* On descend d'une ligne *)
      { 
        before = buf.current :: buf.before;
        current = next_line;
        after = other_lines;
        pos = buf.pos + 1
      }

(** 
* Insère un caractère à la position courante
* @requires caractère valide
* @ensures ajoute le caractère avant le curseur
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
* Supprime le caractère après le curseur (touche Suppr)
* @requires buffer valide
* @ensures supprime le caractère suivant si possible
* @raises aucune exception
*)
let do_suppr buf =
  match buf.current.after with
  | [] -> buf (* Fin de ligne - rien à supprimer *)
  | _::tl -> (* On supprime le caractère suivant *)
      { buf with
        current = { buf.current with after = tl }
      }

(** 
* Supprime le caractère avant le curseur (touche Backspace)
* @requires buffer valide
* @ensures supprime le caractère précédent si possible
* @raises aucune exception
*)
let do_backspace buf =
  match buf.current.before with
  | [] -> buf (* Début de ligne - rien à supprimer *)
  | _::tl -> (* On supprime le caractère précédent *)
      { buf with
        current = {
          before = tl;
          current = Cursor;
          after = buf.current.after;
          pos = buf.current.pos - 1
        }
      }

(** 
* Crée une nouvelle ligne à la position courante
* @requires buffer valide
* @ensures scinde la ligne au curseur
* @raises aucune exception
*)
let create_newline buf =
  let new_line = { (* Nouvelle ligne vide après le curseur *)
    before = [];
    current = Cursor;
    after = buf.current.after;
    pos = 0
  } in
  let current_line = { (* Ligne courante tronquée avant le curseur *)
    before = buf.current.before;
    current = Cursor;
    after = [];
    pos = buf.current.pos
  } in
  { (* Nouveau buffer avec la ligne scindée *)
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
