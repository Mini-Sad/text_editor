
open Projet_v2 (* Supposons que votre module s'appelle Editeur *)

(** Test des fonctions de base *)
let test_fonctions_de_base () =
  let l = { before = ['b'; 'a']; current = Cursor; after = ['c'; 'd']; pos = 2 } in
  let b = { before = []; current = l; after = []; pos = 0 } in
  
  (* Test get_current *)
  assert (get_current l = Cursor);
  
  (* Test get_pos *)
  assert (get_pos l = 2);
  
  (* Test fold *)
  let count_chars z acc =
    List.length z.before + List.length z.after + acc
  in
  assert (fold count_chars (fun _ acc -> acc + 1) 0 b = 5);
  print_endline "✓ Tests fonctions de base passés"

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
  
  print_endline "✓ Tests déplacements passés"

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
  
  print_endline "✓ Tests édition passés"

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
  
  print_endline "✓ Tests cas limites passés"

(** Exécution de tous les tests *)
let () =
  print_endline "Début des tests de l'éditeur (version v2)";
  test_fonctions_de_base ();
  test_deplacements ();
  test_edition ();
  test_cas_limites ();
  print_endline "✅ Tous les tests ont réussi !"