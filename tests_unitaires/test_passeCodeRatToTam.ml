open Rat
open Tds
open Ast
open PasseCodeRatToTam

let creer_info_var nom t =
  let info = InfoVar (nom, t, 0, "LB", false) in
  info_to_info_ast info

(* Tests analyse_expression *)

let%test_unit "analyser_expression - Entier 42" =
  let e = AstType.Entier 42 in
  let code = analyser_expression e in
  match code with
  | s when String.length s > 0 -> ()
  | _ -> failwith "Code entier vide"

let%test_unit "analyser_expression - Booleen true" =
  let e = AstType.Booleen true in
  let code = analyser_expression e in
  match code with
  | s when String.length s > 0 -> ()
  | _ -> failwith "Code booleen true vide"

let%test_unit "analyser_expression - Booleen false" =
  let e = AstType.Booleen false in
  let code = analyser_expression e in
  match code with
  | s when String.length s > 0 -> ()
  | _ -> failwith "Code booleen false vide"

let%test_unit "analyser_expression - Binaire PlusInt" =
  let e = AstType.Binaire (PlusInt, AstType.Entier 3, AstType.Entier 5) in
  let code = analyser_expression e in
  match code with
  | s when String.contains s 'I' -> ()
  | _ -> failwith "Code PlusInt incorrect"

let%test_unit "analyser_expression - Binaire MultInt" =
  let e = AstType.Binaire (MultInt, AstType.Entier 2, AstType.Entier 4) in
  let code = analyser_expression e in
  match code with
  | s when String.contains s 'M' -> ()
  | _ -> failwith "Code MultInt incorrect"

let%test_unit "analyser_expression - Binaire EquInt" =
  let e = AstType.Binaire (EquInt, AstType.Entier 3, AstType.Entier 3) in
  let code = analyser_expression e in
  match code with
  | s when String.contains s 'E' -> ()
  | _ -> failwith "Code EquInt incorrect"

let%test_unit "analyser_expression - Binaire Inf" =
  let e = AstType.Binaire (Inf, AstType.Entier 2, AstType.Entier 5) in
  let code = analyser_expression e in
  match code with
  | s when String.contains s 'L' -> ()
  | _ -> failwith "Code Inf incorrect"

let%test_unit "analyser_expression - Binaire Fraction" =
  let e = AstType.Binaire (Fraction, AstType.Entier 3, AstType.Entier 4) in
  let code = analyser_expression e in
  match code with
  | s when String.length s > 0 -> ()
  | _ -> failwith "Code Fraction vide"

let%test_unit "analyser_expression - Binaire PlusRat" =
  let e = AstType.Binaire (PlusRat, 
    AstType.Binaire (Fraction, AstType.Entier 1, AstType.Entier 2),
    AstType.Binaire (Fraction, AstType.Entier 1, AstType.Entier 3)) in
  let code = analyser_expression e in
  match code with
  | s when String.contains s 'R' -> ()
  | _ -> failwith "Code PlusRat incorrect"

let%test_unit "analyser_expression - Binaire MultRat" =
  let e = AstType.Binaire (MultRat,
    AstType.Binaire (Fraction, AstType.Entier 2, AstType.Entier 3),
    AstType.Binaire (Fraction, AstType.Entier 3, AstType.Entier 4)) in
  let code = analyser_expression e in
  match code with
  | s when String.contains s 'R' -> ()
  | _ -> failwith "Code MultRat incorrect"

let%test_unit "analyser_expression - Unaire Numerateur" =
  let e_frac = AstType.Binaire (Fraction, AstType.Entier 3, AstType.Entier 4) in
  let e = AstType.Unaire (Numerateur, e_frac) in
  let code = analyser_expression e in
  match code with
  | s when String.length s > 0 -> ()
  | _ -> failwith "Code Numerateur vide"

let%test_unit "analyser_expression - Unaire Denominateur" =
  let e_frac = AstType.Binaire (Fraction, AstType.Entier 3, AstType.Entier 4) in
  let e = AstType.Unaire (Denominateur, e_frac) in
  let code = analyser_expression e in
  match code with
  | s when String.length s > 0 -> ()
  | _ -> failwith "Code Denominateur vide"

let%test_unit "analyser_expression - Null" =
  let e = AstType.Null in
  let code = analyser_expression e in
  match code with
  | s when String.length s > 0 -> ()
  | _ -> failwith "Code null vide"

let%test_unit "analyser_expression - New Int" =
  let e = AstType.New Int in
  let code = analyser_expression e in
  match code with
  | s when String.length s > 0 -> ()
  | _ -> failwith "Code new vide"

let%test_unit "analyser_expression - Ident" =
  let info = creer_info_var "x" Int in
  let e = AstType.Ident info in
  let code = analyser_expression e in
  match code with
  | s when String.length s > 0 -> ()
  | _ -> failwith "Code ident vide"

let%test_unit "analyser_expression - Adresse" =
  let info = creer_info_var "x" Int in
  let e = AstType.Adresse info in
  let code = analyser_expression e in
  match code with
  | s when String.length s > 0 -> ()
  | _ -> failwith "Code adresse vide"

let%test_unit "analyser_expression - Deref" =
  let info = creer_info_var "p" (Pointeur Int) in
  let e = AstType.Deref (AstType.Ident info) in
  let code = analyser_expression e in
  match code with
  | s when String.length s > 0 -> ()
  | _ -> failwith "Code deref vide"

let%test_unit "analyser_expression - Ref" =
  let info = creer_info_var "x" Int in
  let e = AstType.Ref info in
  let code = analyser_expression e in
  match code with
  | s when String.length s > 0 -> ()
  | _ -> failwith "Code ref vide"

let%test_unit "analyser_instruction - Declaration" =
  let info = creer_info_var "x" Int in
  let i = AstPlacement.Declaration (info, AstType.Entier 10) in
  let code = analyser_instruction i in
  match code with
  | s when String.length s > 0 -> ()
  | _ -> failwith "Code declaration vide"

let%test_unit "analyser_instruction - Affectation" =
  let info = creer_info_var "x" Int in
  let i = AstPlacement.Affectation (info, AstType.Entier 20) in
  let code = analyser_instruction i in
  match code with
  | s when String.length s > 0 -> ()
  | _ -> failwith "Code affectation vide"

let%test_unit "analyser_instruction - AffectationDeref" =
  let info = creer_info_var "p" (Pointeur Int) in
  let i = AstPlacement.AffectationDeref (AstType.Ident info, AstType.Entier 10) in
  let code = analyser_instruction i in
  match code with
  | s when String.length s > 0 -> ()
  | _ -> failwith "Code affectation deref vide"

let%test_unit "analyser_instruction - AffichageInt" =
  let i = AstPlacement.AffichageInt (AstType.Entier 42) in
  let code = analyser_instruction i in
  match code with
  | s when String.length s > 0 -> ()
  | _ -> failwith "Code affichage int incorrect"

let%test_unit "analyser_instruction - AffichageBool" =
  let i = AstPlacement.AffichageBool (AstType.Booleen true) in
  let code = analyser_instruction i in
  match code with
  | s when String.length s > 0 -> ()
  | _ -> failwith "Code affichage bool incorrect"

let%test_unit "analyser_instruction - AffichageRat" =
  let e = AstType.Binaire (Fraction, AstType.Entier 3, AstType.Entier 4) in
  let i = AstPlacement.AffichageRat e in
  let code = analyser_instruction i in
  match code with
  | s when String.contains s 'C' -> ()
  | _ -> failwith "Code affichage rat incorrect"

let%test_unit "analyser_instruction - AffichagePointeur" =
  let i = AstPlacement.AffichagePointeur (AstType.Null) in
  let code = analyser_instruction i in
  match code with
  | s when String.contains s 'P' -> ()
  | _ -> failwith "Code affichage pointeur incorrect"

let%test_unit "analyser_instruction - Conditionnelle" =
  let i = AstPlacement.Conditionnelle (
    AstType.Booleen true,
    ([AstPlacement.AffichageInt (AstType.Entier 1)], 0),
    ([AstPlacement.AffichageInt (AstType.Entier 2)], 0)
  ) in
  let code = analyser_instruction i in
  match code with
  | s when String.contains s 'J' || String.contains s 'j' -> ()
  | _ -> failwith "Code conditionnelle incorrect"

let%test_unit "analyser_instruction - TantQue" =
  let i = AstPlacement.TantQue (
    AstType.Booleen false,
    ([AstPlacement.AffichageInt (AstType.Entier 1)], 0)
  ) in
  let code = analyser_instruction i in
  match code with
  | s when String.contains s 'J' || String.contains s 'j' -> ()
  | _ -> failwith "Code tantque incorrect"

let%test_unit "analyser_instruction - Empty" =
  let i = AstPlacement.Empty in
  let code = analyser_instruction i in
  match code with
  | "" -> ()
  | _ -> failwith "Code empty non vide"

let%test_unit "analyser_instruction - Retour" =
  let i = AstPlacement.Retour (AstType.Entier 42, 0, 0) in
  let code = analyser_instruction i in
  match code with
  | s when String.contains s 'R' || String.contains s 'r' -> ()
  | _ -> failwith "Code retour incorrect"

let%test_unit "analyser_instruction - RetourVide" =
  let info = creer_info_var "f" Void in
  let i = AstPlacement.RetourVide (info, 0) in
  let code = analyser_instruction i in
  match code with
  | s when String.contains s 'R' || String.contains s 'r' -> ()
  | _ -> failwith "Code retourvide incorrect"
