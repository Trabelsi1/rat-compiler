open Rat
open Tds
open Ast
open Type
open Exceptions
open PasseTdsRat

(*********************************************)
(* Tests unitaires pour PasseTdsRat         *)
(*********************************************)

let creer_tds_test () =
  let tds = creerTDSMere () in
  let info_const = InfoConst ("CONST1", 42) in
  ajouter tds "CONST1" (info_to_info_ast info_const);
  let info_var = InfoVar ("x", Int, 0, "LB", false) in
  ajouter tds "x" (info_to_info_ast info_var);
  let info_fun = InfoFun ("f", Int, [Int; Bool], [false; false]) in
  ajouter tds "f" (info_to_info_ast info_fun);
  let info_enum = InfoEnum ("Couleur", ["Rouge"; "Vert"; "Bleu"]) in
  ajouter tds "Couleur" (info_to_info_ast info_enum);
  let info_rouge = InfoEnumValue ("Rouge", "Couleur", 0) in
  ajouter tds "Rouge" (info_to_info_ast info_rouge);
  tds

(* Tests analyse_tds_expression  *)

let%test_unit "analyse_tds_expression - Entier" =
  let tds = creerTDSMere () in
  let e = AstSyntax.Entier 42 in
  let resultat = analyse_tds_expression tds e in
  match resultat with
  | AstTds.Entier 42 -> ()
  | _ -> failwith "Expression entière incorrecte"

let%test_unit "analyse_tds_expression - Booleen true" =
  let tds = creerTDSMere () in
  let e = AstSyntax.Booleen true in
  let resultat = analyse_tds_expression tds e in
  match resultat with
  | AstTds.Booleen true -> ()
  | _ -> failwith "Expression booléenne incorrecte"

let%test_unit "analyse_tds_expression - Booleen false" =
  let tds = creerTDSMere () in
  let e = AstSyntax.Booleen false in
  let resultat = analyse_tds_expression tds e in
  match resultat with
  | AstTds.Booleen false -> ()
  | _ -> failwith "Expression booléenne incorrecte"

let%test_unit "analyse_tds_expression - Ident existant" =
  let tds = creer_tds_test () in
  let e = AstSyntax.Ident "x" in
  let resultat = analyse_tds_expression tds e in
  match resultat with
  | AstTds.Ident _ -> ()
  | _ -> failwith "Identificateur non résolu"

let%test_unit "analyse_tds_expression - Ident inexistant lève exception" =
  let tds = creerTDSMere () in
  let e = AstSyntax.Ident "inexistant" in
  try
    let _ = analyse_tds_expression tds e in
    failwith "Devrait lever IdentifiantNonDeclare"
  with
  | IdentifiantNonDeclare "inexistant" -> ()
  | _ -> failwith "Mauvaise exception"

let%test_unit "analyse_tds_expression - AppelFonction valide" =
  let tds = creer_tds_test () in
  let e = AstSyntax.AppelFonction ("f", [AstSyntax.Entier 5; AstSyntax.Booleen true]) in
  let resultat = analyse_tds_expression tds e in
  match resultat with
  | AstTds.AppelFonction (_, _) -> ()
  | _ -> failwith "Appel fonction incorrect"

let%test_unit "analyse_tds_expression - AppelFonction inexistante" =
  let tds = creerTDSMere () in
  let e = AstSyntax.AppelFonction ("g", []) in
  try
    let _ = analyse_tds_expression tds e in
    failwith "Devrait lever IdentifiantNonDeclare"
  with
  | IdentifiantNonDeclare "g" -> ()
  | _ -> failwith "Mauvaise exception"

let%test_unit "analyse_tds_expression - Binaire Plus" =
  let tds = creerTDSMere () in
  let e = AstSyntax.Binaire (Plus, AstSyntax.Entier 3, AstSyntax.Entier 5) in
  let resultat = analyse_tds_expression tds e in
  match resultat with
  | AstTds.Binaire (Plus, _, _) -> ()
  | _ -> failwith "Expression binaire incorrecte"

let%test_unit "analyse_tds_expression - Binaire Mult" =
  let tds = creerTDSMere () in
  let e = AstSyntax.Binaire (Mult, AstSyntax.Entier 2, AstSyntax.Entier 4) in
  let resultat = analyse_tds_expression tds e in
  match resultat with
  | AstTds.Binaire (Mult, _, _) -> ()
  | _ -> failwith "Expression binaire incorrecte"

let%test_unit "analyse_tds_expression - Unaire Numerateur" =
  let tds = creerTDSMere () in
  let e = AstSyntax.Unaire (Numerateur, AstSyntax.Entier 5) in
  let resultat = analyse_tds_expression tds e in
  match resultat with
  | AstTds.Unaire (Numerateur, _) -> ()
  | _ -> failwith "Expression unaire incorrecte"

let%test_unit "analyse_tds_expression - Null" =
  let tds = creerTDSMere () in
  let e = AstSyntax.Null in
  let resultat = analyse_tds_expression tds e in
  match resultat with
  | AstTds.Null -> ()
  | _ -> failwith "Expression null incorrecte"

let%test_unit "analyse_tds_expression - New Int" =
  let tds = creerTDSMere () in
  let e = AstSyntax.New Int in
  let resultat = analyse_tds_expression tds e in
  match resultat with
  | AstTds.New Int -> ()
  | _ -> failwith "Expression new incorrecte"

let%test_unit "analyse_tds_expression - Adresse variable existante" =
  let tds = creer_tds_test () in
  let e = AstSyntax.Adresse "x" in
  let resultat = analyse_tds_expression tds e in
  match resultat with
  | AstTds.Adresse _ -> ()
  | _ -> failwith "Adresse incorrecte"

let%test_unit "analyse_tds_expression - Adresse variable inexistante" =
  let tds = creerTDSMere () in
  let e = AstSyntax.Adresse "y" in
  try
    let _ = analyse_tds_expression tds e in
    failwith "Devrait lever IdentifiantNonDeclare"
  with
  | IdentifiantNonDeclare "y" -> ()
  | _ -> failwith "Mauvaise exception"

let%test_unit "analyse_tds_expression - Deref" =
  let tds = creerTDSMere () in
  let e = AstSyntax.Deref (AstSyntax.Null) in
  let resultat = analyse_tds_expression tds e in
  match resultat with
  | AstTds.Deref _ -> ()
  | _ -> failwith "Deref incorrecte"

let%test_unit "analyse_tds_expression - Ref variable existante" =
  let tds = creer_tds_test () in
  let e = AstSyntax.Ref "x" in
  let resultat = analyse_tds_expression tds e in
  match resultat with
  | AstTds.Ref _ -> ()
  | _ -> failwith "Ref incorrecte"

let%test_unit "analyse_tds_expression - EnumValue existante" =
  let tds = creer_tds_test () in
  let e = AstSyntax.EnumValue "Rouge" in
  let resultat = analyse_tds_expression tds e in
  match resultat with
  | AstTds.EnumValue _ -> ()
  | _ -> failwith "EnumValue incorrecte"

let%test_unit "analyse_tds_expression - EnumValue inexistante" =
  let tds = creerTDSMere () in
  let e = AstSyntax.EnumValue "Jaune" in
  try
    let _ = analyse_tds_expression tds e in
    failwith "Devrait lever IdentifiantNonDeclare"
  with
  | IdentifiantNonDeclare "Jaune" -> ()
  | _ -> failwith "Mauvaise exception"

let%test_unit "analyse_tds_expression - Expression imbriquée" =
  let tds = creer_tds_test () in
  let e = AstSyntax.Binaire (Plus, 
    AstSyntax.Binaire (Mult, AstSyntax.Entier 2, AstSyntax.Entier 3),
    AstSyntax.Entier 5) in
  let resultat = analyse_tds_expression tds e in
  match resultat with
  | AstTds.Binaire (Plus, AstTds.Binaire (Mult, _, _), _) -> ()
  | _ -> failwith "Expression imbriquée incorrecte"

let%test_unit "analyse_tds_expression - AppelFonction avec variables" =
  let tds = creer_tds_test () in
  let e = AstSyntax.AppelFonction ("f", [AstSyntax.Ident "x"; AstSyntax.Booleen false]) in
  let resultat = analyse_tds_expression tds e in
  match resultat with
  | AstTds.AppelFonction (_, [AstTds.Ident _; AstTds.Booleen false]) -> ()
  | _ -> failwith "Appel fonction avec variables incorrect"

(* Tests analyse_tds_instruction  *)

let%test_unit "analyse_tds_instruction - Declaration simple" =
  let tds = creerTDSMere () in
  let i = AstSyntax.Declaration (Int, "y", AstSyntax.Entier 10) in
  let resultat = analyse_tds_instruction tds None i in
  match resultat with
  | AstTds.Declaration (Int, _, _) -> ()
  | _ -> failwith "Declaration incorrecte"

let%test_unit "analyse_tds_instruction - Declaration double lève exception" =
  let tds = creerTDSMere () in
  let info_var = InfoVar ("y", Int, 0, "LB", false) in
  ajouter tds "y" (info_to_info_ast info_var);
  let i = AstSyntax.Declaration (Int, "y", AstSyntax.Entier 10) in
  try
    let _ = analyse_tds_instruction tds None i in
    failwith "Devrait lever DoubleDeclaration"
  with
  | DoubleDeclaration "y" -> ()
  | _ -> failwith "Mauvaise exception"

let%test_unit "analyse_tds_instruction - Affectation variable existante" =
  let tds = creer_tds_test () in
  let i = AstSyntax.Affectation ("x", AstSyntax.Entier 20) in
  let resultat = analyse_tds_instruction tds None i in
  match resultat with
  | AstTds.Affectation (_, _) -> ()
  | _ -> failwith "Affectation incorrecte"

let%test_unit "analyse_tds_instruction - Affectation variable inexistante" =
  let tds = creerTDSMere () in
  let i = AstSyntax.Affectation ("z", AstSyntax.Entier 30) in
  try
    let _ = analyse_tds_instruction tds None i in
    failwith "Devrait lever IdentifiantNonDeclare"
  with
  | IdentifiantNonDeclare "z" -> ()
  | _ -> failwith "Mauvaise exception"

let%test_unit "analyse_tds_instruction - Affichage" =
  let tds = creerTDSMere () in
  let i = AstSyntax.Affichage (AstSyntax.Entier 42) in
  let resultat = analyse_tds_instruction tds None i in
  match resultat with
  | AstTds.Affichage _ -> ()
  | _ -> failwith "Affichage incorrect"

let%test_unit "analyse_tds_instruction - Conditionnelle" =
  let tds = creerTDSMere () in
  let i = AstSyntax.Conditionnelle (
    AstSyntax.Booleen true,
    [AstSyntax.Affichage (AstSyntax.Entier 1)],
    [AstSyntax.Affichage (AstSyntax.Entier 2)]
  ) in
  let resultat = analyse_tds_instruction tds None i in
  match resultat with
  | AstTds.Conditionnelle (_, _, _) -> ()
  | _ -> failwith "Conditionnelle incorrecte"

let%test_unit "analyse_tds_instruction - TantQue" =
  let tds = creerTDSMere () in
  let i = AstSyntax.TantQue (
    AstSyntax.Booleen false,
    [AstSyntax.Affichage (AstSyntax.Entier 1)]
  ) in
  let resultat = analyse_tds_instruction tds None i in
  match resultat with
  | AstTds.TantQue (_, _) -> ()
  | _ -> failwith "TantQue incorrect"

let%test_unit "analyse_tds_instruction - Retour avec expression" =
  let tds = creer_tds_test () in
  let info_fun = InfoFun ("test", Int, [], []) in
  let ia_fun = info_to_info_ast info_fun in
  let i = AstSyntax.Retour (AstSyntax.Entier 42) in
  let resultat = analyse_tds_instruction tds (Some ia_fun) i in
  match resultat with
  | AstTds.Retour (_, _) -> ()
  | _ -> failwith "Retour incorrect"

let%test_unit "analyse_tds_instruction - RetourVide" =
  let tds = creerTDSMere () in
  let info_fun = InfoFun ("test", Void, [], []) in
  let ia_fun = info_to_info_ast info_fun in
  let i = AstSyntax.RetourVide in
  let resultat = analyse_tds_instruction tds (Some ia_fun) i in
  match resultat with
  | AstTds.RetourVide _ -> ()
  | AstTds.Empty -> ()
  | _ -> failwith "RetourVide incorrect"

let%test_unit "analyse_tds_instruction - AppelProc" =
  let tds = creer_tds_test () in
  let i = AstSyntax.AppelProc ("f", [AstSyntax.Entier 5; AstSyntax.Booleen true]) in
  let resultat = analyse_tds_instruction tds None i in
  match resultat with
  | AstTds.AppelProc (_, _) -> ()
  | _ -> failwith "AppelProc incorrect"

let%test_unit "analyse_tds_instruction - AffectationDeref" =
  let tds = creerTDSMere () in
  let i = AstSyntax.AffectationDeref (AstSyntax.Null, AstSyntax.Entier 10) in
  let resultat = analyse_tds_instruction tds None i in
  match resultat with
  | AstTds.AffectationDeref (_, _) -> ()
  | _ -> failwith "AffectationDeref incorrecte"


let%test_unit "analyse_tds_instruction - Masquage de variable" =
  let mere = creerTDSMere () in
  let info_var_mere = InfoVar ("x", Int, 0, "LB", false) in
  ajouter mere "x" (info_to_info_ast info_var_mere);
  let fille = creerTDSFille mere in
  let i = AstSyntax.Declaration (Bool, "x", AstSyntax.Booleen true) in
  let resultat = analyse_tds_instruction fille None i in
  match resultat with
  | AstTds.Declaration (Bool, _, _) -> ()
  | _ -> failwith "Masquage incorrect"

let%test_unit "analyse_tds_instruction - Accès variable de la mère" =
  let mere = creerTDSMere () in
  let info_var = InfoVar ("x", Int, 0, "LB", false) in
  ajouter mere "x" (info_to_info_ast info_var);
  let fille = creerTDSFille mere in
  let i = AstSyntax.Affectation ("x", AstSyntax.Entier 42) in
  let resultat = analyse_tds_instruction fille None i in
  match resultat with
  | AstTds.Affectation (_, _) -> ()
  | _ -> failwith "Accès variable mère incorrect"
