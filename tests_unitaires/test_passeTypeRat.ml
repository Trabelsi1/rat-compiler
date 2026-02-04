open Rat
open Tds
open Ast
open Type
open Exceptions
open PasseTypeRat

(***********************)
(* Tests PasseTypeRat  *)
(***********************)

let creer_info_var nom t =
  let info = InfoVar (nom, t, 0, "LB", false) in
  info_to_info_ast info

(* Tests analyse_type_expression *)

let%test_unit "analyse_type_expression - Entier" =
  let e = AstTds.Entier 42 in
  let (t, resultat) = analyse_type_expression e in
  match t, resultat with
  | Int, AstType.Entier 42 -> ()
  | _ -> failwith "Type entier incorrect"

let%test_unit "analyse_type_expression - Booleen true" =
  let e = AstTds.Booleen true in
  let (t, resultat) = analyse_type_expression e in
  match t, resultat with
  | Bool, AstType.Booleen true -> ()
  | _ -> failwith "Type booléen incorrect"

let%test_unit "analyse_type_expression - Booleen false" =
  let e = AstTds.Booleen false in
  let (t, resultat) = analyse_type_expression e in
  match t, resultat with
  | Bool, AstType.Booleen false -> ()
  | _ -> failwith "Type booléen incorrect"

let%test_unit "analyse_type_expression - Ident Int" =
  let info = creer_info_var "x" Int in
  let e = AstTds.Ident info in
  let (t, resultat) = analyse_type_expression e in
  match t, resultat with
  | Int, AstType.Ident _ -> ()
  | _ -> failwith "Type identificateur Int incorrect"

let%test_unit "analyse_type_expression - Ident Bool" =
  let info = creer_info_var "b" Bool in
  let e = AstTds.Ident info in
  let (t, resultat) = analyse_type_expression e in
  match t, resultat with
  | Bool, AstType.Ident _ -> ()
  | _ -> failwith "Type identificateur Bool incorrect"

let%test_unit "analyse_type_expression - Ident Rat" =
  let info = creer_info_var "r" Rat in
  let e = AstTds.Ident info in
  let (t, resultat) = analyse_type_expression e in
  match t, resultat with
  | Rat, AstType.Ident _ -> ()
  | _ -> failwith "Type identificateur Rat incorrect"

let%test_unit "analyse_type_expression - Null" =
  let e = AstTds.Null in
  let (t, resultat) = analyse_type_expression e in
  match t, resultat with
  | Pointeur Undefined, AstType.Null -> ()
  | _ -> failwith "Type null incorrect"

let%test_unit "analyse_type_expression - New Int" =
  let e = AstTds.New Int in
  let (t, resultat) = analyse_type_expression e in
  match t, resultat with
  | Pointeur Int, AstType.New Int -> ()
  | _ -> failwith "Type new Int incorrect"

let%test_unit "analyse_type_expression - New Bool" =
  let e = AstTds.New Bool in
  let (t, resultat) = analyse_type_expression e in
  match t, resultat with
  | Pointeur Bool, AstType.New Bool -> ()
  | _ -> failwith "Type new Bool incorrect"

let%test_unit "analyse_type_expression - Adresse" =
  let info = creer_info_var "x" Int in
  let e = AstTds.Adresse info in
  let (t, resultat) = analyse_type_expression e in
  match t, resultat with
  | Pointeur Int, AstType.Adresse _ -> ()
  | _ -> failwith "Type adresse incorrect"

let%test_unit "analyse_type_expression - Deref Pointeur Int" =
  let info = creer_info_var "p" (Pointeur Int) in
  let e = AstTds.Deref (AstTds.Ident info) in
  let (t, resultat) = analyse_type_expression e in
  match t, resultat with
  | Int, AstType.Deref _ -> ()
  | _ -> failwith "Type deref incorrect"

let%test_unit "analyse_type_expression - Deref non-pointeur lève exception" =
  let info = creer_info_var "x" Int in
  let e = AstTds.Deref (AstTds.Ident info) in
  try
    let _ = analyse_type_expression e in
    failwith "Devrait lever TypeInattendu"
  with
  | TypeInattendu (Int, Pointeur Undefined) -> ()
  | _ -> failwith "Mauvaise exception"

let%test_unit "analyse_type_expression - Binaire PlusInt" =
  let e = AstTds.Binaire (Plus, AstTds.Entier 3, AstTds.Entier 5) in
  let (t, resultat) = analyse_type_expression e in
  match t, resultat with
  | Int, AstType.Binaire (PlusInt, _, _) -> ()
  | _ -> failwith "Type binaire Plus incorrect"

let%test_unit "analyse_type_expression - Binaire MultInt" =
  let e = AstTds.Binaire (Mult, AstTds.Entier 2, AstTds.Entier 4) in
  let (t, resultat) = analyse_type_expression e in
  match t, resultat with
  | Int, AstType.Binaire (MultInt, _, _) -> ()
  | _ -> failwith "Type binaire Mult incorrect"

let%test_unit "analyse_type_expression - Binaire EquInt" =
  let e = AstTds.Binaire (Equ, AstTds.Entier 3, AstTds.Entier 3) in
  let (t, resultat) = analyse_type_expression e in
  match t, resultat with
  | Bool, AstType.Binaire (EquInt, _, _) -> ()
  | _ -> failwith "Type binaire Equ incorrect"

let%test_unit "analyse_type_expression - Binaire Inf" =
  let e = AstTds.Binaire (Inf, AstTds.Entier 2, AstTds.Entier 5) in
  let (t, resultat) = analyse_type_expression e in
  match t, resultat with
  | Bool, AstType.Binaire (Inf, _, _) -> ()
  | _ -> failwith "Type binaire Inf incorrect"

let%test_unit "analyse_type_expression - Binaire types incompatibles" =
  let e = AstTds.Binaire (Plus, AstTds.Booleen true, AstTds.Entier 5) in
  try
    let _ = analyse_type_expression e in
    failwith "Devrait lever TypeBinaireInattendu"
  with
  | TypeBinaireInattendu (Plus, Bool, Int) -> ()
  | _ -> failwith "Mauvaise exception"

let%test_unit "analyse_type_expression - Binaire Fraction" =
  let e = AstTds.Binaire (Fraction, AstTds.Entier 3, AstTds.Entier 4) in
  let (t, resultat) = analyse_type_expression e in
  match t, resultat with
  | Rat, AstType.Binaire (Fraction, _, _) -> ()
  | _ -> failwith "Type binaire Fraction incorrect"

let%test_unit "analyse_type_expression - Unaire Numerateur sur fraction" =
  let e_frac = AstTds.Binaire (Fraction, AstTds.Entier 3, AstTds.Entier 4) in
  let e = AstTds.Unaire (Numerateur, e_frac) in
  let (t, resultat) = analyse_type_expression e in
  match t, resultat with
  | Int, AstType.Unaire (Numerateur, _) -> ()
  | _ -> failwith "Type unaire Numerateur incorrect"

(* Tests analyse_type_instruction *)

let%test_unit "analyse_type_instruction - Declaration Int" =
  let info = creer_info_var "x" Undefined in
  let i = AstTds.Declaration (Int, info, AstTds.Entier 10) in
  let resultat = analyse_type_instruction None i in
  match resultat with
  | AstType.Declaration (_, AstType.Entier 10) -> ()
  | _ -> failwith "Type declaration Int incorrect"

let%test_unit "analyse_type_instruction - Declaration Bool" =
  let info = creer_info_var "b" Undefined in
  let i = AstTds.Declaration (Bool, info, AstTds.Booleen true) in
  let resultat = analyse_type_instruction None i in
  match resultat with
  | AstType.Declaration (_, AstType.Booleen true) -> ()
  | _ -> failwith "Type declaration Bool incorrect"

let%test_unit "analyse_type_instruction - Declaration type incompatible" =
  let info = creer_info_var "x" Undefined in
  let i = AstTds.Declaration (Int, info, AstTds.Booleen true) in
  try
    let _ = analyse_type_instruction None i in
    failwith "Devrait lever TypeInattendu"
  with
  | TypeInattendu (Bool, Int) -> ()
  | _ -> failwith "Mauvaise exception"

let%test_unit "analyse_type_instruction - Affectation Int" =
  let info = creer_info_var "x" Int in
  let i = AstTds.Affectation (info, AstTds.Entier 20) in
  let resultat = analyse_type_instruction None i in
  match resultat with
  | AstType.Affectation (_, AstType.Entier 20) -> ()
  | _ -> failwith "Type affectation incorrect"

let%test_unit "analyse_type_instruction - Affectation type incompatible" =
  let info = creer_info_var "x" Int in
  let i = AstTds.Affectation (info, AstTds.Booleen false) in
  try
    let _ = analyse_type_instruction None i in
    failwith "Devrait lever TypeInattendu"
  with
  | TypeInattendu (Bool, Int) -> ()
  | _ -> failwith "Mauvaise exception"

let%test_unit "analyse_type_instruction - Affichage Int" =
  let i = AstTds.Affichage (AstTds.Entier 42) in
  let resultat = analyse_type_instruction None i in
  match resultat with
  | AstType.AffichageInt _ -> ()
  | _ -> failwith "Type affichage Int incorrect"

let%test_unit "analyse_type_instruction - Affichage Bool" =
  let i = AstTds.Affichage (AstTds.Booleen true) in
  let resultat = analyse_type_instruction None i in
  match resultat with
  | AstType.AffichageBool _ -> ()
  | _ -> failwith "Type affichage Bool incorrect"

let%test_unit "analyse_type_instruction - Affichage Rat" =
  let e = AstTds.Binaire (Fraction, AstTds.Entier 3, AstTds.Entier 4) in
  let i = AstTds.Affichage e in
  let resultat = analyse_type_instruction None i in
  match resultat with
  | AstType.AffichageRat _ -> ()
  | _ -> failwith "Type affichage Rat incorrect"

let%test_unit "analyse_type_instruction - Conditionnelle" =
  let i = AstTds.Conditionnelle (
    AstTds.Booleen true,
    [AstTds.Affichage (AstTds.Entier 1)],
    [AstTds.Affichage (AstTds.Entier 2)]
  ) in
  let resultat = analyse_type_instruction None i in
  match resultat with
  | AstType.Conditionnelle (_, _, _) -> ()
  | _ -> failwith "Type conditionnelle incorrect"

let%test_unit "analyse_type_instruction - Conditionnelle condition non bool" =
  let i = AstTds.Conditionnelle (
    AstTds.Entier 42,
    [AstTds.Affichage (AstTds.Entier 1)],
    [AstTds.Affichage (AstTds.Entier 2)]
  ) in
  try
    let _ = analyse_type_instruction None i in
    failwith "Devrait lever TypeInattendu"
  with
  | TypeInattendu (Int, Bool) -> ()
  | _ -> failwith "Mauvaise exception"

let%test_unit "analyse_type_instruction - TantQue" =
  let i = AstTds.TantQue (
    AstTds.Booleen false,
    [AstTds.Affichage (AstTds.Entier 1)]
  ) in
  let resultat = analyse_type_instruction None i in
  match resultat with
  | AstType.TantQue (_, _) -> ()
  | _ -> failwith "Type tantque incorrect"

let%test_unit "analyse_type_instruction - TantQue condition non bool" =
  let i = AstTds.TantQue (
    AstTds.Entier 5,
    [AstTds.Affichage (AstTds.Entier 1)]
  ) in
  try
    let _ = analyse_type_instruction None i in
    failwith "Devrait lever TypeInattendu"
  with
  | TypeInattendu (Int, Bool) -> ()
  | _ -> failwith "Mauvaise exception"

let%test_unit "analyse_type_instruction - Empty" =
  let i = AstTds.Empty in
  let resultat = analyse_type_instruction None i in
  match resultat with
  | AstType.Empty -> ()
  | _ -> failwith "Type empty incorrect"

let%test_unit "analyse_type_instruction - AffectationDeref" =
  let info = creer_info_var "p" (Pointeur Int) in
  let i = AstTds.AffectationDeref (AstTds.Ident info, AstTds.Entier 10) in
  let resultat = analyse_type_instruction None i in
  match resultat with
  | AstType.AffectationDeref (_, _) -> ()
  | _ -> failwith "Type affectation deref incorrect"

let%test_unit "analyse_type_instruction - AffectationDeref non-pointeur" =
  let info = creer_info_var "x" Int in
  let i = AstTds.AffectationDeref (AstTds.Ident info, AstTds.Entier 10) in
  try
    let _ = analyse_type_instruction None i in
    failwith "Devrait lever TypeInattendu"
  with
  | TypeInattendu (Int, Pointeur Undefined) -> ()
  | _ -> failwith "Mauvaise exception"

let%test_unit "analyse_type_instruction - AffectationDeref type incompatible" =
  let info = creer_info_var "p" (Pointeur Int) in
  let i = AstTds.AffectationDeref (AstTds.Ident info, AstTds.Booleen false) in
  try
    let _ = analyse_type_instruction None i in
    failwith "Devrait lever TypeInattendu"
  with
  | TypeInattendu (Bool, Int) -> ()
  | _ -> failwith "Mauvaise exception"
