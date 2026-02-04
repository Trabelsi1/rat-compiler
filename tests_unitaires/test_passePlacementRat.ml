open Rat
open Tds
open Ast
open Type
open PassePlacementRat

(*****************************)
(* Tests PassePlacementRat   *)
(*****************************)

let creer_info_var nom t =
  let info = InfoVar (nom, t, 0, "LB", false) in
  info_to_info_ast info

let creer_base () =
  0  

(* Tests analyse_placement_expression *)

let%test_unit "analyse_placement_expression - Entier" =
  let e = AstType.Entier 42 in
  let resultat = analyse_placement_expression e in
  match resultat with
  | AstType.Entier 42 -> ()
  | _ -> failwith "Expression entière incorrecte"

let%test_unit "analyse_placement_expression - Booleen" =
  let e = AstType.Booleen true in
  let resultat = analyse_placement_expression e in
  match resultat with
  | AstType.Booleen true -> ()
  | _ -> failwith "Expression booléenne incorrecte"

let%test_unit "analyse_placement_expression - Null" =
  let e = AstType.Null in
  let resultat = analyse_placement_expression e in
  match resultat with
  | AstType.Null -> ()
  | _ -> failwith "Expression null incorrecte"

let%test_unit "analyse_placement_expression - New Int" =
  let e = AstType.New Int in
  let resultat = analyse_placement_expression e in
  match resultat with
  | AstType.New Int -> ()
  | _ -> failwith "Expression new incorrecte"

let%test_unit "analyse_placement_expression - Ident" =
  let info = creer_info_var "x" Int in
  let e = AstType.Ident info in
  let resultat = analyse_placement_expression e in
  match resultat with
  | AstType.Ident _ -> ()
  | _ -> failwith "Identificateur incorrect"

let%test_unit "analyse_placement_expression - Adresse" =
  let info = creer_info_var "x" Int in
  let e = AstType.Adresse info in
  let resultat = analyse_placement_expression e in
  match resultat with
  | AstType.Adresse _ -> ()
  | _ -> failwith "Adresse incorrecte"

let%test_unit "analyse_placement_expression - Deref" =
  let info = creer_info_var "p" (Pointeur Int) in
  let e = AstType.Deref (AstType.Ident info) in
  let resultat = analyse_placement_expression e in
  match resultat with
  | AstType.Deref _ -> ()
  | _ -> failwith "Deref incorrecte"

let%test_unit "analyse_placement_expression - Ref" =
  let info = creer_info_var "x" Int in
  let e = AstType.Ref info in
  let resultat = analyse_placement_expression e in
  match resultat with
  | AstType.Ref _ -> ()
  | _ -> failwith "Ref incorrecte"

let%test_unit "analyse_placement_expression - EnumValue" =
  let info = creer_info_var "Rouge" (Enum "Couleur") in
  let e = AstType.EnumValue info in
  let resultat = analyse_placement_expression e in
  match resultat with
  | AstType.EnumValue _ -> ()
  | _ -> failwith "EnumValue incorrecte"

let%test_unit "analyse_placement_expression - Binaire Plus" =
  let e = AstType.Binaire (PlusInt, AstType.Entier 3, AstType.Entier 5) in
  let resultat = analyse_placement_expression e in
  match resultat with
  | AstType.Binaire (PlusInt, _, _) -> ()
  | _ -> failwith "Binaire incorrect"

let%test_unit "analyse_placement_expression - Binaire Mult" =
  let e = AstType.Binaire (MultInt, AstType.Entier 2, AstType.Entier 4) in
  let resultat = analyse_placement_expression e in
  match resultat with
  | AstType.Binaire (MultInt, _, _) -> ()
  | _ -> failwith "Binaire incorrect"

let%test_unit "analyse_placement_expression - Binaire Fraction" =
  let e = AstType.Binaire (Fraction, AstType.Entier 3, AstType.Entier 4) in
  let resultat = analyse_placement_expression e in
  match resultat with
  | AstType.Binaire (Fraction, _, _) -> ()
  | _ -> failwith "Binaire fraction incorrect"

let%test_unit "analyse_placement_expression - Unaire Numerateur" =
  let e_frac = AstType.Binaire (Fraction, AstType.Entier 3, AstType.Entier 4) in
  let e = AstType.Unaire (Numerateur, e_frac) in
  let resultat = analyse_placement_expression e in
  match resultat with
  | AstType.Unaire (Numerateur, _) -> ()
  | _ -> failwith "Unaire incorrect"

let%test_unit "analyse_placement_expression - AppelFonction" =
  let info = creer_info_var "f" Int in
  let e = AstType.AppelFonction (info, [AstType.Entier 5]) in
  let resultat = analyse_placement_expression e in
  match resultat with
  | AstType.AppelFonction (_, _) -> ()
  | _ -> failwith "AppelFonction incorrect"

(* Tests analyse_placement_instruction *)

let%test_unit "analyse_placement_instruction - Declaration Int" =
  let base = creer_base () in
  let info = creer_info_var "x" Int in
  let i = AstType.Declaration (info, AstType.Entier 10) in
  let (resultat, _) = analyse_placement_instruction base None i in
  match resultat with
  | AstPlacement.Declaration (_, _) -> ()
  | _ -> failwith "Declaration incorrecte"

let%test_unit "analyse_placement_instruction - Declaration Bool" =
  let base = creer_base () in
  let info = creer_info_var "b" Bool in
  let i = AstType.Declaration (info, AstType.Booleen true) in
  let (resultat, _) = analyse_placement_instruction base None i in
  match resultat with
  | AstPlacement.Declaration (_, _) -> ()
  | _ -> failwith "Declaration bool incorrecte"

let%test_unit "analyse_placement_instruction - Affectation" =
  let base = creer_base () in
  let info = creer_info_var "x" Int in
  let i = AstType.Affectation (info, AstType.Entier 20) in
  let (resultat, _) = analyse_placement_instruction base None i in
  match resultat with
  | AstPlacement.Affectation (_, _) -> ()
  | _ -> failwith "Affectation incorrecte"

let%test_unit "analyse_placement_instruction - AffectationDeref" =
  let base = creer_base () in
  let info = creer_info_var "p" (Pointeur Int) in
  let i = AstType.AffectationDeref (AstType.Ident info, AstType.Entier 10) in
  let (resultat, _) = analyse_placement_instruction base None i in
  match resultat with
  | AstPlacement.AffectationDeref (_, _) -> ()
  | _ -> failwith "AffectationDeref incorrecte"

let%test_unit "analyse_placement_instruction - AffichageInt" =
  let base = creer_base () in
  let i = AstType.AffichageInt (AstType.Entier 42) in
  let (resultat, _) = analyse_placement_instruction base None i in
  match resultat with
  | AstPlacement.AffichageInt _ -> ()
  | _ -> failwith "AffichageInt incorrect"

let%test_unit "analyse_placement_instruction - AffichageBool" =
  let base = creer_base () in
  let i = AstType.AffichageBool (AstType.Booleen true) in
  let (resultat, _) = analyse_placement_instruction base None i in
  match resultat with
  | AstPlacement.AffichageBool _ -> ()
  | _ -> failwith "AffichageBool incorrect"

let%test_unit "analyse_placement_instruction - AffichageRat" =
  let base = creer_base () in
  let e = AstType.Binaire (Fraction, AstType.Entier 3, AstType.Entier 4) in
  let i = AstType.AffichageRat e in
  let (resultat, _) = analyse_placement_instruction base None i in
  match resultat with
  | AstPlacement.AffichageRat _ -> ()
  | _ -> failwith "AffichageRat incorrect"

let%test_unit "analyse_placement_instruction - AffichagePointeur" =
  let base = creer_base () in
  let i = AstType.AffichagePointeur (AstType.Null) in
  let (resultat, _) = analyse_placement_instruction base None i in
  match resultat with
  | AstPlacement.AffichagePointeur _ -> ()
  | _ -> failwith "AffichagePointeur incorrect"

let%test_unit "analyse_placement_instruction - AffichageEnum" =
  let base = creer_base () in
  let info = creer_info_var "Rouge" (Enum "Couleur") in
  let i = AstType.AffichageEnum (AstType.EnumValue info) in
  let (resultat, _) = analyse_placement_instruction base None i in
  match resultat with
  | AstPlacement.AffichageEnum _ -> ()
  | _ -> failwith "AffichageEnum incorrect"

let%test_unit "analyse_placement_instruction - Conditionnelle" =
  let base = creer_base () in
  let i = AstType.Conditionnelle (
    AstType.Booleen true,
    [AstType.AffichageInt (AstType.Entier 1)],
    [AstType.AffichageInt (AstType.Entier 2)]
  ) in
  let (resultat, _) = analyse_placement_instruction base None i in
  match resultat with
  | AstPlacement.Conditionnelle (_, _, _) -> ()
  | _ -> failwith "Conditionnelle incorrecte"

let%test_unit "analyse_placement_instruction - TantQue" =
  let base = creer_base () in
  let i = AstType.TantQue (
    AstType.Booleen false,
    [AstType.AffichageInt (AstType.Entier 1)]
  ) in
  let (resultat, _) = analyse_placement_instruction base None i in
  match resultat with
  | AstPlacement.TantQue (_, _) -> ()
  | _ -> failwith "TantQue incorrect"

let%test_unit "analyse_placement_instruction - Empty" =
  let base = creer_base () in
  let i = AstType.Empty in
  let (resultat, _) = analyse_placement_instruction base None i in
  match resultat with
  | AstPlacement.Empty -> ()
  | _ -> failwith "Empty incorrect"

let%test_unit "analyse_placement_instruction - AppelProc" =
  let base = creer_base () in
  let info = creer_info_var "f" Void in
  let i = AstType.AppelProc (info, [AstType.Entier 5]) in
  let (resultat, _) = analyse_placement_instruction base None i in
  match resultat with
  | AstPlacement.AppelProc (_, _) -> ()
  | _ -> failwith "AppelProc incorrect"
