open Rat
open Compilateur
open Exceptions

exception ErreurNonDetectee



let pathFichiersRat = "../../../../../tests/enumeration/sans_fonction/fichiersRat/"

(**********)
(*  TESTS *)
(**********)

(* Tests de déclaration d'enums *)
let%test_unit "testDeclarationEnum1"= 
  let _ = compiler (pathFichiersRat^"testDeclarationEnum1.rat") in ()

let%test_unit "testDeclarationEnum2"= 
  let _ = compiler (pathFichiersRat^"testDeclarationEnum2.rat") in ()

(* Tests avec plusieurs enums *)
let%test_unit "testMultiEnum1"= 
  let _ = compiler (pathFichiersRat^"testMultiEnum1.rat") in ()

(* Tests d'égalité entre enums *)
let%test_unit "testEgaliteEnum1"= 
  let _ = compiler (pathFichiersRat^"testEgaliteEnum1.rat") in ()

let%test_unit "testEgaliteEnum2"= 
  let _ = compiler (pathFichiersRat^"testEgaliteEnum2.rat") in ()

(* Tests d'affichage d'enum *)
let%test_unit "testAffichageEnum1"= 
  let _ = compiler (pathFichiersRat^"testAffichageEnum1.rat") in ()

(* Tests d'erreur de type *)
let%test_unit "testErreurType1"= 
  try 
    let _ = compiler (pathFichiersRat^"testErreurType1.rat")
    in raise ErreurNonDetectee
  with
  | TypeInattendu(Enum "Jour",Int) -> ()

let%test_unit "testErreurType2"= 
  try 
    let _ = compiler (pathFichiersRat^"testErreurType2.rat")
    in raise ErreurNonDetectee
  with
  | TypeInattendu(Enum "Taille",Enum "Couleur") -> ()

(* Tests d'erreur de double déclaration *)
let%test_unit "testErreurDoubleDeclaration1"= 
  try 
    let _ = compiler (pathFichiersRat^"testErreurDoubleDeclaration1.rat")
    in raise ErreurNonDetectee
  with
  | DoubleDeclaration "Jour" -> ()

let%test_unit "testErreurDoubleDeclaration2"= 
  try 
    let _ = compiler (pathFichiersRat^"testErreurDoubleDeclaration2.rat")
    in raise ErreurNonDetectee
  with
  | DoubleDeclaration "Rouge" -> ()

(* Tests d'erreur d'égalité entre enums de types différents *)
let%test_unit "testErreurEgalite1"= 
  try 
    let _ = compiler (pathFichiersRat^"testErreurEgalite1.rat")
    in raise ErreurNonDetectee
  with
  | TypeBinaireInattendu _ -> ()
