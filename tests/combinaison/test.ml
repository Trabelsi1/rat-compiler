open Rat
open Compilateur

(* Changer le chemin d'accès du jar. *)
let runtamcmde = "java -jar ../../../../tests/runtam.jar"

(* Execute the TAM code obtained from the rat file and return the ouptut of this code *)
let runtamcode cmde ratfile =
  let tamcode = compiler ratfile in
  let (tamfile, chan) = Filename.open_temp_file "test" ".tam" in
  output_string chan tamcode;
  close_out chan;
  let ic = Unix.open_process_in (cmde ^ " " ^ tamfile) in
  let printed = input_line ic in
  close_in ic;
  Sys.remove tamfile;
  String.trim printed

(* Compile and run ratfile, then print its output *)
let runtam ratfile =
  print_string (runtamcode runtamcmde ratfile)

(****************************************)
(** Chemin d'accès aux fichiers de test *)
(****************************************)

let pathFichiersRat = "../../../../tests/combinaison/fichiersRat/"

(**********)
(*  TESTS *)
(**********)

let%expect_test "testCombinaison1" =
  runtam (pathFichiersRat^"testCombinaison1.rat");
  [%expect{| 105155155755 |}]

let%expect_test "testEnumRef1" =
  runtam (pathFichiersRat^"testEnumRef1.rat");
  [%expect{| 02 |}]

let%expect_test "testEnumRef2" =
  runtam (pathFichiersRat^"testEnumRef2.rat");
  [%expect{| 0120 |}]

let%expect_test "testEnumPointeur1" =
  runtam (pathFichiersRat^"testEnumPointeur1.rat");
  [%expect{| 012 |}]

let%expect_test "testRefPointeur1" =
  runtam (pathFichiersRat^"testRefPointeur1.rat");
  [%expect{| 1020100200 |}]

let%expect_test "testRefPointeur2" =
  runtam (pathFichiersRat^"testRefPointeur2.rat");
  [%expect{| 10202010 |}]

let%expect_test "testToutCombinaison" =
  runtam (pathFichiersRat^"testToutCombinaison.rat");
  [%expect{| 5612112 |}]

let%expect_test "testSujet" =
  runtam (pathFichiersRat^"testSujet.rat");
  [%expect{| 105101551051510751510 |}]
