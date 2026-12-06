(* ::Package:: *)

(* ::Text:: *)
(*Written December 3rd, 2025.*)

(*Import*)

inputPath = 
  FileNameJoin[{NotebookDirectory[], 
    "Day" <> ToString[day] <> "Input.txt"}];

(*Setup*)

input = IntegerDigits[Import[inputPath, "List"]];

bestNJoltage[bank_List, n_Integer] :=
 Fold[
   Function[
    {runningBest, battery},
    Join[{0}, 
     Max /@ Transpose[{runningBest[[2 ;;]], 
        runningBest[[;; -2]]*10 + battery}]]],
   Table[0, {i, n + 1}],
   bank
   ][[-1]]

(*Part 1*)

Sum[bestNJoltage[bank, 2], {bank, input}]

(*Part 2*)

Sum[bestNJoltage[bank, 12], {bank, input}]