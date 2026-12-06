(* ::Package:: *)

(* ::Text:: *)
(*Written December 1st, 2025.*)

(*Import*)

inputPath = 
  FileNameJoin[{NotebookDirectory[], 
    "Day" <> ToString[day] <> "Input.txt"}];
input = toExpression[Import[inputPath, "List"]];

(*Setup*)

turns = Join[{50}, ToExpression[StringReplace[input, {"L" -> "-", "R" -> "+"}]]];

(*Part 1*)

Count[Mod[Accumulate[turns], 100], 0]

(*Part 2*)

Count[Mod[Accumulate[Flatten[Table[Sign[#], {i, Sign[#], #, Sign[#]}] & /@ turns]], 100], 0]