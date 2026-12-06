(* ::Package:: *)

(* ::Text:: *)
(*Written December 4th, 2025.*)

(*Import*)

inputPath = 
  FileNameJoin[{NotebookDirectory[], 
    "Day" <> ToString[day] <> "Input.txt"}];

(*Setup*)

input = Characters[Import[inputPath, "List"]];

steps =
  FixedPointList[
   Function[grid,
    Map[
     If[#[[2, 2]] == "@" && Count[#, "@", 2] > 4, "@", "."] &,
     Partition[grid, {3, 3}, {1, 1}, {2, -2}, "."],
     {2}]],
   input];

(*Part 1*)

Count[steps[[1]], "@", 2] - Count[steps[[2]], "@", 2]

(*Part 2*)

Count[steps[[1]], "@", 2] - Count[steps[[-1]], "@", 2]