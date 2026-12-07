(* ::Package:: *)

(* ::Text:: *)
(*Written December 7th, 2025.*)

(*Import*)

inputPath = 
  FileNameJoin[{NotebookDirectory[], 
    "Day" <> ToString[day] <> "Input.txt"}];

(*Setup*)

input = Characters /@ Import[inputPath, "List"];
tallyGather[tallies_List] := {#[[1, 1]], Total[#[[;; , 2]]]} & /@ GatherBy[Flatten[tallies, 1], First];

wave = {#, 1} & /@ Position[input, "S"];
advanceWave[{{y_, x_}, count_}] :=
  If[
   input[[y + 1, x]] == "^",
   {{{y + 1, x - 1}, count}, {{y + 1, x + 1}, count}},
   {{{y + 1, x}, count}}];
splitCount = 0;
Do[
  tmpWave = advanceWave /@ wave;
  splitCount += Total[(Length /@ tmpWave) - 1];
  wave = tallyGather[tmpWave],
  {i, Length[input] - 1}];

(*Part 1*)

splitCount

(*Part 2*)

Total[wave[[;; , 2]]]