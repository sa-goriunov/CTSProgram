(* ::Package:: *)

(* Copyright 2026 sa-goriunov sa.goriunov@yandex.ru *)
(* Licensed under Apache 2.0 *)


BeginPackage["CTS`PlasmaDispersionFunction`"];


PlasmaDispersionFunctionZ::usage = "PlasmaDispersionFunctionZ[x_List] calculates the plasma dispersion function with real arguments x.";


Begin["`Private`"];


Needs["CCompilerDriver`"];


(*Src: NRL Plasma Formulary revised, J.D. Huba, 2004*)


FaddeevaPackage = CreateLibrary[ { FileNameJoin[{ParentDirectory[DirectoryName[$InputFileName]], "vendor", "Faddeeva package", "Faddeeva.cc"}] }, "TheFaddeevaPackage", 
"Language" -> "C++", "IncludeDirectories" -> { FileNameJoin[{ParentDirectory[DirectoryName[$InputFileName]], "vendor", "Faddeeva package"}] } ];


(*ImOfFaddeevaFunction = ForeignFunctionLoad[FaddeevaPackage, "w_im", {"CDouble"} -> "CDouble"];*)
ImOfFaddeevaW = LibraryFunctionDeclaration["w_im", FaddeevaPackage, {"CDouble"} -> "CDouble"];


PlasmaDispersionFunctionZ = FunctionCompile[ ImOfFaddeevaW, Function[ Typed[x, "CDouble"], (Sqrt[Pi] (I Exp[- x^2] - LibraryFunction["w_im"][x])) ] ];


(*Z = U/. NDSolve[{ U'[z] == -2(1 + z U[z]), U[0] == I Sqrt[Pi] }, U, {z, -50, 50}][[1]];*)


(*Attributes[PlasmaDispersionFunctionZ] = {Listable};
PlasmaDispersionFunctionZ[x_] := If[ Abs[x] <= 50, 
                                     Z[x],
                                 (*else*) 
                                     I Sqrt[Pi] Exp[- x^2] - 1 / x - 1 / (2 x^3)];*)


End[];


EndPackage[];
