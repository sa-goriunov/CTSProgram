(* ::Package:: *)

(* Copyright 2026 sa-goriunov sa.goriunov@yandex.ru *)
(* Licensed under Apache 2.0 *)


BeginPackage["CTS`PlasmaDispersionFunction`"];


PlasmaDispersionFunctionZ::usage = "PlasmaDispersionFunctionZ[x] calculates the plasma dispersion function with real argument x.";


Begin["`Private`"];


(*Src: NRL Plasma Formulary revised, J.D. Huba, 2004*)


Z = U/. NDSolve[{ U'[z] == -2(1 + z U[z]), U[0] == I Sqrt[Pi] }, U, {z, -50, 50}][[1]];


Attributes[PlasmaDispersionFunctionZ] = {Listable};
PlasmaDispersionFunctionZ[x_] := If[ Abs[x] <= 50, 
                                     Z[x],
                                 (*else*) 
                                     I Sqrt[Pi] Exp[- x^2] - 1 / x - 1 / (2 x^3)];


End[];


EndPackage[];
