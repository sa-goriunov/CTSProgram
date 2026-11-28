(* ::Package:: *)

(* Copyright 2026 sa-goriunov sa.goriunov@yandex.ru *)
(* Licensed under Apache 2.0 *)


BeginPackage["CTS`Ions`NBI`"];


NBI::usage = "NBI is an association, that calculates suspectibility and spectral density of the fast ion beams.";


Begin["`Private`"];


Needs[        "CTS`Constants`"];
Needs["CTS`ConversionFactors`"];


NBI[PlasmaParams_Association, NBIData_Association, K_, W_List, delta_] := Module[{ Z1, Z2, Vc, Vb, nf, H, S0 },


(*The effective charge numbers*)
Z1 = Sum[PlasmaParams["Ions"][[i]]["ni/ne"] PlasmaParams["Ions"][[i]]["Z"]^2 NBIData["NeutralType"]["A"] AtomicMassUnit / PlasmaParams["Ions"][[i]]["m"], { i, Length[PlasmaParams["Ions"]] } ];
Z2 = Sum[PlasmaParams["Ions"][[i]]["ni/ne"] PlasmaParams["Ions"][[i]]["Z"]^2, { i, Length[PlasmaParams["Ions"]] } ] / Z1;


(*The crossover speed*)
Vc = CubeRoot[ 3 Sqrt[2 Pi] ElectronMass Z1 / (2 NBIData["NeutralType"]["A"] AtomicMassUnit) ] PlasmaParams["Vte"];
(*The birth speed*)
Vb = SpeedOfLightC * N[ Sqrt[BoltzmannK * NBIData["Eb"] / (NBIData["NeutralType"]["A"] AtomicMassUnit SpeedOfLightC^2)] ];
Print[Vc, Vb];

(*TODO: Calculate the concentration*)
(*The concentration of the fast particles*)
nf = NBIData["n"];


(*f[Vp_, Vs_] :=Module[{ V, tmp },
V = Sqrt[Vp^2 + Vs^2];
tmp = (V / Vc)^3;
 3 n / (2 Pi Log[ 1 + 1/VRatio ]) Sum[ (l + 1/2) Power[ 1 + VRatio, Z2 l (l+1)/6] K[[l+1]] LegendreP[ l, Vp/V ] Power[ tmp/ (1 + tmp), Z2 l (l+1)/6], {l,0, Length[K] - 1} ] UnitStep[Vb - V] /( V^3 + Vc^3)
];*)


(*TODO: write the function*)
H = 0;
S0 = 0;

(*Return*)
<|
   "SpectralDensityS0" -> S0,
     "SusceptibilityH" -> H
|>
];


End[];


EndPackage[];
