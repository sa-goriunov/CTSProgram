(* ::Package:: *)

(* Copyright 2026 sa-goriunov sa.goriunov@yandex.ru *)
(* Licensed under Apache 2.0 *)


BeginPackage["CTS`Ions`NBI`"];


NBI::usage = "NBI is an association, that calculates suspectibility and spectral density of the unmagnetized fast ion beams.";


Begin["`Private`"];


Needs[        "CTS`Constants`"];
Needs["CTS`ConversionFactors`"];


(*Src: J.D. Gaffey, J. Plasma Phys. 16, 149 (1976)*)
NBIDistributionFunction[V_, Pitch_, nf_, Vc_, Vb_, Z2_, LegendrePCoeffs_] := Module[{ X, Y },

X = ( Abs[V] / Vc )^3;
Y = ( Vb / Vc )^3;

(*Return*)
( 3 / (2 Pi Log[1 + Y])) ( nf / Vc^3) ( UnitStep[Vb - Abs[V]] / ( 1 + X ) ) * 
Sum[ 
    (l + 0.5) LegendrePCoeffs[[l + 1]] LegendreP[l, Pitch] Power[ (1 + 1/Y) X / (1 + X), Z2 l (l + 1) / 6]
, {l, 0, Length[LegendrePCoeffs] - 1}]
];


NBI[PlasmaParams_Association, NBIData_Association, K_, W_List, delta_] := Module[{ Z1, Z2, Vc, Vb, nf, H, S0 },


(*The effective charge numbers*)
Z1 = Sum[PlasmaParams["Ions"][[i]]["ni/ne"] PlasmaParams["Ions"][[i]]["Z"]^2 NBIData["NeutralType"]["A"] AtomicMassUnit / PlasmaParams["Ions"][[i]]["m"], { i, Length[PlasmaParams["Ions"]] } ];
Z2 = Sum[PlasmaParams["Ions"][[i]]["ni/ne"] PlasmaParams["Ions"][[i]]["Z"]^2, { i, Length[PlasmaParams["Ions"]] } ] / Z1;


(*The crossover speed*)
Vc = CubeRoot[ 3 Sqrt[2 Pi] ElectronMass Z1 / (2 NBIData["NeutralType"]["A"] AtomicMassUnit) ] PlasmaParams["Vte"];
(*The birth speed*)
Vb = SpeedOfLightC * N[ Sqrt[BoltzmannK * NBIData["Eb"] / (NBIData["NeutralType"]["A"] AtomicMassUnit SpeedOfLightC^2)] ];


(*The concentration of the fast particles*)
nf = NBIData["n"] * mtocm^(-3);


H = 0;
S0 = ( 2 Pi NBIData["NeutralType"]["Z"]^2 / K["k"] ) ( nf / PlasmaParams["ne"]) NBIDistributionFunction[ W / K["k"], K["kp"]/K["k"], nf, Vc, Vb, Z2, NBIData["LegendrePCoeffs"]];


(*Return*)
<|
   "SpectralDensityS0" -> S0,
     "SusceptibilityH" -> H
|>
];


End[];


EndPackage[];
