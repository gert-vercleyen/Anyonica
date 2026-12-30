(* Mathematica Source File *)
(* Created by the Wolfram Language Plugin for IntelliJ, see http://wlplugin.halirutan.de/ *)
(* :Author: gertvercleyen *)
(* :Date: 2023-09-14 *)

Package["Anyonica`"]


FusionCategory /: ApplyGaugeTransform[ cat_FusionCategory, gaugeVals_, s_ ] :=
  With[{ 
    opts = Normal @ First @ ( List @@ cat ), 
    p = PivotalStructure @ cat, 
    d = CC[cat],
    r = FusionRing @ cat
    },
    AddOptions[opts][FusionCategory][
      "FSymbols" -> ApplyGaugeTransform[ FSymbols @ cat, gaugeVals, s ],
      "RSymbols" -> If[ BraidedQ[cat], ApplyGaugeTransform[ RSymbols @ cat, gaugeVals, s ], Missing["NonBraidedCategory"] ],
      "PivotalStructure" -> 
        If[ 
          MissingQ[p], 
          p,
          Table[ 
            \[ScriptP][a] -> 
              (GaugeTransform[r,s][\[ScriptP][a]] /. p /. gaugeVals), 
            {a,Rank[cat]}
          ]
        ],
      "SkipCheck" -> True
    ]
  ];

(* We need to call this before unprotecting TensorProduct since otherwise we get an error.
I don't know why this happens though *)

Options[TensorProduct];

Unprotect[TensorProduct];

Options[TensorProduct] =
  Join[
    Options[FusionCategory],
    Options[FusionRing],
    { "SimplifyBy" -> RootReduce }
  ];

Protect[TensorProduct];

FusionCategory /: TensorProduct[ cat1: FusionCategory[_], cat2: FusionCategory[_], opts:OptionsPattern[] ] :=
  Module[ { a, sF1, sF2, sR1, sR2, r1, r2, fSymbols, rSymbols, pivStruct, simplify, twists, modQ, sMat,
    zerotoa, atozero },
    simplify =
      OptionValue["SimplifyBy"];

    r1 = Rank[cat1];
    r2 = Rank[cat2];
    newrank = r1*r2;

    (* Describing F-symbols using sparse matrix and coming back will remove the non-trivial 0's 
       Therefore we substitute those for a dummy variable a, which we substitute back for 0 at
       the end
    *)
    a = Unique[x];
    zerotoa[ fs_ ] := MapAt[ ReplaceAll[ 0 -> a ], fs, {All,2} ];
    atozero[ fs_ ] := Normal @ fs /. a -> 0;

    sF1 = SparseArray[ zerotoa @ FSymbols @ cat1 /. F -> List, { r1, r1, r1, r1, r1, r1 } ];
    sF2 = SparseArray[ zerotoa @ FSymbols @ cat2 /. F -> List, { r2, r2, r2, r2, r2, r2 } ];
    fSymbols = 
      simplify @ 
      atozero @
      MapAt[ Apply[F], Most @ ArrayRules @ KroneckerProduct[ sF1, sF2 ], { All, 1 } ];

    If[
      BraidedQ[cat1] && BraidedQ[cat2]
      ,
      sR1      = SparseArray[ RSymbols[cat1] /. R -> List, { r1, r1, r1 } ];
      sR2      = SparseArray[ RSymbols[cat2] /. R -> List, { r2, r2, r2 } ];
      rSymbols = simplify @ MapAt[ Apply[R], Most @ ArrayRules @ KroneckerProduct[ sR1, sR2 ], { All, 1 } ];
      twists   = Thread[ 
                  Array[ \[ScriptT], newrank ] ->  
                  Flatten @ KroneckerProduct[ Values @ Twists @ cat1, Values @ Twists @ cat2 ] 
                ];
      modQ     = TrueQ[ ModularQ[cat1] && ModularQ[cat2] ];
      sMat     = KroneckerProduct[ SMatrix[cat1], SMatrix[cat2] ]
      ,
      rSymbols = Missing["NonBraidedCategory"];
      twists   = Missing["NonBraidedCategory"];
      modQ     = False;
      sMat     = Missing["NonBraidedCategory"]
    ];

    pivStruct =
      Thread[
        Array[ \[ScriptP], r1 * r2 ] ->
        Flatten @
        KroneckerProduct[ Values @ PivotalStructure[cat1], Values @ PivotalStructure[cat2] ]
      ];

    AddOptions[opts][FusionCategory][
      "FusionRing" -> TensorProduct[ FusionRing[cat1], FusionRing[cat2] ],
      "FSymbols"   -> fSymbols,
      "RSymbols"   -> rSymbols,
      "Unitary"    -> And[ UnitaryQ @ cat1, UnitaryQ @ cat2 ],
      "PivotalStructure" -> pivStruct,
      "Twists"     -> twists,
      "Modular"    -> modQ,
      "SMatrix"    -> sMat,
      "SkipCheck"  -> True
    ]
  ];

PackageExport["PermutedFusionCategory"]

PermutedFusionCategory::usage =
  "PermutedFusionCategory[cat,perm] returns a fusion category whose objects are permuted by"<>
  "the permutation vector perm";

Options[PermutedFusionCategory] := 
  { 
    "SkipCheck" -> True,
    "PreEqualCheck" -> RootReduce
  }

(*TODO: include dims ... *)
PermutedFusionCategory[ cat:FusionCategory[data_], perm_, OptionsPattern[] ] :=
  Module[ { pVec, permutedRing, sMat, twists },
    pVec =
      Permute[ Range @ Length @ perm, PermutationCycles @ perm ];

    If[ (* Permutation is trivial *) 
      pVec === Range @ Rank @ cat,
      Return @ cat
    ];

    permutedRing = 
      PermutedRing[ FusionRing @ cat, perm ];

    sMat =
      With[ { s = data["SMatrix"]},
        If[ 
          MatrixQ @ s, 
          s[[ perm, perm ]], 
          s
        ]
      ];
    
    twists = 
      With[ { tw = Twists @ cat },
        If[ 
          MissingQ @ tw,
          tw,
          PermuteSymbols[ tw, pVec ]
        ]
      ];   

    AddOptions[ Normal @ data ][FusionCategory][
      "FusionRing"        -> permutedRing,
      "FSymbols"          -> PermuteSymbols[ FSymbols @ cat, pVec ],
      "RSymbols"          -> If[ BraidedQ[cat], PermuteSymbols[ RSymbols @ cat, pVec ], RSymbols[cat] ],
      "PivotalStructure"  -> PermuteSymbols[ PivotalStructure @ cat, pVec ],
      "Twists"            -> twists,
      "SMatrix"           -> sMat,
      "FormalParameters"  -> FormalCode @ cat,
      "Unitary"           -> UnitaryQ @ cat,
      "Modular"           -> ModularQ @ cat,
      "SkipCheck"         -> OptionValue["SkipCheck"],
      "PreEqualCheck"     -> OptionValue["PreEqualCheck"]
    ]
  ];

ToUnitaryGaugeWithTransform[ cat_FusionCategory, g_, opts:OptionsPattern[] ] :=
  Module[ { transf },
    If[
      TrueQ @ UnitaryGaugeQ[ cat, "SimplifyBy" -> OptionValue["PreEqualCheck"] ],
      { cat, Thread[ g @@@ NZSC[cat] -> 1 ] },
      transf = Last @ ToUnitaryGaugeWithTransform[ FusionRing @ cat, FSymbols @ cat, g, opts ];
      If[
        MissingQ[transf],
        { cat, transf },
        { ApplyGaugeTransform[ cat, transf, g ], transf }
      ]
    ]
  ];

ToUnitaryGauge[ cat_FusionCategory, opts:OptionsPattern[] ] :=
  Module[ {g},
    First @ ToUnitaryGaugeWithTransform[ cat, g, opts ]
  ];

PackageExport["AddMissingData"]

AddMissingData::usage =
  "AddMissingData[cat] returns the fusion category cat with values for \"Unitary\", \"Twists\", \"SMatrix\" and " <>
  "\"Modular\" wherever these are missing. R-symbols and pivotal structures are never computed.\n" <>
  "With the option \"ToUnitaryGauge\" -> True the symbols are also put in a unitary gauge, if there is one.";

Options[AddMissingData] :=
  {
    "ToUnitaryGauge" -> False,
    "SimplifyBy"     -> RootReduce,
    "PreEqualCheck"  -> RootReduce
  };

AddMissingData[ cat:FusionCategory[ data_Association ], opts:OptionsPattern[] ] :=
  Module[
    { new, ring, g, simplify, check, toUG, r, p, braidedQ, pivotalQ, sphericalQ, ribbonQ, positiveQ,
      noUnitary, noRibbon, hasUG, symb, newSymb, transf, newCat, sMat
    },
    simplify = OptionValue["SimplifyBy"];
    check    = OptionValue["PreEqualCheck"];
    toUG     = TrueQ @ OptionValue["ToUnitaryGauge"];

    new  = data;
    ring = FusionRing @ cat;
    r    = RSymbols @ cat;
    p    = PivotalStructure @ cat;

    braidedQ   = !MissingQ[r];
    pivotalQ   = !MissingQ[p];
    sphericalQ = pivotalQ && TrueQ @ SphericalQ[cat];
    ribbonQ    = braidedQ && sphericalQ;
    positiveQ  = sphericalQ && AllTrue[ Values @ QuantumDimensions @ cat, InfN[#,3] > 0 & ];
    noUnitary  = MissingQ[ data["Unitary"] ];

    (* Why there are no twists and no S-matrix *)
    noRibbon =
      Which[
        !braidedQ, Missing["NonBraidedFusionCategory"],
        !pivotalQ, Missing["NonPivotalFusionCategory"],
        True,      Missing["NonSphericalFusionCategory"]
      ];

    (* True if the F-symbols have a unitary gauge. Only computed if it is needed *)
    hasUG =
      Which[
        !toUG && !( noUnitary && positiveQ ),
          Missing["NotNeeded"],
        TrueQ @ UnitaryGaugeQ[ cat, "SimplifyBy" -> check ],
          True,
        True,
          symb =
            If[
              toUG,
              Join[ FSymbols @ cat, If[ braidedQ, r, {} ], If[ pivotalQ, p, {} ] ],
              FSymbols @ cat
            ];
          { newSymb, transf } =
            ToUnitaryGaugeWithTransform[ ring, symb, g, "SimplifyBy" -> simplify, "PreEqualCheck" -> check ];
          If[
            toUG && !MissingQ[transf],
            new["FSymbols"] = FilterFRules @ newSymb;
            If[ braidedQ, new["RSymbols"] = FilterRRules @ newSymb ];
            If[ pivotalQ, new["PivotalStructure"] = FilterPRules @ newSymb ]
          ];
          !MissingQ[transf]
      ];

    If[ noUnitary, new["Unitary"] = positiveQ && TrueQ[hasUG] ];

    newCat = FusionCategory[new];

    If[
      MissingQ[ data["Twists"] ],
      new["Twists"] = If[ ribbonQ, MapAt[ simplify, Twists @ newCat, { All, 2 } ], noRibbon ]
    ];

    If[
      MissingQ[ data["SMatrix"] ],
      new["SMatrix"] = If[ ribbonQ, Map[ simplify, SMatrix @ newCat, { 2 } ], noRibbon ]
    ];

    If[
      MissingQ[ data["Modular"] ],
      sMat = new["SMatrix"];
      new["Modular"] = ribbonQ && MatrixQ[sMat] && TrueQ[ Abs[ Det[ InfN[ sMat, 50 ] ] ] > 1/2 ]
    ];

    FusionCategory[new]
  ];

