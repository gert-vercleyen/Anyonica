(* Mathematica Source File *)
(* Created by the Wolfram Language Plugin for IntelliJ, see http://wlplugin.halirutan.de/ *)
(* :Author: gertvercleyen *)
(* :Date: 2022-04-17 *)

Package["Anyonica`"]

FusionCategories::usage =
"This package contains a list of fusion categories and tools for working with fusion categories. Evaluate ?FusionCategories`* for a list of all functions.";

(*
   All the core data will be stored in an Association for convenience of
   access. We still want FusionCategory to be the head of the object so
   we store the association inside the function FusionRing, which will
   only serve as a wrapper and never return a value
*)

PackageExport["FusionCategory"]

FusionCategory::usage =
  "FusionCategory[ \"FusionRing\" -> r, \"FSymbols\" -> fSymbols, opts ] initializes a fusion category with fusion ring r and F-symbols fSymbols. Extra options include \"RSymbols\"-> rSymbols to initialize a braided fusion category, \"PreEqualCheck\" -> f to apply a function f to both sides of each pentagon equation before checking equality.";
FusionCategory::nofusionring =
  "No fusion ring is provided so no category could be initialized";
FusionCategory::nofsymbols =
  "No F-symbols were provided so no category could be initialized";
FusionCategory::wrongfsymbolsformat =
  "The format for the F-symbols should be a list of the form { \[ScriptCapitalF][indices__] -> value_, ... } or a list of the form { {indices__} -> value }";
FusionCategory::wrongringformat =
  "The fusion ring should be a fusion ring object from the FusionRings package.";
FusionCategory::wrongrsymbolsformat =
  "The format for the R-symbols should be a list of the form { \[ScriptCapitalR][__] ->_, ... }";
FusionCategory::invalidfsymbols =
  "The F-symbols are not a valid solution to the pentagon equations. This might be due Mathematica being unable to simplify certain expressions. If so, use the option \"PreEqualCheck\" to force simplification. Invalid equations:\n`1`";
FusionCategory::invalidrsymbols =
  "The R-symbols are not a valid solution to the hexagon equations. This might be due Mathematica being unable to simplify certain expressions. If so, use the option \"PreEqualCheck\" to force simplification. Invalid equations:\n`1`";
FusionCategory::invalidpsymbols = 
  "The pivotal structure is not a valid solution to the pivotal equations. This might be due Mathematica being unable to simplify certain expressions. If so, use the option \"PreEqualCheck\" to force simplification. Invalid equations:\n`1`";
FusionCategory::invaliddata = 
  "The data provided does not correspond to a fusion category."
FusionCategory::unknownring = 
  "The Option \"ReplaceByKnownRing\"-> True was provided but the ring can't be found in the data set."

Options[ FusionCategory ] =
  {
    "FusionRing"              -> Missing[],
    "FSymbols"                -> Missing[],
    "RSymbols"                -> Missing[],
    "FormalParameters"        -> Missing[],
    "Unitary"                 -> Missing[],
    "PivotalStructure"        -> Missing[],
    "Twists"                  -> Missing[],
    "SMatrix"                 -> Missing[],
    "Modular"                 -> Missing[],
    "Names"                   -> Missing[],
    "PreEqualCheck"           -> RootReduce,
    "ReplaceRingByKnownRing"  -> False,
    "SkipCheck"               -> False
  };

FusionCategory[ ops:OptionsPattern[] ] :=
  FusionCategory[ InitializeFusionCategory[ ops ] ];

Options[ InitializeFusionCategory ] :=
  Options[ FusionCategory ];

InitializeFusionCategory[ ops:OptionsPattern[] ] :=
  Module[
    { ring, fSymbols, rSymbols, preEqualCheck, skipCheck, 
      pivStruct, twists, sMat, modular, perm,
      knownRing
    },
    ring          = OptionValue[ "FusionRing" ];
    fSymbols      = OptionValue[ "FSymbols" ];
    rSymbols      = OptionValue[ "RSymbols" ];
    preEqualCheck = OptionValue[ "PreEqualCheck" ];
    skipCheck     = OptionValue[ "SkipCheck" ];
    pivStruct     = OptionValue[ "PivotalStructure" ];
    twists        = OptionValue[ "Twists" ];
    sMat          = OptionValue[ "SMatrix" ];
    modular       = OptionValue[ "Modular" ];

    If[
      !skipCheck && 
      !ValidInitalizationDataQ[ ring, fSymbols, rSymbols, pivStruct, preEqualCheck ],
      Message[ FusionCategory::invaliddata ]; Abort[]
    ];

    If[ 
      OptionValue["ReplaceRingByKnownRing"], 
      knownRing = ReplaceByKnownRing @ ring;

      If[ MissingQ @ knownRing, Message[FusionCategory::unknownring]; Abort[] ];

      perm = WhichPermutation[ knownRing, ring ];

      ring = Hold[ PermutedRing[ FRBC[#], perm ]&][ FC @ knownRing ]
    ];

    Association[
      "FusionRing"       -> ring,
      "FSymbols"         -> fSymbols,
      "RSymbols"         -> rSymbols,
      "PivotalStructure" -> pivStruct,
      "Twists"           -> twists,
      "SMatrix"          -> sMat,
      "Modular"          -> modular,
      "FormalParameters" -> OptionValue["FormalParameters"],
      "Unitary"          -> OptionValue["Unitary"],
      "Names"            -> OptionValue["Names"]
    ]
  ];

ValidInitalizationDataQ[ ring_, fsymbols_, rsymbols_, psymbols_, preEqualCheck_ ] :=
  Module[
    {vc},
    Which[
      MissingQ @ ring,
        Message[ FusionCategory::nofusionring ]; False,
      MissingQ @ fsymbols,
        Message[ FusionCategory::nofsymbols ]; False,
      !ProperFSymbolRulesQ[ fsymbols ],
        Message[ FusionCategory::wrongfsymbolsformat ]; False,
      !FusionRingQ[ ring ],
        Message[ FusionCategory::wrongringformat ]; False,
      !MissingQ[ rsymbols ] && !ProperRSymbolRulesQ[ rsymbols ],
        Message[ FusionCategory::wrongrsymbolsformat ]; False,
      !TrueQ[vc = CheckPentagonEquations[ ring, fsymbols, "PreEqualCheck" -> preEqualCheck ]],
        Message[ FusionCategory::invalidfsymbols, vc[[2]] ]; False,
      !MissingQ[rsymbols] && 
      !TrueQ[
        vc = CheckHexagonEquations[ ring, fsymbols, rsymbols, "PreEqualCheck" -> preEqualCheck ]
      ],
        Message[ FusionCategory::invalidrsymbols, vc[[2]] ]; False,
      !MissingQ[ psymbols ] && 
      !TrueQ[
        vc = CheckPivotalEquations[ ring, fsymbols, psymbols, "PreEqualCheck" -> preEqualCheck ]
      ],
        Message[ FusionCategory::invalidpsymbols, vc[[2]] ]; False,
      True,
        True
    ]
  ];

(* Replaced by the much faster CheckPentagonEquations
PentagonValidityConstraints[ ring_, fSymbols_, preEqualCheck_ ] :=
  With[{
    pEqns =
      Map[
        preEqualCheck,
        PentagonEquations[ring]/.Dispatch[fSymbols],
        { 2 }
      ]
    },
    pEqns //
    DeleteCases[True] //
    DeleteDuplicates
  ];
*)

PackageExport["CheckPentagonEquations"]

CheckPentagonEquations::usage =
  "CheckPentagonEquations[ ring, fSymbols ] returns True if the F-symbols given by"<>
  "fSymbols satisfy all pentagon equations. Otherwise it returns { False, eqn }" <>
  "where eqn is the first equation that is not satisfied.";

CheckPentagonEquations::notimplementedyet = 
  "Checking pentagon equations is not implemented yet for rings with multiplicity";

Options[CheckPentagonEquations] = 
	{
		"PreEqualCheck" -> RootReduce
	};


CheckPentagonEquations[ ring_FusionRing, fSymbols_List, opts:OptionsPattern[] ] := 
  If[ 
    Mult @ ring === 1, 
    CheckPentagonEquationsWithoutMultiplicity[ ring, fSymbols, opts ], 
    Message[ CheckPentagonEquations::notimplementedyet ]; Abort[]
  ];

Options[CheckPentagonEquationsWithoutMultiplicity] = 
  Options[CheckPentagonEquations];

CheckPentagonEquationsWithoutMultiplicity[ ring_, fSymbols_, opts:OptionsPattern[] ] := 
  Block[ { a, b, c, d, e, f, g, l, k, r, rr, lFInd, zsc, nzsc, check, matches1, matches2, matches3, eqn, sF },
    check     = OptionValue["PreEqualCheck"];
    r         = Rank[ring];
    rr        = Range @ r;
    lFInd     = List @@@ Keys @ fSymbols;
    nzsc      = NZSC @ ring;
    zsc       = Complement[ Tuples @ { rr, rr, rr }, nzsc ];

    sF = SparseArray[ Thread[ List @@@ Keys @ fSymbols -> Values @ fSymbols ], { r, r, r, r, r, r } ];

      Catch[
        (* Collect equations of the form Non0LHS == RHS *)
        Do[
          { f, c, d, e, g, l } = label;
          matches1 = Cases[ lFInd, { a_, b_, l, e, f, k_ } ];
          Do[
            { a, b, k } = label2[[ { 1, 2, 6 } ]];

            eqn =
            (
              sF[[f,c,d,e,g,l]] sF[[a,b,l,e,f,k]] ==
              Sum[ sF[[a,b,c,g,f,h]] sF[[a,h,d,e,g,k]] sF[[b,c,d,k,h,l]], {h,r} ]
            );

            If[ 
              !TrueQ[ check @ eqn ], 
              Throw @ 
                { 
                  False, 
                    F[f,c,d,e,g,l] F[a,b,l,e,f,k] ==
                    Sum[ F[a,b,c,g,f,h] F[a,h,d,e,g,k] F[b,c,d,k,h,l], {h,r} ] 
                } 
            ]
            ,
            { label2, matches1 }
          ],
          { label, lFInd }
        ];

        (* Collect equations of the form 0 == RHS. This is done 
           by constructing the symmetric tree with non-existent  
           bottom fusion channel N[f,l,e] and matching the other
           labels *)
        Do[
          { f, l, e } = n1;
          matches2 = Cases[ nzsc, { a_, b_, f } ];
          matches3 = Cases[ nzsc, { c_, d_, l } ];
          Do[
            { a, b } = Most @ n2;
            { c, d } = Most @ n3;
            eqn = 
              (
                0 == Sum[ sF[[a,b,c,g,f,h]] sF[[a,h,d,e,g,k]] sF[[b,c,d,k,h,l]], {h,r} ]
              );
            If[ 
              !TrueQ[check @ eqn], 
              Throw @ 
                { 
                  False, 
                    F[f,c,d,e,g,l] F[a,b,l,e,f,k] ==
                    Sum[ F[a,b,c,g,f,h] F[a,h,d,e,g,k] F[b,c,d,k,h,l], {h,r} ] 
                } 
            ]
            ,
            { k, r },
            { g, r },
            { n2, matches2 },
            { n3, matches3 }
          ]
          ,
          { n1, zsc }
        ];
        True
      ]

  ];

CheckPentagonEquations[ fSymbols_List, opts:OptionsPattern[] ] :=
  CheckPentagonEquations[ FusionRingFromFSymbols @ fSymbols, fSymbols, opts ];


HexagonValidityConstraints[ ring_, fSymbols_, rSymbols_, preEqualCheck_ ] :=
  With[{
    hEqns =
      Map[
        preEqualCheck,
        HexagonEquations[ring]/.Dispatch[Join[ fSymbols, rSymbols ] ],
        { 2 }
      ]
    },
    hEqns //
    DeleteCases[True] //
    DeleteDuplicates
  ];

PackageExport["CheckHexagonEquations"]

CheckHexagonEquations::usage = 
  "CheckHexagonEquations[r,fSymbols,rSymbols] returns true if fSymbols and"<>
  " rSymbols satisfy the hexagon equations coresponging to the fusion ring r. It "<>
  "returns {False, eqn} where eqn is the first problematic equation in case they don't.";
CheckHexagonEquations::notimplementedyet = 
  "Checking hexagon equations is not implemented yet for rings with multiplicity";

Options[CheckHexagonEquations] = 
  {
    "PreEqualCheck" -> RootReduce 
  };

CheckHexagonEquations[ ring_, fSymbols_, rSymbols_, opts:OptionsPattern[] ] := 
  If[ 
    Mult @ ring === 1, 
    CheckHexagonEquationsWithoutMultiplicity[ ring, fSymbols, rSymbols, opts ],
    Message[CheckHexagonEquations::notimplementedyet]; Abort[]
  ];

Options[CheckHexagonEquationsWithoutMultiplicity] = 
  Options[CheckHexagonEquations];

CheckHexagonEquationsWithoutMultiplicity[ ring_, fSymbols_, rSymbols_, OptionsPattern[] ] := 
  Module[{ a, b, c, d, e, g, sR, sF, rank, matchingLabels, eqn1, eqn2, fLabels, simplify },
    simplify = OptionValue["PreEqualCheck"];
    fLabels  = List @@@ Keys @ fSymbols;
    rank     = Rank[ring];

    (* construct a sparse array of R symbols *)
    sR =
      SparseArray[
        Thread[ List @@@ Keys @ rSymbols  -> Values @ rSymbols ],
        { rank, rank, rank }
      ];

    sF =
      SparseArray[
        Thread[ fLabels -> Values[fSymbols] ],
        { rank, rank, rank, rank, rank, rank }
      ];

    matchingLabels[ { a_, c_, b_, d_, e_} ] :=
      Cases[ fLabels, { c, a, b, d, e, _ } ][[;;,6]];


    Catch[
      Do[ (* Loop over valid F-symbols and construct equations *)
        { a, c, b, d, e, g } = fl;
          
        eqn1 = 
          simplify[   
            sR[[ c, a, e ]] sF[[a,c,b,d,e,g]] sR[[ c, b, g ]] ==
            Sum[
              sF[[ c, a, b, d, e, f ]] sR[[ c, f, d ]] sF[[ a, b, c, d, f, g ]],
              { f, matchingLabels[ { a, c, b, d, e } ] }
            ]
          ];

        If[ 
          !TrueQ[ eqn1 ],
          Throw @
          { 
            False, 
            R[ c, a, e ] F[a,c,b,d,e,g] R[ c, b, g ] ==
            Sum[
              F[ c, a, b, d, e, f ] R[ c, f, d ] F[ a, b, c, d, f, g ],
              { f, matchingLabels[ { a, c, b, d, e } ] }
            ]
          }
        ];

        eqn2 = 
          simplify[
            sR[[ a, c, e ]]^(-1) sF[[a,c,b,d,e,g]] sR[[ b, c, g ]]^(-1) ==
            Sum[
              sF[[ c, a, b, d, e, f ]] sR[[ f, c, d ]]^(-1) sF[[ a, b, c, d, f, g ]],
              { f,  matchingLabels[ { a, c, b, d, e } ] }
            ]
          ];
        
        If[
          !TrueQ[ eqn2 ],
          Throw @ 
          {
            False,
            R[ a, c, e ]^(-1) F[a,c,b,d,e,g] R[ b, c, g ]^(-1) ==
            Sum[
              F[ c, a, b, d, e, f ] R[ f, c, d ]^(-1) F[ a, b, c, d, f, g ],
              { f, matchingLabels[ { a, c, b, d, e } ] }
            ]
          }
        ]  
        ,
        { fl, fLabels }
      ];
      True
    ]
  ];


ProperFSymbolRulesQ[ fSymbols_ ] :=
  PPSQ[ fSymbols ];

ProperLabelRulesQ[ fSymbols_ ] :=
  MatchQ[ fSymbols, { Repeated[ { a__ } -> b_ ] } /; Length[{a}] == 6 ];

ProperRSymbolRulesQ[ rSymbols_ ] :=
  PHSQ[ rSymbols ];

PackageExport["CheckPivotalEquations"]

Options[CheckPivotalEquations] = 
  { "PreEqualCheck" -> RootReduce };

CheckPivotalEquations[ ring_, fSymbols_, pSymbols_, opts:OptionsPattern[] ] := 
  Module[{ r, p, d, sF, rhs, check, a, b, c },
    r = Rank @ ring;
    d = CC[ring];
    p = \[ScriptP];

    check = OptionValue["PreEqualCheck"];

    If[ check[p[1]/.pSymbols] =!= 1, Return @ { False, p[1] == 1 } ];

    sF =
      SparseArray[
        MapAt[ List @@ #&, fSymbols, {All,1} ],
        {r,r,r,r,r,r}
      ];

    rhs[a_,b_,c_] := sF[[a,b,d[c],1,c,d[a]]] sF[[b,d[c],a,1,d[a],d[b]]] sF[[d[c],a,b,1,d[b],c]];

    Catch[
      Do[
        { a, b, c } = triple; 
        If[
          ( rhs @@ triple ) =!= 0 && 
          !TrueQ[ check[ ( ( p[a] p[b] / p[c] ) /. pSymbols) ==  rhs[a,b,c] ]  ],
          Throw @
          { 
            False, 
            ( p[a] p[b] ) / p[c] == 
            F[a,b,d[c],1,c,d[a]] F[b,d[c],a,1,d[a],d[b]] F[d[c],a,b,1,d[b],c]
          }
        ],
        { triple,  Tuples[ Range @ r, 3 ] }
      ];
      True
    ]

  ];


(*
+---------------------------------------------------------------------------+
|                         FUNCTIONS FOR FUSION RINGS                        |
+---------------------------------------------------------------------------+
*)

(*
  Here we overload certain functions for fusion rings to functions on fusion categories.
*)

FusionCategory /: FusionRing[ FusionCategory[data_] ] :=
  ReleaseHold[data["FusionRing"]];

(* List of functions to inherit *)
InheritedFCFunctionsFromFRList =
  {
    MultiplicationTable, MT,
    SymbolicMultiplicationTable, SMT,
    ElementNames,
    AntiparticleMatrix, AM,
    CommutativeQ, CQ,
    GroupRingQ,
    Multiplicity, Mult,
    MultiplicityFreeQ, MFQ,
    NonZeroStructureConstants, NZSC,
    NNonZeroStructureConstants, NNZSC,
    Rank,
    FrobeniusPerronDimensions, FPDims,
    FrobeniusPerronDimension, FPDim,
    NSelfDual, NSD,
    NNonSelfDual, NNSD,
    NSelfDualNonSelfDual, NSDNSD,
    ConjugateCharge, CC,
    FusionRingAutomorphisms, FRA,
    InjectionForm
    (*FusionProduct*)
  };

InheritedFCFunctionFromFRQ[ f_ ] :=
  MemberQ[f] @ InheritedFCFunctionsFromFRList;

(* If function from above list is applied to FusionCategory, redirect it to the fusion ring *)
FusionCategory /: f_[ cat:FusionCategory[ data_ ] ] :=
  f[ FusionRing[cat] ] /; InheritedFCFunctionFromFRQ[f];

FusionCategory /: f_[ cat1:FusionCategory[ data1_ ], cat2:FusionCategory[ data2_ ] ] :=
  f[ FusionRing[cat1], FusionRing[cat2] ] /; InheritedFCFunctionFromFRQ[f];

(* TODO: atm it only works for functions with 1 or 2 arguments: should work for n arguments *)

(* Standard getters *)

FusionCategory /: FormalCode[ FusionCategory[data_] ] :=
  data["FormalParameters"];
  
FusionCategory /: FC[ FusionCategory[data_] ] :=
  data["FormalParameters"];

PackageExport["FSymbols"]

FusionCategory /: FSymbols[ FusionCategory[data_] ] :=
  data["FSymbols"];

PackageExport["FMatrices"]

FMatrices[ cat_FusionCategory ] := 
  ReplaceAll[ FMatrices @ FusionRing @ cat, FSymbols @ cat ];

PackageExport["RSymbols"]

FusionCategory /: RSymbols[ FusionCategory[data_] ] :=
  data["RSymbols"];


PackageExport["UnitaryQ"]

UnitaryQ::usage =
  "UnitaryQ[fusionCat] returns True if it is known that the category has a unitary gauge.";

Options[UnitaryQ] = 
  { "ForceCompute" -> False };

FusionCategory /: UnitaryQ[ cat:FusionCategory[data_], opts:OptionsPattern[] ] :=
  If[
    MissingQ[data["Unitary"]] || OptionValue["ForceCompute"],
    Module[ {g},
      And[
        !MissingQ[ PivotalStructure @ cat ],
        TrueQ @ SphericalQ[cat],
        AllTrue[ Values @ QuantumDimensions @ cat, InfN[#,3] > 0 & ],
        !MissingQ[ Last @ ToUnitaryGaugeWithTransform[ cat, g ] ]
      ]
    ],
    data["Unitary"]
  ];

PackageExport["FusionCategoryByCode"]

FusionCategoryByCode::usage =
	"FusionCategoryByCode[sevenTuple] returns the fusion category with formal code equal to sevenTuple."<>
  "\nFusionCategoryByCode[sixTuple] returns the multiplicity-free category with formal code equal to sixTuple.";

FusionCategoryByCode::notsixorseventuple = 
	"The input `1` should be a six or seventuple of natural numbers.";

PackageExport["FCBC"]

FCBC::usage =
	"Shorthand for FusionCategoryByCode.";

PackageScope["FCBCData"]

FusionCategoryByCode[ tuple_List ] :=
	Switch[ Length @ tuple, 
		7, FCBCData @ tuple,
		6, FCBCData @ Join[ { tuple[[1]] }, { 1 }, Rest @ tuple ],
		_, Message[ FusionCategoryByCode::notsixorseventuple, tuple ]
	];

FCBC = 
  FusionCategoryByCode;

PackageExport["FusionCategoryList"]

FusionCategoryList::usage =
	"FusionCategoryList is a list of all saved FusionRing objects.";


PackageExport["FCL"]

FCL::usage =
	"Shorthand for FusionCategoryList.";

PackageExport["FusionCategories"]

FusionCategories::usage =
  "FusionCategories[ring] returns all stored fusion categories with ring as Grothendieck ring.";

FusionCategories::badarg =
  "`1` should be a list of FusionRing objects.";

FusionCategories[ ring_FusionRing ] :=
  Module[ { fc = FC @ ring, cats },
    If[ Mult[ring] > 1, Return @ Missing["NoCatsWithMultiplicityInDatabase"] ];
    If[ Rank[ring] > 7, Return @ Missing["OnlyRingsUpToRank7InDatabase"] ];
    If[ MissingQ[fc], fc = FC @ ReplaceByKnownRing[ring] ];
    If[ MissingQ[fc], Return @ Missing["RingNotInDB"] ];

    cats = Lookup[ FCBCData, Keys @ KeySelect[ FCBCData, #[[;;4]] == fc& ] ];
    If[ 
      cats === {},
      Missing["RingNotCategorifiable"],
      cats
    ]
  ];


Format[ cat:FusionCategory[r_Association], StandardForm ] :=
  With[{ CFP = r["FormalParameters"], rn = Names @ FusionRing[cat] },
    Which[
      !MissingQ[CFP] && rn =!= {}
      ,
      "FC"[
        "\!\(\*SubscriptBox[\(["<> First @ rn <>"]\),"<>
        " \("<> 
          ToString[CFP[[-3]]]<>","<>
          ToString[CFP[[-2]]]<>","<>
          ToString[CFP[[-1]]]<> 
        " \)"<>
        "]\)"
      ]
      ,
      !MissingQ[CFP]
      ,
      "FC"[ Sequence @@ CFP ]
      ,
      True
      ,
      "FC"[ Sequence @@ FC @ FusionRing[cat], "_" ]
    ]
  ];


PackageExport["AllFusionCategories"]

AllFusionCategories::usage = 
  "AllFusionCategories[r] returns all fusion categories with multiplicity-free Grothendieck ring r, including all possible braided and pivotal structures.";

AllFusionCategories::ringwithmult = 
  "This function is only implemented for fusion rings without multiplicity.";

Options[AllFusionCategories] := 
  Union[ 
    { 
      "UnitarizeGauge" -> True,
      "Directory" -> None
    },
    Options[SPE],
    Options[SHE]
  ];

AllFusionCategories[ r_FusionRing, ops:OptionsPattern[] ] := 
  Module[{
    dir, pentSol, uniquePentSol, unitarizedPentSol, pureHexSol, hexSol, 
    uniqueHexSol, pivSol, fullSol, uniqueFullSol, preCats, finalCats, rs, ps,
    tw, sm, t1, t2, t3, t4, t45, t5, t6, t65, t7, t8, uQ, numericCheck, ovdir
    },
    ovdir = OptionValue["Directory"];
    dir = 
      If[ 
        ovdir === None, 
        FileNameJoin[ {$TemporaryDirectory,"categorifying"<>ToString[RingUUID[r]]} ], 
        ovdir  
      ];

    If[ 
      ovdir === None,
      Print["Storing intermediate results in "<>dir]      
    ];
    
    { t1, pentSol } = AbsoluteTiming @ 
      PrintLog[ 
        AddOptions[ops][SPE][r],
        "Directory" -> dir,
        "FileName"  -> "pentagon_log.nb",
        "OpenNotebook" -> False
      ];

    Export[ FileNameJoin[ { dir, "pentagon_solutions.wxf" } ], pentSol ];

    If[ Length @ pentSol === 0, Return @ {} ];

    { t2, uniquePentSol } = AbsoluteTiming @ DeleteEquivalentSolutions[ pentSol, r ];
    
    Export[ FileNameJoin[ { dir, "unique_pentagon_solutions.wxf" } ], uniquePentSol ];

    { t3, unitarizedPentSol } = AbsoluteTiming[ 
      If[
        OptionValue["UnitarizeGauge"], 
        ToUnitaryGauge[r,#]& /@ uniquePentSol,
        uniquePentSol
      ]
    ];

    Export[ FileNameJoin[ { dir, "unitarized_pentagon_solutions.wxf" } ], unitarizedPentSol ];

    { t4, pureHexSol } = AbsoluteTiming @
      If[ 
        !CommutativeQ[r], 
        ConstantArray[{},Length @ unitarizedPentSol],
        PrintLog[ 
          Table[ AddOptions[ops][SHE][r, "Knowns" -> ps ], { ps, unitarizedPentSol } ],
          "Directory" -> dir,
          "FileName"  -> "hexagon_log.nb",
          "OpenNotebook" -> False
        ]
      ];

    hexSol = 
      Table[ 
        If[ 
          MatchQ[ pureHexSol[[i]], { __List } ], 
          pureHexSol[[i]],
          { unitarizedPentSol[[i]] }
        ],
        { i, Length @ unitarizedPentSol }        
      ];

    Export[ FileNameJoin[ { dir, "hexagon_solutions.wxf" } ], hexSol ];

    { t45, uniqueHexSol } = AbsoluteTiming[ 
      DeleteEquivalentSolutions[r] /@ hexSol
    ];

    Export[ FileNameJoin[ { dir, "unique_hexagon_solutions.wxf" } ], uniqueHexSol ];

    { t5, pivSol } = AbsoluteTiming[ AllPivotalStructures[r,#]& /@ unitarizedPentSol ];

    Export[ FileNameJoin[ { dir, "pivotal_solutions.wxf" } ], pivSol ];

    { t6, fullSol } = AbsoluteTiming @ 
      Table[
        Flatten[
          Table[ 
            Join[ hex, piv ],
            { hex, uniqueHexSol[[i]] },
            { piv, If[ pivSol[[i]] === {}, { {} }, pivSol[[i]] ] }
          ],
          1
        ],
        { i, Length @ uniqueHexSol }
      ];

    Export[ FileNameJoin[ { dir, "full_solutions.wxf" } ], fullSol ];

    { t65, uniqueFullSol } = AbsoluteTiming[
      DeleteEquivalentSolutions[ #, r ]& /@ fullSol
        ];

    Export[ FileNameJoin[ { dir, "unique_full_solutions.wxf" } ], uniqueFullSol ];

    numericCheck[ eqn_Equal ] := Abs[ InfN[ Subtract @@ eqn, 64 ] ] < 10^-32;

    numericCheck[ eqn_ ] := eqn;

    { t7, preCats } = AbsoluteTiming @
      Table[ 
        rs = FilterRRules @ sol;
        If[ rs === {}, rs = Missing["NonBraidedCategory"] ];
        ps = FilterPRules @ sol;
        If[ ps === {}, ps = Missing["NonPivotalCategory"] ];

        FusionCategory[ 
          "FusionRing"       -> r, 
          "FSymbols"         -> FilterFRules @ sol,
          "RSymbols"         -> rs,
          "PivotalStructure" -> ps,
          "PreEqualCheck"    -> numericCheck
        ],
        { sol, Flatten[ uniqueFullSol, 1 ] }
      ];
    
    Export[ FileNameJoin[ { dir, "pre_final_cats.wxf" } ], preCats ];

    { t8, finalCats } = AbsoluteTiming @ 
      Table[ 
        If[ 
          TrueQ @ RibbonQ @ cat,
          tw = RootReduce @ Twists @ cat; 
          sm = RootReduce @ SMatrix @ cat,
          tw = Missing["NonRibbonCategory"];
          sm = Missing["NonRibbonCategory"]
        ];
        uQ = UnitaryQ @ cat;
        FusionCategory[
          "FusionRing"       -> r, 
          "FSymbols"         -> FSymbols @ cat,
          "RSymbols"         -> RSymbols @ cat,
          "PivotalStructure" -> PSymbols @ cat,
          "Twists"           -> tw,
          "SMatrix"          -> sm,
          "Unitary"          -> uQ,
          "SkipCheck"        -> True
        ]
        ,
        { cat, preCats }
      ];

    Export[ 
      FileNameJoin[ { dir, "timings.wxf" } ], 
      { 
        { "Solving pentagon equations", t1 },
        { "Deleting duplicate pentagon solutions", t2 },
        { "Putting pentagon solutions in unitary gauge (if possible)", t3 },
        { "Solving hexagon equations", t4 },
        { "Deleting duplicate hexagon solutions", t45 },
        { "Solving pivotal equations", t5 },
        { "Combining all solutions", t6 },
        { "Deleting equivalent full solutions", t65 },
        { "Checking all solutions numerically and constructing categories", t7 },
        { "Checking unitarity and computing twists and S-matrix if applicable", t8 }
      }
    ];

    Export[ FileNameJoin[ { dir, "final_cats.wxf" } ], finalCats ];

    finalCats

  ];