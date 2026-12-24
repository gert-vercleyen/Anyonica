(* Mathematica Source File *)
(* Created by the Wolfram Language Plugin for IntelliJ, see http://wlplugin.halirutan.de/ *)
(* :Author: gertvercleyen *)
(* :Date: 2023-09-14 *)

Package["Anyonica`"]


ChangeProperty::badarg = 
	"`1` should be a rule or a list of rules";

Options[ChangeProperty] := 
	{ "SkipCheck" -> False, "PreEqualCheck" -> RootReduce };

ChangeProperty[ cat_FusionCategory, prop_, ops:OptionsPattern[] ] :=
  Module[ {opts},
    opts = (* All defining properties of previous fusion cat *)
		ReleaseHold @ Normal @ First[ List @@ cat ];
		Which[ 
			MatchQ[ prop, { _Rule .. } ],
 				AddOptions[opts][FusionCategory][ Sequence @@ prop ],
 			MatchQ[ prop, _Rule ], 
				AddOptions[opts][FusionCategory][ prop ],
			True, Message[ChangeProperty::badarg,prop]
		]
  ];


PackageExport["BraidedQ"]

BraidedQ::usage =
  "BraidedQ[fusionCat] returns True if the fusion category has a set of R-symbols.";

BraidedQ[ cat_FusionCategory ] :=
  !MissingQ[ RSymbols @ cat ];

FusionCategory /: UnitaryGaugeQ[ cat_FusionCategory, opts:OptionsPattern[] ] :=
  UnitaryGaugeQ[ FusionRing @ cat, FSymbols @ cat, opts ];


PackageExport["\[ScriptP]"]

Unprotect[ \[ScriptP] ];

ClearAll[ \[ScriptP] ];

SetAttributes[ \[ScriptP], NHoldAll ];

Protect[ \[ScriptP] ];

\[ScriptP]::usage =
  "Formal symbol that represents a pivotal coefficient.";


PackageExport["PivotalStructure"]

PivotalStructure::usage =
  "PivotalStructure[cat] returns the pivotal structure of the fusion category cat.";

PivotalStructure[ FusionCategory[data_]] :=
  data["PivotalStructure"];

PivotalQ[ cat_FusionCategory ] := 
	!MissingQ[ PivotalStructure @ cat ]


PackageExport["AllPivotalStructures"]

AllPivotalStructures::usage =
  "AllPivotalStructures[fusionCat] returns a list of pivotal structures compatible with the " <>
  "the F-symbols of fusionCat.";


Options[AllPivotalStructures] :=
  {
    "SimplifyBy" -> RootReduce 
  };

AllPivotalStructures[ cat_FusionCategory, opts:OptionsPattern[] ] :=
  Module[{ r, p, d, sF, eqns, rhs },
    r = Rank @ cat;
    d = CC[cat];
    p = \[ScriptP];
    sF =
      SparseArray[
        MapAt[ List @@ #&, FSymbols[cat], {All,1} ],
        {r,r,r,r,r,r}
      ];

    rhs[a_,b_,c_] :=
      sF[[a,b,d[c],1,c,d[a]]] sF[[b,d[c],a,1,d[a],d[b]]] sF[[d[c],a,b,1,d[b],c]];

    eqns = 
      TEL @
      OptionValue["SimplifyBy"][
        Cases[
          Tuples[ Range @ r, 3 ],
          { a_, b_, c_ } /;
          rhs[a,b,c] =!= 0 :>
					(p[a] p[b] )/p[c] == rhs[a,b,c]
        ]/.p[1] -> 1
      ];

    Prepend[ p[1] -> 1 ] /@
    Solve[ eqns, Rest @ Array[ p, r ] ]
  ];

AllPivotalStructures[ ring_FusionRing, fSymbols_List, opts:OptionsPattern[] ] := 
  AddOptions[opts][AllPivotalStructures][ 
    FusionCategory[ "FusionRing" -> ring, "FSymbols" -> fSymbols, "SkipCheck" -> True ] 
  ];

PackageExport["\[ScriptT]"]

Unprotect[ \[ScriptT] ];

ClearAll[ \[ScriptT] ];

SetAttributes[ \[ScriptT], NHoldAll ];

Protect[ \[ScriptT] ];

\[ScriptT]::usage =
  "Formal symbol that represents a topological twist.";

PackageExport["Twists"]

Twists::usage =
  "Twists[cat] returns the topological twists of the fusion category cat.";

Twists::nonribboncat = 
	"Twists is only implemented for ribbon fusion categories.";

Twists[ cat:FusionCategory[data_] ] :=
	Which[
		!MissingQ[data["Twists"]],
			data["Twists"],
		!RibbonQ[cat],
			Message[Twists::nonribboncat];
			{},
		True,
			Module[{ 
				d  = Values @ QuantumDimensions @ cat, 
				rs = Dispatch @ RSymbols @ cat,
				r  = Rank @ cat 
				}, 
				Prepend[ \[ScriptT][1] -> 1] @ 
				Table[ 
					\[ScriptT][a] -> 
					RootReduce[ 
						Sum[ 
							If[ MT[ring][[a,a,c]] =!= 0, d[[c]] \[ScriptCapitalR][a,a,c] /. rs, 0 ],
							{ c, r } 
						] / d[[a]] 
					],
					{ a, 2, r }
				]
			]
	];

PackageExport["\[ScriptD]"]

Unprotect[ \[ScriptD] ];

ClearAll[ \[ScriptD] ];

SetAttributes[ \[ScriptD], NHoldAll ];

Protect[ \[ScriptD] ];

\[ScriptD]::usage =
  "Formal symbol that represents a quantum dimension.";

PackageExport["QuantumDimensions"]

QuantumDimensions::usage =
  "QuantumDimensions[cat] returns a list of dimensions \!\(\*SuperscriptBox[\(Tr\), \(L\)]\)(a) of the simple objects "<>
  "of the fusion category cat";

QuantumDimensions::nopivot = 
	"The fusion category has no pivotal structure";

QuantumDimensions[ cat_FusionCategory ] :=
	If[ 
		PivotalQ @ cat,
		With[{ d = CC[cat] },
			Table[
				\[ScriptD][a] -> \[ScriptP][a] / F[d[a],a,d[a],d[a],1,1], { a, Rank @ cat }
			]/.FSymbols[cat]/.PivotalStructure[cat]
		],
		Message[QuantumDimensions::nopivot]; Return @ Missing[]
	];

PackageExport["RibbonQ"]

RibbonQ::usage =
  "RibbonQ[cat] returns True if cat is known to be a ribbon category.";

RibbonQ[ cat_FusionCategory ] :=
  SphericalQ[cat] && BraidedQ[cat];

PackageExport["SMatrix"]

SMatrix::usage =
  "SMatrix[cat] returns the S-matrix of the fusion category cat if it is a ribbon category and $Failed otherwise.";

Options[SMatrix] = { "ForceCompute" -> False };

SMatrix[ cat:FusionCategory[data_], ops:OptionsPattern[] ] :=
	Module[ { sm = data["SMatrix"], fs, rs, invfs, ring, G, d, qds, r, sumInd },
		Which[ 
			!MissingQ[sm] && !OptionValue["ForceCompute"],    
				Return @ sm,
			!TrueQ[RibbonQ[cat]],  
				$Failed,
			True,
			ring   = FusionRing @ cat;
			r      = Rank @ ring;
			fs     = FSymbols @ cat;
			rs     = RSymbols @ cat;
			invfs  = InverseFSymbols[ ring, G, fs ];
			d      = CC[ring];
			qds    = QuantumDimensions @ cat;

			Table[ 
				sumInd = 
					Cases[ 
						Range @ r, c_ /; 
						MT[ring][[ a, d[b], c ]] != 0  
				];
				\[ScriptD][a] * \[ScriptD][b] *
				Sum[ 
					G[a,d[b],b,a,1,c] *
					R[d[b],a,c] * R[a,d[b],c] *
					F[a,d[b],b,a,c,1], 
					{ c, sumInd }
				]/.Dispatch[Join[fs,rs,qds,invfs]],
				{ a, r }, { b, r }
			]
		]
	];

PackageExport["ModularQ"]

ModularQ::usage =
  "ModularQ[cat] returns True if the fusion category cat is modular.";

ModularQ[ FusionCategory[data_] ] :=
  If[ MissingQ[data["Modular"]], False, data["Modular"] ];

ModularData[ cat_FusionCategory ] :=
  If[
    ModularQ[ cat ],
    { SMatrix[cat], Twists[cat] },
    Missing["NonModularCategory"]
  ];

PackageExport["SphericalQ"]

SphericalQ::usage =
  "SphericalQ[cat] returns True if cat is a sperical fusion category.";

SphericalQ::notpivotal =
  "The category has no pivotal structure so can not be checked for sphericality.";

SphericalQ[ cat_FusionCategory ] :=
	If[ 
		!PivotalQ[cat],
		Message[SphericalQ::notpivotal]; $Failed,
		With[ { dims = QuantumDimensions[cat] },
			If[
				MissingQ[ dims ],
				Message[ SphericalQ::nodims ]; $Failed,
				And @@ 
				Table[ 
					RootReduce[ \[ScriptD][ pair[[1]] ] == \[ScriptD][ pair[[2]] ] /. dims ], 
					{ pair, conjugatePairs @ cat } 
				]
			]
		]
  ];

PackageScope["UnitaryGaugeQ"]

UnitaryGaugeQ[ cat_FusionCategory ] := 
	With[ { fms = FMatrices @ cat },
		AllTrue[ 
			fms,
			TrueQ[ RootReduce[ #.ConjugateTranspose[#] ] == IdentityMatrix[Length @ #] ]&
		]
	];


conjugatePairs[ cat_ ] := 
	List @@@ Union @ DeleteCases[ Sort /@ Normal @ CC @ FusionRing @ cat, i_->i_ ];

CheckFormalCode[c1_,c2_]:=
	With[{fc1 = FormalCode @ c1, fc2 = FormalCode @ c2 },
		If[ !MissingQ[fc1] && !MissingQ[fc2] && Most[fc1] =!= Most[fc2], Throw @ False ]
	];

CheckFusionRing[c1_,c2_] :=
	With[ { eq=EquivalentFusionRingsQ[FusionRing@c1,FusionRing@c2]},
		If[ !TrueQ[eq], Throw @ False ]
	];


PackageExport["EquivalentFusionCategoriesQ"]

Options[EquivalentFusionCategoriesQ] := 
	Union[Options[GaugeInvariants],
	{ 
		"PreEqualCheck" -> RootReduce,
		"UseFormalCode" -> True
	}
];

EquivalentFusionCategoriesQ::braidedvsnonbraided = 
	"Option \"IncludeOnly\" contains R-symbols but exactly one of the two categories "<>
	"doesn't have R-symbols. Assuming they are inequivalent as (pivotal) braided fusion categories.";

EquivalentFusionCategoriesQ::pivotalvsnonpivotal = 
	"Option \"IncludeOnly\" contains P-symbols but exactly one of the two categories "<>
	"doesn't have P-symbols. Assuming they are inequivalent as pivotal (braided) fusion categories.\n"<>
	"Note that having no pivotal structure most likely means it isn't added yet";

EquivalentFusionCategoriesQ[ c1_FusionCategory, c2_FusionCategory, OptionsPattern[] ] :=
  Catch[
    Module[{ check, ring, io, data, sol1, sol2, zerosOf, zeros, gi, vals2 },
      If[ OptionValue["UseFormalCode"], CheckFormalCode[ c1, c2 ] ];

      io    = OptionValue["IncludeOnly"];
      check = OptionValue["PreEqualCheck"];

      CheckFusionRing[ c1, c2 ];

      If[ 
				MemberQ["RSymbols"] @ io && (BraidedQ[c1] =!= BraidedQ[c2]), 
				Message[EquivalentFusionCategoriesQ::braidedvsnonbraided];
				Throw @ False 
			];

      If[ 
				MemberQ["PSymbols"] @ io && (PivotalQ[c1] =!= PivotalQ[c2]), 
				Message[EquivalentFusionCategoriesQ::pivotalvsnonpivotal];
				Throw @ False 
			];

      ring  = FusionRing @ c2;


			data[c_] := 
				Join @@
				comap[ 
					{ 
						If[ MemberQ["FSymbols"] @ io, FSymbols, Splice[{}] ], 
						If[ MemberQ["RSymbols"] @ io, RSymbols, Splice[{}] ], 
						If[ MemberQ["PSymbols"] @ io, PSymbols, Splice[{}] ] 
					}
				] @ c;  

      zerosOf[ sol_ ] := Sort @ Keys @ Select[ sol, Last[#] === 0 & ];

      (* Give the objects of c1 the labels of c2 *)
      sol1  = PermuteSymbols[ data @ c1, WhichPermutation[ ring, FusionRing @ c1 ] ];
      sol2  = data @ c2;
      zeros = zerosOf @ sol2;
      gi    = GaugeInvariants[ ring, "Zeros" -> zeros, "IncludeOnly" -> io ];
      vals2 = check[ gi /. Dispatch[sol2] ];

      Do[
        With[{ s = PermuteSymbols[ sol1, a ] },
          If[
            zerosOf[s] === zeros && 
						TrueQ[ check[ gi /. Dispatch[s] ] == vals2 ],
            Throw @ True
          ]
        ],
        { a, FRA @ ring }
      ];

      False
    ]
  ];


GaugeInvariants::nonbraidedcat = 
  "Gauge invariants for braided category requested but category is not braided.\n"<>
  " Use option \"IncludeOnly\" -> \"FSymbols\" for gauge invariants with only F-symbols.";

GaugeInvariants[ cat_FusionCategory, opts:OptionsPattern[] ] := 
  Module[
    { io, zeros, gi, getSymbols, values },
    io = OptionValue["IncludeOnly"];

    If[ 
      (MemberQ["RSymbols"] @ io) && !BraidedQ[cat], 
      Message[GaugeInvariants::nonbraidedcat]; Return @ $Failed  
    ];

    zeros = Keys @ Select[ FSymbols @ cat, #[[2]] === 0& ];

    gi = AddOptions[opts][GaugeInvariants][ FusionRing @ cat, "Zeros" -> zeros ];

		getSymbols = 
			comap[ 
				{ 
					If[ MemberQ["FSymbols"] @ io, FSymbols, Splice[{}] ], 
					If[ MemberQ["RSymbols"] @ io, RSymbols, Splice[{}] ], 
					If[ MemberQ["PSymbols"] @ io, PSymbols, Splice[{}] ] 
				}
			];  

		values = Dispatch[ Join @@ getSymbols @ cat ];	

    Thread[ gi -> ( gi/.values ) ]
  ];

PackageExport["FusionCategoryAutomorphisms"]

FusionCategoryAutomorphisms::usage =
  "FusionCategoryAutomorphisms[cat,u] returns the automorphisms of the fusion category cat in the symbol u.";

Options[FusionCategoryAutomorphisms] :=
	Union[
		Options[AutomorphismEquations], 
    Options[FusionRingAutomorphisms],
		Options[ReduceBinomialSystem],
		Options[SolveBinomialSystem],
    { "Permutations" -> Missing[] }
	];

FusionCategoryAutomorphisms[ cat_FusionCategory, u_, opts:OptionsPattern[] ] :=
	Module[
		{ ring, FRAuth, catAuth, g, eqnsPerPerm, vars, symmetries, solutions, 
		z, trivialSymbols, structConst, reducedSymmetries, autEqns, fixedSymbols, AddKnowns,
		reducedSystem }, 
		ring = FusionRing @ cat; 
		
		If[ Rank @ ring === 1, Return @ {{ {1}, { u[1,1,1] -> 1 } }} ];

		FRAuth = 
			If[ 
				OptionValue["Permutations"] =!= Missing[],
				OptionValue["Permutations"],
				AddOptions[opts][FusionRingAutomorphisms][ ring ]
			];
		
		structConst = NZSC @ cat;

		vars = u @@@ structConst;
		
		symmetries = 
			<|
				"Transforms" -> ( u[##] -> ( g[#1] g[#2] / g[#3] ) u[##] & ) @@@ structConst, 
				"Symbols" -> {g}
			|>;
		
		trivialSymbols = Thread[ u @@@ Cases[ structConst, { 1, __ } | { _, 1, _ }] -> 1 ];
		
		(* Only symmetries that keep the trivial u symbols invariant are allowed *)
		reducedSymmetries = 
      RestrictMultiplicativeSymmetries[ symmetries, Keys @ trivialSymbols, g ];
    
    (* Break the symmetry *)
    fixedSymbols = Last @ BreakMultiplicativeSymmetry[ reducedSymmetries ];
			
		(* Function that adds trivial data and fixed symbols to solution *)
		AddKnowns[ sol_ ] := Sort @ Join[ trivialSymbols, fixedSymbols, sol ];
			
		solutions = 
      DeleteDuplicates[ #, GSEQ[ MultiplicativeGaugeMatrix[symmetries] ] ]& @*
      ReverseSortBy[Count[1] @* Values] /@ (* Prefer solutions with highest number of 1's *)
			Table[
				autEqns = 
          AddOptions[opts][AutomorphismEquations][ cat, perm, u ] //
          ReplaceAll[ Dispatch @ Join[ trivialSymbols, fixedSymbols ] ] //
          TEL;

        If[
          MemberQ[False] @ autEqns,
          { },

          reducedSystem = 
            ( # == 0 ) & /@
            AddOptions[opts][ReduceBinomialSystem][ autEqns, GetVariables[ autEqns, u ] ]["Polynomials"];
					
					Which[ 
						MemberQ[False] @ reducedSystem,
							{},
						reducedSystem === {},
							AddKnowns /@ { {} },
						True,
							AddKnowns /@ 
							AddOptions[opts][SolveBinomialSystem][ 
								reducedSystem, 
								GetVariables[ reducedSystem, u ], 
								z, 
								"NonSingular" -> True 
							]
					]
        ]
        ,	
				{ perm, FRAuth } 
			];
    
		Flatten[
			Table[ { FRAuth[[i]], # }& /@ solutions[[i]], { i, Length @ FRAuth }  ], 
			1
		]
	];

PackageExport["FCA"]

FCA::usage =
  "Shorthand for FusionCategoryAutomorphisms.";

FCA = FusionCategoryAutomorphisms;

Options[AutomorphismEquations] = 
	{ "Type" -> { "Braided", "Pivotal" } };

(* TODO: Add equations for pivotal symbols *)	
AutomorphismEquations[ cat_, perm_, g_, opts:OptionsPattern[] ] := 
	Module[{ring, permute, transform, symbols, symbolsValues, bq, pq },
		bq = BraidedQ[cat] && MemberQ["Braided"] @ OptionValue["Type"];
		pq = PivotalQ[cat] && MemberQ["Pivotal"] @ OptionValue["Type"];

		ring = FusionRing @ cat;
		
		permute = 
			If[
				perm === Range @ Rank @ cat,
				Identity,
				ReplaceAll[ 
					If[ pq,  Append[ \[ScriptD][a_] :> \[ScriptD][ perm[[a]] ] ], Identity ] @ 
					If[ bq,  Append[ R[a_,b_,c_] :> R[ perm[[a]], perm[[b]], perm[[c]] ] ], Identity ] @ 
					{ 
						g[a_,b_,c_] :> g[ perm[[a]], perm[[b]], perm[[c]] ],
						F[a_,b_,c_,d_,e_,f_] :> F[ perm[[a]], perm[[b]], perm[[c]], perm[[d]], perm[[e]], perm[[f]] ]
					}
				]
			];
		
		transform = 
			ReplaceAll[ 
				If[ pq, Append[ \[ScriptD][i_] :> permute @ \[ScriptD][i] ], Identity ] @
				If[ bq, Append[ R[i__] :> permute @  GaugeTransform[g] @ R[i] ], Identity ] @
				{ 
					g[i__] :> permute @ g[i], 
					F[i__] :> permute @ GaugeTransform[g] @ F[i]
				}
			];
			
		symbols = 
			Join[
				FSymbols @ ring,
				If[ bq, RSymbols @ ring, {} ],
				If[ pq, Array[ \[ScriptD], Rank @ ring ], {} ]
			];

		symbolsValues = 
			Dispatch @
			Join[
				FSymbols @ cat, 
				If[ bq, RSymbols @ cat, {} ], 
				If[ pq, QuantumDimensions @ cat, {} ]
			];
		
		TrimEquationList[
			Thread[ symbols == transform @ symbols ]/.symbolsValues
		]
	]



cayleyTable[ autData_, u_ ] := 
	Module[{ groupedData, permMT, g, permute, autProduct, symmetries, prod, equivalentQ },
		(* Group autos by permutation *)
		(*
		groupedData = GroupBy[ autData, First ];
		
		permMT = 
			Transpose @ (* We take the left action as default *)
			With[ 
				{ perms = Keys @ groupedData }, 
				Table[ 
					First @ 
					FirstPosition[ perms, PermutationProduct[ p1, p2 ] ],
					{ p1, perms },
					{ p2, perms }
				]
			];
			*)
			
		permute[p_][ u[a_,b_,c_] ] := u[ p[[a]], p[[b]], p[[c]] ];
		
		autProduct[ a1_, a2_ ] :=
			Module[ { 
				ip = InversePermutation @ First @ a1,
				u1 = Last @ a1,
				u2 = Last @ a2,
				a, b, c
				},
				{
					PermutationProduct[ First @ a2, First @ a1 ], 
					Table[
						{ a, b, c } = labels;
						u[ a, b, c ] -> ( u[ a, b, c ] /. u1 ) * ( permute[ip][ u[ a, b, c ] ] /. u2 ),
						{ labels, List @@@ Keys @ u1 }
					]
				}
			];
		
		(* Define equivalence between two group elements: 
			 - permutations must match 
			 - gauge transforms must only be equivalent 
		*)
		symmetries =
			With[ { lb = List @@@ Keys @ autData[[1,2]] },
				<|
					"Transforms" -> ( (u[##] -> u[##] * (g[#1] g[#2]/g[#3]))& @@@ lb ),
					"Symbols" -> {g}
				|>
			];
		
		equivalentQ[ a1_, a2_ ] := 
			First[a1] == First[a2] && 
			GSEQ[symmetries][ Last @ a1, Last @ a2 ];
			
		Table[ 
			prod = autProduct[ a1, a2 ];
			First @ 
			FirstPosition[ autData, el_ /; equivalentQ[ el, prod ], None, {1}, Heads -> False ]
			,
			{ a1, autData }, 
			{ a2, autData }
		]
		
	]
