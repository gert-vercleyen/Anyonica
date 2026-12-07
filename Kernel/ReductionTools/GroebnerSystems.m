(* Mathematica Source File *)
(* Created by the Wolfram Language Plugin for IntelliJ, see http://wlplugin.halirutan.de/ *)
(* :Author: gertvercleyen *)
(* :Date: 2023-04-05 *)

Package["Anyonica`"]


PackageExport["ParallelGroebnerBasis"]

ParallelGroebnerBasis::usage =
"ParallelGroebnerBasis[pols,vars] calculates Groebner bases with different permutations of the variables on different kernels and returns the "<>
"first result found.";

Options[ ParallelGroebnerBasis ] :=
Options[ GroebnerBasis ];

ParallelGroebnerBasis[ pols_, vars_, opts:OptionsPattern[] ] :=
Module[ { Groebner, varsLists, basis },
  Quiet[
    LaunchKernels[];

    varsLists =
    If[
      (* More orders than kernels *)
      Length[vars]! > $KernelCount,
      (* THEN: take random permutations *)
      SeedRandom[1];
      Prepend[vars] @
      Table[ Permute[ vars, RandomPermutation[Length[vars]] ], { $KernelCount - 1 } ],
      (* ELSE: all permutations *)
      Permutations[ vars ]
    ];

    Groebner[ variables_ ] :=
    GroebnerBasis[ pols, variables, opts ];

    DistributeDefinitions[Groebner];

    basis =
    ParallelTry[
      Groebner, varsLists
    ];

    CloseKernels[]
    ,
    { LaunchKernels::nodef }
  ];

  basis
];

PackageExport["PGB"]

PGB::usage =
"Shorthand for ParallelGroebnerBasis.";

PGB =
ParallelGroebnerBasis;


PackageExport["IncrementalGroebnerBasis"]

IncrementalGroebnerBasis::usage =
"IncrementalGroebnerBasis[pols,vars] calculates Groebner basis by incrementally taking subsets of pols.";

Options[IncrementalGroebnerBasis] :=
  Join[
    {
      "SimplifyIntermediateResultsBy" -> RootReduce,
      "ReduceRoots" -> True,
      "ReducePowerSums" -> False,
      "Cutoff" -> .2,
      "Parallel" -> False,
      "GroebnerWeightFunction" -> PolynomialDegree
    },
    Options[GroebnerBasis]
  ];

IncrementalGroebnerBasis[ pols_, vars_, opts : OptionsPattern[] ] :=
Module[
  { cutoff, weight, ReduceSystem, Slice, RecursiveGroebner, parallelQ, Groebner,simplify },
  cutoff    = OptionValue["Cutoff"];
  weight    = OptionValue["GroebnerWeightFunction"];
  parallelQ = OptionValue["Parallel"];

  simplify =
    Composition[
      OptionValue["SimplifyIntermediateResultsBy"],
      If[
        OptionValue["ReduceRoots"] && MemberQ[ pols, _Root, Infinity ],
        SafeRootReduce,
        Identity
      ],
      If[
        OptionValue["ReducePowerSums"],
        PowerSumReduce,
        Identity
      ]
    ];

  Slice[ sys_, gb_ ] :=
    Join[
      gb,
      sys[[ ;; Ceiling[ Length[sys] * cutoff ] ]]
    ];

  Groebner =
    If[
      parallelQ,
      ParallelGroebnerBasis,
      GroebnerBasis
    ];

  ReduceSystem[ sys_, gb_ ] :=
    SortBy[ #, Function[ pol, weight[ pol, vars ] ] ] & @
    DeleteDuplicates @
    DeleteCases[0] @
    Map[
      simplify[ AddOptions[opts][PolynomialReduce][ #, gb, vars ][[2]] ]&,
      sys
    ];

  RecursiveGroebner[ sys_, gb_ ] :=
    If[
      sys === {},
      gb,
      With[{ newGB = simplify /@ AddOptions[ opts ][ Groebner ][ Slice[ sys, gb ], vars ] },
        RecursiveGroebner[ ReduceSystem[ sys, newGB ], newGB ]
      ]
    ];

  RecursiveGroebner[ simplify /@ pols, { } ]
];

PackageExport["IGB"]

IGB::usage =
  "Shorthand for IncrementalGroebnerBasis.";

IGB = IncrementalGroebnerBasis;


PackageScope["SolveGroebnerSystem"]

(* Construct solutions to the systems returned by the various GroebnerSystems functions *)
SolveGroebnerSystem[ system_Association, s_ ] :=
  Module[{
    basis         = system["GroebnerBasis"],
    assumptions   = Replace[ system["Assumptions"], None -> True ],
    rules         = system["Rules"],
    solutions
    },

    If[ basis === {1} || assumptions === False, Return @ { } ];

    solutions = 
      If[ 
        basis === {},
        { { } },
        MapAt[
          simplify,
          ToNumericRootIsolation @ 
          SolveUsingReduce[
            Thread[ basis == 0 ],
            GetVariables[ basis, s ]
          ],
        { All, All, 2 }
        ]
      ];

      Join @@ 
      Map[
        Function[ 
          sol,
          With[ { condition = ConditionsAt[ assumptions, Dispatch @ sol, s ] },
            If[ 
              condition === False,
              { },
              RestrictFamily[ rules /. Dispatch @ sol, condition, s ]
            ]
          ]
        ],
        solutions
      ]
  ];

PackageScope["ConditionsAt"]

(* True, False, or what is left of the assumptions if parameters remain.
   The conditions are tested one at a time and in order, stopping at the first that fails.
*)

ConditionsAt[ assumptions_, sol_, s_ ] := 
  Catch[
    And @@ 
    Map[ 
      Function[
        c,
        With[
          {
            value = 
              DecideCondition[ 
                Quiet @ Check[ c /. sol, False, { Power::infy, Infinity::indet } ],
                s
              ]
          },
          If[ value === False, Throw @ False, value ]
        ]
      ],
      DeleteDuplicates @ 
      Replace[ assumptions, { None -> {}, a_And :> List @@ a, a_ :> { a } } ]
    ]
  ];

(* The kernel can not decide x != 0 for a number that is zero without being written as 0.
   RootReduce can. An infinite or indeterminate difference means a zero denominator *)
DecideCondition[ cond : True | False, _ ] := cond;

DecideCondition[ cond_, s_ ] :=
  If[
    GetVariables[ cond, s ] =!= { },
    cond,
    cond /. HoldPattern[ Unequal[ a_, b_ ] ] :>
      With[ { d = Quiet @ RootReduce[ a - b ] },
        d =!= 0 && FreeQ[ d, DirectedInfinity | Indeterminate ]
      ]
  ];


PackageScope["RestrictFamily"]

RestrictFamily[ rules_, condition_, s_ ] :=
  Module[{ params, domain, reduced, branches, rulesFor },

    domain = condition /. rules;

    If[ domain === False, Return @ {} ];

    If[ domain === True, Return @ {rules} ];

    params = GetVariables[ Values @ rules, s ];
    
    reduced = 
      If[ 
        params === {},
        domain,
        Reduce[ 
          domain,
          params,
          Complexes,
          Backsubstitution -> True
        ]
      ];

    If[ reduced === False, Return @ {} ];

    If[ 
      !FreeQ[reduced,_Reduce] || reduced === $Failed, 
      reduced = domain 
    ];

    reduced = LogicalExpand[reduced];

    branches = 
      If[ 
        Head[reduced] === Or,
        List @@ reduced,
        {reduced}
      ];

    rulesFor[branch_] := 
      Module[{terms, bindings, substitution, residual },
        If[ 
          rules === { }, 
          Return @ 
          ConditionalExpression[ { }, branch ] 
        ];

        terms = 
          If[ 
            Head[branch] === And,
            List @@ branch,
            {branch}
          ];

        bindings = 
          Cases[ 
            terms,
            HoldPattern[ lhs_ == rhs_ ] :>
            Which[
              MemberQ[ params, lhs ], lhs -> rhs,
              MemberQ[ params, rhs ], rhs -> lhs,
              True, Nothing
            ]
          ];

        substitution = 
          Thread[ 
            params -> 
            FixedPoint[ 
              ReplaceAll[bindings], 
              params, 
              Length @ bindings
            ]
          ];

        residual = branch /. substitution;

        MapAt[ 
          ConditionalExpression[ # /. substitution, residual ]&,
          rules,
          {All,2}
        ]
      ];
      rulesFor /@ branches
  ];