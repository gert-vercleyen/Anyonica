(* Mathematica Source File *)
(* Created by the Wolfram Language Plugin for IntelliJ, see http://wlplugin.halirutan.de/ *)
(* :Author: gert *)
(* :Date: 2023-10-17 *)

Package["Anyonica`"]

(* This file contains functions that reduce systems of polynomials. Originally these could take either the form of a system of
   polynomial equations, or a list of polynomials but we will try to convert all functions to work with lists of polynomials.
   It is easy to convert between the two.

   Every function that reduces a system should have a standard output in the form of
   <|
      "Polynomials" -> list of polynomials after reduction,
      "Assumptions" -> logical expression that expresses assumptions on the variables,
      "Values"      -> list of rules mapping the original unknowns to expressions in terms of unknowns appearing in
                       the list of polynomials after reduction, or numbers if all polynomials have been solved for                 
      "Symbol"      -> the symbol used for the variables
   |>

   We should also use this as a standard input. 
   We can set up the polynomials with singly-indexed variables when we create such a system and 
   keep the old variables as keys of "Values"

   We call this the Standard System Data Structure (SSDS)

   Every function that reduces a system should also have 2 standard inputs for the system: either in SSDS form or just
   as a list of polynomials.


*)

(*
+---------------------------------------------------------------------------+
|                        REDUCTION OF ANY SYSTEM                            |
+---------------------------------------------------------------------------+
*)


Options[ReduceSystemRecursively] := 
  {
    "SortRulesBy" -> None
  };

(* 
    oracle: a function that returns True when an equation/polynomial can be used 
    to obtain info about the system
    toRules: a function that maps an equation/polynomial to a list of replacement rules 
   *)
ReduceSystemRecursively[ oracle_, toRules_ , system_] :=
  Module[ 
    { reduce  },

    SetAttributes[ reduce, Listable ];

    reduce[sys_] := 
      ReduceSystems[oracle,toRules,ruleWeight][sys];
   
    FixedPoint[ reduce, { system } ]
  ];
(*
ReduceSystems[ oracle_, toRules_, OptionsPattern[] ][ system_ ]
  Module[
    { rulesLists, sort,  },
    sort = 
      If[ OptionValue["SortRulesBy"] =!= None, SortBy[OptionValue["SortRulesBy"]], Identity ];

    (* Obtain all info using the oracle and construct lists of rules from this info *)
    (* The rules will be sorted by a weightfunction *)

    rulesLists = 
      Map[  
        toRules,
        Select[
          SystemPolynomials[system],
          TrueQ @* oracle
        ]
      ];

    (* Sort rules within lists of rules by complexity and remove clashing rules *)
      RemoveCircularRules[ SystemSymbol[system] ] @*
      sort @ 



  ]
*)


(* Here follows an attempt at an abstract function that reduces systems *)


(*  Remove circular rules from a list of rules
    ASSUMPTIONS: the variables must be indexed by a single integer!
 *)

(* The method removes too many rules though *)
RemoveCircularRules[ x_ ][ rules_ ] :=
  Module[{rulesLists, clashingQ},
   rulesLists = 
    Developer`ToPackedArray[
     Flatten @* Join /@
       Map[
        GetVariables[#,x] &,
        List @@@ rules,
        {2}
        ] /. x[i_] :> i
     ];
   
   clashingQ[i1_, i2_] :=
    ClashingRulesQ[rulesLists[[i1]], rulesLists[[i2]]];
   
   rules[[
     DeleteDuplicates[
      Range @ Length @ rulesLists,
      clashingQ
      ]
     ]]
   ];

ClashingRulesQ[ l1_, l2_ ] :=
  Or[
    First[l1] === First[l2], 
    MemberQ[ First @ l1] @ Rest[l2], 
    MemberQ[ First @ l2] @ Rest[l1]
  ];

(* Apply a set of rules to itself until all rules are as advanced as possible. 
  E.g. { x[1] -> x[2], x[2] -> x[3] } should become { x[1] -> x[3], x[2] -> x[3] }
 *)





(*
+---------------------------------------------------------------------------+
|                      REDUCTION OF BINOMIAL SYSTEM                         |
+---------------------------------------------------------------------------+
*)


(* Sometimes the smith decomposition is too heavy for a computer to carry out.
   If this is the case one can reduce the binomial system first using
   other methods 
 *)

(* TODO: convert functions to work with polynomials instead of equations *)
PackageExport["ReduceBinomialSystem"]

ReduceBinomialSystem::usage =
"ReduceBinomialSystem[binomials,vars] returns an association containing (1) a reduced set of polynomials under" <>
"the assumption none of the variables are 0, (2) a boolean expression encoding the assumptions on the variables, and (3) assignments of variables in terms of " <>
"those that appear in the reduced polynomials.";

ReduceBinomialSystem::wrongvarsformat =
"`1` should be a list of variables";

ReduceBinomialSystem::wrongeqnsformat =
"`1` should be a list of binomial equations";

Options[ReduceBinomialSystem] :=
  Join[
    Options[ ReduceBinSysHermite ],
    {
      "Method" -> "HermiteDecomposition"
    }
  ];


argCheck[ binEqns_, vars_ ] :=
  Which[
    !BinomialSystemQ[binEqns]
    ,
    Message[ ReduceBinomialSystem::wrongeqnsformat, binEqns ]; Abort[]
    ,
    Head[vars] =!= List
    ,
    Message[ ReduceBinomialSystem::wrongvarsformat, vars ]; Abort[]
  ];

ReduceBinomialSystem[ binomialEqns_, variables_, opts:OptionsPattern[] ] :=
(
  argCheck[ binomialEqns, variables ];
  Module[
    { eqns, vars, revertVars, x, procID, result, t },

    procID = 
      ToString @ Unique[];

    printlog["RBS:init", { procID, binomialEqns, variables, {opts} } ];
    
    { t, result } = 
      AbsoluteTiming[
        Which[ 
          binomialEqns === {} && variables === {}, 
            Return @ <| 
              "Polynomials" -> {},
              "Assumptions" -> True,
              "Values" -> {}
            |>,
          binomialEqns === {},
            Return @ <| 
              "Polynomials" -> {},
              "Assumptions" -> True,
              "Values" -> Thread[ variables -> variables ]
            |>,
          variables === { },
            If[ 
              MemberQ[False] @ binomialEqns
              ,
              Return @ <| 
                "Polynomials" -> 1,
                "Assumptions" -> True,
                "Values" -> {} 
              |>
              ,
              Return @ <| 
                "Polynomials" -> ToPolynomial /@ (Subtract @@@ TEL @ binomialEqns),
                "Assumptions" -> True,
                "Values" -> {} 
              |>
            ]
        ];

        { eqns, vars, revertVars } =
          SimplifyVariables[ ToProperBinomialEquation @ binomialEqns, variables, x ];

        If[
          OptionValue["Method"] === "HermiteDecomposition",
          AddOptions[opts][ReduceBinSysHermite][ eqns, vars ]/.revertVars,
          { eqns, equivs } = 
            Catch @
            FixedPoint[ 
              UpdateEquivalences[x], 
              { NormalForm @ ToProperBinomialEquation @ eqns, { } } 
            ] /. revertVars;
          
          If[ 
            MemberQ[False] @ eqns
            ,
            <|
              "Polynomials" -> {1},
              "Assumptions" -> {False},
              "Values" -> {}
            |>
            ,
            <|
              "Polynomials" -> ToPolynomial /@ (Subtract @@@ TEL @ eqns),
              "Assumptions" -> {True},
              "Values" -> equivs
            |>
          ]
        ]
      ];

    printlog[ "RBS:results", { procID, result, t  } ];

    result

  ]
);

Options[ReduceBinSysHermite] := 
  Join[
    Options[ ReduceSemiLinModZ ],
    { 
      "SimplifyIntermediateResultsBy" -> RootReduce,
      "ExternalEvaluation" -> None,
      "Session" -> None
    }
  ];

ReduceBinSysHermite::badopt = 
  "Option \"ExternalEvaluation\" should be either None or \"Julia\"."

ReduceBinSysHermite[ preEqns_, vars_, opts:OptionsPattern[] ] := 
  Module[ { eqns, simplify, session, invalidSys, semilinsys, procID, rhs, th,  newRHS, 
    u, h, mat, t, result, check, x, sess, ext, checkValidity, neweqns, newvars, revertvars,
    hnf, rank }, 

    procID   = ToString @ Unique[];
    check    = OptionValue["PreEqualCheck"];
    sess     = OptionValue["Session"];
    ext      = OptionValue["ExternalEvaluation"];
    simplify = OptionValue["SimplifyIntermediateResultsBy"]; 

    eqns = TEL @ Map[ simplify, preEqns ]; 


    { t, result } = 
    AbsoluteTiming[

      printlog["RBSVHD:init", { procID, eqns, vars } ]; 

      (* Check for trivial system *)
      If[ 
        eqns === {},
        Return @ <| "Polynomials" -> {}, "Assumptions" -> True, "Values" -> Thread[vars->vars] |>
      ];

      Catch[

      If[ 
        !MatchQ[ext, None | "Julia"], 
        Message[ ReduceBinSysHermite::badopt ]; Abort[]
      ];

      session = 
        If[ sess === None && ext === "Julia", StartExternalSession["Julia"], sess ];

      invalidSys = <| "Polynomials" -> {1}, "Assumptions" -> False, "Values" -> {} |>;

      checkValidity[ h_, rhs_ ] :=
        With[{ rank = First @ Dimensions @ h },
          If[ 
            rank =!= 0 && !MatchQ[ check /@ rhs[[ rank + 1 ;; ]] , { 1 ... } ],
            printlog["Gen:has_False", { procID, { h, rhs } } ];
            Throw @ invalidSys
          ]
        ];

      (* printlog["RBSVHDJ:init", { procID, Length @ equations, subsysSize } ];*)

      { neweqns, newvars, revertvars } =
        SimplifyVariables[ eqns, vars, x ];

      (*Transform the system to a matrix equation. This step is expensive 
        so best to do it only once*)
      semilinsys = 
        Catch[
          AddOptions[opts][BinToSemiLin][ neweqns, newvars, x ]
        ];
      
      If[ (* If system is inconsistent BinToSemiLin throws list with String as first arg *)
        TrueQ @ StringQ @ First @ semilinsys, 
        printlog["Gen:has_False", { procID, semilinsys } ];
        Throw @ invalidSys 
      ];
      
      { mat, rhs } = semilinsys;

      If[ 
        TrueQ[ MemberQ[ 0 ] @ Map[ check, rhs ] ], 
        printlog["Gen:has_False", { procID, { mat, rhs } } ];
        Throw @ invalidSys 
      ];
      
      hnf = 
        If[ 
          ext === "Julia", 
          JuliaHNFWithTransform[ session, # ]&, 
          SparseHermiteDecomposition
        ];

      printlog[ "RBSVHD:hermitestart", { procID, ext } ];

     { th, { u, h } } =  AbsoluteTiming @ hnf @ mat; 

      printlog[ "RBSVHD:hermitefinish", { procID, th, {u,h} } ];

      newRHS = PowerDot[ rhs, u ];

      rank  = Length @ Union @ SparseArray[h]["NonzeroPositions"][[;;,1]]; (* all zero-rows have been deleted from h *)

      h = h[[ ;; rank ]];

      checkValidity[ h, newRHS ];

      printlog[ "RBSVHD:reduction", { procID, rank } ];
      
      <| 
        "Polynomials" ->
          TPL @ ToPolynomial @ TEL @
          ( Thread[ PowerDot[ newvars, h ] == newRHS[[;;rank]] ]/.revertvars),
        "Assumptions" -> And @@ Thread[newvars != 0 ]/.revertvars,
        "Values" -> Thread[ newvars -> newvars ]/.revertvars
      |>
    ]
    ];

    printlog["Gen:results", {procID, result, t }];

    If[ sess == None && ext == "Julia", DeleteObject @ session ]; 

    result
    
  ];

FindEquivalences[ eqns_, x_ ] :=
  With[{ eqnVarPairs = { #, LinearVars[#,x], GetVariables[#,x] }& /@ eqns },
    DeleteDuplicates[
      DeleteCases[ eqnVarPairs, { _, { }, _ } ],
      IntersectingQ[  Last @ #1, Last @ #2 ]&
    ]
  ];

LinearVars[ eqn_, x_ ] :=
  With[{ powerVars = Cases[ eqn, Power[ a_, b_ ] /; Abs[b] > 1 :> a, Infinity ] },
    GetVariables[ eqn, x, powerVars ]
  ];

EquivalencesToRules[ equivs_, x_ ] :=
  EquivToRule[x] /@ equivs;

EquivToRule[x_][ { eqn_, linvars_, vars_ } ] :=
  With[{ var = First @ linvars },
    Solve[ eqn, var ][[1,1]]
  ];

UpdateEquivalences[x_][ { eqns_, equivs_ }] :=
  With[ { equivRules =  EquivToRule[x] /@ FindEquivalences[ eqns, x ] },
    {
      TEL @
      NormalForm @
      ToProperBinomialEquation @  (* This should not be necessary when only working with binomial equations, still the computer takes ages when I leave this function out*)
      ReplaceAll[ eqns, Dispatch[equivRules] ],
      Join[ equivs/.Dispatch[equivRules], equivRules ]
    }
  ];

SetAttributes[NormalForm,Listable];
NormalForm[True]    = True;
NormalForm[False]   = False;
NormalForm[ eqn_ ] := eqn[[2]] / eqn[[1]] == 1;


(*
+---------------------------------------------------------------------------+
|                 REDUCTION OF GENERAL SYSTEM VIA BINOMIALS                 |
+---------------------------------------------------------------------------+
*)

PackageExport["ReduceByBinomials"]

ReduceByBinomials::usage =
  "ReduceByBinomials[sumEqns,binomialEqns,vars,s] recursively reduces sumEqns using solutions to binomialEqns"<>
  " and expresses vars in terms of new variables, labeled by s, that appear in the reduced sumEqns.";

ReduceByBinomials::notlistofequations =
  "`1` is not a list of equations.";

ReduceByBinomials::notbinomialsystem =
  "`1` is not a list of binomial equations.";

ReduceByBinomials::notlistofvars =
  "`1` is not a list of variables.";

Options[ ReduceByBinomials ] :=
  Join[
    Options[ SolveBinomialSystem ],
    Options[ ReduceBinomialSystem ],
    { 
      "MaxNumberOfBinomialEquations" -> Infinity,
      "TrimUsingInvariants" -> False
    }
  ];

CheckArgs[ sumEqns_, binomialEqns_, vars_ ] :=
  Which[
    !ListOfEquationsQ[sumEqns]
    ,
    Message[ReduceByBinomials::notlistofequations, sumEqns ];
    Abort[]
    ,
    !BinomialSystemQ[binomialEqns]
    ,
    Message[ ReduceByBinomials::notbinomialsystem, binomialEqns ];
    Abort[]
    ,
    !ListQ[vars]
    ,
    Message[ ReduceByBinomials::notlistofvars, vars ];
    Abort[]
  ];

ReduceByBinomials[ sumEqns_, binomialEqns_, vars_, s_, opts:OptionsPattern[] ] :=
(
  CheckArgs[ sumEqns, binomialEqns, vars ];
  Module[{
    SolveRepeatedly, firstSystems, constraints, invertibleMatrices, polynomialConstraints, simplify,
    preEqCheck, procID, absTime, result, maxNBin, newBinEqns, newNonBinEqns, invars
    },
    invertibleMatrices    = OptionValue["InvertibleMatrices"];
    polynomialConstraints = OptionValue["PolynomialConstraints"];
    simplify              = OptionValue["SimplifyIntermediateResultsBy"];
    preEqCheck            = OptionValue["PreEqualCheck"];
    invars                = OptionValue["TrimUsingInvariants"];
    procID                = ToString[Unique[]];

    printlog["RBM:init", {procID, sumEqns, binomialEqns, vars, s, {opts}}];

    { absTime, result } =
    AbsoluteTiming[

      (* The last argument contains the invariants (or False), expressed in the variables
         that the binomial equations of that call are solved for *)
      SolveRepeatedly[ { {}, nonBinEqns_ }, _, _, prevSols_, _, _ ] :=
        Sow[ { nonBinEqns, prevSols } ];

      SolveRepeatedly[ { binEqns_, nonBinEqns_ }, variables_, s[i_], prevSols_, constr_, invs_ ] :=
        Module[ { updatedSystems },
          updatedSystems =
            AddOptions[opts][SolveAndUpdate][
              binEqns, nonBinEqns, constr, variables, s[i],
              "NonSingular"   -> True,
              "Symmetries"    -> None,  (* Symmetries are exhausted by first call. If not set to None, the original symmetries are used and an error occurs  *)
              "TrimUsingInvariants" -> invs (* The invariants from opts are still expressed in the original variables *)
            ];

          If[ updatedSystems === {}, Return @ {} ];

          Do[
            SolveRepeatedly[
              BinSplit[ sys["Equations"], BinomialEquationQ @* preEqCheck ],
              GetVariables[ Normal @ sys["Equations"], s[i] ] ,
              s[i+1],
              Normal @ prevSols /. sys["Solution"],
              sys["Constraints"],
              UpdateInvariants[ invs, sys["Solution"] ]
            ]
            ,
            { sys, updatedSystems }
          ]
        ];


      firstSystems = 
        AddOptions[opts][SolveAndUpdate][
          binomialEqns,
          sumEqns,
          { polynomialConstraints, invertibleMatrices },
          vars,
          s[1]
        ];

      If[ firstSystems === {}, Return @ {} ];

      Reap[
        Do[
          SolveRepeatedly[
            BinSplit[ sys["Equations"], BinomialEquationQ @* preEqCheck ],
            GetVariables[ Normal @ sys["Solution"], s[1] ],
            s[2],
            Normal @ sys["Solution"],
            sys["Constraints"],
            UpdateInvariants[ invars, sys["Solution"] ]
          ]
          ,
          { sys, firstSystems }
        ];
      ][[2]] /. ( s[_][i_] :> s[i] ) /. ( {x_List} :> x )
    ];

    printlog["RBM:solutions", {procID, result}];
    printlog["Gen:results", {procID, result, absTime}];

    result
  ]
);


PackageExport["RBB"]

RBB::usage =
  "Shorthand for ReduceByBinomials.";

RBB = ReduceByBinomials;


(* Expresses the invariants in terms of the variables that appear in the right hand sides of sol *)
UpdateInvariants[ False, _ ] :=
  False;

UpdateInvariants[ invars_, sol_ ] :=
  invars /. sol;


Options[SolveAndUpdate] := Options[ReduceByBinomials];

(* Solves binEqns, updates sumEqns and constraints and checks for validity.
  A list of triples { sumEqns_i, sol_i, constr_i } is returned
*)
SolveAndUpdate[ binEqns_, sumEqns_, constraints_, vars_, s_, opts:OptionsPattern[] ] :=
  Module[{ soln, solve, preEqCheck, simplify, simplifySolutions, procID, absTime, result, eqnSolConstr, notInvalidPos,
    newSoln, invars, invVals },
    simplify   = OptionValue["SimplifyIntermediateResultsBy"];
    preEqCheck = OptionValue["PreEqualCheck"];
    solve      = If[ OptionValue["NonSingular"], SNSBS, SBS ];
    procID     = ToString[ Unique[] ];
    invars     = OptionValue @ "TrimUsingInvariants";

    simplifySolutions =
      Function[
        solutions,
        If[
          solutions =!= {},
          MapAt[ simplify, solutions, { All, All, 2 } ],
          {}
        ]
      ];

    printlog[ "SAU:init", {procID, binEqns,sumEqns,vars,s,{opts}} ];

    { absTime, result } =
    AbsoluteTiming[
      (* Note that we simplify solutions first and then simplify sumEqns again. 
        This is to reduce memory pressure *)
      soln =
        Map[
          Dispatch,
          simplifySolutions @ 
          AddOptions[opts][solve][ binEqns, vars, s ]
        ];

      If[
        invars === False || Length[soln] === 1
        ,
        printlog["SAU:using_invariants", {procID,Length @ soln}];

        (* Solutions for which all invariants coincide, as expressions in the new variables,
           only differ by a gauge transform so we keep one of them *)
        invVals = preEqCheck[ invars /. # ]& /@ soln;

        newSoln = soln[[ DeleteDuplicatesBy[ Range @ Length @ soln, invVals[[#]]& ] ]];

        printlog["SAU:reduced_systems", {procID, Length @ newSoln }];
        ,
        newSoln = soln
      ];

      eqnSolConstr =
        Table[
          {
            TEL @ AddOptions[opts][UpdateAndCheck][ sumEqns, sol, Identity ],
            sol,
            AddOptions[opts][UpdateConstraints][ constraints, sol ]
          },
          { sol, newSoln }
        ];

      printlog["SAU:updated_sys", {procID, eqnSolConstr[[;;,1]], eqnSolConstr[[;;,3]] } ];

      notInvalidPos =
        Flatten @
        Position[
          eqnSolConstr,
          { e_, sl_, c_ } /;
          c =!= {False} && NotInvalidNonZeroSolutionQ[e,preEqCheck][sl],
          {1}
        ];

      If[
        Length[notInvalidPos] != Length[newSoln],
        printlog["SAU:invalid_positions", {procID, Complement[ Range @ Length @ newSoln, notInvalidPos ] } ]
      ];

      Table[
        <|
          "Equations"   -> eqnSolConstr[[i,1]],
          "Solution"    -> eqnSolConstr[[i,2]],
          "Constraints" -> eqnSolConstr[[i,3]]
        |>,
        { i, notInvalidPos }
      ]
    ];

    printlog["SAU:remainingsol", {procID,soln,result}];
    printlog["Gen:results", {procID,result,absTime}];

    result
  ];


Options[UpdateConstraints] =
  {
    "SimplifyIntermediateResultsBy" -> RootReduce,
    "PreEqualCheck" -> RootReduce 
  };

PackageScope["UpdateConstraints"]

UpdateConstraints[ { polConstr_, invertibleMatrices_ }, solution_, opts:OptionsPattern[] ] :=
Module[ { newPolConstr, newInvMats, simplify, preEqCheck },
  simplify   = OptionValue["SimplifyIntermediateResultsBy"];
  preEqCheck = OptionValue["PreEqualCheck"];

  newPolConstr =
    AddOptions[opts][UpdateAndCheck][ polConstr, solution, Identity ];

  If[ newPolConstr === { False }, Return @ { False } ];

  newInvMats =
    AddOptions[opts][UpdateAndCheck][ invertibleMatrices, solution, Det[#] != 0& ];

  If[ newInvMats === { False }, Return @ { False } ];

  {
    Select[ Not @* TrueQ @* preEqCheck ] @ newPolConstr,
    DeleteCases[ mat_/; TrueQ[ Det[mat] != 0 ] ] @ newInvMats
  }

];

PackageScope["UpdateInvertibleMatrices"]

UpdateInvertibleMatrices[ {}, _ ] :=
  {};

UpdateInvertibleMatrices[ mats_List, soln_ ] :=
  ( mats /. Dispatch[soln] ) //
  DeleteCases[ mat_/; TrueQ[Det[mat] != 0] ];

Options[ SimplestLinearRule ] =
  { "LinearReductionWeight" -> RationalWeight };

SimplestLinearRule[ pols_, s_, opts:OptionsPattern[] ] :=
  With[
    {
      cases =
      Cases[
        FindLinearRule[ #, s ]& /@ pols,
        r_/; Head[ r ] =!= Missing
      ],
      weightfn =
      OptionValue["LinearReductionWeight"]
    },

    If[
      cases === {},
      Return @ Missing[]
    ];

    MinimalBy[
      cases,
      weightfn[ (#[[2]])["Numerator"], (#[[2]])["Denominator"] ]&,
      1
    ][[1]]
  ];

RationalWeight[ num_, denom_ ] :=
  Which[
    MonomialQ[ num ] && MonomialQ[ denom ],
    { 0, LeafCount @ Cancel[num/denom] },
    MonomialQ[ denom ],
    { 1, LeafCount @ Cancel[num/denom] },
    True,
    { 2, LeafCount @ denom }
  ];


(*
+---------------------------------------------------------------------------+
|                     REDUCTION VIA LINEAR POLYNOMIALS                      |
+---------------------------------------------------------------------------+
*)

PackageExport["ReduceByLinearity"]

ReduceByLinearity::usage =
  "ReduceByLinearity[systems] reduces each system <| \"Polynomials\" -> pols, \"Assumptions\" -> prop, " <>
  "\"Rules\" -> rules, \"Parameter\" -> s |> of the list systems by solving the polynomials that are linear in " <>
  "one of the variables s[i] for that variable. It returns a list of systems of the same form in which no " <>
  "polynomial is linear in a variable. Nothing is assumed about the variables apart from prop.\n" <>
  "ReduceByLinearity[polList,s] does the same for the list of polynomials polList, assuming that none of the " <>
  "variables s[1], ..., s[n] are zero. The rules of the result give these variables in terms of the remaining ones.";

Options[ReduceByLinearity] =
  {
    "SimplifyIntermediateResultsBy"    -> RootReduce,
    "PreEqualCheck"                    -> RootReduce,
    "LinearReductionWeight"            -> RationalWeight,
    "MaxBranchesPerStep"               -> 16,
    "ReduceAssumptions"                -> True,
    "ReduceByLinearityMaxMemoryFactor" -> .9
  };


(* For legacy compatibility *)
ReduceByLinearity[ polList_List, s_Symbol, opts:OptionsPattern[] ] :=
  With[ { vars = GetVariables[ polList, s ] },
    ReduceByLinearity[
      {
        <|
          "Polynomials" -> polList,
          "Assumptions" -> And @@ ( # != 0 & /@ vars ),
          "Rules"       -> Thread[ vars -> vars ],
          "Parameter"   -> s
        |>
      },
      opts
    ]
  ];


ReduceByLinearity[ systems : { ___Association }, opts:OptionsPattern[] ] :=
  Module[ { procID, time, result },
    procID = ToString @ Unique[];

    printlog[ "RBL:init", { procID, systems, { opts } } ];

    { time, result } =
      AbsoluteTiming[
        Join @@ ( 
          AddOptions[opts][ReduceSystemByLinearity][ 
            #, 
            #["Parameter"]
          ]& /@ systems 
        )
      ];

    printlog[ "Gen:results", { procID, result, time } ];

    result
  ];

PackageExport["RBL"]

RBL::usage =
  "Shorthand for ReduceByLinearity.";

RBL = ReduceByLinearity;

(* Reduces one system. 
   The local functions work on a list { pols, nz, other, rules }, where
   * pols   are the polynomials that have to vanish,
   * nz     are polynomials that are known to be non-zero. The variables in this list are the non-zero variables,
   * other  is the part of the assumptions that is not of the form p != 0,
   * rules  give the variables that have been solved in terms of the remaining variables. 
*)
Options[ReduceSystemByLinearity] := 
  Options[ReduceByLinearity];

ReduceSystemByLinearity[ system_Association, s_, opts:OptionsPattern[] ] :=
  Module[
    { simplify, check, weight, reduceAssumptions, maxMemFactor,
      maxSplits, rootReduce, id, allVars, fRules, nz0, other0, pols0,
      Unreduced, Vars, NonZeroVars, PolForm, Simplified, ToPol, 
      RemoveContent, ContentVars, NonZeroPols, SplitAssumptions, 
      StripNonZeroFactors, NonZeroQ, LinearRules, LinearPols,
      ChooseRule, SelectRules, SplitCase, UpdateSystem, SafeUpdate, InvalidQ, 
      RecursiveReduce, ToSystem, CR
    },

    (* For simplicity*)
    CR = CoefficientRules;
    OV = OptionValue;

    simplify          = OptionValue["SimplifyIntermediateResultsBy"];
    check             = OptionValue["PreEqualCheck"];
    weight            = OptionValue["LinearReductionWeight"];
    reduceAssumptions = OptionValue["ReduceAssumptions"];
    maxMemFactor      = OptionValue["ReduceByLinearityMaxMemoryFactor"];

    (* For simplicity*)
    CR = CoefficientRules;

    (* k denominators that may be zero give 2^k cases, 
       so one step takes at most Log2 of the cap *)
    maxSplits = Max[ 0, Floor @ Log2 @ OptionValue @ "MaxBranchesPerStep"];

    rootReduce = 
      If[ 
        simplify === RootReduce && MemberQ[ system["Polynomials"], _Root, Infinity ],
        SafeRootReduce,
        Identity
      ];

    id     := ToString @ Unique[];
    fRules  = system["Rules"];
    allVars = GetVariables[ { system["Polynomials"], system["Assumptions"] }, s ];

    Vars[ expr_ ] := GetVariables[ expr, s ];

    NonZeroVars[ nz_ ] := Cases[ nz, _s ];

    PolForm = Expand @* Numerator @* Cancel @* Together;

    Simplified[ pol_ ] := 
      With[ { new = rootReduce @ simplify @ pol },
        If[ NumericQ @ new && TrueQ[check @ new == 0], 0, new ]
      ];
    
    ToPol = Simplified @* PolForm;

    (* Divide pol by last coeff and nonzero vars that all terms share *)
    RemoveContent[ pol_, nzVars_List ] := 
      With[ { vars = Vars @ pol },
        If[ 
          vars === { },
          pol,
          With[ 
            { cr = CR[ pol, vars ] },
            { minExps = 
                ( Min /@ Transpose @ Keys @ cr ) *
                Boole[ MemberQ[ nzVars, # ]& /@ vars ] 
            },
            Expand @ Cancel[ pol / ( cr[[ -1, 2 ]] * Times @@ (vars^minExps) ) ]
          ]
        ]
      ];

    (* Vars that divide all terms of pol *)
    ContentVars[ pol_ ] := 
      With[ { vars = Vars @ pol },
        If[ 
          vars === { },
          { },
          Pick[ 
            vars,
            Positive[ Min /@ Transpose @ Keys @ CR[ pol, vars ] ]
          ]
        ]
      ];

    (* The non-zero expressions exprs as a list of non-zero polynomials. 
       A monomial times a polynomial is non-zero if and only if its variables 
       and the polynomial are non-zero, so the variables are split off. 
       Numbers are removed, except 0, which means the assumptions cannot hold *)
    NonZeroPols[ exprs_List ] := 
      DeleteDuplicates @ 
      DeleteCases[ n_?NumericQ /; check[n] =!= 0 ] @ 
      Flatten[ 
        { ContentVars @ #, RemoveContent[ #, Vars @ # ] } & /@
        ( ToPol /@ exprs)
      ];
    
    (* 
      { 
        expressions that prop declares to be non-zero, 
        conjunction of the conjuncts of prop of any other form 
      } 
    *)
    SplitAssumptions[ prop_ ] :=
      With[ { conjuncts = If[ Head[ prop ] === And, List @@ prop, { prop } ] },
        {
          Subtract @@@ Cases[ conjuncts, HoldPattern[ Unequal[ _, _ ] ] ],
          And @@ DeleteCases[ conjuncts, HoldPattern[ Unequal[ _, _ ] ] ]
        }
      ];

    (* pol without the factors that it has in common with the non-zero polynomials nz. 
      A common divisor of pol and a non-zero polynomial cannot vanish *)
    StripNonZeroFactors[ pol_, nz_List ] :=
      With[
        { vars = Vars @ pol },
        { nzPols = Select[ DeleteCases[ nz, _s ], IntersectingQ[ vars, Vars @ # ]& ] },
        FixedPoint[
          Function[ p, Fold[ Cancel[ #1 / PolynomialGCD[ #1, #2 ] ]&, p, nzPols ] ],
          RemoveContent[ pol, NonZeroVars @ nz ]
        ]
      ];

    NonZeroQ[ pol_, nz_List ] :=
      With[ { rest = StripNonZeroFactors[ pol, nz ] },
        NumericQ[ rest ] && check[ rest ] =!= 0
      ];

    (* The ways to solve pol for one of its variables x in which it is linear: 
       a list of { key, x, a, b } with pol == a x + b. 
       Rules with a small key come first. 
       The key is { 0, weight } if the denominator a is trivially non-zero, 
       i.e. a number or a monomial in non-zero variables, 
       and { 1, weight } otherwise *)

    LinearRules[ pol_, vars_, nzVars_ ] := 
      SortBy[ 
        Function[ x,
          With[ 
            { a = Coefficient[ pol, x ], b = Coefficient[ pol, x, 0 ] },
            { 
              { Boole[ !NumericQ @ RemoveContent[ a, nzVars ] ], weight[ -b, a ] },
              x, a, b
            }
          ]
        ] /@ Pick[ vars, Exponent[ pol, # ]& /@ vars, 1 ]
        ,
        First
      ];

    (* { key of its first rule, position, variables, rules } 
      for each polynomial that is linear in a variable, ordered by key *)
    LinearPols[ pols_, nzVars_ ] :=
      SortBy[ 
        Cases[ 
          MapIndexed[ 
            With[ 
              { vars = Vars @ #1 },
              { LinearRules[ #1, vars, nzVars ], First @ #2, vars }
            ]&,
            pols
          ],
          { rules : { __ }, pos_, vs_ } :> { rules[[ 1, 1 ]], pos, vs, rules }
        ]
        ,
        First
      ];

    (* The rule that is used for a polynomial, 
       given its entry in the result of LinearPols: 
       { type, position, x, a, b }. The type is
       "NonZero"  if the denominator a is known to be non-zero,
       "Deduced"  if a is non-zero because b is: a x + b == 0 and a == 0 would give b == 0,
       "Split"    if both a != 0 and a == 0 have to be considered *)
      ChooseRule[ { { 0, _  }, pos_, _, rules_ }, _ ] := 
        Join[ { "NonZero", pos }, Rest @ First @ rules ];

      ChooseRule[ { _, pos_, _, rules_ }, nz_ ] := 
        FirstCase[ 
          rules,
          { _, x_, a_, b_ } /; NonZeroQ[ a, nz ] :> { "NonZero", pos, x, a, b },
          FirstCase[ 
            rules, 
            { _, x_, a_, b_ } /; NonZeroQ[ b, nz ] :> { "Deduced", pos, x, a, b },
            Join[ { "Split", pos }, Rest @ First @ rules ]
          ]
        ];
      
    (* The rules of one step: polynomials with pairwise disjoint variables, 
       each with the rule that solves it. 
       The number of rules without a case distinction is not limited. 
       Rules of type "Split" are taken until there are maxSplits of them. 
       If there is nothing else to do, one rule of type "Split" is taken 
       whatever maxSplits is *)
    
    SelectRules[ pols_, nz_ ] := 
      Module[{ lps, usedVars, chosen, nSplits, firstSplit, rule },
        usedVars   = { };
        chosen     = { };
        nSplits    = 0;
        firstSplit = None;

        lps = LinearPols[ pols, NonZeroVars @ nz ];

        (* As long as some denominators are trivially non-zero only 
           those rules are used. A case distinction in the same step 
           would repeat their substitutions in every case *)
        
        If[ 
          lps =!= { } && lps[[ 1, 1, 1 ]] === 0,
          lps = TakeWhile[ lps, #[[ 1, 1 ]] === 0 & ]
        ];

        Do[
          If[ IntersectingQ[ usedVars, lp[[3]] ], Continue[] ];
          rule = ChooseRule[ lp, nz ];
          If[ 
            First @ rule === "Split" && nSplits >= maxSplits,
            firstSplit = rule; Break[]
          ];
          If[ First @ rule === "Split", nSplits++ ];
          
          AppendTo[ chosen, rule ]; (* TODO: EEEUW UGLY UGLY UGLY *)
          usedVars = Join[ usedVars, lp[[3]] ],
          { lp, lps }
        ];

        If[ chosen === { } && firstSplit =!= None, { firstSplit }, chosen ]
      ];

      (* Case n of the 2^k cases for the k rules of type "Split": 
      { rules with a != 0, rules with a == 0 }. 
      The binary digits of n mark the denominators that are zero, 
      so in case 0 no denominator is zero *)
    SplitCase[ chosen_, n_ ] :=
      With[
        { splits = Cases[ chosen, { "Split", __ } ] },
        { zero = Pick[ splits, Rest @ IntegerDigits[ n + 2^Length[ splits ], 2 ], 1 ] },
        { Complement[ chosen, zero ], zero }
      ];

    (* The system for one case. 
       The polynomials of all rules leave the system: 
      a x + b is solved for x if a != 0, and it is replaced by a and b if a == 0 
    *)
    UpdateSystem[ { pols_, nz_, other_, rules_ }, { solved_, zero_ } ] :=
      Module[ { subst, dispatch, zeroDens, modZero, otherParts, newNZ, nzVars, UpdatePol, newPols },
        subst    = ( #[[3]] -> Cancel[ -#[[5]] / #[[4]] ] )& /@ solved;
        dispatch = If[ subst === { }, { }, Dispatch @ subst ];

        (* If a is zero then a without its non-zero factors is zero as well *)
        zeroDens = Simplified @ StripNonZeroFactors[ #[[4]], nz ]& /@ zero;

        (* Remainder modulo the denominators that are zero. 
           These have no variables in common, so they form a
           Groebner basis and the remainder is unique *)
        modZero =
          If[
            zero === { },
            Identity,
            Expand @ PolynomialReduce[ #, zeroDens, allVars ][[2]] &
          ];

        otherParts = SplitAssumptions[ other /. dispatch ];

        newNZ =
          NonZeroPols[
            modZero /@ PolForm /@
            Join[
              nz /. dispatch,
              Cases[ solved, { "Deduced" | "Split", _, _, a_, _ } :> a ],
              First @ otherParts
            ]
          ];

        nzVars = NonZeroVars @ newNZ;

        (* Polynomials that are not changed by the rules keep their form *)
        UpdatePol[ pol_ ] :=
          With[
            { subs = pol /. dispatch },
            { new = modZero @ If[ subs === pol, pol, PolForm @ subs ] },
            If[ new === pol, pol, RemoveContent[ Simplified @ new, nzVars ] ]
          ];

        newPols =
          TrimPolynomialList @
          Join[
            UpdatePol /@ Delete[ pols, List /@ Join[ solved, zero ][[ ;;, 2 ]] ],
            RemoveContent[ Simplified @ modZero @ StripNonZeroFactors[ #[[5]], nz ], nzVars ]& /@ zero,
            RemoveContent[ #, nzVars ]& /@ zeroDens
          ];

        (* Variables that are non-zero in this case only can now be divided out as well *)
        If[
          !SubsetQ[ NonZeroVars @ nz, nzVars ],
          newPols = TrimPolynomialList[ RemoveContent[ #, nzVars ]& /@ newPols ]
        ];

        {
          newPols,
          newNZ,
          Last @ otherParts,
          Join[ 
            Thread[ 
              Keys @ rules -> 
              Together[ Values @ rules /. dispatch ] 
            ], 
            subst 
          ]
        }
      ]; 

    SafeUpdate[ sys : { pols_, nz_, other_, rules_ }, case : { solved_, zero_ } ] :=
      MemoryConstrained[
        UpdateSystem[ sys, case ],
        Floor[ MemoryAvailable[] * maxMemFactor ],
        printlog[ "RBL:memory_overflow", { id } ];
        Unreduced @
        {
          Join[ pols, Cases[ zero, { _, _, _, a_, _ } :> a ] ],
          Join[ nz, Cases[ solved, { "Deduced" | "Split", _, _, a_, _ } :> a ] ],
          other,
          rules
        }
      ];

      (* True if it is certain that the system has no solutions *)
    InvalidQ[ { pols_, nz_, other_, _ } ] :=
      Or[
        other === False,
        MemberQ[ nz, 0 ],
        MemberQ[ pols, _?NumericQ ],
        IntersectingQ[ pols, nz ]
      ];

    RecursiveReduce[ Unreduced[ sys_ ] ] := { sys };

    RecursiveReduce[ sys : { pols_, nz_, _, _ } ] :=
      If[
        InvalidQ @ sys
        ,
        printlog[ "RBL:no_solutions", { id } ];
        { }
        ,
        With[ { chosen = SelectRules[ pols, nz ] },
          If[
            chosen === { }
            ,
            printlog[ "RBL:no_rules_left", { id } ];
            { sys }
            ,
            printlog[ "RBL:rules", { id, chosen, Count[ chosen, { "Split", __ } ] } ];
            Join @@
            Table[
              RecursiveReduce @ SafeUpdate[ sys, SplitCase[ chosen, n ] ],
              { n, 0, 2^Count[ chosen, { "Split", __ } ] - 1 }
            ]
          ]
        ]
      ];
    
    ToSystem[ { pols_, nz_, other_, rules_ } ] :=
      With[
        {
          assumptions = ( And @@ ( # != 0 & /@ nz ) ) && other,
          dispatch    = If[ rules === { }, { }, Dispatch @ rules ]
        },
        {
          reduced =
            If[
              TrueQ @ reduceAssumptions,
              LogicalExpand @ Reduce[ assumptions, Backsubstitution -> True ],
              assumptions
            ]
        },
        If[
          reduced === False,
          { },
          {
            <|
              "Polynomials" -> pols,
              "Assumptions" -> reduced,
              "Rules"       -> Thread[ Keys @ fRules -> simplify /@ ( Values @ fRules /. dispatch ) ],
              "Parameter"   -> s
            |>
          }
        ]
      ];

    { nz0, other0 } = SplitAssumptions[ And @@ Flatten @ { system["Assumptions"] } ];
    nz0   = NonZeroPols @ nz0;
    pols0 = 
      TrimPolynomialList[ 
        RemoveContent[ ToPol @ #, NonZeroVars @ nz0 ]& /@ system["Polynomials"] 
      ];

    Join @@
    Map[
      ToSystem,
      Block[ { $RecursionLimit = Infinity },
        RecursiveReduce @ { pols0, nz0, other0, { } }
      ]
    ]

  ];



(*
PackageExport["ReduceByLinearity"]

ReduceByLinearity::usage =
  "ReduceByLinearity[polList,s] reduces polList by using polynomials in polList that are linear in one of the "<>
  "variables labeled by s. It assumes none of the variables s[1], ..., s[n] are zero but uses no other assumptions";

Options[ReduceByLinearity] :=
  Join[
    {
      "SimplifyIntermediateResultsBy" -> RootReduce,
      "ReduceByLinearityMaxMemoryFactor" -> .9,
      "PreEqualCheck" -> RootReduce
    },
    Options[SimplestLinearRule]
  ];

(*ReduceByLinearity[ { } , _, ___ ] :=
  <| "Polynomials" -> {}, "Assumptions" -> True, "Rules" -> { } |>;*)


ReduceByLinearity[ polList_List, s_, opts:OptionsPattern[] ] :=
  Module[
    {
      check, ToPol, vars, RCF, InvalidPolSystem, UpdateSystem, RecursiveReduce, time, result, procID, id, RatRule,
      ReduceSystem, AddNonZeroPols, simplify, rootReduce, MonQ, PolRest, maxMemFactor, NonZeroByFactorsQ
    },
    maxMemFactor = OptionValue["ReduceByLinearityMaxMemoryFactor"];
    simplify     = OptionValue["SimplifyIntermediateResultsBy"];
    check        = OptionValue["PreEqualCheck"];
    
    procID = ToString @ Unique[];
    id    := ToString @ Unique[];
    vars   = GetVariables[ polList, s ];
    RCF    = RemoveCommonFactors[ #, s ]&;

    rootReduce = (* TODO: might want to give user the option to turn this off *)
      If[
        MemberQ[ polList, _Root, Infinity ],
        SafeRootReduce,
        Identity
      ];

    (* We need to store the numerator and denominator of rational functions separately because
      because Mathematica automatically cancels common factors.
      RatRule converts the target of the linear rule to an actual rational function. *)
    RatRule[ Missing[] ] := Missing[];

    RatRule[ a_ -> b_Association ] :=
      a -> Cancel[ b["Numerator"] / b["Denominator"] ];

    ToPol =
      RCF @* rootReduce @* simplify @* Expand @* Numerator @* Cancel @* Together;

    MonQ[ pol_ ] :=
      Length[ MonomialList[ pol ] ] === 1;

    PolRest[ pol_, ps_ ] :=
      RCF @ PolynomialReduce[ pol, ps, vars ][[2]];

    (* It is assumed that none of the variables are 0 *)
    InvalidPolSystem[ pols_, nonZeroPols_, rules_  ] :=
      With[
        {
          polProblem = (* note that all zeros are assumed to be removed from pols *)
            FirstCase[ pols, p_ /;  MonQ[p] || MemberQ[p] @ nonZeroPols ],
          nonZeroPolProblem = MemberQ[0] @ nonZeroPols,
          ruleProblem = MemberQ[0] @ rules[[;;, 2]]
        },
        Which[
          !MissingQ[ polProblem ]
          ,
          printlog["RBL:pol_problem", { id , polProblem, pols } ];
          True
          ,
          nonZeroPolProblem
          ,
          printlog["RBL:non_zero_pol_problem"];
          True
          ,
          ruleProblem
          ,
          printlog["RBL:rule_problem", { id, rules } ];
          True
          ,
          (* ELSE: no problem *)
          True
          ,
          False
        ]
      ];

    UpdateSystem[ pols_, nonZeroPols_, knownRules_, rule_ ] :=
      MemoryConstrained[
        {
          TrimPolynomialList @ Map[ ToPol, pols /. rule ],
          DeleteCases[ ToPol /@ (nonZeroPols /. rule), c_?NumericQ /; check[c] =!= 0 ],
          Append[rule] @ Expand[ knownRules/.rule ]
        }
        ,
        Floor[ MemoryAvailable[] * maxMemFactor ]
        ,
        Sow[ { pols, nonZeroPols, knownRules } ];
        $Aborted
      ];

    ReduceSystem[ pols_, nonZeroPols_, rules_, pol_ ] :=
      MemoryConstrained[
        {
          TrimPolynomialList @ Map[ RCF[PolRest[ #, pol ]]&, pols ],
          nonZeroPols,
          rules
        }
        ,
        Floor[ MemoryAvailable[] * maxMemFactor ]
        ,
        Sow[ { pols, nonZeroPols, rules } ];
        $Aborted
      ];

    AppendAtFirst[x_][l_List] := 
      { Append[x] @ l[[1]], l[[2]], l[[3]] };

    (* Add denominators appearing in the rules to the set of nonzero pols *)
    AddNonZeroPols[ pols_, nonZeroPols_, rules_ ] :=
    With[
      {
        denominators =
        Denominator @* Cancel @* Together /@
        rules[[;;,2]]
      },
      <|
        "Polynomials" ->  DeleteDuplicates @ Map[ Expand, pols ],
        "Assumptions" ->
          LogicalExpand @
          Reduce[
            Thread[
              Union[
                Map[ RCF, Join[ nonZeroPols, denominators ] ],
                GetVariables[ polList, s ]/.rules
              ] != 0
            ],
            Backsubstitution -> True
          ],
        "Rules" -> SortBy[First] @ rules
      |>
    ];

    (* True if pol is a monomial times factors of the polynomials in nzps *)
    NonZeroByFactorsQ[ pol_, nzps_List ] :=
      With[
        { nonNumNzps = DeleteCases[ nzps, _?NumericQ ] },
        {
        rest =
          FixedPoint[
            Function[ 
              p, 
              Fold[ 
                Cancel[ #1 / PolynomialGCD[ #1, #2 ] ]&, 
                p,
                nonNumNzps 
              ]
            ],
            pol
          ]
        },
        rest =!= 0 && MonQ[ rest ]
      ];

    RecursiveReduce[$Aborted] =
    $Aborted;

    RecursiveReduce[
      ps_,    (* Polynomials:                        *)
      nzps_,  (* Non-zero polynomials: initially { } *)
      rs_     (* Substitution rules:   initially { } *)
    ] :=
    Catch[

      If[ InvalidPolSystem[ ps, nzps, rs ], Throw @ Null ];

      With[
        { lRule = AddOptions[opts][SimplestLinearRule][ ps, s ] },
        { denom = If[ MissingQ @ lRule, Missing[], RCF @ lRule[[2]]["Denominator"] ] },

        printlog["RBL:simplest_rule", { id, lRule, s } ];

        If[ (* No linear rules in system *)
          MissingQ @ lRule
          ,
          printlog["RBL:no_rules_left", { id } ];
          Sow[ { ps, nzps, rs } ];
          Throw @ Null
        ];

        If[ (* Denominator in rule isn't zero *)
          NonZeroByFactorsQ[ denom, nzps ]
          ,
          printlog[ "RBL:nonzero_denominator", { id, lRule } ];
          RecursiveReduce @@
          UpdateSystem[ ps, nzps, rs, RatRule @ lRule ];
          Throw @ Null
        ];

        (* Denominator in rule contains sum. *)

        (* ASSUME DENOMINATOR != 0 *)
        printlog[ "RBL:assuming_nonzero_denominator", { id, lRule } ];
        RecursiveReduce @@
        UpdateSystem[ ps, Append[ denom ] @  nzps, rs, RatRule @ lRule ];

        (* ASSUME DENOMINATOR == 0 *)
        printlog[ "RBL:reduction", { id, denom, s } ];
        RecursiveReduce @@ AppendAtFirst[denom] @ ReduceSystem[ ps, nzps, rs, denom ]
      ]
    ];

    printlog["RBL:init", { procID, polList, s, { opts } } ];

    { time, result } =
    AbsoluteTiming @
    Block[ { $RecursionLimit = Infinity },
      AddNonZeroPols @@@
      DeleteCases[
        Reap[ 
          RecursiveReduce[ 
            RCF /@ polList, 
            GetVariables[polList,s], 
            { } 
          ] 
        ][[2]] /. {{x__}} :> {x},
        { { 1 }, { }, { } }
      ]
    ];

    printlog["Gen:results", { procID, result, time } ];

    result

  ];

PackageExport["RBL"]

RBL::usage =
  "Shorthand for ReduceByLinearity.";

RBL = ReduceByLinearity;


FindLinearRule[ pol_, s_ ] :=
  Module[{ nonLinVars, linVars, var },
    nonLinVars =
    Cases[ { pol }, Power[ s[i__], _ ] :> s[i], { 1, 5 } ] // DeleteDuplicates;

    linVars =
    Tally @
    Cases[
      pol,
      s[i__] /; FreeQ[s[i]] @ nonLinVars,
      Infinity
    ];

    If[
      linVars === {},
      Return @ Missing[],
      var =
      MinimalBy[ linVars, Last, 1 ][[1,1]];
      Collect[ pol, var ] /. a_. * var + b_ : 0 :> var -> <| "Denominator" -> a, "Numerator" -> -b |>
    ]
  ];


*)
(*
+---------------------------------------------------------------------------+
|                        REDUCING VIA TRIVIALITIES                          |
+---------------------------------------------------------------------------+
*)

PackageExport["ReduceTrivialities"]

ReduceTrivialities::usage =
"ReduceTrivialities[eqnList,vars] reduces eqnList recursively by using trivial equalities in eqnList.";

Options[ReduceTrivialities] =
{
  "SimplifyBy" -> Identity,
  "Parameters" -> {}
};

ReduceTrivialities[ eqnsList_?ListOfEquationsQ, vars_, OptionsPattern[] ] :=
Module[ { newEqns, newVars, revertVars, s, newSystem, simplify },
  simplify =
  OptionValue["SimplifyBy"];
  { newEqns, newVars, revertVars } =
    SimplifyVariables[ eqnsList, vars, s ];

  newSystem =
    UpdateSystemViaTrivialities[ s, simplify ][ {}, {}, newEqns ];

  Normal[newSystem]/.revertVars
];

(* Update system to find all trivial information *)
UpdateSystemViaTrivialities[ s_Symbol, simplify_ ][
  knownVars_List,
  mapToReps_List,
  eqnsList_?ListOfEquationsQ
] :=
With[{
  newSystem =
  Catch[
    FixedPoint[ MoldEquationsViaTrivialities[s,simplify], { knownVars, mapToReps, eqnsList } ]
  ]
},
  If[
    newSystem === {False},
    { {}, {}, {False} },
    newSystem
  ]
];

MoldEquationsViaTrivialities[ s_Symbol, simplify_ ][ { knownVars_List, mapToReps_List, {} } ] :=
  { knownVars, mapToReps, {} };
  
MoldEquationsViaTrivialities[ s_Symbol, simplify_ ][
  { knownVars_List, mapToReps_, eqnsList_?ListOfEquationsQ }
] :=
  With[{
    newVarsAndEqns =
      FixedPoint[ UpdateVariablesAndSystem[s,simplify], {  knownVars, eqnsList } ]
    },
    With[{
      newEquivClassesAndEqns =
        FixedPoint[ UpdateEquivalenceClasses[s,simplify], {  mapToReps, newVarsAndEqns[[2]] } ]
      },
      {
        newVarsAndEqns[[1]],
        newEquivClassesAndEqns[[1]],
        DeleteDuplicates @
        Map[
          Sort,
          newEquivClassesAndEqns[[2]]
        ]
      }
    ]
  ];

UpdateVariablesAndSystem[ s_Symbol, simplify_ ][ { knownVars_List, {} } ] :=
  { knownVars, {} };
UpdateVariablesAndSystem[ s_Symbol, simplify_ ][ { knownVars_List, eqnsList_?ListOfEquationsQ } ] :=
  With[{
    newKnownVars =
    UpdateKnownVars[ knownVars, eqnsList, s ] //
    simplify
  },
  {
    newKnownVars,
    ReplaceAll[ eqnsList, Dispatch[newKnownVars] ] //
    simplify //
    DeleteCases[True] //
    CheckSystemValidity
  }
];

UpdateKnownVars[ knownVars_List, eqnsList_?ListOfEquationsQ , s_Symbol ] :=
Join[
  knownVars,
  Cases[ eqnsList, s[i__] == x_?NumericQ | x_?NumericQ == s[i__] :> ( s[i] -> x ) ]
];

(* Replace all equivalent F symbols by representatives and update eqnsList *)
UpdateEquivalenceClasses[ s_Symbol, simplify_ ][ { mapToReps_, {} } ] :=
{ mapToReps, {} };
UpdateEquivalenceClasses[ s_Symbol, simplify_ ][ { mapToReps_, eqnsList_?ListOfEquationsQ } ] :=
Module[{
  newReps =
  Dispatch @
  MapToReps @
  CreateEquivalenceClasses[s][ eqnsList ]
},
  {
    Dispatch @ Join[ Normal @ mapToReps /. newReps, Normal @ newReps ],
    ( eqnsList /. newReps ) //
    simplify //
    DeleteCases[True] //
    CheckSystemValidity
  }
];

(* To use all equations of the form s[i__] == s[j__] we construct equivalence classes *)
CreateEquivalenceClasses[ s_Symbol ][ eqnsList_?ListOfEquationsQ ] :=
ConnectedComponents @
Graph @
Cases[ eqnsList, s[a__] == s[b__] :> UndirectedEdge[ s[a], s[b] ] ];

MapToReps[ equivClasses_List ] :=
Flatten[
  Thread[ Most[#] -> Last[#] ]& /@
  equivClasses
];
