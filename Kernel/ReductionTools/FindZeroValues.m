(* ::Package:: *)

Package["Anyonica`"]

(*
+---------------------------------------------------------------------------+
|                                                                           |
|                             FINDING 0-VALUES                              |
|                                                                           |
+---------------------------------------------------------------------------+
*)

PackageExport["FindZeroValues"]

FindZeroValues::usage =
  "FindZeroValues[eqns,vars] returns a list of all possible configurations of zero values of vars, consistent with " <>
  "polynomial equations eqns";

FindZeroValues::wrongequationsformat =
  "`1` must be a list of equations/inequalities.";

FindZeroValues::wrongvariablesformat =
  "`1` must be a list of variables of the form _Symbol[i__Integer].";
FindZeroValues::emptylistofvariables = 
  "The list of variables must be non-empty";

Options[ FindZeroValues ] :=
  Join[
    {
      "FindZerosBy" -> "Logic",
      "InvertibleMatrices" -> {},
      "Equivalences" -> {},
      "BinomialConsistencyCheck" -> True
    },
    Options[SumEqnsToProp],
    Options[BooleanZeroValues],
    Options[ReduceViaLogic]
  ];

CheckArgs[ eqns_, vars_ ] :=
  Which[
    !ListQ[eqns]
    ,
    Message[ FindZeroValues::wrongequationsformat, eqns ];
    Abort[]
    ,
    !ListQ[vars]
    ,
    Message[ FindZeroValues::wrongvariablesformat, vars ];
    Abort[]
    ,
    Length[vars] === 0
    ,
    Message[ FindZeroValues::emptylistofvariables ];
    Abort[]
  ];

FindZeroValues[ eqns_, vars_, opts:OptionsPattern[] ] :=
(
  CheckArgs[eqns, vars];
  Module[
    {
      regMats, simpleEqns, simpleVars, revertVars, simpleMats, b, procID,
      result, absTime, proposition, knowns, equivs, reducedVars, AddExtraInfo,
      preProp, binEqns, sumEqns, trivialVars, eRules, reducedMats, reducedEqns,
      simpleERules, remainingVars, FilterSolutions, trivialVarsFromMats, trivialVarsFromEquivalences,
      properEquivalences, allsatSolutions, replaceTrivialVars, reducedERules, dEquiv, repsOfVars
    },
    regMats  = OptionValue["InvertibleMatrices"];
    eRules   = OptionValue["Equivalences"];
    bincheck = OptionValue["BinomialConsistencyCheck"];

    procID = ToString @ Unique[];

    printlog["FZV:init", {procID, eqns, vars, {opts}}];

    { absTime, result } =
      AbsoluteTiming[
      Catch[
        { { simpleEqns, simpleMats, simpleERules }, simpleVars, revertVars } =
          SimplifyVariables[ { eqns, regMats, eRules }, vars, b ];

        (* An equation that is False can never be satisfied *)
        If[ MemberQ[False] @ simpleEqns, Throw @ { } ];

        (* We can use a reduced set of variables by using (tetrahedral) equivalences *)
        (* First we split the tetrahedral equivalences in (1) rules that demand an F-symbol to be non
           zero and (2) rules that express F-symbols in terms of other F-symbols *)

        { trivialVarsFromEquivalences, properEquivalences } = 
          BinSplit[ simpleERules, Last[#] === 1& ];

        reducedMats = simpleMats/.Dispatch[simpleERules];

        trivialVars = 
          Union @ 
          Join[
            Cases[ reducedMats, {{a_}} /; a =!= 1 :> a ],
            Keys @ trivialVarsFromEquivalences
          ];

        replaceTrivialVars = ReplaceAll[ Dispatch @ Thread[ trivialVars -> 1 ] ];

        reducedMats =
          WithMinimumDimension[ reducedMats, 2 ] // 
          replaceTrivialVars;

        If[
          MemberQ[False] @ PermanentConditions[b] @ reducedMats,
          printlog["FZV:non_invertible_matrix", { procID, reducedMats }];
          Throw @ { }
        ];

        reducedERules = 
          MapAt[ replaceTrivialVars, simpleERules, {All,2} ];

        reducedVars = 
          DeleteCases[1] @ 
          Union @ 
          replaceTrivialVars @ 
          (simpleVars/.reducedERules);

        If[ 
          Length[reducedVars] === 0
          ,
          printlog["FZV:all_vars_trivial", { procID } ];
          Throw @ { { } }
        ];

        If[ 
          OptionValue["FindZerosBy"] == "JuliaPicoSAT"
          ,
          Print["Not implemented yet."]; Abort[];
        ];

        { binEqns, sumEqns } =  BinomialSplit @ simpleEqns;

        dEquiv = Dispatch @ properEquivalences;

        (*
        (* 
          TODO: only check agains sumeqns that weren't used 
          to find zero values *)

        sumSubsetPos = 
          With[{
            reducedEqns  = DeleteCases[True] @ ReduceMonomials @ sumEqns
            },
            Switch[ func,
              "LeafCount"
              ,
              LeafCountEqnsPos[ reducedEqns, par ]
              ,
              "SolutionCount"
              ,
              SolutionCountEqnsPos[ reducedEqns, x, par ]
              ,
              "TermCount"
              ,
              TermCountEqnsPos[ reducedEqns, par ]
            ]
          ];
        *)

        (* Convert the equations to a proposition. The equivalences only hold up to non-zero
           factors, so they may never be substituted in the equations themselves: equivalent
           monomials would then be added together (e.g. 0 == m1 + m2 would become 0 == 2 m,
           or even 0 == 2), while in an actual solution they can have opposite signs.
           BinEqnsToProp therefore applies the equivalences to the individual monomials. *)
        preProp =
          And[
            BinEqnsToProp[ binEqns, replaceTrivialVars @* ReplaceAll[dEquiv] ],
            AddOptions[opts][SumEqnsToProp][ sumEqns, properEquivalences, trivialVars, b ],
            MatsToProposition[b] @ reducedMats/.dEquiv
          ]/.b[i_]:>i;

        If[ Head[preProp] === And, preProp = DeleteDuplicates @ preProp ];

        printlog[ "FZV:preProp", { procID, preProp } ];

        (* Reduce the proposition using logic *)
        { proposition, knowns, equivs } = 
          AddOptions[opts][ReduceViaLogic][ preProp ]/.i_Integer :> b[i];

        remainingVars =
          Complement[ reducedVars, First /@ knowns, First /@ equivs ];

        printlog[ "FZV:reduced_system", { procID, proposition, knowns, equivs, remainingVars } ];

        (* If the proposition can not be satisfied there are no valid configurations *)
        If[ proposition === False, Throw @ { } ];

        (* Returns the list of ALL variables that are 0 for a given solution of the proposition:
           every member of an equivalence class takes the value of the representative of
           that class, not just the representative itself. *)
        (* The representative (or 1) of each variable does not depend on the solution, so it is
           computed once instead of once per solution *)
        repsOfVars =
          replaceTrivialVars[ simpleVars/.dEquiv ];

        AddExtraInfo[ sol_ ] :=
          With[
            { values =
              Dispatch @
                Join[
                  sol,
                  knowns,
                  MapAt[ ReplaceAll[Dispatch @ sol], equivs, { All, 2 } ]
                ]
            },
            SortBy[First] @
            Cases[
              Thread[ simpleVars -> ( repsOfVars/.values ) ],
              Rule[ var_, False ] :> Rule[ var, 0 ]
            ]
          ];

        If[ (* If all variables are known *)
          Length[ remainingVars ] === 0
          , (* THEN: solution is trivial *) 
          Throw @ { AddExtraInfo @ {} /.revertVars }
        ];

        FilterSolutions[ soln_ ] :=
          Select[
            soln,
            FreeQ[ 
              sumEqns/.Dispatch[#], 
              False  | 
              0 == HoldPattern[Times[__]] | 
              HoldPattern[Times[__]] == 0 |
              0 == Power[ a_, b_ ] |
              Power[ a_, b_ ] == 0
            ]&
          ];


        allsatSolutions = 
          Map[
            AddExtraInfo,
            Switch[ OptionValue["FindZerosBy"],
              "Logic", 
                AddOptions[opts][BooleanZeroValues][ 
                  BooleanMinimize @ #1, 
                  #2 
                ]& ,
              "Reduce", 
                ZeroValuesFromReduce,
              "CCode",  
                CCodeZeroValues
            ] @@
            { proposition, remainingVars }
          ];

        printlog["FZV:allsat_solutions", { procID, allsatSolutions } ];

        ReplaceAll[
          FilterSolutions @ allsatSolutions,
          revertVars
        ]
      ]
      ];

      printlog["FZV:solutions", {procID,result}];

      printlog["Gen:results", {procID, result, absTime}];

      result
  ]
);

MatrixOfOnesQ[ m_ ] := MatchQ[ m, { { 1 .. } .. } ];

PackageExport["FZV"]

FZV::usage =
  "Shorthand for FindZeroValues.";

FZV = FindZeroValues;

Options[SumEqnsToProp] =
  {
    "SumSubsetFunction" -> "LeafCount",
    "SumSubsetParameter" -> "Default"
  };

SumEqnsToProp[ { }, equivs_, trivVars_,  x_, opts:OptionsPattern[] ] := True;

SumEqnsToProp[ eqns_, equivs_, trivVars_, x_, opts:OptionsPattern[] ] :=
  With[
    {
      func = OptionValue["SumSubsetFunction"],
      par  = OptionValue["SumSubsetParameter"],
      trivRules = Dispatch @ Thread[ trivVars -> 1 ],
      reducedEqns  = DeleteCases[True] @ ReduceMonomials @ eqns
    },
    BinEqnsToProp[
      Switch[ func,
        "LeafCount"
        ,
        LeafCountEqns[ reducedEqns, par ]
        ,
        "SolutionCount"
        ,
        SolutionCountEqns[ reducedEqns, x, par ]
        ,
        "TermCount"
        ,
        TermCountEqns[ reducedEqns, par ]
      ],
      ReplaceAll[
        Dispatch @
        Join[
          Thread[ trivVars -> 1 ],
          Map[ First[#] -> ( Last[#]/.trivRules )&, equivs ]
        ]
      ]
    ]
  ];

LeafCountEqns[ eqns_, par_ ] :=
  With[ { p = If[ par === "Default", .3, par ] },
    MinimalBy[ eqns, LeafCount, Ceiling[ Length[eqns] * p ] ]
  ];

LeafCountEqnsPos[ eqns_, par_ ] :=
  With[ { p = If[ par === "Default", .3, par ] },
    MinimalBy[ 
      Thread[ Range @ Length @ eqns -> eqns ], 
      LeafCount, 
      Ceiling[ Length[eqns] * p ] 
    ][[;;,1]]
  ];

SolutionCountEqns[ eqns_, x_, par_ ] :=
  With[{ p = If[ par === "Default", .3, par ] },
    MinimalBy[ eqns, CountSumSol[x], Ceiling[ Length[eqns] * p ] ]
  ];


SolutionCountEqnsPos[ eqns_, x_, par_ ] :=
  With[{ p = If[ par === "Default", .3, par ] },
    MinimalBy[ 
      Thread[ Range @ Length @ eqns -> eqns ], 
      CountSumSol[x] @* Last, 
      Ceiling[ Length[eqns] * p ] 
    ][[;;,1]]
  ];

CountSumSol[x_][ eqn_ ] :=
  With[
    {
    prop =
      NotOnlyOne @@
      Map[
        IntToBool,
        ( List @@ eqn ) /. Plus -> Sequence /. Times -> And
      ],
    vars =
      GetVariables[ eqn, x ]
    },
    SatisfiabilityCount[ prop, vars ]
  ];

TermCountEqns[ eqns_, par_ ] :=
  With[
    { p = If[ par === "Default", 3, par  ] },
    Select[
      eqns,
      nTerms[#] <= p &
    ]
  ];

TermCountEqnsPos[ eqns_, par_ ] :=
  With[
    { p = If[ par === "Default", 3, par  ] },
    Select[
      Range @ Length @ eqns,
      nTerms[eqns[[#]]] <= p &
    ]
  ];

nTerms[ sumEqn_ ] :=
  Length[ Flatten[( List @@ sumEqn )/.Plus -> List ] ];

PropToEqns[ prop_And ] :=
  Map[
    Simplify,
    ( List @@ BooleanConvert[ prop, "CNF" ] ) /. HoldPattern[Or[x__]] :> ( Plus[x] >= 1 ) /. Not[a_] :> (1 - a)/.Equivalent->Equal
  ];

PropToEqns[ prop_Or ] :=
  Map[
    Simplify,
    { BooleanConvert[ prop, "CNF" ] } /. HoldPattern[Or[x__]] :> ( Plus[x] >= 1 ) /. Not[a_] :> (1 - a)/.Equivalent->Equal
  ];

PropToEqns[ True ] := { True };

PropToEqns[ False ] := { False };

PackageScope["EqnsToProp"]

EqnsToProp[ eqns_ ] :=
  And @@
  EqnToProp[
    DeleteCases[True] @
    ReduceMonomials @
    eqns
  ];


EqnsToProp[ eqns_, simplifications_ ] :=
  And @@
  EqnToProp[
    DeleteCases[True] @
    ReduceMonomials @
    eqns
  ]/.simplifications;

(* BinEqnsToProp[ eqns, replace ] returns the proposition that states that none of the equations
   has exactly one non-zero monomial. The function replace (which typically replaces variables by
   equivalent ones) is applied to the lists of monomials of the equations, and not to the equations
   themselves, so different monomials can never be added to, or cancelled against, each other. *)
BinEqnsToProp[ eqns_, replace_ ] :=
  And @@
  Map[
    TermsToProp,
    DeleteDuplicates[
      Sort /@ ReduceMonomials @ replace @ Map[ EqnToTerms, DeleteCases[True] @ eqns ]
    ]
  ];

(* List of the monomials that appear in an equation *)
EqnToTerms[ eqn_ ] :=
  ( List @@ eqn )/.Plus -> Sequence;

(* An equation can only hold if the number of its non-zero monomials is different from 1 *)
TermsToProp[ terms_List ] :=
  BooleanConvert[
    NotOnlyOne @@ Map[ IntToBool, terms/.Times -> And ],
    "CNF"
  ];

SetAttributes[EqnToProp,Listable];

EqnToProp[eqn_] :=
  BooleanConvert[
    If[
      MemberQ[ HoldPattern[ Plus[__] ] ] @ eqn
      ,
      NotOnlyOne @@
      Map[
        IntToBool,
        ( List @@ eqn )/.Plus -> Sequence/.Times -> And
      ]
      ,
      Map[
        IntToBool,
        Equivalent[ First @ eqn, Last @ eqn ]/.Times -> And
      ]
    ],
    "CNF"
  ];

(* Returns True if exactly one of the arguments is True *)
OnlyOne[ args__ ] :=
 	Or @@
  Table[
  	And @@ MapAt[ Not, Not /@ { args }, { i } ], { i, Length @ {args} }
  ];

(* Returns a proposition that is True iff the number of arguments that are True
   is different from 1, i.e. each argument that is True implies that at least one of the other
   arguments is True. *)
NotOnlyOne[ args__ ] :=
  With[ { l = { args } },
    And @@ Table[ Or @@ MapAt[ Not, l, i ], { i, Length @ l } ]
  ];

IntToBool[1]  := True;
IntToBool[0]  := False;
IntToBool[x_] := x;

PackageScope["BooleanZeroValues"]

Options[BooleanZeroValues] :=
  Options[SatisfiabilityInstances];

BooleanZeroValues[ prop_, remainingVars_, opts:OptionsPattern[] ] :=
  Module[
    { instances, procID, result, time },
    procID = ToString @ Unique[];

    printlog["BZV:init",{procID,prop,remainingVars,{opts}}];

    { time, result } =
      AbsoluteTiming[
        instances =
          Catch[
            AddOptions[opts][SatisfiabilityInstances][
              prop,
              remainingVars,
              All
            ]
          ];

        If[
          !MatchQ[ instances, { { __?BooleanQ }.. } ]
          ,
          Return @ {} 
        ];

        Thread[ remainingVars -> # ]& /@
        instances

      ];
    result

  ];

ZeroValuesFromReduce[ prop_, reducedVars_ ] :=
  SolveUsingReduce[
    Join[
      PropToEqns @ prop,
      Thread[ 0 <= reducedVars <= 1 ]
    ],
    reducedVars,
    Integers
  ]//
  ReplaceAll[ {HoldPattern[a_->0]:>a->False, HoldPattern[a_->1]:>a->True } ];

CCodeZeroValues[ prop_, reducedVars_ ] :=
  SolveDiophantineSystem[ PropToEqns @ prop, reducedVars, { 0, 1 } ]//
  ReplaceAll[ {HoldPattern[a_->0]:>a->False, HoldPattern[a_->1]:>a->True } ];

Options[ReduceViaLogic] = 
  {
    "LevelOfSimplification" -> 2
  };

ReduceViaLogic[ proposition_, OptionsPattern[] ] :=
  Module[
    { UpdateKnowns, UpdateEquivalences, SimplifySystem, simplify1, simplify2, simplify3, simplify4, findEquiv,
      TransferKnowns, FindEquivs, RepeatedUpdateEquivalences, lSymp, combinedSimplification, combinedSimplify 
    },

    (* TODO: implement error message if lSymp > 4 *)
    lSymp =
      Min[ 4, OptionValue["LevelOfSimplification"] ];

    (* Transfer known values from equivs to knowns *)
    TransferKnowns[ { prop_, knowns_, equivs_ } ] :=
      Module[ { newKnowns, newEquivs },
        { newKnowns, newEquivs } =
          BinSplit[ equivs, BooleanQ @* Last ];

        { prop, Join[ knowns, newKnowns ], newEquivs }
      ];

    UpdateKnowns[ { prop_, knowns_, equivs_ } ] :=
      TransferKnowns @
      Switch[ Head[prop],
        And
        ,
        With[{
          newKnowns =
            DeleteDuplicates @
            ReplaceAll[
              Cases[ prop, _Integer | Not[_Integer] ],
              { i_Integer :> ( i -> True ), Not[ i_Integer ] :> ( i -> False ) }
            ]
          },

          {
            prop/.Dispatch[newKnowns],
            Join[ knowns, newKnowns ],
            equivs/.Dispatch[newKnowns]
          }
        ]
        ,
        Or | Symbol
        ,
        { prop, knowns, equivs }
        ,
        Integer
        ,
        { True, Append[ prop -> True ] @ knowns, equivs/.prop -> True }
        ,
        Not (* Only a single negated variable is left: without this case the Switch stays unevaluated *)
        ,
        If[
          IntegerQ @ First @ prop
          ,
          { True, Append[ First[prop] -> False ] @ knowns, equivs/.First[prop] -> False }
          ,
          { prop, knowns, equivs }
        ]
        ,
        _
        ,
        { prop, knowns, equivs }
      ];

    (* Find disjunct equivalences *)
    FindEquivs[prop_] :=
      DeleteDuplicates[
        Cases[
          prop,
          (Equivalent[i_Integer, y_] | Equivalent[y_, i_Integer]) /; FreeQ[y, i] :> i -> y
        ],
        IntersectingQ[ Cases[ #1, _Integer, Infinity ], Cases[ #2, _Integer, Infinity ] ] &
      ];

    UpdateEquivalences[ { prop_, knowns_, equivs_ } ] :=
      With[ { newEquivs = FindEquivs @  prop },
        { prop/.Dispatch[newEquivs], FixKnowns @ knowns, Join[ equivs/.Dispatch[newEquivs], newEquivs ] }
      ];

    FixKnowns[ knowns_List ] := 
      knowns/.(HoldPattern[Not[i_]->True] :> HoldPattern[i -> False] )

    RepeatedUpdateEquivalences =
      FixedPoint[ UpdateEquivalences, # ]&;

    SimplifySystem[ { prop_, knowns_, equivs_ } ] :=
      If[
        TrueQ @ prop
        ,
        { prop, knowns, equivs }
        ,
        With[ { newProp = prop/.{ And -> Union @* And, Or -> Union @* Or } },
          {
            If[
              Length[newProp] <= 1,
              newProp,
              Quiet[
                DeleteDuplicatesBy[Sort] @ newProp,
                Sort::normal
              ]
            ],
            knowns,
            equivs
          }
        ]
      ];

    simplify1 =
      FixedPoint[ SimplifySystem @* UpdateEquivalences @* UpdateKnowns, # ]&;

    simplify2 = (* Converting to CNF often gives extra info about variables *)
      FixedPoint[ UpdateKnowns, { BooleanConvert[ #[[1]], "CNF" ], #[[2]], #[[3]] } ]&;

    simplify3 = (* Converting back to "DNF" can reduce the number of variables as well *)
        QuietCheck[
        With[
          { dnfForm = BooleanConvert[ #[[1]], "DNF" ] },
          { removeRedundantVars = Dispatch[ Thread[ (Intersection @@ (dnfForm/.{ And|Or->List })) -> True ] ] },
          {
            dnfForm /. removeRedundantVars,
            Join[ #[[2]], Normal @ removeRedundantVars ],
            #[[3]] /. removeRedundantVars
          }
        ],
        #
      ]&;

    simplify4 = (* Often some equivalences remain but UpdateEquivalences doesn't work on "DNF"/"CNF" forms so we revert *)
      QuietCheck[
        simplify1 @
        {
          ReplaceRepeated[
            BooleanConvert[ #[[1]],"CNF"],
            And[ p1___, (! a_ || b_), (a_ || ! b_), p2___ ] :> And[ p1, Equivalent[ a, b ], p2 ]
          ],
          #[[2]],
          #[[3]]
        }
        ,
        #
      ]&;

      combinedSimplify = 
        Composition @@ 
        { simplify4, simplify3, simplify2, simplify1 }[[-lSymp;;]];

      combinedSimplify @ { proposition, { }, { } }
  ];


MatsToProposition[b_][ matList_ ] :=
  And @@ ( MatProp[b] /@ DeleteDuplicates[matList] );

(* MatProp[b][mat] returns the proposition that states that there is a permutation s for which
   none of the entries mat[[i,s[i]]] is zero.

   For a matrix whose entries are 0, 1, or a variable b[i] this is done without the permanent
   (a sum of n! terms that then has to be converted from DNF to CNF). By the Frobenius-Koenig
   theorem such a permutation exists if and only if the matrix has no s x t submatrix of zeros
   with s + t = n + 1. *)
MatProp[ b_ ][ mat_ ] :=
  If[
    ZeroOneVarMatrixQ[b][mat]
    ,
    PerfectMatchingProp @ mat
    ,
    With[ { p = Permanent @ mat },
      If[
        TrueQ[ (p /.b[_] -> 0 ) > 0 ],
        True,
        BooleanConvert[ ReduceMonomials @ p /. { Times -> And, Plus -> Or } , "CNF" ]
      ]
    ]
  ];

ZeroOneVarMatrixQ[ b_ ][ mat_ ] :=
  SquareMatrixQ[ mat ] && MatchQ[ mat, { { ( 0 | 1 | b[_] ) .. } .. } ];

PerfectMatchingProp[ mat_ ] :=
  With[ { n = Length @ mat },
    If[ (* There is a permutation that only meets entries equal to 1 *)
      Permanent[ Replace[ mat, { 1 -> 1, _ -> 0 }, { 2 } ] ] > 0
      ,
      True
      ,
      With[ { boolMat = Replace[ mat, { 0 -> False, 1 -> True }, { 2 } ] },
        And @@
        DeleteDuplicates @
        Flatten @
        Table[
          Or @@ Union @ Flatten @ boolMat[[ rows, cols ]],
          { s, n },
          { rows, Subsets[ Range @ n, { s } ] },
          { cols, Subsets[ Range @ n, { n + 1 - s } ] }
        ]
      ]
    ]
  ];


ReduceMonomials[ expr_ ] :=
  expr //
  ReplaceAll[ Power[ a_, b_Integer ] :> a ] //
  ReplaceAll[ Times[ a_?NumericQ, b__ ] :> Times[b] ];


PermanentConditions[ b_ ][ mats_List ] :=
  Map[
    PermanentCondition[b],
    DeleteDuplicates @ mats
  ];

(* If the entries are 0, 1, or a variable, no terms of the permanent can cancel. The permanent is
   then identically zero if and only if the (numeric) permanent of the pattern of non-zero entries
   is zero, so there is no need to expand a symbolic permanent with n! terms. *)
PermanentCondition[ b_ ][ mat_ ] :=
  If[
    ZeroOneVarMatrixQ[b][mat]
    ,
    Permanent[ Replace[ mat, { 0 -> 0, _ -> 1 }, { 2 } ] ] != 0
    ,
    Expand[ Permanent[ mat ] ] != 0
  ];
