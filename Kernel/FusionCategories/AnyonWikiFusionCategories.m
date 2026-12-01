(* Mathematica Source File *)
(* :Date: 2026-11-25 *)

Package["Anyonica`"]

(*
+---------------------------------------------------------------------------+
|           FUSION CATEGORIES FROM THE ANYONWIKI DATABASE                   |
+---------------------------------------------------------------------------+

  Anyonica does not ship its own list of fusion categories. The categories are taken from the AnyonWikiDatabase,

    https://github.com/anyonwiki/AnyonWikiDatabase

  Downloading the file AlgebraicStructures/FusionCategories.tar.gz of that repository, checking whether it has
  changed, and keeping .mx files of the converted data is done by Kernel/FusionRings/AnyonWikiDatabaseConnection.m,
  in the same way as for the fusion rings. This file

    1. converts the JSON files of the database to the data of FusionCategory objects
       (ConvertAnyonWikiFusionCategories),
    2. defines FusionCategoryList, FCL and FCBCData, the association that FusionCategoryByCode uses
       (UseAnyonWikiFusionCategories).

  The .mx file contains, for every category, the association of a FusionCategory object without the key
  "FusionRing". The fusion ring is taken from FusionRingList when the categories are loaded, so that the rings in
  the categories are always the rings Anyonica uses.

  What the database provides and what Anyonica uses:

    f_symbols         "a_b_c_d_e_1_1_f_1_1" -> value   becomes   \[ScriptCapitalF][a,b,c,d,e,f] -> value
    r_symbols         "a_b_c_1_1" -> value             becomes   \[ScriptCapitalR][a,b,c] -> value
    p_symbols         "a" -> value                     becomes   \[ScriptP][a] -> value
    twists            fractions q, one per object      become    \[ScriptT][a] -> Exp[ 2 Pi I q ]
    s_matrix          matrix                           is used as it is
    is_unitary, is_modular                             are what UnitaryQ and ModularQ return

  The four labels that are 1 are the labels of the vertices; Anyonica only works with categories without
  multiplicity. The database contains twists and S-matrices of modular categories only. For the other braided
  spherical categories these are Missing["NotInDatabase"].

  A value is a string that denotes an algebraic number (see AnyonWikiDatabaseConnection.m), and it is converted to
  a rational number, a number with square roots, or a Root object. The format of the database also allows values
  that are elements of a number field, given by the coefficients of the powers of a generator of that field; these
  are converted to polynomials in that generator.
*)

PackageExport["FusionCategoryList"]

FusionCategoryList::usage =
  "FusionCategoryList is a list of all saved FusionCategory objects.";

PackageExport["FCL"]

FCL::usage =
  "Shorthand for FusionCategoryList.";

PackageScope["FCBCData"]

FCBCData::usage =
  "FCBCData is the association that maps a formal code to the fusion category with that code.";

(* These are assigned by UseAnyonWikiFusionCategories *)
FCBCData =
  <||>;

FCL =
  FusionCategoryList =
    { };

(* What Kernel/FusionRings/AnyonWikiDatabaseConnection.m uses of this file *)

PackageScope["ConvertAnyonWikiFusionCategories"]

ConvertAnyonWikiFusionCategories::usage =
  "ConvertAnyonWikiFusionCategories[files] returns a list with, for every fusion category in the JSON files files " <>
  "of the AnyonWiki database, the association of a FusionCategory object without the key \"FusionRing\". It " <>
  "returns $Failed if there are no such categories or if one of the files can not be read.";

PackageScope["UseAnyonWikiFusionCategories"]

UseAnyonWikiFusionCategories::usage =
  "UseAnyonWikiFusionCategories[data] makes the fusion categories with the data that " <>
  "ConvertAnyonWikiFusionCategories returned the elements of FusionCategoryList.";

PackageScope["$AnyonWikiFusionCategoriesLoaded"]

$AnyonWikiFusionCategoriesLoaded::usage =
  "$AnyonWikiFusionCategoriesLoaded is True once the file AnyonWikiFusionCategories.m has been loaded.";

UpdateAnyonWikiDatabase::categories =
  "`1` entries of the database could not be converted to fusion categories. They were skipped. The first of these " <>
  "have formal codes or identifiers `2`.";

UpdateAnyonWikiDatabase::multiplicity =
  "`1` fusion categories of the database have fusion rules with multiplicity. Anyonica can not work with these, so " <>
  "they were skipped.";

UpdateAnyonWikiDatabase::symbols =
  "For `1` fusion categories the exact F-symbols, R-symbols, pivotal structure, twists or S-matrix that were " <>
  "constructed from the database do not agree with the numerical values the database provides. The first of " <>
  "these categories have formal codes `2`.";

UpdateAnyonWikiDatabase::norings =
  "`1` fusion categories of the AnyonWiki database are not in FusionCategoryList, because their fusion rings are " <>
  "not in FusionRingList.";


(*
+---------------------------------------------------------------------------+
|                    VALUES AND LABELS OF THE SYMBOLS                       |
+---------------------------------------------------------------------------+
*)

(* What went wrong during a conversion; ConvertAnyonWikiFusionCategories reports this *)
$skippedFiles =
  { };

$skippedCategories =
  { };

$multiplicityCategories =
  0;

$suspectCategories =
  { };

(* { exact value, machine precision value } of an entry of the database, or { $Failed, Indeterminate }. An entry is
   a string that denotes an algebraic number, or the list of the coefficients of an element of a number field with
   respect to the powers 1, x, x^2, ... of the generator x of that field. generator is { exact value, machine
   precision value } of x, or None if the category does not use a number field. *)
entryValue[ id_String, _ ] :=
  AnyonWikiNumber[id];

entryValue[ coefficients:{ __Integer }, { generator_, approximation_ } ] :=
  With[{ powers = Range[ 0, Length[coefficients] - 1 ] },
    { coefficients . generator^powers, coefficients . approximation^powers }
  ];

entryValue[ ___ ] :=
  { $Failed, Indeterminate };

(* The database gives the embedding of the generator of the number field of a category in the complex numbers *)
fieldGenerator[ category_Association ] :=
  With[{ generator = AnyonWikiNumber[ Lookup[ category, "embedding" ] ] },
    If[ First[generator] === $Failed, None, generator ]
  ];

(* keys are the labels of symbols as strings, such as "1_2_1_2_2_1_1_2_1_1". Returns these labels as lists of
   length integers, or $Failed *)
symbolLabels[ keys_List, length_Integer ] :=
  If[
    FreeQ[ StringMatchQ[ keys, RegularExpression["[1-9][0-9]*(_[1-9][0-9]*)*"] ], False ],
    With[{ labels = Map[ FromDigits, StringSplit[ keys, "_" ], { 2 } ] },
      If[ AllTrue[ labels, Length[#] === length & ], labels, $Failed ]
    ],
    $Failed
  ];

(* The labels at the positions objects are objects of a category with rank objects; the labels at the positions
   vertices are labels of vertices, which must be 1 *)
validLabelsQ[ labels_List, objects_List, vertices_List, rank_Integer ] :=
  Max[ labels[[ All, objects ]] ] <= rank &&
  ( vertices === { } || Max[ labels[[ All, vertices ]] ] == 1 );

(* The symbols that the database gives as the association symbols: "label" -> value. numeric contains their
   numerical values. Returns the list of rules symbol[ labels of objects ] -> exact value, sorted by label. It is
   { } if the database has no such symbols, and $Failed if the symbols can not be used. If the exact values do
   not agree with the numerical ones, code is added to $suspectCategories *)
symbolRules[ symbol_, symbols_Association, numeric_, objects_List, vertices_List, rank_Integer, generator_, code_ ] :=
  If[
    Length[symbols] == 0,
    { },
    Module[{ keys, labels, values, exact, order },
      keys =
        Keys[symbols];
      labels =
        symbolLabels[ keys, Length[objects] + Length[vertices] ];
      values =
        entryValue[ #, generator ]& /@ Values[symbols];
      exact =
        values[[ All, 1 ]];

      If[
        labels === $Failed || !validLabelsQ[ labels, objects, vertices, rank ] || !FreeQ[ exact, $Failed ],

        $Failed,

        If[
          !AnyonWikiNumbersAgreeQ[ values[[ All, 2 ]], If[ AssociationQ[numeric], Lookup[ numeric, keys ], None ] ],
          AppendTo[ $suspectCategories, code ]
        ];
        order =
          Ordering[labels];
        Thread[ ( ( symbol @@ # )& /@ labels[[ order, objects ]] ) -> exact[[order]] ]
      ]
    ]
  ];

(* The database writes null for data it does not have *)
symbolRules[ _, Null | _Missing, ___ ] :=
  { };

symbolRules[ ___ ] :=
  $Failed;


(*
+---------------------------------------------------------------------------+
|                 FROM JSON TO THE DATA OF A FUSIONCATEGORY                 |
+---------------------------------------------------------------------------+

  The associations have the keys that the function FusionCategory creates, except "FusionRing", in the same
  order, followed by the key "UUID" with the identifier of the category in the database.
*)

categoryRecord[ category_Association, uuid_String ] :=
  With[{ code = Lookup[ category, "anyonwiki_code" ] },
    Which[
      !( VectorQ[ code, IntegerQ ] && Length[code] === 7 && Min[code] >= 0 && First[code] >= 1 ),
        AppendTo[ $skippedCategories, uuid ];
        $Failed,
      code[[2]] =!= 1,
        $multiplicityCategories++;
        $Failed,
      True,
        categoryRecord[ category, uuid, code ]
    ]
  ];

categoryRecord[ category_Association, uuid_String, code_List ] :=
  Module[{ rank, generator, f, r, p, twists, sMatrix, noModularData },
    rank =
      First[code];
    generator =
      fieldGenerator[category];

    f =
      symbolRules[
        \[ScriptCapitalF], Lookup[ category, "f_symbols" ], Lookup[ category, "numeric_f_symbols" ],
        { 1, 2, 3, 4, 5, 8 }, { 6, 7, 9, 10 }, rank, generator, code
      ];
    r =
      symbolRules[
        \[ScriptCapitalR], Lookup[ category, "r_symbols" ], Lookup[ category, "numeric_r_symbols" ],
        { 1, 2, 3 }, { 4, 5 }, rank, generator, code
      ];
    p =
      symbolRules[
        \[ScriptP], Lookup[ category, "p_symbols" ], Lookup[ category, "numeric_p_symbols" ],
        { 1 }, { }, rank, generator, code
      ];

    If[
      f === $Failed || f === { } || r === $Failed || p === $Failed,

      AppendTo[ $skippedCategories, code ];
      $Failed,

      twists =
        AnyonWikiNumbers[ Lookup[ category, "twists" ], Lookup[ category, "numeric_twists" ], { rank } ];
      sMatrix =
        AnyonWikiNumbers[ Lookup[ category, "s_matrix" ], Lookup[ category, "numeric_s_matrix" ], { rank, rank } ];
      If[ !Last[twists] || !Last[sMatrix], AppendTo[ $suspectCategories, code ] ];

      (* Why a category has no twists or no S-matrix *)
      noModularData =
        Which[
          r === { },
            Missing["NonBraidedFusionCategory"],
          Lookup[ category, "is_spherical" ] === False,
            Missing["NonSphericalFusionCategory"],
          True,
            Missing["NotInDatabase"]
        ];

      <|
        "FSymbols"         -> f,
        "RSymbols"         -> If[ r === { }, Missing["NonBraidedFusionCategory"], r ],
        "PivotalStructure" -> If[ p === { }, Missing["NotInDatabase"], p ],
        "Twists" ->
          If[
            ListQ[ First[twists] ],
            Thread[ Table[ \[ScriptT][a], { a, rank } ] -> Exp[ 2 * Pi * I * First[twists] ] ],
            noModularData
          ],
        "SMatrix"          -> If[ ListQ[ First[sMatrix] ], First[sMatrix], noModularData ],
        "Modular"          -> TrueQ[ Lookup[ category, "is_modular" ] ],
        "FormalParameters" -> code,
        "Unitary"          -> TrueQ[ Lookup[ category, "is_unitary" ] ],
        "Names"            -> AnyonWikiNames[category],
        "UUID"             -> uuid
      |>
    ]
  ];

categoryRecord[ _, uuid_ ] :=
  (
    AppendTo[ $skippedCategories, uuid ];
    $Failed
  );

(* The records of all categories in a JSON file of the database. A JSON file without the key "data" does not
   contain fusion categories and is ignored *)
fileCategories[ file_String ] :=
  Module[{ json, data },
    json =
      Quiet @ Import[ file, "RawJSON" ];

    Which[
      !AssociationQ[json],
        AppendTo[ $skippedFiles, FileNameTake[file] ];
        { },
      !AssociationQ[ json["data"] ],
        { },
      True,
        data =
          json["data"];
        DeleteCases[ categoryRecord[ data[#], # ]& /@ Keys[data], $Failed ]
    ]
  ];

ConvertAnyonWikiFusionCategories[ files_List ] :=
  Module[{ categories },
    $skippedFiles           = { };
    $skippedCategories      = { };
    $multiplicityCategories = 0;
    $suspectCategories      = { };

    PrintTemporary[
      "Anyonica: converting the fusion categories of the AnyonWiki database. This can take a few minutes, but it " <>
      "is only needed once for every version of the database."
    ];

    categories =
      Join @@ ( fileCategories /@ files );

    (* FusionCategoryList is sorted by formal code *)
    categories =
      categories[[ Ordering[ Lookup[ categories, "FormalParameters" ] ] ]];

    If[ $skippedFiles =!= { }, Message[ UpdateAnyonWikiDatabase::files, $skippedFiles ] ];
    If[
      $skippedCategories =!= { },
      Message[
        UpdateAnyonWikiDatabase::categories, Length[ $skippedCategories ], Take[ $skippedCategories, UpTo[5] ]
      ]
    ];
    If[
      $multiplicityCategories > 0,
      Message[ UpdateAnyonWikiDatabase::multiplicity, $multiplicityCategories ]
    ];
    If[
      $suspectCategories =!= { },
      Message[
        UpdateAnyonWikiDatabase::symbols,
        Length @ DeleteDuplicates @ $suspectCategories,
        Take[ DeleteDuplicates @ $suspectCategories, UpTo[5] ]
      ]
    ];

    (* Data of which a file is unreadable is not used: it would silently replace a complete copy by a partial one *)
    If[ categories === { } || $skippedFiles =!= { }, $Failed, categories ]
  ];


(*
+---------------------------------------------------------------------------+
|                     THE LIST OF FUSION CATEGORIES                         |
+---------------------------------------------------------------------------+
*)

(* The formal code of the fusion ring of a category, or None *)
ringCode[ record_Association ] :=
  With[{ code = Lookup[ record, "FormalParameters", { } ] },
    If[ ListQ[code] && Length[code] >= 4, Take[ code, 4 ], None ]
  ];

ringCode[ ___ ] :=
  None;

(* records is what ConvertAnyonWikiFusionCategories returned, possibly read from a .mx file. Returns the number of
   fusion categories in FusionCategoryList *)
UseAnyonWikiFusionCategories[ records_List ] :=
  Module[{ known, categories },
    known =
      Select[ records, KeyExistsQ[ FRBCData, ringCode[#] ]& ];

    If[
      Length[known] < Length[records],
      Message[ UpdateAnyonWikiDatabase::norings, Length[records] - Length[known] ]
    ];

    categories =
      FusionCategory[ Join[ <| "FusionRing" -> FRBCData[ ringCode[#] ] |>, # ] ]& /@ known;

    FCBCData =
      AssociationThread[ Lookup[ known, "FormalParameters" ], categories ];
    FCL =
      FusionCategoryList =
        categories;

    Length[categories]
  ];


(*
+---------------------------------------------------------------------------+
|                 LOAD THE CATEGORIES WITH THE PACKAGE                      |
+---------------------------------------------------------------------------+

  The fusion categories can only be loaded when both this file and AnyonWikiDatabaseConnection.m have been loaded,
  and the order in which the files of the package are loaded is not relied upon. If this file is loaded last, the
  categories are loaded here. If it is loaded first, AnyonWikiDatabaseConnection.m loads them after the fusion
  rings: it then finds $AnyonWikiFusionCategoriesLoaded equal to True.
*)

$AnyonWikiFusionCategoriesLoaded =
  True;

If[ TrueQ[ $AnyonWikiConnectionLoaded ], LoadAnyonWikiFusionCategories[] ];
