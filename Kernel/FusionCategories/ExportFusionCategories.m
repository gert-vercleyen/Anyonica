(* Mathematica Source File *)
(* :Date: 2026-12-10 *)

Package["Anyonica`"]

(*
+---------------------------------------------------------------------------+
|        EXPORT OF FUSION CATEGORIES IN THE FORMAT OF THE ANYONWIKI         |
+---------------------------------------------------------------------------+

  The reverse of AnyonWikiFusionCategories.m. AnyonWikiRecord turns a FusionCategory into an association with the
  fields that the AnyonWikiDatabase,

    https://github.com/anyonwiki/AnyonWikiDatabase

  stores for a fusion category, and ExportFusionCategories writes a list of categories to a JSON file with the
  structure and the layout of the file Rank1-7.json of that database.

  Where the fields come from:

    f_symbols, r_symbols, p_symbols     the symbols of the category:
                                          \[ScriptCapitalF][a,b,c,d,e,f] -> value   as   "a_b_c_d_e_1_1_f_1_1" -> identifier
                                          \[ScriptCapitalR][a,b,c] -> value         as   "a_b_c_1_1" -> identifier
                                          \[ScriptP][a] -> value                    as   "a" -> identifier
                                        where the identifier is the string that denotes value in the database
    quantum_dimensions                  computed from the symbols, as QuantumDimensions does
    is_braided, is_pivotal              whether the category has R-symbols, a pivotal structure
    is_spherical, is_ribbon             computed from the quantum dimensions
    in_unitary_gauge                    computed from the symbols, numerically with 30 digits
    twists, s_matrix                    what the category has stored; a twist Exp[ 2 Pi I q ] becomes the fraction q
    is_unitary, is_modular              what the category has stored
    anyonwiki_code, uuid                the formal code and the key "UUID" of the category; a category without that
                                        key gets a new uuid
    fusion_ring                         the key "UUID" of the fusion ring
    tex_names                           the names of the ring in the database, with the last three numbers of the
                                        formal code as subscript
    numeric_...                         the numerical values of the exact values
    software, references                the options "Software" and "References"

  Every other field is data that Anyonica does not have. Such a field is null, the way the database writes
  data that is missing.
*)

PackageExport["AnyonWikiRecord"]

AnyonWikiRecord::usage =
  "AnyonWikiRecord[cat] returns the association with the fields that the AnyonWiki database stores for the fusion " <>
  "category cat. The options \"Software\" and \"References\" give the fields software and references.";

AnyonWikiRecord::symbols =
  "`1` of the fusion category should be a list of rules symbol[ labels ] -> value in which every symbol has `2` " <>
  "labels.";

AnyonWikiRecord::numbers =
  "`1` of the values of `2` of the fusion category are not exact algebraic numbers, so they can not be written " <>
  "in the format of the database. The first of these are `3`.";

AnyonWikiRecord::twists =
  "The twists of the fusion category should be a list of rules \[ScriptT][a] -> Exp[ 2 Pi I q ], one for every " <>
  "object a, with q a rational number.";

PackageExport["ExportFusionCategories"]

ExportFusionCategories::usage =
  "ExportFusionCategories[ file, cats ] writes the fusion categories in the list cats to the JSON file file, with " <>
  "the structure of the files of the AnyonWiki database. An element of cats may also be an association that " <>
  "AnyonWikiRecord returned. Besides the options of AnyonWikiRecord there is the option \"Info\": the text of " <>
  "the field info of the file.";

ExportFusionCategories::categories =
  "`1` is neither a fusion category nor an association that AnyonWikiRecord returned.";

ExportFusionCategories::failed =
  "Element `1` of the list of fusion categories could not be exported, so no file was written.";

ExportFusionCategories::uuids =
  "Every fusion category needs a uuid of its own. These uuids appear more than once: `1`.";

ExportFusionCategories::json =
  "`1` can not be written as JSON.";

ExportFusionCategories::file =
  "The file `1` could not be written.";

Options[AnyonWikiRecord] =
  {
    "Software"   -> Automatic,
    "References" -> None
  };

Options[ExportFusionCategories] =
  Join[ Options[AnyonWikiRecord], { "Info" -> Automatic } ];


(*
+---------------------------------------------------------------------------+
|                     NUMBERS, LABELS AND SYMBOLS                           |
+---------------------------------------------------------------------------+
*)

(* Reports why a category can not be converted and leaves the conversion *)
SetAttributes[ fail, HoldFirst ];

fail[ message_, arguments___ ] :=
  (
    Message[ message, arguments ];
    Throw[ $Failed, conversionFailure ]
  );

(* { identifier, value with 30 digits } of the exact number x. The identifier is $Failed if x is not an exact
   algebraic number. The results are remembered in exportCache until the end of a conversion: a category contains
   the same numbers many times *)
numberData[ x_ ] :=
  With[{ known = exportCache[x] },
    If[
      ListQ[known],
      known,
      exportCache[x] =
        With[{ id = AnyonWikiNumberID[x] },
          { id, If[ StringQ[id], preciseValue[x], Indeterminate ] }
        ]
    ]
  ];

(* x with 30 digits. A real or imaginary part that is 20 orders of magnitude smaller than x is 0, the same limit
   as the one that is used to order the roots of a polynomial. This is what makes the numerical value of a real
   number have imaginary part 0.0 *)
preciseValue[ x_ ] :=
  With[{ z = Quiet @ N[ x, 30 ] },
    With[{ small = 10^-20 * Abs[z] },
      If[ Abs[ Re[z] ] <= small, 0, Re[z] ] + I * If[ Abs[ Im[z] ] <= small, 0, Im[z] ]
    ]
  ];

(* The numerical values of the database are pairs { real part, imaginary part } of machine numbers *)
machinePairs[ values_List ] :=
  N[ Transpose[{ Re[values], Im[values] }] ];

(* { identifiers, values with 30 digits } of the exact numbers in the list numbers. field is the key of the
   category that the numbers belong to, for the message about numbers that are not exact algebraic numbers *)
numberIdentifiers[ numbers_List, field_String ] :=
  With[{ data = numberData /@ numbers },
    With[{ bad = Flatten @ Position[ data[[ All, 1 ]], $Failed, { 1 }, Heads -> False ] },
      If[
        bad =!= { },
        fail[ AnyonWikiRecord::numbers, Length[bad], field, Take[ numbers[[bad]], UpTo[3] ] ]
      ];
      { data[[ All, 1 ]], data[[ All, 2 ]] }
    ]
  ];

(* { labels, values } of a list of rules symbol[ labels ] -> value in which every symbol has length labels. A
   category that does not have such symbols gives { { }, { } } *)
symbolData[ _Missing, _Integer ] :=
  { { }, { } };

symbolData[ rules:{ __Rule }, length_Integer ] :=
  With[{ labels = List @@@ Keys[rules] },
    If[
      MatrixQ[ labels, IntegerQ ] && Last @ Dimensions[labels] === length,
      { labels, Values[rules] },
      $Failed
    ]
  ];

symbolData[ ___ ] :=
  $Failed;

(* The labels of symbols as the database writes them, such as "1_2_1_2_2_1_1_2_1_1". positions says which label
   goes where; 0 stands for the label of a vertex, which is always 1 *)
labelStrings[ { }, _ ] :=
  { };

labelStrings[ labels_List, positions_List ] :=
  With[{ columns = Append[ Transpose[labels], ConstantArray[ 1, Length[labels] ] ] },
    ( StringRiffle[ #, "_" ]& ) /@ IntegerString[ Transpose[ columns[[ positions /. 0 -> -1 ]] ] ]
  ];

$fPositions = { 1, 2, 3, 4, 5, 0, 0, 6, 0, 0 };

$rPositions = { 1, 2, 3, 0, 0 };

$pPositions = { 1 };

(* The database is written by the JSON package of Julia, which sorts keys by the codes of their characters. Sort
   has another order for strings *)
characterOrdering[ strings_List ] :=
  Ordering[ PadRight[ ToCharacterCode[strings] ] ];

(* The fields with the exact and with the numerical values of the symbols symbols = { labels, values } *)
symbolFields[ { labels_, values_ }, positions_, field_String ] :=
  Module[{ keys, order, ids, precise },
    keys =
      labelStrings[ labels, positions ];
    order =
      characterOrdering[keys];
    { ids, precise } =
      numberIdentifiers[ values, field ];

    {
      AssociationThread[ keys[[order]] -> ids[[order]] ],
      AssociationThread[ keys[[order]] -> machinePairs[ precise[[order]] ] ]
    }
  ];


(*
+---------------------------------------------------------------------------+
|                    PROPERTIES THAT ARE COMPUTED                           |
+---------------------------------------------------------------------------+
*)

(* The quantum dimensions \[ScriptP][a] / \[ScriptCapitalF][ dual[a], a, dual[a], dual[a], 1, 1 ], as in the function
   QuantumDimensions *)
quantumDimensions[ { fLabels_, fValues_ }, { pLabels_, pValues_ }, dual_, rank_Integer ] :=
  With[{ f = AssociationThread[ fLabels -> fValues ], p = AssociationThread[ pLabels -> pValues ] },
    Table[ p[{ a }] / f[{ dual[a], a, dual[a], dual[a], 1, 1 }], { a, rank } ]
  ];

unitaryQ[ matrix_ ] :=
  SquareMatrixQ[matrix] &&
  TrueQ[ Max[ Abs[ matrix . ConjugateTranspose[matrix] - IdentityMatrix[ Length[matrix] ] ] ] < 10^-20 ];

(* The matrix with the symbols \[ScriptCapitalF][a,b,c,d,e,f] for given a, b, c, d: e numbers the rows and f the
   columns *)
fMatrix[ labels_, values_ ] :=
  With[{ entry = AssociationThread[ labels[[ All, { 5, 6 } ]] -> values ] },
    Table[
      Lookup[ entry, Key[{ e, f }], 0 ],
      { e, Union[ labels[[ All, 5 ]] ] }, { f, Union[ labels[[ All, 6 ]] ] }
    ]
  ];

(* True if the F-matrices are unitary and the R-symbols and the pivotal coefficients have absolute value 1. The
   arguments are the labels of the F-symbols and the values, with 30 digits, of the F-, R- and P-symbols *)
unitarySymbolsQ[ fLabels_, f_, r_, p_ ] :=
  AllTrue[
    GatherBy[ Range @ Length[fLabels], fLabels[[ #, 1 ;; 4 ]]& ],
    unitaryQ[ fMatrix[ fLabels[[#]], f[[#]] ] ]&
  ] &&
  TrueQ[ Max[ Abs[ Abs[ Join[ r, p ] ]^2 - 1 ] ] < 10^-20 ];

(* The rational number q with -1/2 < q <= 1/2 for which the twist t equals Exp[ 2 Pi I q ], or $Failed. The
   denominator is limited: every number of absolute value 1 is close to some Exp[ 2 Pi I q ] *)
twistFraction[ t_ ] :=
  Module[{ z, q },
    z =
      Quiet @ N[ t, 40 ];
    q =
      If[ NumericQ[z] && TrueQ[ Abs[z] > 1/2 ], Rationalize[ Arg[z] / ( 2 Pi ), 10^-30 ], $Failed ];
    If[ q === -1/2, q = 1/2 ];

    If[
      MatchQ[ q, _Integer | _Rational ] && Denominator[q] < 10^6 && TrueQ[ Abs[ z - Exp[ 2 Pi I q ] ] < 10^-30 ],
      q,
      $Failed
    ]
  ];

twistFractions[ twists:{ __Rule }, rank_Integer ] :=
  With[{ fractions = twistFraction /@ ( Array[ \[ScriptT], rank ] /. twists ) },
    If[ !FreeQ[ fractions, $Failed ], fail[ AnyonWikiRecord::twists ] ];
    fractions
  ];

twistFractions[ ___ ] :=
  Missing[];


(*
+---------------------------------------------------------------------------+
|                  DATA THAT IS NOT ABOUT THE SYMBOLS                       |
+---------------------------------------------------------------------------+
*)

(* The keys under which the database stores names *)
$nameConventions =
  { "group_like", "miscellaneous", "physics", "quantum_group_like" };

(* The database names a category after its ring: a name n of the ring gives the name [n]_{f,b,p} of the category
   with formal code { ..., f, b, p }. The names of the ring are those of the database, in LaTeX. Rings that do not
   come from the database do not have them *)
categoryTeXNames[ ring_, code_ ] :=
  With[{ names = ring["TeXNames"] },
    AssociationMap[
      Function[ convention,
        With[{ list = If[ AssociationQ[names] && ListQ[code], Lookup[ names, convention, Null ], Null ] },
          If[
            VectorQ[ list, StringQ ] && list =!= { },
            ( "[" <> # <> "]_{" <> StringRiffle[ IntegerString[ code[[ 5 ;; 7 ]] ], "," ] <> "}" )& /@ list,
            Null
          ]
        ]
      ],
      $nameConventions
    ]
  ];

(* The software that the data comes from. The doi is the one of all versions of Anyonica together *)
softwareField[ Automatic ] :=
  With[{ version = Quiet @ PacletObject["Anyonica"]["Version"] },
    If[
      StringQ[version],
      <|
        "all" ->
          <|
            "doi"     -> "10.5281/zenodo.10686859",
            "name"    -> "Anyonica",
            "swhid"   -> Null,
            "url"     -> "https://github.com/gert-vercleyen/Anyonica/tree/" <> version,
            "version" -> version
          |>
      |>,
      <||>
    ]
  ];

softwareField[ software_Association ] :=
  software;

softwareField[ _ ] :=
  <||>;

referencesField[ references_Association ] :=
  references;

referencesField[ references:{ __String } ] :=
  <| "all" -> references |>;

referencesField[ reference_String ] :=
  <| "all" -> { reference } |>;

referencesField[ _ ] :=
  <||>;

(* The database identifies its entries by a version 1 UUID: the time in units of 100 ns since 15 October 1582,
   followed by random numbers. AbsoluteTime counts the seconds since 1 January 1900 *)
newUUID[] :=
  With[{
    time = Round[ ( AbsoluteTime[ TimeZone -> 0 ] + 10010304000 ) * 10^7 ],
    hex  = IntegerString[ #1, 16, #2 ]&
    },
    StringRiffle[
      {
        hex[ BitAnd[ time, 2^32 - 1 ], 8 ],
        hex[ BitAnd[ BitShiftRight[ time, 32 ], 2^16 - 1 ], 4 ],
        hex[ 2^12 + BitShiftRight[ time, 48 ], 4 ],
        hex[ 2^15 + RandomInteger[ 2^14 - 1 ], 4 ],
        hex[ BitOr[ 2^40, RandomInteger[ 2^48 - 1 ] ], 12 ]
      },
      "-"
    ]
  ];


(*
+---------------------------------------------------------------------------+
|                    FROM FUSIONCATEGORY TO RECORD                          |
+---------------------------------------------------------------------------+

  The keys are in the order in which the database has them.
*)

exportRecord[ cat:FusionCategory[ data_Association ], software_, references_ ] :=
  Module[
    { ring, rank, code, f, r, p, fIDs, fNumeric, rIDs, rNumeric, pIDs, pNumeric, braided, pivotal, dimensions,
      dimensionIDs, dimensionValues, spherical, twists, twistIDs, sMatrix, sIDs, sValues, modular
    },
    ring =
      FusionRing[cat];
    rank =
      Rank[ring];
    code =
      With[{ c = data["FormalParameters"] }, If[ VectorQ[ c, IntegerQ ] && Length[c] === 7, c, Null ] ];

    f = symbolData[ data["FSymbols"], 6 ];
    r = symbolData[ data["RSymbols"], 3 ];
    p = symbolData[ data["PivotalStructure"], 1 ];

    If[ f === $Failed || f === { { }, { } }, fail[ AnyonWikiRecord::symbols, "FSymbols", 6 ] ];
    If[ r === $Failed, fail[ AnyonWikiRecord::symbols, "RSymbols", 3 ] ];
    If[
      p === $Failed || ( p =!= { { }, { } } && Sort[ First[p] ] =!= List /@ Range[rank] ),
      fail[ AnyonWikiRecord::symbols, "PivotalStructure", 1 ]
    ];

    { fIDs, fNumeric } = symbolFields[ f, $fPositions, "FSymbols" ];
    { rIDs, rNumeric } = symbolFields[ r, $rPositions, "RSymbols" ];
    { pIDs, pNumeric } = symbolFields[ p, $pPositions, "PivotalStructure" ];

    braided =
      Length[rIDs] > 0;
    pivotal =
      Length[pIDs] > 0;

    (* The quantum dimensions, and whether an object always has the dimension of its dual *)
    If[
      pivotal,
      dimensions =
        quantumDimensions[ f, p, CC[ring], rank ];
      { dimensionIDs, dimensionValues } =
        numberIdentifiers[ dimensions, "QuantumDimensions" ];
      spherical =
        dimensionIDs === dimensionIDs[[ CC[ring] /@ Range[rank] ]],

      dimensionIDs = dimensionValues = Null;
      spherical = False
    ];

    twists =
      twistFractions[ data["Twists"], rank ];
    twistIDs =
      If[ ListQ[twists], AnyonWikiNumberID /@ twists, Null ];

    sMatrix =
      data["SMatrix"];
    { sIDs, sValues } =
      If[
        MatrixQ[sMatrix] && Dimensions[sMatrix] === { rank, rank },
        numberIdentifiers[ Flatten[sMatrix], "SMatrix" ],
        { Null, Null }
      ];

    (* A category that is not braided or not spherical is not modular; otherwise only the category knows *)
    modular =
      Replace[ data["Modular"], Except[ True | False ] :> If[ braided && spherical, Null, False ] ];

    <|
      "anyonwiki_code"              -> code,
      "base_field"                  -> "QQBar",
      "embedding"                   -> Null,
      "f_symbols"                   -> fIDs,
      "fusion_ring"                 -> With[{ uuid = ring["UUID"] }, If[ StringQ[uuid], uuid, Null ] ],
      "gauge_split_basis"           -> Null,
      "gauge_split_transform"       -> Null,
      "in_minimal_field"            -> Null,
      "in_unitary_gauge" ->
        unitarySymbolsQ[
          First[f],
          Last /@ numberData /@ Last[f], Last /@ numberData /@ Last[r], Last /@ numberData /@ Last[p]
        ],
      "is_braided"                  -> braided,
      "is_modular"                  -> modular,
      "is_pivotal"                  -> pivotal,
      "is_spherical"                -> spherical,
      "is_unitary"                  -> Replace[ data["Unitary"], Except[ True | False ] -> Null ],
      "minimal_fields"              -> Null,
      "names"                       -> AssociationMap[ Null &, $nameConventions ],
      "non_trivial_sub_fusion_cats" -> Null,
      "numeric_f_symbols"           -> fNumeric,
      "numeric_p_symbols"           -> pNumeric,
      "numeric_quantum_dimensions"  -> If[ pivotal, machinePairs[dimensionValues], Null ],
      "numeric_r_symbols"           -> rNumeric,
      "numeric_s_matrix"            -> If[ ListQ[sIDs], Partition[ machinePairs[sValues], rank ], Null ],
      "numeric_twists"              -> If[ ListQ[twists], machinePairs[twists], Null ],
      "p_symbols"                   -> pIDs,
      "quantum_dimensions"          -> dimensionIDs,
      "r_symbols"                   -> rIDs,
      "realizations"                -> <||>,
      "references"                  -> referencesField[references],
      "s_matrix"                    -> If[ ListQ[sIDs], Partition[ sIDs, rank ], Null ],
      "software"                    -> softwareField[software],
      "tex_names"                   -> categoryTeXNames[ ring, code ],
      "twists"                      -> twistIDs,
      "uuid"                        -> With[{ uuid = data["UUID"] }, If[ StringQ[uuid], uuid, newUUID[] ] ],
      "is_ribbon"                   -> braided && spherical
    |>
  ];

AnyonWikiRecord[ cat_FusionCategory, opts:OptionsPattern[] ] :=
  With[{
    record =
      Catch[ exportRecord[ cat, OptionValue["Software"], OptionValue["References"] ], conversionFailure ]
    },
    Clear[exportCache];
    record
  ];


(*
+---------------------------------------------------------------------------+
|                               JSON                                        |
+---------------------------------------------------------------------------+

  The files of the database are written by the JSON package of Julia, with pretty = true and inline_limit = 10.
  An object or an array is then written with one element per line, indented by two spaces per level, except
  inside an array with fewer than 10 elements: such an array is written on one line, without spaces. jsonText
  writes the same text, so that a category that is exported takes the same lines as it takes in the database.
*)

(* number is a number with an exponent, as Developer`WriteRawJSONString writes it: "-2.84e4" or "1.0e-3". Julia
   writes a number from 10^-4 up to 10^6 without an exponent, and so does plainNumber *)
plainNumber[ number_String ] :=
  Module[{ parts, sign, digits, exponent },
    parts =
      StringSplit[ number, { ".", "e" } ];
    sign =
      If[ StringStartsQ[ number, "-" ], "-", "" ];
    digits =
      StringDrop[ parts[[1]], StringLength[sign] ] <> If[ parts[[2]] === "0", "", parts[[2]] ];
    exponent =
      If[ StringStartsQ[ parts[[3]], "-" ], -FromDigits[ StringDrop[ parts[[3]], 1 ] ], FromDigits[ parts[[3]] ] ];

    Which[
      exponent < -4 || exponent > 5,
        number,
      exponent < 0,
        sign <> "0." <> StringRepeat[ "0", -exponent - 1 ] <> digits,
      StringLength[digits] <= exponent + 1,
        sign <> StringPadRight[ digits, exponent + 1, "0" ] <> ".0",
      True,
        sign <> StringInsert[ digits, ".", exponent + 2 ]
    ]
  ];

(* The JSON of value on one line, as Julia writes it. Developer`WriteRawJSONString is what ExportString uses for
   "RawJSON" with "Compact" -> True; calling it directly is 400 times as fast for a small value. It differs from
   Julia in two ways: it writes a backslash in front of every / in a string, and it writes more numbers with an
   exponent. Numbers are only looked for outside strings *)
compactJSON[ value_ ] :=
  With[{ json = Quiet @ Developer`WriteRawJSONString[ value, "Compact" -> True ] },
    Which[
      !StringQ[json],
        Throw[ value, jsonFailure ],
      StringFreeQ[ json, "e" ] && StringFreeQ[ json, "\\/" ],
        json,
      True,
        StringReplace[
          json,
          {
            string:RegularExpression[ "\"(?:[^\"\\\\]|\\\\.)*\"" ] :> StringReplace[ string, "\\/" -> "/" ],
            number:RegularExpression[ "-?[0-9]\\.[0-9]+e-?[0-9]+" ]   :> plainNumber[number]
          }
        ]
    ]
  ];

indentation[ depth_Integer ] :=
  "\n" <> StringRepeat[ "  ", depth ];

jsonText[ object_Association, depth_Integer ] :=
  If[
    Length[object] == 0,
    "{}",
    StringJoin[
      "{",
      Riffle[
        KeyValueMap[
          { indentation[ depth + 1 ], compactJSON[#1], ": ", jsonText[ #2, depth + 1 ] }&,
          object
        ],
        ","
      ],
      indentation[depth],
      "}"
    ]
  ];

jsonText[ array_List, depth_Integer ] :=
  If[
    Length[array] < 10,
    compactJSON[array],
    StringJoin[
      "[",
      Riffle[ { indentation[ depth + 1 ], jsonText[ #, depth + 1 ] }& /@ array, "," ],
      indentation[depth],
      "]"
    ]
  ];

jsonText[ value_, _Integer ] :=
  compactJSON[value];

infoField[ info_String ] :=
  info;

infoField[ _ ] :=
  "List of multiplicity-free complex fusion categories, exported by Anyonica with the structure of the " <>
  "AnyonWikiDatabase. The fields are explained in the file " <>
  "AlgebraicStructures/FusionCategories/MultFreeFusionCategories/README.md of " <>
  "https://github.com/anyonwiki/AnyonWikiDatabase.";

(* The file is written as bytes, in UTF-8 and with the line ends as they are, on every system *)
writeText[ file_String, text_String ] :=
  With[{ stream = Quiet @ OpenWrite[ file, BinaryFormat -> True ] },
    If[
      Head[stream] === OutputStream,
      With[{ result = Quiet @ BinaryWrite[ stream, StringToByteArray[ text, "UTF-8" ] ] },
        Close[stream];
        If[ result === $Failed, $Failed, file ]
      ],
      $Failed
    ]
  ];

(* The record of an element of the list that is exported *)
elementRecord[ cat_FusionCategory, software_, references_ ] :=
  exportRecord[ cat, software, references ];

elementRecord[ record_Association, _, _ ] :=
  record;

elementRecord[ other_, _, _ ] :=
  fail[ ExportFusionCategories::categories, other ];

ExportFusionCategories[ file_String, cats_List, opts:OptionsPattern[] ] :=
  Module[{ software, references, position, records, uuids, text },
    software =
      OptionValue["Software"];
    references =
      OptionValue["References"];

    (* Nothing is written if one of the categories can not be converted; position says which one *)
    position =
      0;
    records =
      Catch[ ( position++; elementRecord[ #, software, references ] )& /@ cats, conversionFailure ];
    Clear[exportCache];

    If[
      records === $Failed,
      Message[ ExportFusionCategories::failed, position ];
      Return[$Failed]
    ];

    uuids =
      Lookup[ records, "uuid", Null ];

    Which[
      !VectorQ[ uuids, StringQ ],
        Message[ ExportFusionCategories::categories, SelectFirst[ records, !StringQ[ Lookup[ #, "uuid", Null ] ]& ] ];
        $Failed,
      !DuplicateFreeQ[uuids],
        Message[ ExportFusionCategories::uuids, Keys @ Select[ Counts[uuids], # > 1 & ] ];
        $Failed,
      True,
        text =
          Catch[
            jsonText[
              <|
                "data"  -> AssociationThread[ uuids -> records ][[ characterOrdering[uuids] ]],
                "info"  -> infoField[ OptionValue["Info"] ],
                "order" -> uuids
              |>,
              0
            ],
            jsonFailure
          ];
        Which[
          !StringQ[text],
            Message[ ExportFusionCategories::json, text ];
            $Failed,
          writeText[ file, text ] === $Failed,
            Message[ ExportFusionCategories::file, file ];
            $Failed,
          True,
            file
        ]
    ]
  ];

ExportFusionCategories[ file_String, cat:( _FusionCategory | _Association ), opts:OptionsPattern[] ] :=
  ExportFusionCategories[ file, { cat }, opts ];
