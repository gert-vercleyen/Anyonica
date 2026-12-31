(* ::Package:: *)

(* AddCategoriesToAWD.wl, version 2 of 30 December 2026

   Adds fusion categories that were found with Anyonica to a JSON file with fusion categories of the
   AnyonWikiDatabase (AWD), such as

     AlgebraicStructures/FusionCategories/MultFreeFusionCategories/Rank1-7.json

   In a notebook or a script:

     Get[ "AddCategoriesToAWD.wl" ];
     report = AddCategoriesToAWD[ candidates, "Rank1-7.json", "Rank1-7.new.json" ];

   From a terminal:

     wolframscript -file AddCategoriesToAWD.wl CANDIDATES Rank1-7.json Rank1-7.new.json [--dry-run] ...

   Needs Anyonica 0.9.29.1 or later (AddMissingData, AnyonWikiRecord and ExportFusionCategories).


   CANDIDATES, the categories that Anyonica found, are one of

     - a list of FusionCategory objects, nested in any way, for any number of fusion rings,
     - code -> solutions, or a list of these: the code { r, m, nnsd, i } of a fusion ring and a list of
       solutions, each a list of rules for the F-symbols, the pivotal coefficients and, if the category is
       braided, the R-symbols,
     - the name of a .wxf, .mx, .m or .wl file that contains one of the above,
     - the name of a folder of the FusionCatSearch repository, or of one of its ring folders such as
       7_1_2_11: the solutions in unique_full_solutions.wxf are then used.

   Candidates that are already in the file, and candidates that are equivalent to an earlier candidate, are
   left out.


   WHAT THE SCRIPT DOES

     1. It reads the file and reports what is wrong with the entries it contains. These entries are never
        changed.
     2. Per fusion ring it compares all candidates with all entries of that ring in the file. Two categories
        are the same if a gauge transform combined with an automorphism of the fusion ring maps the
        F-symbols, R-symbols and pivotal coefficients of the one to those of the other. This is decided with
        the gauge invariants of Anyonica (GaugeInvariants), evaluated with 100 digits, exactly as
        DeleteEquivalentSolutions does it. The same comparison with only the F-symbols, with the F- and
        R-symbols and with the F-symbols and pivotal coefficients gives the classes that the indices need.
     3. For every new category: AddMissingData completes the data, a version 1 uuid is made, and
        AnyonWikiRecord makes the entry.
     4. The new categories get their codes (see below).
     5. The new entries are written behind the last entry of "data", and their uuids behind the last uuid
        of "order". The rest of the text of the file is copied byte for byte: nothing is parsed and
        written again. The result is first written to a temporary file, read back and checked, and only
        then given its name.


   THE CODES  { r, m, nnsd, i, f, b, p }

     r, m, nnsd, i   the code of the fusion ring
     f               the same for categories with equivalent F-symbols, different otherwise
     b               0 for a category without braiding. Otherwise the same for categories with equivalent
                     F- and R-symbols, different for other categories with the same f
     p               the same for categories with equivalent F-symbols and pivotal coefficients. A p always
                     belongs to one such class: two categories with the same f and the same p are
                     equivalent as pivotal categories. A class has one p, unless categories that are not
                     equivalent have the same f, the same b and equivalent pivotal structures, which
                     happens when a braiding breaks a symmetry of the fusion category. Such a class gets
                     as many p as it needs, in one block if the class is new, and every b uses the first
                     of them that is free. The file does the same: [.]_{1,1,2} and [.]_{1,1,3} of
                     FR^{5,1,4}_1 are equivalent as pivotal categories

   An index that the file already uses for a class is used again. New indices follow the largest index in
   use, and go first to the categories that sort first by "Weight" (by default: braided, unitary,
   spherical, ribbon, modular, in this order). No code that is in the file is ever given out again.

   If the indices in the file do not fit the classes (equivalent F-symbols with different f, one f for
   inequivalent F-symbols, and so on), then no code for a new category in such a class can follow the
   rules. Such categories are not added, and the reason is reported, unless "OnLabelConflict" -> "Add".


   WHAT IS CHECKED BEFORE A FILE IS WRITTEN

     - without the new entries, the text of the new file is the text of the old file
     - read back, every old entry is identical to what it was, and so are "info" and the start of "order"
     - every new entry has a uuid that is its key, a fusion ring and a code of 7 integers
     - no code of a new entry is the code of another entry
     - no new entry is equivalent to an entry of the file or to another new entry
     - the numbers written in a new entry, read back, are the numbers of the category that Anyonica found
   If one of these fails, or if anything unexpected happens, no file is written.


   WHEN SOMETHING GOES WRONG

     - A problem with one ring stops the work on that ring only: a check that fails, a message while its
       categories are compared, a function of Anyonica that gives up. None of its categories is added. The
       reason is printed, and it is under "RingsNotDone" in the report.
     - Aborting the evaluation ends the run, and no file is written. While a function of Anyonica is running,
       an abort only makes that function give up; the third abort always ends the run.
     - During a run, messages show an expression of more than 50000 bytes as <<expression of n bytes>>.


   OPTIONS

     "DryRun" -> False            True: do everything except writing the file
     "Rings" -> All               or a list of codes { r, m, nnsd, i }, or a function of such a code that
                                  gives True, such as ( First[#] <= 7 & ): only use candidates of these rings
     "OnLabelConflict" -> "Skip"  "Add": also add categories whose code can not follow the rules above
     "VerifyEquations" -> True    check the pentagon, hexagon and pivotal equations of every new category
                                  numerically (once per set of F-symbols) before it is added. With
                                  CheckPentagonEquations and its relatives: this can take long
     "CrossCheck" -> True         compare the number of classes with what DeleteEquivalentSolutions finds.
                                  This can take long as well
     "SelfTest" -> True           per ring, check that a random gauge transform and a random automorphism
                                  of a category give an equivalent category
     "CheckAllRings" -> False     True: also compare the entries of the rings without candidates with each
                                  other, and report equal categories and indices that do not fit
     "WorkingPrecision" -> 100    digits for all numerical comparisons
     "Weight" -> Automatic        a function that gives, for a FusionCategory, a list of True and False;
                                  True sorts first, the first element counts most
     "Software" -> Automatic      passed on to AnyonWikiRecord
     "References" -> None         passed on to AnyonWikiRecord
     "ReportFile" -> None         name of a JSON file for the report

   THE REPORT

   The function returns the report as an association, or $Failed if nothing could be done:

     "File", "FileSHA256"         the file that was read
     "NewFile", "NewFileSHA256"   the file that was written, None if no file was written
     "Anyonica"                   the version of Anyonica
     "Entries"                    the number of entries that the file had
     "Added"                      the new entries: uuid, code, ring and where the category came from
     "AddedByRing"                uuid of a fusion ring -> uuids of its new categories. The fusion rings of
                                  the database are not touched: this is what has to be added to the field
                                  "categorifications" of these rings
     "Known"                      candidates that are in the file, with the uuid and code they have there
     "Repeated"                   candidates that are equivalent to an earlier candidate
     "Skipped"                    candidates that were not used, with the reason
     "FileOnly"                   ring -> uuids of entries of the file that no candidate is equivalent to
     "RingsNotDone"               ring -> why nothing was done for it
     "NewNumbers"                 identifiers of numbers in the new entries that no old entry uses
     "Messages"                   everything that was printed
*)

BeginPackage[ "AddCategoriesToAWD`", { "Anyonica`" } ];

AddCategoriesToAWD::usage =
  "AddCategoriesToAWD[ candidates, file, newFile ] adds the fusion categories in candidates that are not yet " <>
  "in the JSON file file of the AnyonWikiDatabase to that file, and writes the result to newFile, which may " <>
  "be file itself. The entries that file contains are not changed. See the top of AddCategoriesToAWD.wl.";

Begin[ "`Private`" ];

(* Reading this file again, in a session that has read an earlier version of it, replaces all of that version *)
Quiet @ ClearAll[ "AddCategoriesToAWD`Private`*" ];


(*
+---------------------------------------------------------------------------+
|                         SETTINGS AND MESSAGES                             |
+---------------------------------------------------------------------------+
*)

Options[ AddCategoriesToAWD ] =
  {
    "DryRun"           -> False,
    "Rings"            -> All,
    "OnLabelConflict"  -> "Skip",
    "VerifyEquations"  -> True,
    "CrossCheck"       -> True,
    "SelfTest"         -> True,
    "CheckAllRings"    -> False,
    "WorkingPrecision" -> 100,
    "Weight"           -> Automatic,
    "Software"         -> Automatic,
    "References"       -> None,
    "ReportFile"       -> None
  };

(* Set at the start of every run. Two numbers are the same if they differ, relatively, by less than $awdSame,
   and different if they differ by more than $awdDifferent. Anything in between stops the work on a ring *)
$awdPrecision = 100;

$awdSame = 10^-50;

$awdDifferent = 10^-25;

$awdLog = { };

$awdNumberCache = <||>;

$awdRootCache = <||>;

$awdUUIDCounter = 0;

$awdEquationCache = <||>;

$awdAborts = 0;

(* Printed at the start of a run, so that the output says which version of this file was read *)
$awdVersion = "version 2 of 30 December 2026";

(* Throw[ text, awdStop ] ends the run, Throw[ text, awdStopRing ] ends the work on a ring, and
   Throw[ text, awdSkip ] ends the work on a candidate. In all cases text says why *)

awdCodeString[ code_List ] :=
  StringRiffle[ ToString /@ code, "_" ];

awdKeyCode[ key_String ] :=
  FromDigits /@ StringSplit[ key, "_" ];

awdRingCodeQ[ code_ ] :=
  VectorQ[ code, IntegerQ ] && Length[code] === 4 && Min[code] >= 0 && First[code] >= 1;

(* The code of a category: 7 integers, with positive rank, multiplicity, f and p *)
awdCodeQ[ code_ ] :=
  VectorQ[ code, IntegerQ ] && Length[code] === 7 && Min[code] >= 0 && Min[ code[[ { 1, 2, 5, 7 } ]] ] >= 1;

awdUUIDQ[ s_ ] :=
  StringQ[s] &&
  StringMatchQ[ s, RegularExpression[ "[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}" ] ];

(* The first elements of a list, for a message *)
awdSome[ list_List ] :=
  StringRiffle[ ( ToString[ #, InputForm ]& ) /@ Take[ list, UpTo[5] ], ", " ] <>
  If[ Length[list] > 5, ", ... (" <> ToString[ Length[list] ] <> " in total)", "" ];

(* level is "Info", "Warning" or "Error"; ring is the code of a ring as a string, or None *)
awdNote[ level_String, ring_, text_String ] :=
  (
    AppendTo[ $awdLog, <| "Level" -> level, "Ring" -> ring, "Text" -> text |> ];
    Print[
      Switch[ level, "Warning", "WARNING  ", "Error", "ERROR    ", _, "         " ],
      If[ StringQ[ring], "[" <> ring <> "] ", "" ],
      text
    ];
  );

(* The value of expr, or $Failed if its evaluation is aborted: that is how functions of Anyonica give up.
   The run goes on then, but not after the third abort: it may be the user who wants to stop *)
SetAttributes[ awdGuard, HoldFirst ];

awdGuard[ expr_ ] :=
  CheckAbort[
    expr,
    $awdAborts++;
    If[
      $awdAborts >= 3,
      awdNote[ "Error", None, "Three computations were aborted. The run stops here and no file is written." ];
      Abort[]
    ];
    $Failed
  ];

(* What a message shows of an expression that it mentions. Large expressions are not written out: a notebook
   can spend minutes on formatting them and then gives up with $Aborted. Nothing is evaluated here *)
SetAttributes[ awdMessageArgument, HoldAllComplete ];

awdMessageArgument[ expr_ ] :=
  If[
    ByteCount[ Unevaluated[expr] ] <= 50000,
    Short[ HoldForm[expr], 5 ],
    "<<expression of " <> ToString[ ByteCount[ Unevaluated[expr] ] ] <> " bytes>>"
  ];

(* Functions of Anyonica that are used. A name that Anyonica does not know would silently become a symbol
   of this file *)
$awdAnyonicaNames =
  {
    "AddMissingData", "AnyonWikiRecord", "ExportFusionCategories", "GaugeInvariants", "GaugeSymmetries",
    "DeleteEquivalentSolutions", "PermuteSymbols", "FusionRingAutomorphisms", "FusionRingByCode",
    "WhichPermutation", "ReplaceByKnownRing", "CheckPentagonEquations", "CheckHexagonEquations",
    "CheckPivotalEquations", "FilterFRules", "FilterRRules", "FilterPRules", "FSymbols", "RSymbols",
    "PSymbols", "PivotalStructure", "FusionCategory", "FusionRing"
  };

awdRequire[] :=
  With[ { missing = Select[ $awdAnyonicaNames, Names[ "Anyonica`" <> # ] === { } & ] },
    If[
      missing =!= { },
      Throw[
        "This version of Anyonica does not have " <> StringRiffle[ missing, ", " ] <>
        ". Anyonica 0.9.29.1 or later is needed.",
        awdStop
      ]
    ];
    If[
      Context[ \[ScriptCapitalF] ] =!= "Anyonica`" || Context[ \[ScriptCapitalR] ] =!= "Anyonica`" ||
      Context[ \[ScriptP] ] =!= "Anyonica`",
      Throw[ "Anyonica was not loaded before this file was read.", awdStop ]
    ]
  ];


(*
+---------------------------------------------------------------------------+
|                          READING THE DATABASE                             |
+---------------------------------------------------------------------------+

  The file is read twice: as bytes, for the text that is copied, and with Import, for the data. The hash of
  the file is compared before and after, so that both are the same version of the file.
*)

awdFileHash[ file_String ] :=
  With[ { hash = Quiet @ FileHash[ file, "SHA256" ] },
    If[ IntegerQ[hash], IntegerString[ hash, 16, 64 ], $Failed ]
  ];

awdReadText[ file_String ] :=
  Module[ { bytes, text },
    bytes = Quiet @ ReadByteArray[file];
    If[ Head[bytes] =!= ByteArray, Throw[ "The file " <> file <> " could not be read.", awdStop ] ];
    text = Quiet @ ByteArrayToString[ bytes, "UTF-8" ];
    If[
      !StringQ[text] || StringToByteArray[ text, "UTF-8" ] =!= bytes,
      Throw[ "The file " <> file <> " is not valid UTF-8.", awdStop ]
    ];
    { bytes, text }
  ];

awdReadDatabase[ file_String ] :=
  Module[ { hash, bytes, text, json },
    If[ !FileExistsQ[file], Throw[ "The file " <> file <> " does not exist.", awdStop ] ];
    hash = awdFileHash[file];
    { bytes, text } = awdReadText[file];
    json = Quiet @ Import[ file, "RawJSON" ];
    If[
      hash === $Failed || awdFileHash[file] =!= hash || FileByteCount[file] =!= Length[bytes],
      Throw[ "The file " <> file <> " changed while it was being read.", awdStop ]
    ];
    If[
      !AssociationQ[json] || !AssociationQ[ Lookup[ json, "data", Null ] ] || !ListQ[ Lookup[ json, "order", Null ] ],
      Throw[ "The file " <> file <> " is not a JSON object with an object \"data\" and a list \"order\".", awdStop ]
    ];
    <| "File" -> file, "Bytes" -> bytes, "Text" -> text, "JSON" -> json, "SHA256" -> hash |>
  ];

(* The text of the list "order", as the JSON package of Julia writes it with pretty = true and
   inline_limit = 10: on one line if it has fewer than 10 elements *)
awdOrderText[ uuids_List ] :=
  If[
    Length[uuids] < 10,
    "[" <> StringRiffle[ ( "\"" <> # <> "\"" )& /@ uuids, "," ] <> "]",
    "[" <> StringRiffle[ ( "\n    \"" <> # <> "\"" )& /@ uuids, "," ] <> "\n  ]"
  ];

(* Where the new entries go. The file must have the layout of the files of the database: two spaces per
   level, every key of the file itself on a line of its own. Lines that start with exactly two spaces
   therefore only occur at the top level. Returns
     "DataEmpty"    whether "data" is {}
     "DataInsert"   the position of the character behind which the new entries are written
     "OrderSpan"    the positions of the [ and the ] of "order" *)
awdLayout[ text_String, json_Association ] :=
  Module[ { stop, dataStart, dataEnd, close, orderStart, orderEnd, first, order },
    stop = Throw[ "The file does not have the layout of the database files: " <> #, awdStop ]&;

    If[ !StringFreeQ[ text, "\r" ], stop[ "it contains carriage returns." ] ];

    dataStart = StringPosition[ text, "\n  \"data\": {" ];
    If[ Length[dataStart] =!= 1, stop[ "no line that starts \"data\"." ] ];
    dataEnd = dataStart[[ 1, 2 ]];

    close = StringPosition[ text, "\n  }" ];

    orderStart = StringPosition[ text, "\n  \"order\": [" ];
    If[ Length[orderStart] =!= 1, stop[ "no line that starts \"order\"." ] ];
    orderStart = orderStart[[ 1, 2 ]];

    order = json["order"];
    If[ !VectorQ[ order, awdUUIDQ ], stop[ "\"order\" does not only contain uuids." ] ];
    orderEnd = orderStart + StringLength[ awdOrderText[order] ] - 1;
    If[
      orderEnd > StringLength[text] || StringTake[ text, { orderStart, orderEnd } ] =!= awdOrderText[order],
      stop[ "\"order\" is not written as expected." ]
    ];

    Which[
      Length[ json["data"] ] == 0,
        If[
          StringTake[ text, { dataEnd, dataEnd + 1 } ] =!= "{}" || close =!= { },
          stop[ "\"data\" is empty but not written as {}." ]
        ];
        <| "DataEmpty" -> True, "DataInsert" -> dataEnd, "OrderSpan" -> { orderStart, orderEnd } |>,
      True,
        If[
          Length[close] =!= 1 || close[[ 1, 1 ]] < dataEnd,
          stop[ "\"data\" does not end with a line of two spaces and }." ]
        ];
        first = close[[ 1, 1 ]];
        If[
          StringTake[ text, { dataEnd + 1, dataEnd + 6 } ] =!= "\n    \"" ||
          StringTake[ text, { first - 6, first - 1 } ] =!= "\n    }",
          stop[ "the entries of \"data\" are not indented with four spaces." ]
        ];
        <| "DataEmpty" -> False, "DataInsert" -> first - 1, "OrderSpan" -> { orderStart, orderEnd } |>
    ]
  ];

(* The characters from, ..., to of text; nothing if to < from *)
awdTake[ text_String, from_Integer, to_Integer ] :=
  If[ to < from, "", StringTake[ text, { from, to } ] ];

(* edits is a list of { from, to, new }: the characters from, ..., to of text are replaced by new. With
   to = from - 1 nothing is removed and new is written in front of the character from *)
awdEdit[ text_String, edits_List ] :=
  Module[ { pieces = { }, position = 1 },
    Do[
      AppendTo[ pieces, awdTake[ text, position, edit[[1]] - 1 ] ];
      AppendTo[ pieces, edit[[3]] ];
      position = edit[[2]] + 1,
      { edit, SortBy[ edits, First ] }
    ];
    AppendTo[ pieces, awdTake[ text, position, StringLength[text] ] ];
    StringJoin[pieces]
  ];


(*
+---------------------------------------------------------------------------+
|                    WHAT IS WRONG WITH THE FILE AS IT IS                   |
+---------------------------------------------------------------------------+

  Only reports. Returns what the rest of the script needs:
    "Keys"       the keys of an entry, in the order in which most entries have them
    "ByRing"     ring code as a string -> uuids of the entries with a valid code of that ring
    "Numbers"    all strings that the entries use for exact numbers
*)

awdAudit[ json_Association, text_String, layout_Association ] :=
  Module[
    { data, order, uuids, entries, valid, bad, codes, counts, rings, keyLists, keys, common, starts, byRing },
    data  = json["data"];
    order = json["order"];
    uuids = Keys[data];

    bad = Select[ uuids, !AssociationQ[ data[#] ]& ];
    If[ bad =!= { }, awdNote[ "Warning", None, "Entries that are not objects: " <> awdSome[bad] <> "." ] ];
    entries = Select[ uuids, AssociationQ[ data[#] ]& ];

    bad = Select[ uuids, !awdUUIDQ[#]& ];
    If[ bad =!= { }, awdNote[ "Warning", None, "Keys of \"data\" that are not uuids: " <> awdSome[bad] <> "." ] ];

    bad = Select[ entries, Lookup[ data[#], "uuid", Null ] =!= # & ];
    If[
      bad =!= { },
      awdNote[
        "Warning", None,
        "Entries without uuid, or with a uuid that is not their key: " <> awdSome[bad] <> "."
      ]
    ];

    bad = Select[ entries, !awdCodeQ[ Lookup[ data[#], "anyonwiki_code", Null ] ]& ];
    If[
      bad =!= { },
      awdNote[ "Warning", None, "Entries without a code of 7 integers: " <> awdSome[bad] <> "." ]
    ];
    valid = Complement[ entries, bad ];

    bad = Select[ entries, !StringQ[ Lookup[ data[#], "fusion_ring", Null ] ]& ];
    If[ bad =!= { }, awdNote[ "Warning", None, "Entries without a fusion ring: " <> awdSome[bad] <> "." ] ];

    codes  = AssociationMap[ data[#]["anyonwiki_code"]&, valid ];
    counts = Select[ Counts[ Values[codes] ], # > 1 & ];
    If[
      Length[counts] > 0,
      awdNote[ "Warning", None, "Codes that more than one entry has: " <> awdSome[ Keys[counts] ] <> "." ]
    ];

    (* One ring, one uuid *)
    rings =
      GroupBy[
        Select[ valid, StringQ[ Lookup[ data[#], "fusion_ring", Null ] ]& ],
        ( awdCodeString[ Take[ codes[#], 4 ] ]& ) -> ( data[#]["fusion_ring"]& ),
        Union
      ];
    bad = Keys @ Select[ rings, Length[#] > 1 & ];
    If[
      bad =!= { },
      awdNote[ "Warning", None, "Rings whose categories refer to different fusion rings: " <> awdSome[bad] <> "." ]
    ];
    bad = Keys @ Select[ Counts[ Join @@ Values[rings] ], # > 1 & ];
    If[
      bad =!= { },
      awdNote[
        "Warning", None,
        "Fusion rings that categories with different ring codes refer to: " <> awdSome[bad] <> "."
      ]
    ];

    bad =
      Select[
        valid,
        With[ { r = Lookup[ data[#], "r_symbols", Null ] },
          AssociationQ[r] && ( ( codes[#][[6]] == 0 ) =!= ( Length[r] == 0 ) )
        ]&
      ];
    If[
      bad =!= { },
      awdNote[
        "Warning", None,
        "Entries whose 6th index is 0 although they have R-symbols, or the other way round: " <> awdSome[bad] <> "."
      ]
    ];

    If[
      Sort[order] =!= Sort[uuids],
      awdNote[
        "Warning", None,
        "\"order\" is not a list of the keys of \"data\": " <> ToString[ Length @ Complement[ uuids, order ] ] <>
        " keys are missing, " <> ToString[ Length @ Complement[ order, uuids ] ] <> " elements are not keys, " <>
        ToString[ Length[order] - Length[ DeleteDuplicates[order] ] ] <> " elements are repeated."
      ]
    ];

    keyLists = Keys /@ ( data /@ entries );
    keys = If[ keyLists === { }, None, First @ Commonest[ keyLists, 1 ] ];
    common = If[ keys === None, { }, Select[ entries, Sort[ Keys[ data[#] ] ] =!= Sort[keys] & ] ];
    If[
      common =!= { },
      awdNote[ "Warning", None, "Entries with other fields than most entries: " <> awdSome[common] <> "." ]
    ];

    (* A key that occurs twice in the text is one key after Import *)
    If[
      !layout["DataEmpty"],
      starts = StringCount[ text, RegularExpression[ "\n    \"[^\"\n]*\": \\{" ] ];
      If[
        starts =!= Length[entries] - Count[ data /@ entries, <||> ],
        awdNote[
          "Warning", None,
          "The text of the file has " <> ToString[starts] <> " entries but \"data\" has " <>
          ToString[ Length[entries] ] <> " keys: a key occurs more than once."
        ]
      ]
    ];

    byRing = GroupBy[ valid, awdCodeString[ Take[ codes[#], 4 ] ]& ];

    <|
      "Keys"    -> keys,
      "ByRing"  -> byRing,
      "Numbers" -> Union @@ ( awdEntryNumbers[ data[#] ]& /@ entries )
    |>
  ];

(* The strings that denote exact numbers in an entry: the values of its symbols, its quantum dimensions,
   its twists and its S-matrix *)
awdEntryNumbers[ entry_Association ] :=
  Select[
    Flatten[
      Function[ key,
        With[ { field = Lookup[ entry, key, Null ] },
          Which[ AssociationQ[field], Values[field], ListQ[field], field, True, { } ]
        ]
      ] /@ { "f_symbols", "r_symbols", "p_symbols", "quantum_dimensions", "twists", "s_matrix" }
    ],
    StringQ
  ];


(*
+---------------------------------------------------------------------------+
|                           ALGEBRAIC NUMBERS                               |
+---------------------------------------------------------------------------+

  The database denotes an algebraic number by "a0_a1_..._an__i": the i'th root of a0 + a1 x + ... + an x^n,
  where the real roots come first, in increasing order, followed by the other roots, sorted by real part
  and then by imaginary part.

  awdNumber gives { exact value, value with $awdPrecision digits } and remembers what it found. The value of
  the number 0 is the integer 0, also numerically: the zeros of a category are found by looking for 0.
*)

awdInteger[ s_String ] :=
  If[ StringStartsQ[ s, "-" ], -FromDigits[ StringDrop[ s, 1 ] ], FromDigits[s] ];

awdN[ x_ ] :=
  If[ x === 0, 0, N[ x, $awdPrecision ] ];

(* The positions of the numbers in values, in the order of the database *)
awdRootOrder[ values_List ] :=
  Module[ { all, reals, others, tolerance, groups },
    all = Range @ Length[values];
    reals = Select[ all, TrueQ[ Im[ values[[#]] ] == 0 ]& ];
    others = Complement[ all, reals ];
    reals = SortBy[ reals, Function[ k, Re[ values[[k]] ] ] ];
    others = SortBy[ others, Function[ k, Re[ values[[k]] ] ] ];

    (* Roots whose real parts agree to half of the digits have the same real part *)
    tolerance = 10^( -Floor[ $awdPrecision / 2 ] );
    groups =
      Split[
        others,
        Function[
          { k, l },
          Abs[ Re[ values[[k]] ] - Re[ values[[l]] ] ] <= tolerance * Max[ 1, Abs[ values[[k]] ], Abs[ values[[l]] ] ]
        ]
      ];
    others = Join @@ ( SortBy[ #, Function[ k, Im[ values[[k]] ] ] ]& /@ groups );

    Join[ reals, others ]
  ];

(* name is the string of the coefficients: the key under which the roots are remembered *)
awdRoots[ name_String, coefficients_List ] :=
  With[ { known = Lookup[ $awdRootCache, name ] },
    If[ ListQ[known], known, $awdRootCache[name] = awdNewRoots[coefficients] ]
  ];

awdNewRoots[ coefficients_List ] :=
  Module[ { degree, polynomial, exact, numeric, order },
    degree = Length[coefficients] - 1;
    polynomial = Function @@ { coefficients . ( Slot[1]^Range[ 0, degree ] ) };
    exact = Table[ Root[ polynomial, k ], { k, degree } ];
    numeric = N[ exact, $awdPrecision ];
    order = awdRootOrder[numeric];
    { exact[[order]], numeric[[order]] }
  ];

awdNumber[ id_String ] :=
  With[ { known = Lookup[ $awdNumberCache, id ] },
    If[ ListQ[known] || known === $Failed, known, $awdNumberCache[id] = awdNewNumber[id] ]
  ];

awdNumber[ _ ] :=
  $Failed;

awdNewNumber[ id_String ] :=
  If[
    !StringMatchQ[ id, RegularExpression[ "-?[0-9]+(_-?[0-9]+)+__[1-9][0-9]*" ] ],
    $Failed,
    Module[ { parts, coefficients, index, degree, value, roots },
      parts = StringSplit[ id, "__" ];
      coefficients = awdInteger /@ StringSplit[ parts[[1]], "_" ];
      index = FromDigits[ parts[[2]] ];
      degree = Length[coefficients] - 1;
      Which[
        Last[coefficients] == 0 || index > degree,
          $Failed,
        degree == 1,
          value = -coefficients[[1]] / coefficients[[2]];
          { value, awdN[value] },
        True,
          roots = Quiet @ awdRoots[ parts[[1]], coefficients ];
          If[
            MatchQ[ roots, { _List, _List } ] && VectorQ[ roots[[2]], NumberQ ],
            { roots[[ 1, index ]], roots[[ 2, index ]] },
            $Failed
          ]
      ]
    ]
  ];

(* The value with $awdPrecision digits of an exact number of a candidate, or $Failed. A value that is 0
   without being written as 0 becomes the integer 0 *)
awdNumeric[ value_ ] :=
  If[
    value === 0,
    0,
    With[ { number = Quiet @ N[ value, $awdPrecision ] },
      Which[
        !NumberQ[number],
          $Failed,
        TrueQ[ number == 0 ] || Precision[number] < $awdPrecision / 2,
          If[ ( Quiet @ RootReduce[value] ) === 0, 0, $Failed ],
        True,
          number
      ]
    ]
  ];

(* True if the numbers in the list numeric agree with stored: pairs { real part, imaginary part } of
   machine numbers *)
awdAgreeQ[ { }, stored_ ] :=
  stored === { };

awdAgreeQ[ numeric_List, stored_ ] :=
  MatrixQ[ stored, NumericQ ] && Dimensions[stored] === { Length[numeric], 2 } &&
  TrueQ[ Max[ Abs[ numeric - stored . { 1, I } ] ] <= 10^-9 * Max[ 1, Max[ Abs[numeric] ] ] ];

(* True if all numbers of the two lists are the same, False if a number differs. Stops the work on the ring
   if this can not be decided: the precision is then too low *)
awdSameVectorQ[ u_List, v_List ] :=
  If[
    Length[u] =!= Length[v],
    Throw[ "Internal error: lists of numbers of different length.", awdStopRing ],
    If[
      Length[u] == 0,
      True,
      With[ {
        difference =
          Max @ MapThread[
            If[ TrueQ[ #2 == 0 ], 0, #1 / #2 ]&,
            { Abs[ u - v ], MapThread[ Max, { Abs[u], Abs[v] } ] }
          ]
        },
        Which[
          TrueQ[ difference <= $awdSame ],      True,
          TrueQ[ difference >= $awdDifferent ], False,
          True,
            Throw[
              "Two lists of gauge invariants differ by " <> ToString[ N[difference], InputForm ] <>
              ", which is neither clearly zero nor clearly nonzero. Try a higher \"WorkingPrecision\".",
              awdStopRing
            ]
        ]
      ]
    ]
  ];

awdSameVectorQ[ ___ ] :=
  Throw[ "Internal error: awdSameVectorQ needs two lists of numbers.", awdStopRing ];


(*
+---------------------------------------------------------------------------+
|                 THE SYMBOLS OF AN ENTRY OF THE DATABASE                   |
+---------------------------------------------------------------------------+

  An item is what is compared: an entry of the file or a candidate. It is an association with
    "Braided"   whether there are R-symbols
    "Exact"     <| "F" -> rules, "R" -> rules, "P" -> rules |> with the exact values, sorted by symbol
    "Numeric"   the rules of all symbols together, with the values with $awdPrecision digits
*)

$awdLabelPattern =
  RegularExpression[ "[1-9][0-9]*(_[1-9][0-9]*)*" ];

(* field is the association label -> string of a number. The labels at the positions objects are objects,
   those at the positions vertices label vertices and must be 1. Returns
   { symbols, exact values, numerical values, labels }, or $Failed *)
awdFieldSymbols[ head_, field_, objects_List, vertices_List, rank_Integer ] :=
  Catch[
    Module[ { keys, labels, values },
      If[ !AssociationQ[field], Throw[ $Failed, awdField ] ];
      keys = Keys[field];
      If[ keys === { }, Throw[ { { }, { }, { }, { } }, awdField ] ];
      If[
        !AllTrue[ keys, Function[ key, StringQ[key] && StringMatchQ[ key, $awdLabelPattern ] ] ],
        Throw[ $Failed, awdField ]
      ];
      labels = Map[ FromDigits, StringSplit[ keys, "_" ], { 2 } ];
      If[
        !MatrixQ[labels] || Last @ Dimensions[labels] =!= Length[objects] + Length[vertices] ||
        Max[ labels[[ All, objects ]] ] > rank ||
        ( vertices =!= { } && Max[ labels[[ All, vertices ]] ] =!= 1 ),
        Throw[ $Failed, awdField ]
      ];
      values = awdNumber /@ Values[field];
      If[ MemberQ[ values, $Failed ], Throw[ $Failed, awdField ] ];
      { ( head @@ # )& /@ labels[[ All, objects ]], values[[ All, 1 ]], values[[ All, 2 ]], keys }
    ],
    awdField
  ];

awdSortedRules[ symbols_List, values_List ] :=
  SortBy[ Thread[ symbols -> values ], First ];

(* The item of an entry of the file, or a string that says why it can not be used. Also checks the exact
   values against the numerical values of the entry *)
awdEntryItem[ entry_Association, rank_Integer ] :=
  Module[ { f, r, p, numeric },
    f =
      awdFieldSymbols[
        \[ScriptCapitalF], Lookup[ entry, "f_symbols", Null ], { 1, 2, 3, 4, 5, 8 }, { 6, 7, 9, 10 }, rank
      ];
    r = awdFieldSymbols[ \[ScriptCapitalR], Lookup[ entry, "r_symbols", Null ], { 1, 2, 3 }, { 4, 5 }, rank ];
    p = awdFieldSymbols[ \[ScriptP], Lookup[ entry, "p_symbols", Null ], { 1 }, { }, rank ];
    numeric[ field_, keys_ ] :=
      With[ { stored = Lookup[ entry, field, Null ] },
        If[ AssociationQ[stored], Lookup[ stored, keys, Null ], Null ]
      ];
    Which[
      f === $Failed || r === $Failed || p === $Failed,
        "its symbols can not be read",
      f[[1]] === { } || p[[1]] === { },
        "it has no F-symbols or no pivotal coefficients",
      MemberQ[ Join[ r[[2]], p[[2]] ], 0 ],
        "an R-symbol or a pivotal coefficient is 0",
      !awdAgreeQ[ f[[3]], numeric[ "numeric_f_symbols", f[[4]] ] ] ||
      !awdAgreeQ[ r[[3]], numeric[ "numeric_r_symbols", r[[4]] ] ] ||
      !awdAgreeQ[ p[[3]], numeric[ "numeric_p_symbols", p[[4]] ] ],
        "its exact and its numerical symbols do not agree",
      True,
        <|
          "Braided" -> ( r[[1]] =!= { } ),
          "Exact" ->
            <|
              "F" -> awdSortedRules[ f[[1]], f[[2]] ],
              "R" -> awdSortedRules[ r[[1]], r[[2]] ],
              "P" -> awdSortedRules[ p[[1]], p[[2]] ]
            |>,
          "Numeric" -> awdSortedRules[ Join[ f[[1]], r[[1]], p[[1]] ], Join[ f[[3]], r[[3]], p[[3]] ] ]
        |>
    ]
  ];


(*
+---------------------------------------------------------------------------+
|                             THE CANDIDATES                                |
+---------------------------------------------------------------------------+

  The candidates are sorted by ring before anything is loaded, so that the files of a ring are only read
  when that ring is worked on. awdBatches returns an association
    ring code as a string -> list of functions
  where every function, called without arguments, returns a list of { where it comes from, FusionCategory }.
  Candidates of which the ring is not known are under the key "unknown".
*)

awdRingQ[ ring_ ] :=
  MatchQ[ ring, FusionRing[ _Association ] ];

awdCategoryQ[ cat_ ] :=
  MatchQ[ cat, FusionCategory[ _Association ] ];

(* The ring code, as a string, of a FusionCategory. A ring without code is looked up in FusionRingList *)
awdRingKey[ cat_ ] :=
  Module[ { ring, code },
    ring = If[ awdCategoryQ[cat], Quiet @ CheckAbort[ FusionRing[cat], $Failed ], $Failed ];
    code = If[ awdRingQ[ring], ring["FormalParameters"], $Failed ];
    If[
      !awdRingCodeQ[code] && awdRingQ[ring],
      ring = Quiet @ CheckAbort[ ReplaceByKnownRing[ring], $Failed ];
      code = If[ awdRingQ[ring], ring["FormalParameters"], $Failed ]
    ];
    If[ awdRingCodeQ[code], awdCodeString[code], "unknown" ]
  ];

(* A list of solutions, however it is nested. A solution is a list of rules *)
awdSolutions[ solution:{ __Rule } ] :=
  { solution };

awdSolutions[ list_List ] :=
  Join @@ ( awdSolutions /@ list );

awdSolutions[ _ ] :=
  { };

(* The candidates { where it comes from, FusionCategory } of the solutions for the ring with this code *)
awdSolutionCandidates[ code_List, solutions_List, label_String ] :=
  With[ { ring = FusionRingByCode[code] },
    MapIndexed[
      Function[ { solution, position },
        With[ { f = FilterFRules[solution], r = FilterRRules[solution], p = FilterPRules[solution] },
          {
            label <> " solution " <> ToString[ First[position] ],
            If[
              Length[f] + Length[r] + Length[p] =!= Length[solution],
              Missing[ "it has rules for other symbols than F-symbols, R-symbols and pivotal coefficients" ],
              FusionCategory[
                <|
                  "FusionRing"       -> ring,
                  "FSymbols"         -> f,
                  "RSymbols"         -> If[ r === { }, Missing[ "NonBraidedCategory" ], r ],
                  "PivotalStructure" -> If[ p === { }, Missing[ "NonPivotalCategory" ], p ],
                  "Twists"           -> Missing[],
                  "SMatrix"          -> Missing[],
                  "Modular"          -> Missing[],
                  "FormalParameters" -> Missing[],
                  "Unitary"          -> Missing[],
                  "Names"            -> Missing[]
                |>
              ]
            ]
          }
        ]
      ],
      awdSolutions[solutions]
    ]
  ];

(* The content of a file of FusionCatSearch: { seconds, solutions } *)
awdSearchFile[ file_String, code_List ] :=
  With[ {
    content = Quiet @ Import[ file, "WXF" ],
    label = FileNameJoin[ Take[ FileNameSplit[file], -Min[ 2, Length @ FileNameSplit[file] ] ] ]
    },
    Which[
      MatchQ[ content, { _?NumericQ, _List } ],
        awdSolutionCandidates[ code, content[[2]], label ],
      ListQ[content],
        awdSolutionCandidates[ code, content, label ],
      True,
        awdNote[ "Error", awdCodeString[code], "The file " <> file <> " could not be read." ];
        { }
    ]
  ];

awdRingFolderQ[ dir_String ] :=
  DirectoryQ[dir] &&
  StringMatchQ[ Last @ FileNameSplit[ ExpandFileName[dir] ], RegularExpression[ "[0-9]+_[0-9]+_[0-9]+_[0-9]+" ] ] &&
  FileExistsQ[ FileNameJoin[ { dir, "unique_full_solutions.wxf" } ] ];

awdBatches[ candidates_ ] :=
  Module[ { batches = <||>, problems = { }, add, collect, searchFile },
    add[ key_String, function_ ] :=
      ( batches[key] = Append[ Lookup[ batches, key, { } ], function ] );

    (* A file unique_full_solutions.wxf in a ring folder of FusionCatSearch *)
    searchFile[ file_String ] :=
      With[ { c = awdKeyCode[ FileNameSplit[ ExpandFileName[file] ][[-2]] ], f = file },
        add[ awdCodeString[c], awdSearchFile[ f, c ]& ]
      ];

    collect[ cat_FusionCategory, label_ ] :=
      With[ { c = cat, l = label }, add[ awdRingKey[c], { { l, c } }& ] ];

    collect[ ( code_List -> solutions_List ), label_ ] :=
      If[
        awdRingCodeQ[code],
        With[ { c = code, s = solutions, l = label <> " ring " <> awdCodeString[code] },
          add[ awdCodeString[c], awdSolutionCandidates[ c, s, l ]& ]
        ],
        AppendTo[ problems, label <> ": " <> ToString[ code, InputForm ] <> " is not the code of a fusion ring" ]
      ];

    collect[ list_List, label_ ] :=
      If[
        MatchQ[ list, { __Rule } ] && !MatchQ[ list, { ( _List -> _List ) .. } ],
        AppendTo[ problems, label <> " is a list of rules without a fusion ring; give it as code -> solutions" ],
        MapIndexed[ collect[ #1, label <> "[[" <> ToString[ First[#2] ] <> "]]" ]&, list ]
      ];

    collect[ path_String, label_ ] :=
      Which[
        awdRingFolderQ[path],
          searchFile[ FileNameJoin[ { path, "unique_full_solutions.wxf" } ] ],
        DirectoryQ[path],
          With[ { folders = Select[ FileNames[ "*", path ], awdRingFolderQ ] },
            If[
              folders === { },
              AppendTo[ problems, "the folder " <> path <> " has no ring folders with unique_full_solutions.wxf" ],
              Scan[ collect[ #, label ]&, folders ]
            ]
          ],
        FileExistsQ[path] && FileNameTake[path] === "unique_full_solutions.wxf" &&
        awdRingFolderQ[ DirectoryName[path] ],
          searchFile[path],
        FileExistsQ[path],
          With[ {
            content =
              Quiet @ If[ MemberQ[ { "m", "wl" }, ToLowerCase @ FileExtension[path] ], Get[path], Import[path] ]
            },
            If[
              MatchQ[ content, _FusionCategory | _List | _Rule ],
              collect[ content, path ],
              AppendTo[ problems, "the file " <> path <> " does not contain fusion categories" ]
            ]
          ],
        True,
          AppendTo[ problems, "there is no file or folder " <> path ]
      ];

    collect[ other_, label_ ] :=
      AppendTo[ problems, label <> " is not a fusion category but has head " <> ToString[ Head[other] ] ];

    collect[ candidates, "candidates" ];

    Scan[ awdNote[ "Error", None, "Candidates: " <> # <> "." ]&, Take[ problems, UpTo[10] ] ];
    If[
      Length[problems] > 10,
      awdNote[ "Error", None, ToString[ Length[problems] - 10 ] <> " more problems with the candidates." ]
    ];
    batches
  ];

(* The candidate as an item on the ring ring of the database, with the objects in the order of that ring.
   Throws the reason to awdSkip if it can not be used *)
awdCandidateItem[ cat_, ring_, symbols_Association ] :=
  Module[ { data, ring0, permutation, permuted, f, r, p, braided, relabel, numeric, rules },
    If[ MissingQ[cat], Throw[ First[cat], awdSkip ] ];
    If[ !awdCategoryQ[cat], Throw[ "it is not a FusionCategory object", awdSkip ] ];
    data = First[cat];
    ring0 = Quiet @ CheckAbort[ FusionRing[cat], $Failed ];
    If[ !awdRingQ[ring0], Throw[ "it has no fusion ring", awdSkip ] ];

    (* The permutation that gives the objects of the candidate the labels they have in the database *)
    permuted = ring0["MultiplicationTable"] =!= ring["MultiplicationTable"];
    permutation =
      If[
        permuted,
        Quiet @ CheckAbort[ WhichPermutation[ ring, ring0 ], $Failed ],
        Range @ Length @ ring["MultiplicationTable"]
      ];
    If[
      !VectorQ[ permutation, IntegerQ ] || Sort[permutation] =!= Range @ Length @ ring["MultiplicationTable"],
      Throw[ "its fusion ring is not the ring with this code", awdSkip ]
    ];
    relabel = If[ permuted, PermuteSymbols[ #, permutation ]&, SortBy[ #, First ]& ];

    f = Lookup[ data, "FSymbols", Missing[] ];
    r = Lookup[ data, "RSymbols", Missing[] ];
    p = Lookup[ data, "PivotalStructure", Missing[] ];
    If[ !MatchQ[ f, { __Rule } ], Throw[ "it has no F-symbols", awdSkip ] ];
    If[ !MatchQ[ p, { __Rule } ], Throw[ "it has no pivotal structure", awdSkip ] ];
    braided = MatchQ[ r, { __Rule } ];
    If[ !braided && !MissingQ[r] && r =!= { }, Throw[ "its R-symbols are not a list of rules", awdSkip ] ];

    f = relabel[f];
    p = relabel[p];
    r = If[ braided, relabel[r], { } ];
    If[
      Keys[f] =!= symbols["F"] || Keys[p] =!= symbols["P"] || ( braided && Keys[r] =!= symbols["R"] ),
      Throw[ "its symbols are not the symbols of the ring", awdSkip ]
    ];

    rules = Join[ f, r, p ];
    numeric = awdNumeric /@ Values[rules];
    If[ MemberQ[ numeric, $Failed ], Throw[ "not all values of its symbols are exact numbers", awdSkip ] ];
    If[
      MemberQ[ Take[ numeric, -( Length[r] + Length[p] ) ], 0 ],
      Throw[ "an R-symbol or a pivotal coefficient is 0", awdSkip ]
    ];
    (* An F-symbol that is 0 without being written as 0 is written as 0 from here on *)
    f = Thread[ Keys[f] -> MapThread[ If[ #2 === 0, 0, #1 ]&, { Values[f], Take[ numeric, Length[f] ] } ] ];

    <|
      "Braided"  -> braided,
      "Exact"    -> <| "F" -> f, "R" -> r, "P" -> p |>,
      "Numeric"  -> SortBy[ Thread[ Keys[rules] -> numeric ], First ],
      "Data"     -> data,
      "Permuted" -> permuted
    |>
  ];


(*
+---------------------------------------------------------------------------+
|                         EQUIVALENCE OF CATEGORIES                         |
+---------------------------------------------------------------------------+

  As in DeleteEquivalentSolutions. The automorphisms of the ring permute the configurations of zeros of the
  F-symbols. Every item is first permuted such that its zeros are those of the first configuration z0 of
  its orbit. Two items with the same z0 are then equivalent if an automorphism that leaves z0 as it is
  maps the values of the gauge invariants of the one to those of the other.

  This is done four times, with the invariants of
    "F"     the F-symbols                                  (5th index)
    "FR"    the F- and R-symbols                           (6th index)
    "FP"    the F-symbols and pivotal coefficients         (7th index)
    "FPR"   all symbols                                    (is it the same category?)
  A class is a string: number of the configuration of zeros, a point, and the number of the class.
*)

$awdLevels =
  <|
    "F"   -> { "FSymbols" },
    "FR"  -> { "FSymbols", "RSymbols" },
    "FP"  -> { "FSymbols", "PSymbols" },
    "FPR" -> { "FSymbols", "PSymbols", "RSymbols" }
  |>;

awdItemLevels[ item_ ] :=
  If[ TrueQ[ item["Braided"] ], { "F", "FP", "FR", "FPR" }, { "F", "FP" } ];

awdInvariants[ ring_, z0_, level_String ] :=
  With[ {
    invariants =
      awdGuard[ GaugeInvariants[ ring, "Zeros" -> z0, "IncludeOnly" -> $awdLevels[level] ] ]
    },
    If[ !ListQ[invariants], Throw[ "GaugeInvariants failed for the symbols " <> level <> ".", awdStopRing ] ];
    invariants
  ];

(* invariants is an association level -> gauge invariants. Returns level -> list with, for every
   automorphism in stabilizer, the values of the invariants of rules after that automorphism *)
awdOrbit[ rules:{ __Rule }, stabilizer:{ { __Integer } .. }, invariants_Association ] :=
  Module[ { values, tables },
    tables = Dispatch[ PermuteSymbols[ rules, # ] ]& /@ stabilizer;
    values = Table[ ReplaceAll[ list, table ], { table, tables }, { list, Values[invariants] } ];
    If[
      !AllTrue[ values, AllTrue[ #, VectorQ[ #, NumberQ ]& ]& ],
      Throw[ "The gauge invariants could not be evaluated numerically.", awdStopRing ]
    ];
    AssociationThread[ Keys[invariants] -> Transpose[values] ]
  ];

awdOrbit[ ___ ] :=
  Throw[ "Internal error: awdOrbit needs rules, permutations and gauge invariants.", awdStopRing ];

(* A number per list of invariants, to find out fast that two lists are different. Lists that are the same
   give numbers that differ by much less than $awdDifferent *)
awdProjection[ values_List, weights_List ] :=
  If[
    Length[values] =!= Length[weights],
    Throw[ "Internal error: lists of gauge invariants and weights of different length.", awdStopRing ],
    If[ values === { }, 0, weights . ( values / Sqrt[ 1 + Abs[values]^2 ] ) ]
  ];

awdProjection[ ___ ] :=
  Throw[ "Internal error: awdProjection needs a list of numbers and a list of weights.", awdStopRing ];

awdRandomWeights[ n_Integer ] :=
  If[ n == 0, { }, RandomComplex[ { -1 - I, 1 + I }, n, WorkingPrecision -> $awdPrecision ] ];

(* The configuration of zeros of numerical rules: the rules with value 0, sorted *)
awdZeros[ rules_List ] :=
  Sort @ Cases[ rules, HoldPattern[ _ -> 0 ] ];

(* PermuteSymbols, also for a list without rules: most categories have no zeros *)
awdPermute[ { }, _List ] :=
  { };

awdPermute[ rules_List, permutation_List ] :=
  PermuteSymbols[ rules, permutation ];

(* The first configuration of the orbit of zeros, and an automorphism that maps zeros to it *)
awdFirstZeros[ zeros_List, automorphisms_List ] :=
  With[ { images = awdPermute[ zeros, # ]& /@ automorphisms },
    With[ { position = First @ Ordering[ images, 1 ] },
      { images[[position]], automorphisms[[position]] }
    ]
  ];

(* rules with a random gauge transform applied to it. A zero stays the integer 0 *)
awdRandomGauge[ ring_, rules_List ] :=
  Module[ { g, symbols, transforms, variables, values },
    symbols = Keys[rules];
    transforms = GaugeSymmetries[ ring, symbols, g ][ "Transforms" ];
    If[
      !MatchQ[ transforms, { __Rule } ] || Keys[transforms] =!= symbols,
      Throw[ "GaugeSymmetries did not return the transforms of the symbols.", awdStopRing ]
    ];
    variables = Union @ Cases[ Values[transforms], _g, { 0, Infinity } ];
    values =
      Thread[
        variables ->
        RandomReal[ { 1/2, 2 }, Length[variables], WorkingPrecision -> $awdPrecision ] *
        Exp[ I * RandomReal[ { 0, 2 Pi }, Length[variables], WorkingPrecision -> $awdPrecision ] ]
      ];
    Thread[
      symbols ->
      MapThread[
        If[ #1 === 0, 0, #2 ]&,
        { Values[rules], Values[transforms] /. Dispatch[values] /. Dispatch[rules] }
      ]
    ]
  ];

(* The classes of the items of one ring: a list with, for every item, an association level -> class *)
awdClassify[ ring_, items_List, selfTest_ ] :=
  Module[ { automorphisms, zeros, distinct, firsts, which, canonical, classes, indices, found },
    automorphisms = awdGuard[ FusionRingAutomorphisms[ring] ];
    If[
      !MatchQ[ automorphisms, { { __Integer } .. } ],
      Throw[ "FusionRingAutomorphisms did not return permutations.", awdStopRing ]
    ];

    (* For every different configuration of zeros: the first configuration of its orbit, and an automorphism
       that maps it to that one. which[[n]] is the position of the configuration of item n *)
    zeros = awdZeros[ #["Numeric"] ]& /@ items;
    distinct = DeleteDuplicates[zeros];
    firsts = awdFirstZeros[ #, automorphisms ]& /@ distinct;
    which = Function[ z, SelectFirst[ Range @ Length[distinct], distinct[[#]] === z & ] ] /@ zeros;
    canonical = DeleteDuplicates[ First /@ firsts ];
    If[
      !VectorQ[ which, IntegerQ ],
      Throw[ "Internal error: the zeros of a category are not among the zeros of the categories.", awdStopRing ]
    ];

    (* The items with the same first configuration are compared with each other. Only data goes to
       awdClassifyGroup: the items, and for every item its automorphism *)
    classes = ConstantArray[ Null, Length[items] ];
    Do[
      indices = Select[ Range @ Length[items], firsts[[ which[[#]], 1 ]] === canonical[[g]] & ];
      found =
        awdClassifyGroup[
          ring, items[[indices]], canonical[[g]], firsts[[ which[[indices]], 2 ]], automorphisms, g, selfTest
        ];
      If[
        !MatchQ[ found, { __Association } ] || Length[found] =!= Length[indices],
        Throw[ "Internal error: the classes of the categories of a ring could not be determined.", awdStopRing ]
      ];
      classes[[indices]] = found,
      { g, Length[canonical] }
    ];
    If[
      !AllTrue[
        Range @ Length[items],
        AssociationQ[ classes[[#]] ] && Keys[ classes[[#]] ] === awdItemLevels[ items[[#]] ] &&
        AllTrue[ Values[ classes[[#]] ], StringQ ] &
      ],
      Throw[ "Internal error: not every category got its classes.", awdStopRing ]
    ];
    classes
  ];

(* The items all have the zeros z0 after their automorphism in toFirst (a list of permutations, one per
   item). Returns the list of associations level -> class of the items *)
awdClassifyGroup[
    ring_, items_List, z0_List, toFirst_List, automorphisms_List, number_Integer, selfTest_
  ] :=
  Module[
    { stabilizer, levels, invariants, weights, standard, representatives, result, orbit, projections, class,
      found, first, scrambled, sigma, target, one, other
    },
    If[
      Length[toFirst] =!= Length[items] || !MatchQ[ toFirst, { { __Integer } .. } ],
      Throw[ "Internal error: there is not one automorphism per category.", awdStopRing ]
    ];
    stabilizer = Select[ automorphisms, awdPermute[ z0, # ] === z0 & ];
    If[
      stabilizer === { },
      Throw[ "Internal error: no automorphism keeps the zeros of the categories where they are.", awdStopRing ]
    ];
    levels = If[ AnyTrue[ items, TrueQ[ #["Braided"] ]& ], { "F", "FP", "FR", "FPR" }, { "F", "FP" } ];
    invariants = AssociationMap[ awdInvariants[ ring, z0, # ]&, levels ];
    weights = AssociationMap[ awdRandomWeights[ Length[ invariants[#] ] ]&, levels ];

    (* The numerical symbols of every item after its automorphism: these all have the zeros z0 *)
    standard = MapThread[ PermuteSymbols, { #["Numeric"]& /@ items, toFirst } ];
    If[
      !AllTrue[ standard, MatchQ[ #, { __Rule } ] && awdZeros[#] === z0 & ],
      Throw[
        "Internal error: PermuteSymbols did not give the symbols with their zeros in the first place.",
        awdStopRing
      ]
    ];

    (* A random gauge transform and a random automorphism of an item must give an equivalent item *)
    If[
      TrueQ[selfTest],
      first = First @ Join[ Select[ Range @ Length[items], TrueQ[ items[[#]]["Braided"] ]& ], { 1 } ];
      sigma = RandomChoice[automorphisms];
      scrambled = PermuteSymbols[ awdRandomGauge[ ring, items[[first]]["Numeric"] ], sigma ];
      If[
        !MatchQ[ scrambled, { __Rule } ],
        Throw[ "Self test failed: a gauge transform and an automorphism did not give symbols.", awdStopRing ]
      ];
      target = awdFirstZeros[ awdZeros[scrambled], automorphisms ];
      If[
        First[target] =!= z0,
        Throw[ "Self test failed: an automorphism changed the orbit of the zeros.", awdStopRing ]
      ];
      one =
        awdOrbit[
          PermuteSymbols[ scrambled, Last[target] ], stabilizer,
          KeyTake[ invariants, awdItemLevels[ items[[first]] ] ]
        ];
      other =
        awdOrbit[
          standard[[first]], { Range @ Length[sigma] }, KeyTake[ invariants, awdItemLevels[ items[[first]] ] ]
        ];
      Do[
        If[
          !TrueQ @ AnyTrue[ one[level], awdSameVectorQ[ #, First @ other[level] ]& ],
          Throw[
            "Self test failed: a gauge transform and an automorphism of a category gave a category that " <>
            "is not equivalent to it (symbols " <> level <> ").",
            awdStopRing
          ]
        ],
        { level, Keys[one] }
      ]
    ];

    (* level -> list of { class, values of the invariants, projection } *)
    representatives = AssociationMap[ { }&, levels ];
    result = { };
    Do[
      orbit = awdOrbit[ standard[[n]], stabilizer, KeyTake[ invariants, awdItemLevels[ items[[n]] ] ] ];
      class = <||>;
      Do[
        projections = awdProjection[ #, weights[level] ]& /@ orbit[level];
        If[
          !VectorQ[ projections, NumberQ ] || Length[projections] =!= Length[stabilizer],
          Throw[ "Internal error: the gauge invariants of a category could not be compared.", awdStopRing ]
        ];
        found = None;
        Do[
          If[
            found === None &&
            TrueQ @ AnyTrue[
              Range @ Length[projections],
              (
                TrueQ[
                  Abs[ projections[[#]] - representative[[3]] ] <
                  $awdDifferent * Max[ 1, Abs[ projections[[#]] ], Abs[ representative[[3]] ] ]
                ] &&
                awdSameVectorQ[ orbit[level][[#]], representative[[2]] ]
              )&
            ],
            found = representative[[1]]
          ],
          { representative, representatives[level] }
        ];
        If[
          found === None,
          found = ToString[number] <> "." <> ToString[ Length[ representatives[level] ] + 1 ];
          representatives[level] =
            Append[ representatives[level], { found, First @ orbit[level], First[projections] } ]
        ];
        class[level] = found,
        { level, Keys[orbit] }
      ];
      AppendTo[ result, class ],
      { n, Length[items] }
    ];
    result
  ];

(* The exact solution of an item with the symbols of a level, for DeleteEquivalentSolutions *)
awdExactSolution[ item_, level_String ] :=
  Join @@ (
    item["Exact"] /@ Switch[ level, "F", { "F" }, "FR", { "F", "R" }, "FP", { "F", "P" }, _, { "F", "P", "R" } ]
  );

(* Stops the work on the ring if DeleteEquivalentSolutions finds another number of classes *)
awdCrossCheck[ ring_, items_List, classes_List ] :=
  Do[
    With[ { indices = Select[ Range @ Length[items], MemberQ[ awdItemLevels[ items[[#]] ], level ]& ] },
      If[
        Length[indices] > 1,
        With[ {
          mine = Length @ DeleteDuplicates[ #[level]& /@ classes[[indices]] ],
          theirs =
            awdGuard[
              DeleteEquivalentSolutions[
                awdExactSolution[ items[[#]], level ]& /@ indices, ring, "Numeric" -> True, "Accuracy" -> 64
              ]
            ]
          },
          If[
            !ListQ[theirs] || Length[theirs] =!= mine,
            Throw[
              "For the symbols " <> level <> " this script finds " <> ToString[mine] <>
              " classes of equivalent categories, and DeleteEquivalentSolutions " <>
              If[ ListQ[theirs], ToString[ Length[theirs] ], "none (it gave up or was aborted)" ] <>
              ". \"CrossCheck\" -> False skips this comparison.",
              awdStopRing
            ]
          ]
        ]
      ]
    ],
    { level, { "F", "FP", "FR", "FPR" } }
  ];

(* The class that says whether two items are the same category *)
awdFullClass[ item_, class_Association ] :=
  If[ item["Braided"], "braided " <> class["FPR"], "not braided " <> class["FP"] ];


(*
+---------------------------------------------------------------------------+
|                               THE CODES                                   |
+---------------------------------------------------------------------------+

  In what follows a labelled item is an association with
    "F", "FR", "FP"   its classes ("FR" is None without braiding)
    "Braided"
  and, for an entry of the file, "f", "b", "p": the last three numbers of its code. For a new category,
  "Key" is the list that decides which category comes first: the smaller list.
*)

(* What is wrong with the indices of the entries db of a ring *)
awdLabelProblems[ db_List ] :=
  Module[ { problems = { }, byClass, byIndex },
    byClass = Select[ GroupBy[ db, ( #["F"]& ) -> ( #["f"]& ), Union ], Length[#] > 1 & ];
    If[
      Length[byClass] > 0,
      AppendTo[
        problems,
        "categories with equivalent F-symbols have different 5th indices: " <> awdSome[ Values[byClass] ]
      ]
    ];
    byIndex = Select[ GroupBy[ db, ( #["f"]& ) -> ( #["F"]& ), Union ], Length[#] > 1 & ];
    If[
      Length[byIndex] > 0,
      AppendTo[
        problems,
        "the 5th indices " <> awdSome[ Keys[byIndex] ] <> " are used for F-symbols that are not equivalent"
      ]
    ];
    byIndex = Select[ GroupBy[ db, ( #["f"]& ) -> ( #["Braided"]& ), Union ], Length[#] > 1 & ];
    If[
      Length[byIndex] > 0,
      AppendTo[
        problems,
        "the 5th indices " <> awdSome[ Keys[byIndex] ] <> " have categories with and without braiding"
      ]
    ];
    byClass =
      Select[
        GroupBy[ Select[ db, #["Braided"]& ], ( #["FR"]& ) -> ( { #["f"], #["b"] }& ), Union ],
        Length[#] > 1 &
      ];
    If[
      Length[byClass] > 0,
      AppendTo[
        problems,
        "categories with equivalent F- and R-symbols have different 5th and 6th indices: " <>
        awdSome[ Values[byClass] ]
      ]
    ];
    byIndex =
      Select[
        GroupBy[ Select[ db, #["Braided"]& ], ( { #["f"], #["b"] }& ) -> ( #["FR"]& ), Union ],
        Length[#] > 1 &
      ];
    If[
      Length[byIndex] > 0,
      AppendTo[
        problems,
        "the 5th and 6th indices " <> awdSome[ Keys[byIndex] ] <> " are used for braidings that are not equivalent"
      ]
    ];
    byIndex = Select[ GroupBy[ db, ( { #["f"], #["p"] }& ) -> ( #["FP"]& ), Union ], Length[#] > 1 & ];
    If[
      Length[byIndex] > 0,
      AppendTo[
        problems,
        "the 5th and 7th indices " <> awdSome[ Keys[byIndex] ] <>
        " are used for pivotal structures that are not equivalent"
      ]
    ];
    problems
  ];

(* Why the new category new can not get a code that follows the rules, given the entries db of its ring.
   An empty list if it can *)
awdConflicts[ db_List, new_Association ] :=
  Module[ { reasons = { }, sameF, fs, f, group, sameFR, bs, ps },
    sameF = Select[ db, #["F"] === new["F"] & ];
    fs = Union[ #["f"]& /@ sameF ];
    If[
      Length[fs] > 1,
      AppendTo[ reasons, "entries with equivalent F-symbols have different 5th indices " <> ToString[fs] ]
    ];
    If[
      fs =!= { },
      f = First[fs];
      group = Select[ db, #["f"] === f & ];
      If[
        AnyTrue[ group, #["F"] =!= new["F"] & ],
        AppendTo[ reasons, "the 5th index " <> ToString[f] <> " is also used for F-symbols that are not equivalent" ]
      ];
      If[
        new["Braided"] && AnyTrue[ sameF, !#["Braided"]& ],
        AppendTo[ reasons, "it is braided, but the file has its fusion category without braiding (6th index 0)" ]
      ];
      If[
        !new["Braided"] && AnyTrue[ sameF, #["Braided"]& ],
        AppendTo[ reasons, "it has no R-symbols, but its fusion category is braided in the file" ]
      ];
      If[
        new["Braided"],
        sameFR = Select[ db, #["Braided"] && #["FR"] === new["FR"] & ];
        bs = Union[ { #["f"], #["b"] }& /@ sameFR ];
        If[
          Length[bs] > 1,
          AppendTo[
            reasons,
            "entries with equivalent F- and R-symbols have different 5th and 6th indices " <> ToString[bs]
          ]
        ];
        If[
          bs =!= { } && AnyTrue[ group, #["Braided"] && #["b"] === bs[[ 1, 2 ]] && #["FR"] =!= new["FR"] & ],
          AppendTo[
            reasons,
            "the 6th index " <> ToString[ bs[[ 1, 2 ]] ] <> " is also used for a braiding that is not equivalent"
          ]
        ]
      ];
      ps = Union[ #["p"]& /@ Select[ group, #["FP"] === new["FP"] & ] ];
      If[
        ps =!= { } && Select[ ps, awdPureQ[ group, new["FP"], # ]& ] === { },
        AppendTo[
          reasons,
          "the 7th indices " <> ToString[ps] <> " of the equivalent pivotal categories are also used for " <>
          "pivotal categories that are not equivalent"
        ]
      ]
    ];
    reasons
  ];

(* True if, in the entries group with one 5th index, the 7th index p is only used for the class class *)
awdPureQ[ group_List, class_, p_ ] :=
  !AnyTrue[ group, #["p"] === p && #["FP"] =!= class & ];

(* The last three numbers of the codes of the new categories new, given the entries db of their ring.
   With impure = True a 7th index that the file uses for several classes may be used again *)
awdAssign[ db_List, new_List, impure_ ] :=
  Module[
    { used, order, fOf, nextF, labels, group, members, bOf, nextB, bOfMember, pOf, nextP, classes, have, need,
      class, b, free
    },
    used = { #["f"], #["b"], #["p"] }& /@ db;

    (* The new categories, the nicest first *)
    order = SortBy[ Range @ Length[new], { Function[ i, new[[i]]["Key"] ], Identity } ];

    (* 5th index *)
    fOf = <||>;
    Scan[ ( fOf[ #["F"] ] = Min[ Lookup[ fOf, #["F"], Infinity ], #["f"] ] )&, db ];
    nextF = Max[ 0, #["f"]& /@ db ];
    Scan[
      Function[ i,
        If[ !KeyExistsQ[ fOf, new[[i]]["F"] ], nextF++; fOf[ new[[i]]["F"] ] = nextF ]
      ],
      order
    ];

    labels = ConstantArray[ Null, Length[new] ];
    Do[
      group = Select[ db, #["f"] === f & ];
      members = Select[ order, fOf[ new[[#]]["F"] ] === f & ];

      (* 6th index *)
      bOf = <||>;
      Scan[ If[ #["Braided"], bOf[ #["FR"] ] = Min[ Lookup[ bOf, #["FR"], Infinity ], #["b"] ] ]&, group ];
      nextB = Max[ 0, #["b"]& /@ group ];
      Scan[
        Function[ i,
          If[
            new[[i]]["Braided"] && !KeyExistsQ[ bOf, new[[i]]["FR"] ],
            nextB++;
            bOf[ new[[i]]["FR"] ] = nextB
          ]
        ],
        members
      ];
      bOfMember = AssociationMap[ Function[ i, If[ new[[i]]["Braided"], bOf[ new[[i]]["FR"] ], 0 ] ], members ];

      (* 7th index. First the indices that the file has for every class *)
      pOf = <||>;
      Scan[
        Function[ entry,
          If[
            TrueQ[impure] || awdPureQ[ group, entry["FP"], entry["p"] ],
            pOf[ entry["FP"] ] = Union[ Lookup[ pOf, entry["FP"], { } ], { entry["p"] } ]
          ]
        ],
        group
      ];
      nextP = Max[ 0, #["p"]& /@ group ];

      (* Then every class, the nicest first, gets the new indices that it needs: the largest number of new
         categories of that class with one 6th index, minus the indices of the class that are free there.
         That is one index, unless categories that are not equivalent have the same 5th and 6th index and
         equivalent pivotal structures *)
      classes = DeleteDuplicates[ Function[ i, new[[i]]["FP"] ] /@ members ];
      Do[
        have = Lookup[ pOf, c, { } ];
        need =
          Max[
            0,
            Function[ b0,
              Length @ Select[ members, new[[#]]["FP"] === c && bOfMember[#] === b0 & ] -
              Length @ Select[ have, !MemberQ[ used, { f, b0, # } ]& ]
            ] /@ Union[ bOfMember /@ Select[ members, new[[#]]["FP"] === c & ] ]
          ];
        pOf[c] = Join[ have, nextP + Range[need] ];
        nextP = nextP + need,
        { c, classes }
      ];

      (* Every category gets the first index of its class that gives a code that is not in use *)
      Scan[
        Function[ i,
          class = new[[i]]["FP"];
          b = bOfMember[i];
          free = Select[ pOf[class], !MemberQ[ used, { f, b, # } ]& ];
          If[
            free === { },
            nextP++;
            pOf[class] = Append[ pOf[class], nextP ];
            free = { nextP }
          ];
          labels[[i]] = { f, b, First[free] };
          AppendTo[ used, labels[[i]] ]
        ],
        members
      ],
      { f, Union[ fOf[ #["F"] ]& /@ new ] }
    ];
    labels
  ];


(*
+---------------------------------------------------------------------------+
|                    FROM A NEW CATEGORY TO ITS ENTRY                       |
+---------------------------------------------------------------------------+
*)

(* A version 1 uuid, like those of the database: the time in units of 100 ns since 15 October 1582, followed
   by random numbers. AbsoluteTime counts the seconds since 1 January 1900 *)
awdNewUUID[ taken_List ] :=
  Module[ { time, hex, uuid },
    hex = IntegerString[ #1, 16, #2 ]&;
    $awdUUIDCounter++;
    time = Round[ ( AbsoluteTime[ TimeZone -> 0 ] + 10010304000 ) * 10^7 ] + $awdUUIDCounter;
    uuid =
      StringRiffle[
        {
          hex[ BitAnd[ time, 2^32 - 1 ], 8 ],
          hex[ BitAnd[ BitShiftRight[ time, 32 ], 2^16 - 1 ], 4 ],
          hex[ 2^12 + BitAnd[ BitShiftRight[ time, 48 ], 2^12 - 1 ], 4 ],
          hex[ 2^15 + RandomInteger[ 2^14 - 1 ], 4 ],
          hex[ BitOr[ 2^40, RandomInteger[ 2^48 - 1 ] ], 12 ]
        },
        "-"
      ];
    If[ MemberQ[ taken, uuid ] || !awdUUIDQ[uuid], awdNewUUID[taken], uuid ]
  ];

(* How the pentagon, hexagon and pivotal equations are compared, as in AllFusionCategories *)
awdEquationCheck[ equation_Equal ] :=
  TrueQ[ Abs[ N[ Subtract @@ equation, { Infinity, 64 } ] ] < 10^-32 ];

awdEquationCheck[ other_ ] :=
  other;

(* True if the item satisfies the equations. The results are remembered in $awdEquationCache, which is
   emptied for every ring: many categories of a ring have the same F-symbols. A check that was aborted is
   remembered as well: every category that needs it is then left out, with that reason *)
awdRemember[ key_, test_ ] :=
  With[ { hash = Hash[key] },
    If[
      !KeyExistsQ[ $awdEquationCache, hash ],
      $awdEquationCache[hash] = Quiet @ awdGuard[ test[] ]
    ];
    If[
      $awdEquationCache[hash] === $Failed,
      Throw[ "the check of its equations was aborted", awdSkip ],
      TrueQ[ $awdEquationCache[hash] ]
    ]
  ];

awdEquationsQ[ item_, ring_ ] :=
  With[ { f = item["Exact"]["F"], r = item["Exact"]["R"], p = item["Exact"]["P"] },
    awdRemember[
      { "pentagon", f },
      CheckPentagonEquations[ ring, f, "PreEqualCheck" -> awdEquationCheck ]&
    ] &&
    (
      !item["Braided"] ||
      awdRemember[
        { "hexagon", f, r },
        CheckHexagonEquations[ ring, f, r, "PreEqualCheck" -> awdEquationCheck ]&
      ]
    ) &&
    awdRemember[
      { "pivotal", f, p },
      CheckPivotalEquations[ ring, f, p, "PreEqualCheck" -> awdEquationCheck ]&
    ]
  ];

(* The names of the entry without the subscript _{f,b,p} of its own code: an association convention ->
   list of names or Null. $Failed if the names do not all end with that subscript *)
awdSubscript[ code_List ] :=
  "_{" <> StringRiffle[ ToString /@ code[[ 5 ;; 7 ]], "," ] <> "}";

awdNameStems[ entry_Association ] :=
  With[ { names = Lookup[ entry, "tex_names", Null ], code = Lookup[ entry, "anyonwiki_code", Null ] },
    If[
      !AssociationQ[names] || !( VectorQ[ code, IntegerQ ] && Length[code] === 7 ),
      $Failed,
      With[ { subscript = awdSubscript[code] },
        Catch[
          Map[
            Function[ list,
              Which[
                list === Null,
                  Null,
                VectorQ[ list, StringQ ] && AllTrue[ list, Function[ name, StringEndsQ[ name, subscript ] ] ],
                  Function[ name, StringDrop[ name, -StringLength[subscript] ] ] /@ list,
                True,
                  Throw[ $Failed, awdNames ]
              ]
            ],
            names
          ],
          awdNames
        ]
      ]
    ]
  ];

awdNamesFromStems[ stems_Association, code_List ] :=
  With[ { subscript = awdSubscript[code] },
    Map[ Function[ list, If[ list === Null, Null, Function[ name, name <> subscript ] /@ list ] ], stems ]
  ];

(* The entry of a new category, with { 0, 0, 0 } for the last three numbers of its code: these are only
   known when all new categories of the ring have an entry. Throws the reason to awdSkip if there is no
   entry *)
awdNewEntry[ item_, ring_, code4_List, uuid_String, settings_Association ] :=
  Module[ { data, completed, cat, entry },
    data =
      Join[
        <|
          "FusionRing"       -> ring,
          "FSymbols"         -> item["Exact"]["F"],
          "RSymbols"         -> If[ item["Braided"], item["Exact"]["R"], Missing[ "NonBraidedCategory" ] ],
          "PivotalStructure" -> item["Exact"]["P"]
        |>,
        KeyDrop[
          item["Data"],
          Join[
            { "FusionRing", "FSymbols", "RSymbols", "PivotalStructure", "FormalParameters", "UUID" },
            (* After a permutation of the objects these would be in the old order *)
            If[ TrueQ[ item["Permuted"] ], { "Twists", "SMatrix", "Modular" }, { } ]
          ]
        ]
      ];

    completed = awdGuard[ AddMissingData[ FusionCategory[data] ] ];
    If[ !awdCategoryQ[completed], Throw[ "AddMissingData did not return a fusion category", awdSkip ] ];
    If[
      Lookup[ First[completed], "FSymbols" ] =!= data["FSymbols"] ||
      Lookup[ First[completed], "RSymbols" ] =!= data["RSymbols"] ||
      Lookup[ First[completed], "PivotalStructure" ] =!= data["PivotalStructure"],
      Throw[ "AddMissingData changed the symbols", awdSkip ]
    ];

    cat =
      FusionCategory[
        Join[ First[completed], <| "FormalParameters" -> Join[ code4, { 0, 0, 0 } ], "UUID" -> uuid |> ]
      ];
    entry =
      awdGuard[
        AnyonWikiRecord[ cat, "Software" -> settings["Software"], "References" -> settings["References"] ]
      ];
    If[ !AssociationQ[entry], Throw[ "AnyonWikiRecord did not return an entry", awdSkip ] ];
    { entry, cat }
  ];

(* Throws the reason to awdSkip if the entry is not a complete and correct entry for the item *)
awdCheckEntry[ entry_Association, item_, uuid_String, ringUUID_String, code4_List, rank_Integer ] :=
  Module[ { written, check, numbers },
    If[ Lookup[ entry, "uuid", Null ] =!= uuid, Throw[ "its entry does not have its uuid", awdSkip ] ];
    If[
      Lookup[ entry, "fusion_ring", Null ] =!= ringUUID,
      Throw[ "its entry does not refer to the fusion ring", awdSkip ]
    ];
    If[
      Lookup[ entry, "anyonwiki_code", Null ] =!= Join[ code4, { 0, 0, 0 } ],
      Throw[ "its entry does not have the code of the ring", awdSkip ]
    ];
    If[
      !AllTrue[
        { "is_braided", "is_pivotal", "is_spherical", "is_unitary", "is_ribbon", "is_modular", "in_unitary_gauge" },
        Function[ key, MemberQ[ { True, False }, Lookup[ entry, key, Null ] ] ]
      ],
      Throw[
        "its entry does not say whether it is braided, pivotal, spherical, unitary, ribbon and modular",
        awdSkip
      ]
    ];
    If[
      entry["is_braided"] =!= item["Braided"] || entry["is_pivotal"] =!= True,
      Throw[ "its entry is wrong about the braiding or the pivotal structure", awdSkip ]
    ];

    (* The symbols that were written, read back as the entries of the file are read, are those of the item *)
    written = awdEntryItem[ entry, rank ];
    If[ StringQ[written], Throw[ "of its entry, " <> written, awdSkip ] ];
    If[
      Keys[ written["Numeric"] ] =!= Keys[ item["Numeric"] ] ||
      !TrueQ @ Catch[ awdSameVectorQ[ Values[ written["Numeric"] ], Values[ item["Numeric"] ] ], awdStopRing ],
      Throw[ "the symbols in its entry are not its symbols", awdSkip ]
    ];

    (* The other exact numbers agree with their numerical values *)
    check[ exact_, numeric_ ] :=
      Which[
        Lookup[ entry, exact, Null ] === Null && Lookup[ entry, numeric, Null ] === Null,
          True,
        True,
          numbers = awdNumber /@ Flatten[ { entry[exact] } ];
          !MemberQ[ numbers, $Failed ] &&
          awdAgreeQ[ numbers[[ All, 2 ]], Partition[ Flatten[ { entry[numeric] } ], 2 ] ]
      ];
    If[
      !TrueQ[ check[ "quantum_dimensions", "numeric_quantum_dimensions" ] ] ||
      !TrueQ[ check[ "twists", "numeric_twists" ] ] ||
      !TrueQ[ check[ "s_matrix", "numeric_s_matrix" ] ],
      Throw[
        "the quantum dimensions, twists or S-matrix in its entry do not agree with their numerical values",
        awdSkip
      ]
    ];
    If[
      Lookup[ entry, "quantum_dimensions", Null ] === Null ||
      ( entry["is_ribbon"] && Lookup[ entry, "twists", Null ] === Null ),
      Throw[ "its entry has no quantum dimensions, or it is ribbon and has no twists", awdSkip ]
    ];
  ];

(* True if two values that were read from JSON are the same. Machine numbers may differ in their last bits *)
awdSameJSONQ[ a_Association, b_Association ] :=
  Keys[a] === Keys[b] && AllTrue[ Keys[a], Function[ key, awdSameJSONQ[ a[key], b[key] ] ] ];

awdSameJSONQ[ a_List, b_List ] :=
  Length[a] === Length[b] && ( And @@ MapThread[ awdSameJSONQ, { a, b } ] );

awdSameJSONQ[ a_Real, b_Real ] :=
  a == b || Abs[ a - b ] <= 2.^-40 * Max[ Abs[a], Abs[b] ];

awdSameJSONQ[ a_, b_ ] :=
  a === b;

(* The text of the entry as it is written in the file, without comma, and the entry as Import reads it
   from that text. The text is written by ExportFusionCategories, to a file in the folder dir *)
awdEntryText[ entry_Association, dir_String ] :=
  Module[ { uuid, file, result, text, start, stop, json },
    uuid = entry["uuid"];
    file = FileNameJoin[ { dir, "entry-" <> uuid <> ".json" } ];
    result = awdGuard[ ExportFusionCategories[ file, { entry } ] ];
    If[
      result === $Failed || !FileExistsQ[file],
      Throw[ "ExportFusionCategories could not write its entry", awdSkip ]
    ];
    text = Last @ awdReadText[file];
    json = Quiet @ Import[ file, "RawJSON" ];
    Quiet @ DeleteFile[file];

    start = StringPosition[ text, "\n    \"" <> uuid <> "\": {\n" ];
    stop = StringPosition[ text, "\n    }" ];
    If[
      Length[start] =!= 1 || Length[stop] =!= 1 ||
      !StringStartsQ[ text, "{\n  \"data\": {\n    \"" <> uuid <> "\": {\n" ] ||
      StringTake[ text, { stop[[ 1, 2 ]] + 1, Min[ stop[[ 1, 2 ]] + 6, StringLength[text] ] } ] =!= "\n  },\n",
      Throw[ "ExportFusionCategories did not write its entry with the layout of the database", awdSkip ]
    ];
    If[
      !AssociationQ[json] || !AssociationQ[ Lookup[ json, "data", Null ] ] ||
      !awdSameJSONQ[ Lookup[ json["data"], uuid, Null ], entry ],
      Throw[ "its entry, read back from the text that was written for it, is not the same entry", awdSkip ]
    ];
    { StringTake[ text, { start[[ 1, 1 ]] + 1, stop[[ 1, 2 ]] } ], json["data"][uuid] }
  ];


(*
+---------------------------------------------------------------------------+
|                               ONE RING                                    |
+---------------------------------------------------------------------------+

  Returns an association with
    "Added"     list of <| "UUID", "Code", "Source", "Entry", "Text", ... |> for the new categories
    "Known"     list of <| "Source", "UUID", "Code" |>: candidates that are in the file
    "Repeated"  list of <| "Source", "SameAs" |>: candidates that are equivalent to an earlier candidate
    "Skipped"   list of <| "Source", "Reason" |>: candidates that could not be used
    "FileOnly"  uuids of the entries of the file that no candidate is equivalent to (none if there is no
                source of candidates for the ring)
  Throws a string to awdStopRing if nothing can be done for the ring.
*)

awdProcessRing[
    key_String, loaders_List, data_Association, audit_Association, settings_Association, takenUUIDs_List,
    dir_String
  ] :=
  Catch[
    Module[
      { code4, ring, rank, ringUUID, symbols, uuids, entries, offset, dbItems, raw, candidates = { }, skipped = { },
        items, classes, full, labelled, dbLabelled, duplicates, fileOnly, known = { }, repeated = { }, fresh = { },
        seen = <||>, mixed, conflicts, built = { }, uuid, taken, pair, keyOf, labels, sibling, stems, added = { },
        entry, textAndEntry, code, done = 0
      },
      $awdEquationCache = <||>;

      code4 = awdKeyCode[key];
      ring = FusionRingByCode[code4];
      If[ !awdRingQ[ring], Throw[ "Anyonica has no fusion ring with this code.", awdStopRing ] ];
      rank = Length @ ring["MultiplicationTable"];
      If[
        Max[ ring["MultiplicationTable"] ] =!= 1 || rank =!= code4[[1]] || code4[[2]] =!= 1,
        Throw[ "The ring is not a multiplicity-free ring of rank " <> ToString[ code4[[1]] ] <> ".", awdStopRing ]
      ];
      ringUUID = ring["UUID"];
      If[
        !awdUUIDQ[ringUUID],
        Throw[ "The fusion ring of Anyonica has no uuid. This needs Anyonica 0.9.29.1 or later.", awdStopRing ]
      ];
      symbols = <| "F" -> Sort @ FSymbols[ring], "R" -> Sort @ RSymbols[ring], "P" -> Sort @ PSymbols[ring] |>;

      (* The entries of the ring in the file *)
      uuids = Lookup[ audit["ByRing"], key, { } ];
      offset = Length[uuids];
      entries = data /@ uuids;
      With[ { other = Select[ uuids, Lookup[ data[#], "fusion_ring", Null ] =!= ringUUID & ] },
        If[
          other =!= { },
          Throw[
            "The entries " <> awdSome[other] <> " of this ring refer to another fusion ring than " <> ringUUID <>
            ", the uuid that Anyonica has for it.",
            awdStopRing
          ]
        ]
      ];
      dbItems = awdEntryItem[ #, rank ]& /@ entries;
      With[ { bad = Select[ Range[offset], StringQ[ dbItems[[#]] ]& ] },
        If[
          bad =!= { },
          Throw[
            "The entry " <> uuids[[ First[bad] ]] <> " can not be compared with: " <> dbItems[[ First[bad] ]] <> ".",
            awdStopRing
          ]
        ]
      ];
      With[ {
        bad =
          Select[
            Range[offset],
            Function[ i,
              Keys[ dbItems[[i]]["Exact"]["F"] ] =!= symbols["F"] ||
              Keys[ dbItems[[i]]["Exact"]["P"] ] =!= symbols["P"] ||
              ( dbItems[[i]]["Braided"] && Keys[ dbItems[[i]]["Exact"]["R"] ] =!= symbols["R"] )
            ]
          ]
        },
        If[
          bad =!= { },
          Throw[
            "The symbols of the entry " <> uuids[[ First[bad] ]] <> " are not the symbols of the ring.",
            awdStopRing
          ]
        ]
      ];

      (* The candidates *)
      raw = Join @@ ( Function[ loader, loader[] ] /@ loaders );
      Do[
        With[ { item = Catch[ awdCandidateItem[ candidate[[2]], ring, symbols ], awdSkip ] },
          If[
            StringQ[item],
            AppendTo[ skipped, <| "Source" -> candidate[[1]], "Reason" -> item |> ],
            AppendTo[ candidates, Append[ item, "Source" -> candidate[[1]] ] ]
          ]
        ],
        { candidate, raw }
      ];
      awdNote[
        "Info", key,
        ToString[offset] <> " entries in the file, " <> ToString[ Length[raw] ] <> " candidates" <>
        If[ skipped =!= { }, ", of which " <> ToString[ Length[skipped] ] <> " can not be used", "" ] <> "."
      ];
      (* Without candidates there is only something to do if the entries of the file are to be checked *)
      If[
        candidates === { } && ( offset == 0 || !TrueQ[ settings["CheckAllRings"] ] ),
        Throw[
          <|
            "Added" -> { }, "Known" -> { }, "Repeated" -> { }, "Skipped" -> skipped,
            "FileOnly" -> If[ loaders === { }, { }, uuids ]
          |>,
          awdDone
        ]
      ];

      (* Which categories are the same *)
      items = Join[ dbItems, candidates ];
      classes = Check[ awdClassify[ ring, items, settings["SelfTest"] ], $Failed ];
      If[
        !MatchQ[ classes, { __Association } ] || Length[classes] =!= Length[items],
        Throw[ "While the categories were compared a message was generated: see above.", awdStopRing ]
      ];
      awdNote[
        "Info", key,
        "Classes of equivalent symbols among the entries and the candidates together: " <>
        StringRiffle[
          Table[
            level <> " " <> ToString[ Length @ DeleteDuplicates @ DeleteMissing @ Lookup[ classes, level ] ],
            { level, { "F", "FR", "FP", "FPR" } }
          ],
          ", "
        ] <> "."
      ];
      If[
        TrueQ[ settings["CrossCheck"] ],
        awdNote[
          "Info", key,
          "Counting these classes once more with DeleteEquivalentSolutions. This can take long; " <>
          "\"CrossCheck\" -> False skips it."
        ];
        awdCrossCheck[ ring, items, classes ]
      ];
      full = MapThread[ awdFullClass, { items, classes } ];
      labelled =
        MapThread[
          Function[ { item, class },
            <|
              "F" -> class["F"], "FR" -> Lookup[ class, "FR", None ], "FP" -> class["FP"],
              "Braided" -> item["Braided"]
            |>
          ],
          { items, classes }
        ];

      (* The same category has the same F-symbols, the same braiding and the same pivotal structure, and
         the same braiding or the same pivotal structure has the same F-symbols *)
      If[
        AnyTrue[
          Values @ GroupBy[ Range @ Length[items], Function[ i, full[[i]] ] ],
          Function[ group, Length @ Union[ Function[ x, { x["F"], x["FR"], x["FP"] } ] /@ labelled[[group]] ] > 1 ]
        ] ||
        AnyTrue[
          Values @ GroupBy[ Select[ labelled, #["Braided"]& ], ( #["FR"]& ) -> ( #["F"]& ), Union ],
          Length[#] > 1 &
        ] ||
        AnyTrue[ Values @ GroupBy[ labelled, ( #["FP"]& ) -> ( #["F"]& ), Union ], Length[#] > 1 & ],
        Throw[ "Internal error: the classes of equivalent categories contradict each other.", awdStopRing ]
      ];

      (* What is wrong with the entries of the file *)
      dbLabelled =
        Table[
          Join[ labelled[[i]], AssociationThread[ { "f", "b", "p" } -> entries[[i]]["anyonwiki_code"][[ 5 ;; 7 ]] ] ],
          { i, offset }
        ];
      duplicates = Select[ Values @ GroupBy[ Range[offset], Function[ i, full[[i]] ] ], Length[#] > 1 & ];
      If[
        duplicates =!= { },
        awdNote[
          "Warning", key,
          "The file has entries that are the same category: " <>
          awdSome[ Function[ group, StringRiffle[ uuids[[group]], " = " ] ] /@ duplicates ] <> "."
        ]
      ];
      Scan[ awdNote[ "Warning", key, "In the file, " <> # <> "." ]&, awdLabelProblems[dbLabelled] ];
      fileOnly =
        If[
          loaders === { },
          { },
          uuids[[ Select[ Range[offset], !MemberQ[ Drop[ full, offset ], full[[#]] ]& ] ]]
        ];

      (* Which candidates are new *)
      Do[
        With[ { same = Select[ Range[offset], full[[#]] === full[[ offset + k ]] & ] },
          Which[
            same =!= { },
              AppendTo[
                known,
                <|
                  "Source" -> candidates[[k]]["Source"],
                  "UUID"   -> uuids[[ First[same] ]],
                  "Code"   -> entries[[ First[same] ]]["anyonwiki_code"]
                |>
              ],
            KeyExistsQ[ seen, full[[ offset + k ]] ],
              AppendTo[
                repeated,
                <|
                  "Source" -> candidates[[k]]["Source"],
                  "SameAs" -> candidates[[ seen[ full[[ offset + k ]] ] ]]["Source"]
                |>
              ],
            True,
              seen[ full[[ offset + k ]] ] = k;
              AppendTo[ fresh, k ]
          ]
        ],
        { k, Length[candidates] }
      ];

      (* A fusion category has braidings or it has none: if candidates with equivalent F-symbols have
         R-symbols, those without R-symbols are not categories of the database *)
      mixed =
        Select[
          fresh,
          Function[ k,
            !candidates[[k]]["Braided"] &&
            AnyTrue[
              fresh,
              Function[ l,
                candidates[[l]]["Braided"] && labelled[[ offset + l ]]["F"] === labelled[[ offset + k ]]["F"]
              ]
            ]
          ]
        ];
      Scan[
        Function[ k,
          AppendTo[
            skipped,
            <|
              "Source" -> candidates[[k]]["Source"],
              "Reason" -> "it has no R-symbols, but other candidates with equivalent F-symbols are braided"
            |>
          ]
        ],
        mixed
      ];
      fresh = Complement[ fresh, mixed ];

      (* Categories whose code can not follow the rules *)
      conflicts = AssociationMap[ Function[ k, awdConflicts[ dbLabelled, labelled[[ offset + k ]] ] ], fresh ];
      If[
        settings["OnLabelConflict"] =!= "Add",
        Scan[
          Function[ k,
            AppendTo[
              skipped,
              <|
                "Source" -> candidates[[k]]["Source"],
                "Reason" -> "its code can not follow the rules: " <> StringRiffle[ conflicts[k], "; " ]
              |>
            ]
          ],
          Select[ fresh, conflicts[#] =!= { } & ]
        ];
        fresh = Select[ fresh, conflicts[#] === { } & ],
        Scan[
          Function[ k,
            awdNote[
              "Warning", key,
              candidates[[k]]["Source"] <> " is added although " <> StringRiffle[ conflicts[k], "; " ] <> "."
            ]
          ],
          Select[ fresh, conflicts[#] =!= { } & ]
        ]
      ];
      If[
        fresh =!= { },
        awdNote[
          "Info", key,
          If[ TrueQ[ settings["VerifyEquations"] ], "Checking the equations and completing", "Completing" ] <>
          " the data of " <> ToString[ Length[fresh] ] <> " new categories. This can take long."
        ]
      ];

      (* The entries of the new categories, still without the last three numbers of their codes. The key
         says which category comes first: True comes before False *)
      taken = takenUUIDs;
      keyOf =
        If[
          settings["Weight"] === Automatic,
          Function[ { e, c }, e /@ { "is_braided", "is_unitary", "is_spherical", "is_ribbon", "is_modular" } ],
          Function[ { e, c }, settings["Weight"][c] ]
        ];
      Do[
        With[ {
          result =
            Catch[
              If[
                TrueQ[ settings["VerifyEquations"] ] && !awdEquationsQ[ candidates[[k]], ring ],
                Throw[ "it does not satisfy the pentagon, hexagon or pivotal equations", awdSkip ]
              ];
              uuid = awdNewUUID[taken];
              pair = awdNewEntry[ candidates[[k]], ring, code4, uuid, settings ];
              awdCheckEntry[ First[pair], candidates[[k]], uuid, ringUUID, code4, rank ];
              With[ { weight = keyOf[ First[pair], Last[pair] ] },
                If[ !ListQ[weight], Throw[ "\"Weight\" did not give a list", awdSkip ] ];
                <|
                  "Index" -> k,
                  "UUID"  -> uuid,
                  "Entry" -> First[pair],
                  "Key"   -> ( If[ TrueQ[#], 0, 1 ]& /@ weight )
                |>
              ],
              awdSkip
            ]
          },
          If[
            StringQ[result],
            AppendTo[ skipped, <| "Source" -> candidates[[k]]["Source"], "Reason" -> result |> ],
            AppendTo[ built, result ];
            AppendTo[ taken, result["UUID"] ]
          ]
        ];
        done++;
        If[
          Mod[ done, 10 ] == 0 && done < Length[fresh],
          awdNote[ "Info", key, ToString[done] <> " of these " <> ToString[ Length[fresh] ] <> " are done." ]
        ],
        { k, fresh }
      ];

      (* The codes *)
      labels =
        awdAssign[
          dbLabelled,
          Function[ b, Append[ labelled[[ offset + b["Index"] ]], "Key" -> b["Key"] ] ] /@ built,
          settings["OnLabelConflict"] === "Add"
        ];
      If[
        !MatchQ[ labels, { { _Integer, _Integer, _Integer } ... } ] || Length[labels] =!= Length[built] ||
        !DuplicateFreeQ[labels] ||
        Intersection[ labels, Function[ x, { x["f"], x["b"], x["p"] } ] /@ dbLabelled ] =!= { } ||
        !AllTrue[
          Range @ Length[built],
          Function[ n,
            awdCodeQ[ Join[ code4, labels[[n]] ] ] &&
            ( ( labels[[ n, 2 ]] == 0 ) === !candidates[[ built[[n]]["Index"] ]]["Braided"] )
          ]
        ],
        Throw[ "Internal error: the new codes are not valid, not different from each other, or in use.", awdStopRing ]
      ];

      (* With the new categories the indices of the ring fit the classes as well as they did without *)
      If[
        settings["OnLabelConflict"] =!= "Add" &&
        awdLabelProblems[
          Join[
            dbLabelled,
            MapThread[
              Function[ { one, label },
                Join[ labelled[[ offset + one["Index"] ]], AssociationThread[ { "f", "b", "p" } -> label ] ]
              ],
              { built, labels }
            ]
          ]
        ] =!= awdLabelProblems[dbLabelled],
        Throw[ "Internal error: the new codes do not follow the rules for the indices.", awdStopRing ]
      ];

      (* The names are those of the other categories of the ring in the file, if there are any *)
      sibling = SelectFirst[ awdNameStems /@ entries, AssociationQ, None ];

      Do[
        entry = built[[n]]["Entry"];
        code = Join[ code4, labels[[n]] ];
        stems = awdNameStems[entry];
        If[
          n == 1 && sibling =!= None && stems =!= $Failed && stems =!= sibling,
          awdNote[
            "Info", key,
            "The names that Anyonica has for this ring are not those of the entries in the file. " <>
            "Those of the file are used."
          ]
        ];
        If[ sibling =!= None, stems = sibling ];
        If[
          stems === $Failed,
          Throw[
            "Internal error: the names in the entry of a new category do not have the expected form.",
            awdStopRing
          ]
        ];
        entry["anyonwiki_code"] = code;
        entry["tex_names"] = awdNamesFromStems[ stems, code ];

        (* The fields, in the order of the entries of the file *)
        If[
          audit["Keys"] =!= None,
          If[
            Sort[ Keys[entry] ] =!= Sort[ audit["Keys"] ],
            Throw[
              "The entries that AnyonWikiRecord makes do not have the fields of the entries of the file. " <>
              "Different: " <>
              awdSome[
                Join[ Complement[ Keys[entry], audit["Keys"] ], Complement[ audit["Keys"], Keys[entry] ] ]
              ] <> ".",
              awdStop
            ]
          ];
          entry = KeyTake[ entry, audit["Keys"] ]
        ];

        (* In the file every unitary category has its symbols in a unitary gauge *)
        If[
          TrueQ[ entry["is_unitary"] ] && !TrueQ[ entry["in_unitary_gauge"] ],
          awdNote[
            "Warning", key,
            candidates[[ built[[n]]["Index"] ]]["Source"] <> " is unitary, but its symbols are not in a " <>
            "unitary gauge. It is added as it is. AddMissingData[ cat, \"ToUnitaryGauge\" -> True ] gives " <>
            "the category in a unitary gauge."
          ]
        ];

        textAndEntry = Catch[ awdEntryText[ entry, dir ], awdSkip ];
        If[
          StringQ[textAndEntry],
          Throw[ "For " <> candidates[[ built[[n]]["Index"] ]]["Source"] <> ": " <> textAndEntry <> ".", awdStopRing ]
        ];
        AppendTo[
          added,
          <|
            "UUID"       -> built[[n]]["UUID"],
            "Code"       -> code,
            "Ring"       -> key,
            "FusionRing" -> ringUUID,
            "Source"     -> candidates[[ built[[n]]["Index"] ]]["Source"],
            "Text"       -> First[textAndEntry],
            "Entry"      -> Last[textAndEntry]
          |>
        ],
        { n, Length[built] }
      ];

      <|
        "Added"    -> SortBy[ added, #["Code"]& ],
        "Known"    -> known,
        "Repeated" -> repeated,
        "Skipped"  -> skipped,
        "FileOnly" -> fileOnly
      |>
    ],
    awdDone
  ];


(*
+---------------------------------------------------------------------------+
|                              THE WHOLE RUN                                |
+---------------------------------------------------------------------------+
*)

awdRun[ candidates_, dbFile_String, outFile_String, settings_Association ] :=
  Catch[
    Module[
      { db, json, data, layout, audit, batches, keys, others, wanted, dir, results = <||>, stopped = <||>, added,
        taken, target, oldOrder, newOrder, dataText, edits, newText, shift, restored, temporary, backup, bytes,
        check, report, newNumbers
      },
      awdNote[ "Info", None, "AddCategoriesToAWD.wl, " <> $awdVersion <> "." ];
      awdRequire[];
      If[
        !IntegerQ[ settings["WorkingPrecision"] ] || settings["WorkingPrecision"] < 40,
        Throw[ "\"WorkingPrecision\" must be an integer of at least 40.", awdStop ]
      ];
      If[
        !MemberQ[ { "Skip", "Add" }, settings["OnLabelConflict"] ],
        Throw[ "\"OnLabelConflict\" must be \"Skip\" or \"Add\".", awdStop ]
      ];
      $awdPrecision   = settings["WorkingPrecision"];
      $awdSame        = 10^( -Floor[ $awdPrecision / 2 ] );
      $awdDifferent   = 10^( -Floor[ $awdPrecision / 4 ] );
      $awdNumberCache = <||>;
      $awdRootCache   = <||>;
      $awdUUIDCounter = 0;
      $awdAborts      = 0;

      (* The file *)
      db = awdReadDatabase[ ExpandFileName[dbFile] ];
      target = ExpandFileName[outFile];
      json = db["JSON"];
      data = json["data"];
      layout = awdLayout[ db["Text"], json ];
      awdNote[
        "Info", None,
        "Read " <> db["File"] <> ": " <> ToString[ Length[data] ] <> " entries, SHA-256 " <> db["SHA256"] <> "."
      ];
      audit = awdAudit[ json, db["Text"], layout ];

      (* The candidates, per ring *)
      batches = awdBatches[candidates];
      If[
        KeyExistsQ[ batches, "unknown" ],
        awdNote[
          "Warning", None,
          ToString[ Length[ batches["unknown"] ] ] <>
          " candidates are not used: they are not fusion categories on a ring of FusionRingList."
        ]
      ];

      (* The rings of this run: those with candidates and, if asked for, the other rings of the file *)
      keys = SortBy[ DeleteCases[ Keys[batches], "unknown" ], awdKeyCode ];
      others = SortBy[ Complement[ Keys[ audit["ByRing"] ], keys ], awdKeyCode ];
      wanted = settings["Rings"];
      Which[
        wanted === All,
          Null,
        MatchQ[ wanted, { ___?awdRingCodeQ } ],
          keys = Select[ keys, MemberQ[ awdCodeString /@ wanted, # ]& ];
          others = Select[ others, MemberQ[ awdCodeString /@ wanted, # ]& ],
        ListQ[wanted],
          Throw[
            "\"Rings\" must be All, a list of codes { r, m, nnsd, i } of fusion rings, or a function of such a code.",
            awdStop
          ],
        True,
          keys = Select[ keys, TrueQ[ wanted[ awdKeyCode[#] ] ]& ];
          others = Select[ others, TrueQ[ wanted[ awdKeyCode[#] ] ]& ]
      ];
      awdNote[
        "Info", None,
        "Fusion rings with candidates in this run: " <> ToString[ Length[keys] ] <> "." <>
        Which[
          others === { },
            "",
          TrueQ[ settings["CheckAllRings"] ],
            " Rings of the file without candidates, whose entries are compared with each other: " <>
            ToString[ Length[others] ] <> ".",
          True,
            " Rings of the file without candidates: " <> ToString[ Length[others] ] <> ". Their entries are " <>
            "not compared with each other; \"CheckAllRings\" -> True does that."
        ]
      ];
      If[ TrueQ[ settings["CheckAllRings"] ], keys = SortBy[ Join[ keys, others ], awdKeyCode ] ];

      (* Ring by ring. A problem with one ring does not stop the others *)
      dir = CreateDirectory[];
      taken = Keys[data];
      Do[
        With[ {
          result =
            Catch[
              CheckAbort[
                awdProcessRing[ key, Lookup[ batches, key, { } ], data, audit, settings, taken, dir ],
                Quiet @ DeleteDirectory[ dir, DeleteContents -> True ];
                awdNote[ "Error", key, "The run was aborted. No file is written." ];
                Abort[]
              ],
              awdStopRing
            ]
          },
          If[
            StringQ[result],
            awdNote[ "Error", key, result <> " No category of this ring is added." ];
            stopped[key] = result,
            results[key] = result;
            taken = Join[ taken, #["UUID"]& /@ result["Added"] ];
            awdNote[
              "Info", key,
              ToString[ Length[ result["Added"] ] ] <> " new, " <> ToString[ Length[ result["Known"] ] ] <>
              " already in the file, " <> ToString[ Length[ result["Repeated"] ] ] <> " repeated, " <>
              ToString[ Length[ result["Skipped"] ] ] <> " not used." <>
              If[
                result["Added"] =!= { },
                " New codes end with " <> awdSome[ #["Code"][[ 5 ;; 7 ]]& /@ result["Added"] ] <> ".",
                ""
              ] <>
              If[
                result["FileOnly"] =!= { },
                " " <> ToString[ Length[ result["FileOnly"] ] ] <>
                " entries of the file are not among the candidates.",
                ""
              ]
            ];
            Scan[
              awdNote[ "Warning", key, #["Source"] <> " is not used: " <> #["Reason"] <> "." ]&,
              result["Skipped"]
            ]
          ]
        ],
        { key, keys }
      ];
      Quiet @ DeleteDirectory[ dir, DeleteContents -> True ];

      added = Join @@ ( #["Added"]& /@ Values[results] );

      (* Every new entry has a new uuid and a new code *)
      If[
        !DuplicateFreeQ[ #["UUID"]& /@ added ] ||
        Intersection[ #["UUID"]& /@ added, Keys[data] ] =!= { } ||
        !DuplicateFreeQ[ #["Code"]& /@ added ] ||
        Intersection[
          #["Code"]& /@ added,
          Lookup[ #, "anyonwiki_code", Null ]& /@ Select[ Values[data], AssociationQ ]
        ] =!= { } ||
        !AllTrue[
          added,
          Function[ a,
            awdUUIDQ[ a["UUID"] ] && awdCodeQ[ a["Code"] ] && a["Entry"]["uuid"] === a["UUID"] &&
            a["Entry"]["anyonwiki_code"] === a["Code"] && awdUUIDQ[ a["Entry"]["fusion_ring"] ]
          ]
        ],
        Throw[ "Internal error: the new entries do not all have a new uuid and a new code.", awdStop ]
      ];

      newNumbers = Complement[ Union @@ ( awdEntryNumbers[ #["Entry"] ]& /@ added ), audit["Numbers"] ];

      report =
        <|
          "File"          -> db["File"],
          "FileSHA256"    -> db["SHA256"],
          "NewFile"       -> None,
          "NewFileSHA256" -> None,
          "Anyonica"      -> Quiet @ Check[ PacletObject["Anyonica"]["Version"], None ],
          "Entries"       -> Length[data],
          "Added"         -> ( KeyDrop[ #, { "Text", "Entry" } ]& /@ added ),
          "AddedByRing"   -> GroupBy[ added, ( #["FusionRing"]& ) -> ( #["UUID"]& ) ],
          "Known"         -> Join @@ ( #["Known"]& /@ Values[results] ),
          "Repeated"      -> Join @@ ( #["Repeated"]& /@ Values[results] ),
          "Skipped"       -> Join @@ ( #["Skipped"]& /@ Values[results] ),
          "FileOnly"      -> Select[ #["FileOnly"]& /@ results, # =!= { } & ],
          "RingsNotDone"  -> stopped,
          "NewNumbers"    -> newNumbers
        |>;

      If[
        added === { },
        awdNote[ "Info", None, "There is nothing to add. No file is written." ];
        Throw[ awdFinish[ report, settings["ReportFile"] ], awdDone ]
      ];

      (* The new text: the old text with the new entries behind the last entry, and with the new "order" *)
      oldOrder = awdOrderText[ json["order"] ];
      newOrder = awdOrderText[ Join[ json["order"], #["UUID"]& /@ added ] ];
      dataText = StringRiffle[ #["Text"]& /@ added, ",\n" ];
      edits =
        SortBy[
          {
            {
              layout["DataInsert"] + 1, layout["DataInsert"],
              If[ layout["DataEmpty"], "\n" <> dataText <> "\n  ", ",\n" <> dataText ]
            },
            { layout["OrderSpan"][[1]], layout["OrderSpan"][[2]], newOrder }
          },
          First
        ];
      newText = awdEdit[ db["Text"], edits ];

      (* Without what was added, the new text is the old text *)
      shift = StringLength[ edits[[ 1, 3 ]] ] - ( edits[[ 1, 2 ]] - edits[[ 1, 1 ]] + 1 );
      restored =
        awdEdit[
          newText,
          {
            {
              edits[[ 1, 1 ]], edits[[ 1, 1 ]] + StringLength[ edits[[ 1, 3 ]] ] - 1,
              awdTake[ db["Text"], edits[[ 1, 1 ]], edits[[ 1, 2 ]] ]
            },
            {
              edits[[ 2, 1 ]] + shift, edits[[ 2, 1 ]] + shift + StringLength[ edits[[ 2, 3 ]] ] - 1,
              awdTake[ db["Text"], edits[[ 2, 1 ]], edits[[ 2, 2 ]] ]
            }
          }
        ];
      If[
        restored =!= db["Text"] ||
        ( Length[ json["order"] ] >= 10 && !StringStartsQ[ newOrder, StringDrop[ oldOrder, -4 ] ] ),
        Throw[ "Internal error: the new text is not the old text with entries added.", awdStop ]
      ];

      If[
        TrueQ[ settings["DryRun"] ],
        awdNote[
          "Info", None,
          "Dry run: " <> ToString[ Length[added] ] <> " categories would be added. No file is written."
        ];
        Throw[ awdFinish[ report, settings["ReportFile"] ], awdDone ]
      ];

      (* Write under another name, read back and check, and only then give the file its name *)
      temporary = target <> ".tmp-" <> ToString[$ProcessID];
      bytes = CheckAbort[ awdWrite[ temporary, newText ], Quiet @ DeleteFile[temporary]; Abort[] ];
      check =
        CheckAbort[
          Catch[ awdVerify[ temporary, bytes, json, added ], awdStop ],
          Quiet @ DeleteFile[temporary];
          Abort[]
        ];
      If[
        StringQ[check],
        Quiet @ DeleteFile[temporary];
        Throw[ check, awdStop ]
      ];
      If[
        awdFileHash[ db["File"] ] =!= db["SHA256"],
        Quiet @ DeleteFile[temporary];
        Throw[ "The file " <> db["File"] <> " changed during the run.", awdStop ]
      ];
      (* An abort has to wait until the file is in place *)
      AbortProtect[
        If[
          FileExistsQ[target],
          (* The old file keeps existing, under another name, until the new one is in place *)
          backup = target <> ".old-" <> ToString[$ProcessID];
          Quiet @ RenameFile[ target, backup ];
          If[
            FileExistsQ[target] || !FileExistsQ[backup],
            Throw[
              "The file " <> target <> " could not be replaced and is as it was. The new file is " <>
              temporary <> ".",
              awdStop
            ]
          ];
          Quiet @ RenameFile[ temporary, target ];
          If[
            !FileExistsQ[target] || awdFileHash[target] =!= check["SHA256"],
            Throw[
              "The new file could not be put in place. The file as it was is " <> backup <>
              ", the new file is " <> temporary <> " or " <> target <> ".",
              awdStop
            ]
          ];
          Quiet @ DeleteFile[backup],
          Quiet @ RenameFile[ temporary, target ]
        ];
        If[
          !FileExistsQ[target] || awdFileHash[target] =!= check["SHA256"],
          Throw[
            "The file " <> target <> " is not what was written. The new file may still be " <> temporary <> ".",
            awdStop
          ]
        ]
      ];

      report["NewFile"] = target;
      report["NewFileSHA256"] = check["SHA256"];
      awdNote[
        "Info", None,
        "Wrote " <> target <> ": " <> ToString[ Length[data] + Length[added] ] <> " entries, " <>
        ToString[ Length[added] ] <> " of them new, SHA-256 " <> check["SHA256"] <> "."
      ];
      If[
        newNumbers =!= { },
        awdNote[
          "Info", None,
          ToString[ Length[newNumbers] ] <> " algebraic numbers of the new entries are not used by the old entries."
        ]
      ];
      awdNote[
        "Info", None,
        "Not done by this script: the field \"categorifications\" of " <>
        ToString[ Length[ report["AddedByRing"] ] ] <>
        " fusion rings. The uuids are under \"AddedByRing\" in the report."
      ];
      awdFinish[ report, settings["ReportFile"] ]
    ],
    awdDone
  ];

(* Writes the report to a file, if a file is asked for, and returns it. The messages are added last *)
awdFinish[ report_Association, file_ ] :=
  (
    If[
      StringQ[file],
      If[
        ( Quiet @ Export[ file, awdJSONReady[ Append[ report, "Messages" -> $awdLog ] ], "RawJSON" ] ) === $Failed,
        awdNote[ "Warning", None, "The report could not be written to " <> file <> "." ],
        awdNote[ "Info", None, "The report is in " <> file <> "." ]
      ]
    ];
    Append[ report, "Messages" -> $awdLog ]
  );

(* Writes the text as bytes and returns those bytes *)
awdWrite[ file_String, text_String ] :=
  Module[ { bytes = StringToByteArray[ text, "UTF-8" ], stream },
    stream = Quiet @ OpenWrite[ file, BinaryFormat -> True ];
    If[ Head[stream] =!= OutputStream, Throw[ "The file " <> file <> " could not be written.", awdStop ] ];
    BinaryWrite[ stream, bytes ];
    Close[stream];
    bytes
  ];

(* Reads the file that was written and checks it against the data json of the old file and the new entries
   added. Throws the reason to awdStop if something is wrong *)
awdVerify[ file_String, bytes_ByteArray, json_Association, added_List ] :=
  Module[ { onDisk, new, oldKeys, newKeys, codes, entries },
    onDisk = Quiet @ ReadByteArray[file];
    If[ onDisk =!= bytes, Throw[ "The file that was written is not what should have been written.", awdStop ] ];
    new = Quiet @ Import[ file, "RawJSON" ];
    If[
      !AssociationQ[new] || Keys[new] =!= Keys[json],
      Throw[ "The file that was written can not be read back.", awdStop ]
    ];

    oldKeys = Keys[ json["data"] ];
    newKeys = #["UUID"]& /@ added;
    If[
      !AssociationQ[ new["data"] ] || Keys[ new["data"] ] =!= Join[ oldKeys, newKeys ],
      Throw[ "The file that was written does not have the old entries followed by the new ones.", awdStop ]
    ];
    If[
      KeyTake[ new["data"], oldKeys ] =!= json["data"],
      Throw[ "In the file that was written an old entry is not what it was.", awdStop ]
    ];
    If[
      KeyDrop[ new, { "data", "order" } ] =!= KeyDrop[ json, { "data", "order" } ],
      Throw[ "In the file that was written something outside \"data\" and \"order\" changed.", awdStop ]
    ];
    If[
      new["order"] =!= Join[ json["order"], newKeys ],
      Throw[ "In the file that was written \"order\" is not the old list followed by the new uuids.", awdStop ]
    ];
    If[
      !AllTrue[ added, Function[ a, new["data"][ a["UUID"] ] === a["Entry"] ] ],
      Throw[ "In the file that was written a new entry is not what was made for it.", awdStop ]
    ];

    (* Every new entry has its uuid, a ring and a code, and its code is the code of no other entry *)
    entries = Select[ Values[ new["data"] ], AssociationQ ];
    codes = Counts[ Lookup[ #, "anyonwiki_code", Null ]& /@ entries ];
    If[
      !AllTrue[
        newKeys,
        Function[ uuid,
          With[ { entry = new["data"][uuid] },
            AssociationQ[entry] && entry["uuid"] === uuid && awdUUIDQ[uuid] && awdCodeQ[ entry["anyonwiki_code"] ] &&
            awdUUIDQ[ entry["fusion_ring"] ] && Lookup[ codes, Key[ entry["anyonwiki_code"] ], 0 ] === 1
          ]
        ]
      ],
      Throw[
        "In the file that was written a new entry has no uuid, no ring, no code, or a code that is in use.",
        awdStop
      ]
    ];
    With[ { hash = awdFileHash[file] },
      If[ !StringQ[hash], Throw[ "The hash of the file that was written could not be computed.", awdStop ] ];
      <| "SHA256" -> hash |>
    ]
  ];

(* The report with only what JSON has: None becomes null *)
awdJSONReady[ a_Association ] :=
  Association @ KeyValueMap[ ToString[#1] -> awdJSONReady[#2]&, a ];

awdJSONReady[ l_List ] :=
  awdJSONReady /@ l;

awdJSONReady[ x_ ] :=
  Which[
    StringQ[x] || IntegerQ[x] || x === True || x === False, x,
    x === None || x === Null, Null,
    True, ToString[ x, InputForm ]
  ];

AddCategoriesToAWD[ candidates_, dbFile_String, outFile_String, opts:OptionsPattern[] ] :=
  Module[ { settings, result },
    $awdLog = { };
    settings =
      Association[
        ( # -> OptionValue[ AddCategoriesToAWD, { opts }, # ] )& /@ Keys @ Options[AddCategoriesToAWD]
      ];
    result =
      Block[ { $MessagePrePrint = awdMessageArgument },
        Catch[ awdRun[ candidates, dbFile, outFile, settings ], awdStop ]
      ];
    If[
      StringQ[result],
      awdNote[ "Error", None, result ];
      awdNote[ "Error", None, "No file was written." ];
      $Failed,
      result
    ]
  ];

(* For wolframscript -file AddCategoriesToAWD.wl CANDIDATES FILE NEWFILE [options]. Returns the exit code *)
awdMain[ arguments_List ] :=
  Catch[
    Module[ { flags, names, options = { }, result },
      flags = Select[ arguments, StringStartsQ[ #, "--" ]& ];
      names = Select[ arguments, !StringStartsQ[ #, "--" ]& ];
      If[
        Length[names] =!= 3,
        Print[
          "Usage: wolframscript -file AddCategoriesToAWD.wl CANDIDATES FILE NEWFILE [--dry-run] " <>
          "[--add-on-conflict] [--no-verify] [--no-cross-check] [--check-all-rings] " <>
          "[--rings=7_1_2_11,6_1_0_5] [--max-rank=7] [--references=DOI] [--report=FILE]"
        ];
        Throw[ 2, awdDone ]
      ];
      Do[
        Which[
          flag === "--dry-run",
            AppendTo[ options, "DryRun" -> True ],
          flag === "--add-on-conflict",
            AppendTo[ options, "OnLabelConflict" -> "Add" ],
          flag === "--no-verify",
            AppendTo[ options, "VerifyEquations" -> False ],
          flag === "--no-cross-check",
            AppendTo[ options, "CrossCheck" -> False ],
          flag === "--check-all-rings",
            AppendTo[ options, "CheckAllRings" -> True ],
          StringStartsQ[ flag, "--rings=" ],
            AppendTo[ options, "Rings" -> ( awdKeyCode /@ StringSplit[ StringDrop[ flag, 8 ], "," ] ) ],
          StringMatchQ[ flag, RegularExpression[ "--max-rank=[0-9]+" ] ],
            With[ { rank = FromDigits[ StringDrop[ flag, 11 ] ] },
              AppendTo[ options, "Rings" -> ( First[#] <= rank & ) ]
            ],
          StringStartsQ[ flag, "--references=" ],
            AppendTo[ options, "References" -> StringDrop[ flag, 13 ] ],
          StringStartsQ[ flag, "--report=" ],
            AppendTo[ options, "ReportFile" -> StringDrop[ flag, 9 ] ],
          True,
            Print[ "Unknown option " <> flag ];
            Throw[ 2, awdDone ]
        ],
        { flag, flags }
      ];
      result = AddCategoriesToAWD[ names[[1]], names[[2]], names[[3]], Sequence @@ options ];
      If[ AssociationQ[result], 0, 1 ]
    ],
    awdDone
  ];

End[];

EndPackage[];

If[
  Length[ $ScriptCommandLine ] >= 1 && StringQ[ First @ $ScriptCommandLine ] &&
  StringEndsQ[ First @ $ScriptCommandLine, "AddCategoriesToAWD.wl" ],
  Exit[ AddCategoriesToAWD`Private`awdMain[ Rest @ $ScriptCommandLine ] ]
];
