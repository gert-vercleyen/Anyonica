(* ::Package:: *)


Package["Anyonica`"]

(*
+---------------------------------------------------------------------------+
|                                                                           |
|                       LOGGING INTERMEDIATE RESULTS                        |
|                                                                           |
+---------------------------------------------------------------------------+
*)

(* We add a printlog symbol with attribute HoldAllComplete. When we want to print
   to a log this one will be replaced with an actual function by using Block *)
PackageScope["printlog"]

Unprotect[printlog];

SetAttributes[ printlog, HoldAllComplete ];

Protect[printlog];

printlog::usage =
"Inert wrapper that will be replaced by PrintLog if user wants to print log files.";


PackageExport["PrintLog"]

PrintLog::usage =
  "PrintLog[code] exports information of intermediate results to a notebook with clickable hyperlinks.";

PrintLog::tempdir =
  "No option value for \"Directory\" given. Storing log files in home directory under `1`";

PrintLog::cantcreatedirectory =
  "Directory `1` could not be found and could not be created.";

Options[PrintLog] =
  {
    "Directory" -> "Home",
    "FileName" -> "DateTime",
    "OpenNotebook" -> Automatic
  };

SetAttributes[ PrintLog, HoldAllComplete ];

PrintLog[ code_ , opts:OptionsPattern[] ] :=
  Module[{ dir, dataDir, dateString },
    dir = OptionValue["Directory"];
    dateString = 
      DateString[ { "Year", "-", "Month", "-", "Day", "T", "Hour", "_", "Minute", "-", "Second" }];
    (*Which[
      dir == "Home"
      ,
      dir = CreateDirectory @ FileNameJoin[{$HomeDirectory,"LOGFILES_D"<> dateString }];
      dataDir = FileNameJoin[ { dir, "Data" } ];
      CreateDirectory[dataDir];
      Message[ PrintLog::tempdir, dir ]
      ,
      (* Not temporary directory, not an existing directory and can't create directory *)
      !DirectoryQ[ Evaluate @ dir ] && 
      (Quiet[ CreateDirectory[dir] ] === $Failed)
      ,
      Message[ PrintLog::cantcreatedirectory, dir ];
      Abort[]
      ,
      (* Data dir is not temporary directory, not an existing directory and can't create directory *)
      !DirectoryQ[ Evaluate @ dir ] &&
      Quiet[ CreateDirectory[ dataDir = FileNameJoin[ { dir, "Data" }] ] ] === $Failed
      ,
      Message[ PrintLog::cantcreatedirectory, dataDir ];
      Abort[]
      ,(* All other cases *)
      True,
      dataDir = dir
    ];*)
    If[
      dir === "Home",
      dir = FileNameJoin[ { $HomeDirectory, "LOGFILES_D" <> dateString } ];
      Message[ PrintLog::tempdir, dir ],
      (* Absolute path: the kernel and the front end can have different working directories *)
      dir = ExpandFileName[ dir ]
    ];

    (* The data files always go to the subdirectory Data of the directory of the log notebook *)
    dataDir = FileNameJoin[{ dir, "Data" }];

    Do[ 
      If[ !DirectoryQ[ d ], Quiet @ CreateDirectory[ d ] ];
      If[ !DirectoryQ[ d ], Message[ PrintLog::cantcreatedirectory, d ]; Abort[] ],
      { d, { dir, dataDir } }
    ];

    Block[{ fileName, ovfn = OptionValue["FileName"], result },
      
      fileName =
        If[
          ovfn === "DateTime",
          FileNameJoin @ { dir, "WLLOG_" <> dateString <> ".nb" },
          FileNameJoin @ { dir, ovfn }
        ];
      
      Block[ { nbo, $logCells },
        If[ 
          TrueQ @ Replace[ OptionValue["OpenNotebook"], Automatic -> $Notebooks ] 
          ,
          Export[
            fileName,
            TextCell["Log created at " <> DateString[], "Chapter"]
          ];
          
          nbo = NotebookOpen[fileName];

          SetOptions[ nbo, CellGrouping -> Manual ]
          ,
          (* No front end: the kernel keeps the cells and writes the notebook to disk itself *)
          nbo = None;
          $logCells = CreateDataStructure[ "DynamicArray", { Cell[ "Log created at " <> DateString[], "Chapter" ] } ];
          writeLog[ fileName, Normal @ $logCells ]
        ];
        
        Block[ {
          $logDirectory = FileNameDrop[ fileName, -1 ],
          printlog =
            Block[ {
              Internal`$ContextMarks = False
              },
              MyNotebookPrint[ dataDir, fileName, nbo ][##]
            ]&
          },
          result = code;

          If[ 
            nbo === None
            ,
            writeLog[ fileName, First @ ApplyCellGrouping @ Notebook[  Normal @ $logCells ] ]
            ,
            NotebookPut[ ApplyCellGrouping @ NotebookGet @ nbo, nbo ];

            NotebookSave[ nbo ];
          ];

          result
        ]
      ]
    ]
  ];

(* Puts the cells of every process, from its Start cell up to and including its End cell,
   in a cell group. The cells are read once: stack contains the positions of the Start
   cells whose End cell has not been read yet, so the time is linear in the number of
   cells. A ReplaceRepeated with a sequence pattern scans the list of cells again for
   every single group, which becomes very slow for long logs. *)
ApplyCellGrouping[ Notebook[ cells_List, opts___ ] ] :=
  Module[
    { c, n, tags, parent, hasEnd, stack, openIDs, id, type, members, node },
    c = cells;
    n = Length @ c;

    (* { id, "Start" } or { id, "End" } for the cells that open or close a process *)
    tags =
      Replace[
        c,
        {
          Cell[ __, CellTags -> { x_, t : "Start" | "End" }, ___ ] :> { x, t },
          _ -> { "", "" }
        },
        { 1 }
      ];

    parent  = ConstantArray[ 0, n ]; (* Position of the Start cell of the innermost open process, 0 if none *)
    hasEnd  = ConstantArray[ 0, n ]; (* 1 for the Start cells that have an End cell *)
    stack   = { };                   (* Linked list { position, rest } *)
    openIDs = <||>;                   (* IDs of the processes on the stack *)

    Do[
      { id, type } = tags[[i]];

      If[ (* End cell of an open process. Start cells above it on the stack have no End cell *)
        type === "End" && KeyExistsQ[ openIDs, id ],
        While[
          tags[[ First @ stack, 1 ]] =!= id,
          KeyDropFrom[ openIDs, tags[[ First @ stack, 1 ]] ];
          stack = Last @ stack
        ];
        hasEnd[[ First @ stack ]] = 1
      ];

      parent[[i]] = If[ stack === { }, 0, First @ stack ];

      Which[
        type === "Start"
        ,
        stack = { i, stack };
        openIDs[id] = True
        ,
        type === "End" && KeyExistsQ[ openIDs, id ]
        ,
        stack = Last @ stack;
        KeyDropFrom[ openIDs, id ]
      ],
      { i, n }
    ];
    (* members[i] are the positions of the cells directly inside the process that starts at i *)
    members = PositionIndex @ parent;

    node[ i_ ] :=
      Which[
        !KeyExistsQ[ members, i ]
        ,
        c[[i]]
        ,
        hasEnd[[i]] === 1
        ,
        Cell @ CellGroupData[ Prepend[ node /@ members[i], c[[i]] ], Open ]
        , (* Start cell without End cell: its cells are not grouped *)
        True
        ,
        Sequence @@ Prepend[ node /@ members[i], c[[i]] ]
      ];

    Notebook[ node /@ Lookup[ members, 0, { } ], opts ]
  ];

$lastLogSave = 0;

AddCell[ fileName_, nbo_, cell_ ] :=
  (
    SelectionMove[ nbo, After, Notebook ];
    NotebookWrite[
      nbo,
      cell
    ];
    SelectionMove[ nbo, After, Notebook ];

    If[ 
      AbsoluteTime[] - $lastLogSave > 30, 
      NotebookSave[ nbo ]; 
      $lastLogSave = AbsoluteTime[] 
    ];
  );

(* A notebook file contains nothing but the expression Notebook[ { cells }, options ], so the
   kernel can write it without front end. The file is first written under another name: a job
   that is killed while writing then leaves the previous version of the log intact. *)
writeLog[ fileName_, cells_ ] :=
  With[{ tmp = fileName <> ".tmp" },
    Put[ Notebook[ cells, CellGrouping -> Manual ], tmp ];
    RenameFile[ tmp, fileName, OverwriteTarget -> True ]
  ];

(* Used when PrintLog runs without front end: then nbo is None and $logCells is a dynamic array.
   AppendTo on a list copies the list every time, which takes a minute for 40 000 cells. *)
AddCell[ fileName_, None, cell_ ] :=
  (
    $logCells[ "Append", cell ];

    If[
      AbsoluteTime[] - $lastLogSave > 30,
      writeLog[ fileName, Normal @ $logCells ];
      $lastLogSave = AbsoluteTime[]
    ];
  );

stringID[ id_ ] :=
  StringDrop[ ToString[id], 1 ];

dataFileName[ id_, dir_, name_ ] :=
  FileNameJoin[{ dir, name <> "_" <> stringID[id]<>".nb"}];

(* Shows the Module variables in the boxes of data under their plain names: x$248079 -> x.
   boxes is ToBoxes of data, or of Iconize[ data ].
   What is displayed: in boxes a symbol is the string of its name, and those strings are
   replaced. A string that is part of the data is written with its quotes, so it never matches.
   What is hidden (the data of an iconized expression, the interpretation of a Root, ...) is the
   expression itself, held unevaluated in an InterpretationBox. There the symbols are replaced.
   The plain symbols stay unevaluated too, so it does not matter whether e.g. x has a value. *)
hideLocalNumbers[ boxes_, data_ ] :=
  Module[{ localQ, plainName, symbolRules, stringRules },
    localQ = StringMatchQ[ ( LetterCharacter ~~ ( WordCharacter | "$" | "`" ) ... ) ~~ "$" ~~ DigitCharacter .. ];
    plainName = StringReplace[ "$" ~~ DigitCharacter .. ~~ EndOfString -> "" ];

    (* { HoldPattern[ x$248079 ] :> x, ... }; ToExpression makes the symbol x without evaluating it *)
    symbolRules =
      Function[ local,
        ToExpression[ plainName @ SymbolName @ local, InputForm, Function[ plain, HoldPattern[ local ] :> plain, HoldAll ] ]
      ] /@
      Select[ DeleteDuplicates @ Cases[ data, _Symbol, { 0, Infinity }, Heads -> True ], localQ @* SymbolName ];

    (* { "x$248079" -> "x", ... } *)
    stringRules =
      ( # -> plainName[ # ] )& /@
      Select[ DeleteDuplicates @ Cases[ boxes, _String, { 0, Infinity } ], localQ ];

    boxes /. symbolRules /. stringRules
  ];

safeExport[ name_, data_ ] :=
  Block[{ $ContextPath = Append["System`Dump`"] @ $ContextPath },
    With[{
      boxes =
        hideLocalNumbers[
          ToBoxes @ If[ ByteCount[data] < 10^6, data, Iconize[ data, "Large amount of data" ] ],
          data
        ]
      },
      Block[{ Internal`$ContextMarks = Automatic },
        Put[ Notebook[{ Cell[ BoxData @ boxes, "Input" ] }], name ]
      ]
    ]
  ]; 


inputStyle[ string_ ] :=
  StyleBox[
    StringReplace[ string, sym : ( LetterCharacter ~~ WordCharacter ... ) ~~ "$" ~~ DigitCharacter .. :> sym ],
    "Input"
  ];

textStyle[ string_ ] :=
  StyleBox[ string, "Text"];

(* Directory of the log notebook. Set by PrintLog for the duration of the logged computation *)
$logDirectory = None;

(* Path of file relative to the directory of the log notebook, e.g. "./Data/Arguments_123.nb".
   The front end resolves a relative path in a hyperlink from the notebook that contains the
   hyperlink, so the links survive moving or copying the log directory. "/" is used as
   separator because every operating system accepts it; FileNameJoin gives "\\" on Windows. *)
relativePath[ file_String ] :=
  Module[{ from, to, k, n },
    If[ !StringQ[ $logDirectory ], Return[ file ] ];
    from = FileNameSplit @ ExpandFileName @ $logDirectory;
    to   = FileNameSplit @ ExpandFileName @ file;
    k    = Min[ Length @ from, Length @ to ];
    (* Number of leading path components that from and to have in common *)
    n    = LengthWhile[ MapThread[ SameQ, { Take[ from, k ], Take[ to, k ] } ], TrueQ ];
    If[
      n === 0, (* Nothing in common, e.g. different drives on Windows *)
      file,
      StringRiffle[ Join[ { "." }, ConstantArray[ "..", Length[ from ] - n ], Drop[ to, n ] ], "/" ]
    ]
  ];

hyperlinkBox[ label_, link_ ] :=
  With[{ relativeLink = relativePath[ link ] },
    StyleBox[
      Cell[
        BoxData[
          TemplateBox[
            {
              label,
              { relativeLink, None },
              relativeLink
            },
            "HyperlinkDefault"
          ]
        ],
        "Input"
      ],
      "Input"
    ]
  ];

(* Returns a list of hyperlink boxes, riffled with comma's*)
argumentsHyperlink[ args_, options_, link_ ] :=
  Module[{ hl, maxStringLength = 30 },
    (* generate possible hyperlink for options *)
    hl[  opt_ -> val_  ] :=
      With[{
        optString = ToString[ opt ],
        valString = ToString @ InputForm @ val
        },
        {
          inputStyle[ optString <> " -> " ],
          If[
            (* Short option argument *)
            StringLength[ valString ] <= maxStringLength,
            (* THEN: use value itself *)
            inputStyle[ valString ],
            (* ELSE: use hyperlink *)
            hyperlinkBox[ optString, link ]
          ]
        }
      ];
    
    Riffle[
      Join[
        hyperlinkBox[ #, link ]& /@ args,
        hl /@ options
      ],
      inputStyle[", "]
    ]
    
  ];

startCell[ id_, dir_, funName_, argList_, optionList_, link_ ] :=
  Cell[
    TextData[
      Join[
        {
          inputStyle[
            StringJoin[
              "Start "<>stringID[id]<>"\n",
              funName,
              "[ "
            ]
          ]
        },
        argumentsHyperlink[ argList, optionList, link ],
        { inputStyle[" ]"]}
      ]
    ],
    "Text",
    CellTags -> { id, "Start" }
  ];

endCell[ id_, label_, link_, time_ ] :=
  Cell[
    TextData[{
      hyperlinkBox[ label, link ],
      inputStyle[ "\nElapsed time: " <> ToString[ InputForm @ time ]<>"\n" ],
      inputStyle[ "End " <> stringID[id] ]
    }],
    "Text",
    CellTags -> { id, "End" }
  ];

failedCell[ id_ ] :=
  Cell[
    TextData[{
      inputStyle["Process " <> ToString[id] <> " failed"]
    }],
    "Text",
    CellTags -> { id, "Warning" },
    Background -> LightRed
  ];

warningCell[ id_, content_ ] :=
  Cell[
    content,
    "Text",
    CellTags -> { id, "Warning" },
    Background -> LightRed
  ];

(* Generic *)

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "Gen:no_vars", { id_, equations_,___} ] :=
  Module[
    { fn },
    fn = dataFileName[ id, dir, "Equations" ];
    safeExport[ fn, equations ];
    
    AddCell[
      fileName,
      nbo,
      warningCell[
        id,
        TextData[
          {
            inputStyle["Warning! "],
            hyperlinkBox[ "Equations", fn ],
            inputStyle[" contain no variables. This can be a cause of errors. Check the options of the solve function used to get rid of unresolved numeric equalities."]
          }
        ]
      ]
    ]
  ];


MyNotebookPrint[ dir_, fileName_, nbo_ ]["Gen:trivial_system", {id_,__} ] :=
  AddCell[
    fileName,
    nbo,
    Cell[
      "Trivial system of equations.",
      "Text",
      CellTags -> { id, "Info"}
    ]
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ]["Gen:has_False", { id_, data_ } ] :=
  Module[
    { fn },
    fn = dataFileName[ id, dir, "InconsistentSystem" ];
    safeExport[ fn, data ];
    
    AddCell[
      fileName,
      nbo,
      Cell[
        TextData[{
          inputStyle[ "At least one of the " ],
          hyperlinkBox[ "equations", fn ],
          inputStyle[ " is False." ]
        }],
        "Text",
        CellTags -> { id, "Info" }
      ]
    ]
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "Gen:failed", { id_ } ] :=
  AddCell[
    fileName,
    nbo,
    failedCell[id]
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "Gen:results", { id_, results_, time_ } ] :=
  Module[{fn},
    fn = dataFileName[ id, dir, "Results" ];
    safeExport[ fn, results ];
    AddCell[
      fileName,
      nbo,
      endCell[ id, "Results", fn, time ]
    ]
  ];

(* SolveDiophantineSystem *)
MyNotebookPrint[ dir_, fileName_, nbo_ ][ "SDE:init", { id_, eqns_, vars_, ranges_, optionList_ } ] :=
  Module[ { fn },
    fn = dataFileName[ id, dir, "Arguments" ];
    safeExport[ fn, { eqns, vars, ranges, optionList } ];
    
    AddCell[
      fileName,
      nbo,
      startCell[
        id,
        dir,
        "SolveDiophantineSystem",
        { "Equations", "Variables", "Ranges" },
        optionList,
        fn
      ]
    ];
    
    AddCell[
     fileName,
     nbo,
     Cell[
       StringJoin[
         "Started solving ",
         ToString[Length[eqns]],
         " equations in ",
         ToString[Length[vars]],
         " variables."
       ],
       "Text",
       CellTags -> {id,"Info"}
     ]
   ];
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "SDE:solutions", { id_, solutions_, ___ } ] :=
  AddCell[
    fileName,
    nbo,
    Cell[
      "There are " <> ToString[Length[solutions]]<>" solution(s) to the system of Diophantine equations in the given range.",
      "Text",
      CellTags -> { id, "Info" }
    ]
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "SDE:everything_free", _ ] :=
  AddCell[
    fileName,
    nbo,
    Cell[
      "All solutions to the equations are free.",
      "Text",
      CellTags -> {"Info"}
    ]
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "EE:directory", {id_, dir_} ] :=
  AddCell[
    fileName,
    nbo,
    Cell[
      "C files are stored in directory: "<> dir,
      "Text",
      CellTags -> { "Info" }
    ]
  ];

(* FindZeroValues *)
MyNotebookPrint[ dir_, fileName_, nbo_ ][ "FZV:init", { id_, constraints_, variables_, optionList_ } ] :=
 Module[{ fn1 },
   fn1 = dataFileName[ id, dir, "Arguments" ];
   safeExport[ fn1, { constraints, variables, optionList } ];
   
   AddCell[
     fileName,
     nbo,
     startCell[
       id,
       dir,
       "FindZeroValues",
       { "Constraints", "Variables" },
       optionList,
       fn1
     ]
   ]
 ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "FZV:allsat_solutions", { id_, soln_, ___ } ] :=
  Module[{fn},
    fn = dataFileName[ id, dir, "allsat_Solutions" ];
    safeExport[ fn, soln ];
    
    AddCell[
      fileName,
      nbo,
      Cell[
        TextData[{
          inputStyle[ ToString[Length[soln]] <> " " ],
          hyperlinkBox[ "configuration(s)", fn ],
          inputStyle[" of 0 values found using a subset of the equations with more than two terms.\n"<>
          "Filtering out those that are compatible with the other equations..."
          ]
        }],
        "Text",
        CellTags -> { id, "Info" }
      ]
    ];
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "FZV:solutions", { id_, soln_, ___ } ] :=
  Module[{fn},
    fn = dataFileName[ id, dir, "Solutions" ];
    safeExport[ fn, soln ];
    
    AddCell[
      fileName,
      nbo,
      Cell[
        ToString[Length[soln]]<> " final configuration(s) of 0 values found.",
        "Text",
        CellTags -> { id, "Info" }
      ]
    ];
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "FZV:non_invertible_matrix", { id_, mats_ } ] :=
  Module[{ fn },
    fn = dataFileName[ id, dir, "InvertibleMatrices"];
    safeExport[ fn, mats ];

    AddCell[
      fileName,
      nbo,
      Cell[
        TextData[{
          inputStyle[ "The list of " ],
          hyperlinkBox[ "Invertible Matrices", fn ],
          inputStyle[" contains a non-invertible matrix. Assuming no solutions."]
        }],
        "Text",
        CellTags -> {"Info"}
      ]
    ]
  ];


MyNotebookPrint[ dir_, fileName_, nbo_ ][ "FZV:all_vars_trivial", { id_ } ] :=
  AddCell[
    fileName,
    nbo,
    Cell[
      "From the invertible matrices it is found that all variables are non-zero.",
      "Text",
      CellTags -> {"Info"}
    ]
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "FZV:preProp", { id_, prop_ } ] :=
  Module[{ fn },
    fn = dataFileName[ id, dir, "NonReducedProposition"];
    safeExport[ fn, prop ];

    AddCell[
      fileName,
      nbo,
      Cell[
        TextData[{
          inputStyle[ "Constructed the " ],
          hyperlinkBox[ "Proposition", fn ],
          inputStyle[" to be satisfied."]
        }],
        "Text",
        CellTags -> {"Info"}
      ]
    ]
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "FZV:reduced_system", { id_, prop_, knowns_, equivs_, remainingVars_ } ] :=
  Module[{ fn1, fn2 },
    fn1 = dataFileName[ id, dir, "ReducedSystem"];
    safeExport[ fn1, { prop, knowns, equivs} ];
    fn2 = dataFileName[ id, dir, "RemainingVariables"];
    safeExport[ fn2, remainingVars ];

    AddCell[
      fileName,
      nbo,
      Cell[
        TextData[{
          inputStyle[ "A reduced " ],
          hyperlinkBox[ "System", fn1 ],
          inputStyle[" will be solved for the following "],
          hyperlinkBox[ "Variables", fn2 ],
          inputStyle[".\n(note that the variables from 1D matrices have already been filtered out)"]
        }],
        "Text",
        CellTags -> {"Info"}
      ]
    ]
  ];

(* BreakMultiplicativeSymmetry *)
MyNotebookPrint[ dir_, fileName_, nbo_ ][ "BMS:init", { id_, symmetries_, optionList_ } ] :=
  Module[{ fn },
    fn = dataFileName[ id, dir, "Symmetries"];
    safeExport[ fn, symmetries ];
    
    AddCell[
      fileName,
      nbo,
      startCell[
        id,
        dir,
        "BreakMultiplicativeSymmetry",
        { "Symmetries"},
        optionList,
        fn
      ]
    ];
    AddCell[
      fileName,
      nbo,
      Cell[
        "Started breaking multiplicative symmetry.",
        "Text",
        CellTags -> { id, "Info" }
      ]
    ];
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "BMS:fixed_vars", { id_, vars_ } ] :=
  Module[{fn},
    fn = dataFileName[ id, dir, "FixedVars"];
    safeExport[ fn, vars ];
    
    AddCell[
      fileName,
      nbo,
      Cell[
        TextData[{
          inputStyle[ ToString[Length[vars]] <> " " ],
          hyperlinkBox[ "Variable(s)", fn ],
          inputStyle[" fixed."]
        }],
        "Text",
        CellTags -> {"Info"}
      ]
    ]
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "BMS:unfixed_demanded_vars", { id_, vars_ } ] :=
  Module[{fn},
    fn = dataFileName[ id, dir, "UnfixedDemandedVars" ];
    safeExport[ fn, vars ];
    
    AddCell[
      fileName,
      nbo,
      Cell[
        TextData[{
          inputStyle[ "Not enough gauge freedom to fix all demanded variables. Some "],
          hyperlinkBox["Variable(s)", fn],
          inputStyle[" could not be fixed up front."]
        }],
        "Text",
        CellTags -> { "Info" }
      ]
    ];
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "BZV:solutions", { id_, soln_ } ] :=
  MyNotebookPrint[ dir, fileName, nbo ][ "FZV:solutions", { id, soln } ];

(*SolveBinomialSystem*)
MyNotebookPrint[ dir_, fileName_, nbo_ ][ "SMS:init", { id_, eqns_ ,vars_ ,param_, optionList_} ] :=
  Module[{fn},
    fn = dataFileName[ id, dir, "Arguments" ];
    safeExport[ fn, { eqns, vars, param, optionList } ];
    
    AddCell[
      fileName,
      nbo,
      startCell[
        id,
        dir,
        "SolveBinomialSystem",
        { "Equations", "Variables", "Param" },
        optionList,
        fn
      ]
    ];
    
    AddCell[
      fileName,
      nbo,
      Cell[
        "Solving system of " <> ToString[Length[eqns]]<>" equations in "<>ToString[Length[vars]]<>" variables",
        "Text",
        CellTags -> {"Info"}
      ]
    ];
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "SMS:no_zero_vals", { id_, ___} ] :=
  AddCell[
    fileName,
    nbo,
    Cell[
      "No valid combination of 0 values found.",
      "Text",
      CellTags -> { id, "Info" }
    ]
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "SMS:specific_systems", {id_,___} ] :=
  AddCell[
    fileName,
    nbo,
    Cell[
      "Started solving remaining equations per set of 0 values",
      "Text",
      CellTags -> { id, "Info" }
    ]
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "SMS:solutions", {id_,solutions_} ] :=
  AddCell[
    fileName,
    nbo,
    Cell[
      ToString[Length[solutions]] <> " solution(s) found.",
      "Text",
      CellTags -> { id, "Info" }
    ]
  ];

(*SolveNonSingularBinomialSystem*)
MyNotebookPrint[ dir_, fileName_, nbo_ ][ "SNSBS:init", { id_, eqns_, vars_, param_, optionList_ } ] :=
  Module[{ fn1 },
    fn1 = dataFileName[ id, dir, "Arguments" ];
    safeExport[ fn1, { eqns, vars, param, optionList } ];
    
    AddCell[
      fileName,
      nbo,
      startCell[
        id,
        dir,
        "SolveNonSingularBinomialSystem",
        {"Equations", "Variables", "Param" },
        optionList,
        fn1
      ]
    ];
    
    AddCell[
      fileName,
      nbo,
      Cell[
        "Started solving "<>ToString[Length[eqns]]<>" binomial equations in "<> ToString[Length[vars]] <>" variables.",
        "Text",
        CellTags -> { id, "Info" }
      ]
    ];
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "SNSBS:has_false_or_zero", {id_,eqns_,___} ] :=
  AddCell[
    fileName,
    nbo,
    Cell[
      "System contains either False, or equality of form 0 == Times[vars__] or Times[vars__] == 0, where vars only contains non-zero variables: ",
      "Text",
      CellTags -> { id, "Info" }
    ]
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "SNSBS:has_false_or_zero_2", { id_, eqns_, { message_String, pos_, preSimpl_, postSimpl_ }  } ] :=
  Module[{ fn1 },
    fn1 = dataFileName[ id, dir, "Eqns" ];
    safeExport[ fn1, eqns ];
    
    warningCell[
      TextData[
        inputStyle["System of "],
        hyperlinkBox["Equations", fn1 ],
        inputStyle[" contains "],
        If[
          message == "Zero",
          inputStyle["a nonzero variable that has to equal zero "],
          inputStyle[" False "]
        ],
        inputStyle["at position "<> pos<>"."],
        inputStyle[" Equation before simplification: "<> ToString[InputForm[preSimpl]] <> "\n" ],
        inputStyle[" Equation after simplification: "<> ToString[InputForm[postSimpl]] <> "\n" ],
        inputStyle["This could be caused by the fact that Mathematica doesn't always simplify "<>
        "all expressions by default. If this is the case, using the options \"SimplifyIntermediateResultsBy\" and/or "<>
        "\"PreEqualCheck\" can be of use."
        ]
      ]
    
    ]
  ];


MyNotebookPrint[ dir_, fileName_, nbo_ ][ "SNSBS:no_solutions_log_mon", { id_, ___} ] :=
  AddCell[
    fileName,
    nbo,
    Cell[
      "No solutions to the logarithm of the binomial equations.",
      "Text",
      CellTags -> { id, "Info" }
    ]
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "SNSBS:solutions", {id_,solutions_,___} ] :=
  AddCell[
    fileName,
    nbo,
    Cell[
      ToString[Length[solutions]] <> " solution(s) found.",
      "Text",
      CellTags -> { id, "Info" }
    ]
  ];
  
MyNotebookPrint[ dir_, fileName_, nbo_ ][ "SNSBS:constraints_not_satisfied", { id_, preSolutions_, constraints_, invalidPos_ } ] :=
  Module[{ fn1, fn2 },
    fn1 = dataFileName[ id, dir, "PreSolutions" ];
    safeExport[ fn1, preSolutions ];
    fn2 = dataFileName[ id, dir, "Constraints" ];
    safeExport[ fn2, constraints ];
    
    
    AddCell[
      fileName,
      nbo,
      Cell[
        TextData[{
          hyperlinkBox["Solutions",fn1],
          inputStyle[" at positions "<>ToString[invalidPos]<>" do not satisfy the "],
          hyperlinkBox["constraints", fn2 ]
          }
        ],
        "Text",
        CellTags -> { id, "Info" }
      ]
    ];
  ];

(*SolveModZSpace*)
MyNotebookPrint[ dir_, fileName_, nbo_ ][ "SMZS:init", { id_, system_, optionList_ } ] :=
  Module[{fn},
    fn = dataFileName[ id, dir, "System" ];
    safeExport[ fn, system ];
    
    AddCell[
      fileName,
      nbo,
      startCell[
        id,
        dir,
        "SolveModZSpace",
        { "System" },
        optionList,
        fn
      ]
    ];
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "SMZS:nonzero_coeff", { id_, vector_, rank_ }  ] :=
  Module[{fn},
    fn = dataFileName[ id, dir, "RHSVector" ];
    safeExport[ fn, vector ];
    
    AddCell[
      fileName,
      nbo,
      warningCell[
        id,
        TextData[{
          inputStyle["Warning! "],
          hyperlinkBox[ "Vector", fn],
          inputStyle[" contains non-integer entry at position greater than the rank (="<>ToString[rank]<>") of the system. Assuming system has no solutions. This could be because Mathematica doesn't simplify some expressions by default. In this case use the options \"SimplifyBy\" and/or \"IntegerCheck\" to resolve the issue."]
        }]
      ]
    ];
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "SMZS:decomposition", { id_, decomp_ } ] :=
  Module[{fn},
    fn = dataFileName[ id, dir, "SmithDecomposition" ];
    safeExport[ fn, decomp ];
    AddCell[
      fileName,
      nbo,
      Cell[
        TextData[{
          inputStyle["Computed "],
          hyperlinkBox["Smith Decomposition", fn ],
          inputStyle["."]
        }],
        "Text",
        CellTags -> { id, "Info" }
      ]
    ];
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "SMZS:solutions", { id_, solutions_ } ] :=
  AddCell[
    fileName,
    nbo,
    Cell[
      ToString[Length[solutions]] <> " solution(s) found.",
      "Text",
      CellTags -> { id, "Info" }
    ]
  ];

(*SolveSemiLinModZ*)
MyNotebookPrint[ dir_, fileName_, nbo_ ][ "SSES:init", { id_, system_, param_, optionList_, ___ } ] :=
  Module[{fn},
    fn = dataFileName[ id, dir, "Arguments" ];
    safeExport[ fn, { system, param, optionList } ];
    
     AddCell[
       fileName,
       nbo,
       startCell[
         id,
         dir,
         "SolveSemiLinModZ",
         { "System",  "Param" },
         optionList,
         fn
       ]
     ];
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "SSES:decomposition", data_ ] :=
  MyNotebookPrint[ dir, fileName, nbo ][ "SMZS:decomposition", data ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "SSES:nonone_coeff", { id_, vector_, rank_, noc_ }  ] :=
  Module[{fn},
    fn = dataFileName[ id, dir, "RHSVector" ];
    safeExport[ fn, vector ];
    
    AddCell[
      fileName,
      nbo,
      warningCell[
        id,
        TextData[{
          inputStyle["Warning! "],
          hyperlinkBox[ "Vector", fn],
          inputStyle[
            StringJoin[
              " contains value(s) { ",
              ToString @ InputForm[noc],
              ", ... } different from 1 at position greater than the rank (="<>ToString[rank]<>") of the system. Assuming system has no solutions. This could be because Mathematica fails to simplify some expressions. In this case use the options \"SimplifyBy\" and/or \"IntegerCheck\" to resolve the issue."
            ]
          ]
        }]
      ]
    ];
  ];

(*SolvePolynomialSystem*)
MyNotebookPrint[ dir_, fileName_, nbo_ ][ "SPS:init", { id_, eqns_,vars_,param_,optionList_} ] :=
  Module[{ fn1 },
    fn1 = dataFileName[ id, dir, "Arguments" ];
    safeExport[ fn1, { eqns, vars, param, optionList } ];
    
    AddCell[
      fileName,
      nbo,
      startCell[
        id,
        dir,
        "SolvePolynomialSystem",
        { "Equations", "Variables", "Param" },
        optionList,
        fn1
      ]
    ];
    
    AddCell[
      fileName,
      nbo,
      Cell[
        StringJoin[
          "Started solving system of ",
          ToString[Length[eqns]],
          " polynomial equations in ",
          ToString[Length[vars]],
          " variables."
        ],
        "Text",
        CellTags -> { id, "Info" }
      ]
    ];
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "SPS:solutions", { id_, solutions_, ___ } ] :=
  AddCell[
    fileName,
    nbo,
    Cell[
      ToString[Length[solutions]] <> " solution(s) found to system of polynomial equations.",
      "Text",
      CellTags -> { id, "Info" }
    ]
  ];

(*ReduceByBinomials*)
MyNotebookPrint[ dir_, fileName_, nbo_ ][ "RBM:init", { id_, sumEqns_,monEqns_,vars_,symbol_,optionList_ } ] :=
  Module[{ fn1 },
    fn1 = dataFileName[ id, dir, "Arguments" ];
    safeExport[ fn1, { sumEqns, monEqns, vars, symbol, optionList } ];
    
    AddCell[
      fileName,
      nbo,
      startCell[
        id,
        dir,
        "ReduceByBinomials",
        { "SumEquations", "BinomialEquations", "Variables", "Symbol" },
        optionList,
        fn1
      ]
    ];
    
    AddCell[
      fileName,
      nbo,
      Cell[
        StringJoin[
          "Started reducing system of ",
          ToString[Length[sumEqns]],
          " equations containing sums by using ",
          ToString[Length[monEqns]],
          " binomial equations. Total number of variables: ",
          ToString[Length[vars]],
          "."
        ],
        "Text",
        CellTags -> { id, "Info" }
      ]
    ];
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "RBM:solutions", { id_, solutions_, ___ } ] :=
  AddCell[
    fileName,
    nbo,
    Cell[
      ToString[Length[solutions]] <> " solution(s) found.",
      "Text",
      CellTags -> { id, "Info" }
    ]
  ];

(*SolveAndCheck*)
MyNotebookPrint[ dir_, fileName_, nbo_ ][ "SAU:init", { id_, binomialEqns_,sumEqns_,vars_,symbol_,optionList_, ___ } ] :=
  Module[{fn1},
    fn1 = dataFileName[ id, dir, "Arguments" ];
    safeExport[ fn1, { binomialEqns, sumEqns, vars, symbol, optionList } ];
    
    AddCell[
      fileName,
      nbo,
      startCell[
        id,
        dir,
        "SolveAndUpdate",
        { "BinEqns", "NonBinEqns", "Variables", "Symbol" },
        optionList,
        fn1
      ]
    ];
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "SAU:updated_sys", { id_, sumEqns_, constr_ } ] :=
  Module[{fn1,fn2},
    fn1 = dataFileName[ id, dir, "NewSumEqns" ];
    safeExport[ fn1, sumEqns ];
    fn2 = dataFileName[ id, dir, "NewConstraints" ];
    safeExport[ fn2, constr ];

    AddCell[
      fileName,
      nbo,
      Cell[
        TextData[{
          inputStyle[ "Updated the "],
          hyperlinkBox[ "non-binomial equations", fn1 ],
          inputStyle[ " and the "],
          hyperlinkBox[ "constraints", fn2 ]
        }],
        "Text",
        CellTags -> { id, "Info" }
      ]
    ]
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "SAU:invalid_positions", { id_, positions_,  ___ } ] :=
Module[{},
  AddCell[
    fileName,
    nbo,
    Cell[
      TextData[{
        inputStyle[
          StringJoin[
            "Solutions with positions ",
            ToString[positions],
            " are rejected because the updated equations contain either False, 0 == monomial, monomial == 0, ",
            " or because some of the constraints are not satisfied."
          ]
        ]
      }],
      "Text",
      CellTags -> { id, "Info" }
    ]
  ]
];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "SAU:remainingsol", { id_, soln_, validSoln_,  ___ } ] :=
  Module[{fn1,fn2},
    fn1 = dataFileName[ id, dir, "Solutions" ];
    safeExport[ fn1, soln ];
    fn2 = dataFileName[ id, dir, "RemainingSolutions" ];
    safeExport[ fn2, validSoln ];
    
    AddCell[
      fileName,
      nbo,
      Cell[
        TextData[{
          inputStyle[
            StringJoin[
              "There are ",
              ToString[Length[soln]],
              " "
            ]
          ],
          hyperlinkBox[ "Solution(s)", fn1 ],
          inputStyle[
            StringJoin[
              " to the binomial equations. ",
              ToString[Length[validSoln]],
              " "
            ]
          ],
          hyperlinkBox[ "Solution(s)", fn2 ],
          inputStyle[" of these are compatible with the equations containing sums."]
        }],
        "Text",
        CellTags -> { id, "Info" }
      ]
    ];
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "SAU:using_invariants", { id_, num_,  ___ } ] :=
Module[{},
  AddCell[
    fileName,
    nbo,
    Cell[
      TextData[{
        inputStyle[
          StringJoin[
            "Using invariants to get rid of equivalent solutions of solution set containing ",
            ToString[num],
            " solutions." 
          ]
        ]
      }],
      "Text",
      CellTags -> { id, "Info" }
    ]
  ]
];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "SAU:reduced_systems", { id_, num_,  ___ } ] :=
Module[{},
  AddCell[
    fileName,
    nbo,
    Cell[
      TextData[{
        inputStyle[
          StringJoin[
            ToString[num],
            " solutions remain after removing equivalent ones."
          ]
        ]
      }],
      "Text",
      CellTags -> { id, "Info" }
    ]
  ]
];

(* ToUnitaryGauge *)
MyNotebookPrint[ dir_, fileName_, nbo_ ][ "TUG:init", { id_, ring_, FSymb_, optionList_,___ } ] :=
  Module[{fn1, fn2},
    fn1 = dataFileName[ id, dir, "Arguments" ];
    safeExport[ fn1, { ring, FSymb, optionList } ];

    AddCell[
      fileName,
      nbo,
      startCell[
        id,
        dir,
        "ToUnitaryGauge",
        { "Ring", "FSymbols" },
        optionList,
        fn1
      ]
    ];
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "TUG:already_unitary", { id_} ] :=
  AddCell[
    fileName,
    nbo,
    Cell[
      "The FSymbols are already in a unitary gauge",
      "Text",
      CellTags -> { id, "Info" }
    ]
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "TUG:constraints", { id_, binomialConstr_, sumConstr_, ___ } ] :=
  Module[{fn1,fn2},
    fn1 = dataFileName[ id, dir, "BinomialConstraints" ];
    safeExport[ fn1, binomialConstr ];
    fn2 = dataFileName[ id, dir, "SumConstraints" ];
    safeExport[ fn2, sumConstr ];

    AddCell[
      fileName,
      nbo,
      Cell[
        TextData[{
          inputStyle[
            StringJoin[
              "The demands for a unitary gauge is a system of ",
              ToString[Length[binomialConstr]],
              " "
            ]
          ],
          hyperlinkBox[ "Binomial Equations", fn1 ],
          inputStyle[
            StringJoin[
              " and ",
              ToString[Length[sumConstr]],
              " "
            ]
          ],
          hyperlinkBox[ "Equations with sums", fn2 ],
          inputStyle[", where the variables are radii of complex numbers."]
        }],
        "Text",
        CellTags -> { id, "Info" }
      ]
    ];
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "TUG:decomposition", data_ ] :=
  MyNotebookPrint[ dir, fileName, nbo ][ "SMZS:decomposition", data ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "TUG:nonone_coeff", data_ ] :=
  MyNotebookPrint[ dir, fileName, nbo ][ "SSES:nonone_coeff", data ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "TUG:parametrization", { id_, parametrization_, rsc_, ___ } ] :=
  Module[{fn1,fn2},
    fn1 = dataFileName[ id, dir, "Parametrization" ];
    safeExport[ fn1, parametrization ];
    fn2 = dataFileName[ id, dir, "ReducedSumConstraints" ];
    safeExport[ fn2, rsc ];

    AddCell[
      fileName,
      nbo,
      Cell[
        TextData[{
          inputStyle[ "Used the "],
          hyperlinkBox[ "Solution To The Binomial Equations", fn1 ],
          inputStyle[" to reduce the "],
          hyperlinkBox[ "Equations With Sums", fn2 ]
        }],
        "Text",
        CellTags -> { id, "Info" }
      ]
    ];
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "TUG:zero_variable", { id_, binEqns_ } ] :=
  Module[{fn1},
    fn1 = dataFileName[ id, dir, "inconsistent_system" ];
    safeExport[ fn1, binEqns ];

    AddCell[
      fileName,
      nbo,
      Cell[
        TextData[{
          inputStyle[ "The "],
          hyperlinkBox[ "system of binomial equations", fn1 ],
          inputStyle[" implies that a gauge variable is zero. Assuming no solutions."]
        }],
        "Text",
        CellTags -> { id, "Info" }
      ]
    ];
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "TUG:no_vars_conclusion", { id_, sol_, sumQ_, realQ_, posQ_ } ] :=
  Module[{fn},
    fn = dataFileName[ id, dir, "Parametrization" ];
    safeExport[ fn, sol ];

    AddCell[
      fileName,
      nbo,
      Cell[
        TextData[{
          inputStyle["There are no variables left to solve for. The tests whether the "],
          hyperlinkBox[ "Solution", fn ],
          inputStyle[
            StringJoin[
              "\n(1) satisfies the equations with sums,",
              "\n(2) is positive, and ",
              "\n(3) is real \nreturned \n(1) ",
              ToString[sumQ],
              ",\n(2) ",
              ToString[realQ],
              ",\n(3) ",
              ToString[posQ],
              ".\n",
              "The solution will therefore be ",
              If[ sumQ && realQ && posQ, "accepted", "rejected"]
            ]
          ]
        }],
        "Text",
        CellTags -> { id, "Info" }
      ]
    ];
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "TUG:vars_conclusion", { id_, sol_, gauge_, ___ } ] :=
  Module[{fn1,fn2},
    fn1 = dataFileName[ id, dir, "Parametrization" ];
    safeExport[ fn1, sol ];
    fn2 = dataFileName[ id, dir, "Gauge" ];
    safeExport[ fn2, gauge ];

    AddCell[
      fileName,
      nbo,
      Cell[
        TextData[{
          inputStyle["The "],
          hyperlinkBox[ "Solution", fn1 ],
          inputStyle[
            StringJoin[
              " to the binomial equations does",
              If[ gauge === {}, " not",""],
              " admit a "
              ]
            ],
          If[
            gauge === {},
            inputStyle["unitary gauge"],
            hyperlinkBox[ "Unitary Gauge", fn2 ]
          ]
        }],
        "Text",
        CellTags -> { id, "Info" }
      ]
    ];
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "TUG:sol_not_unitary", { id_, ___ } ] :=
  AddCell[
    fileName,
    nbo,
    warningCell[
      id,
      "After performing the gauge transform, UnitaryGaugeQ still returns False. Best to double check the result manually. If the symbols are indeed not in a unitary gauge, try adjusting the options for ToUnitaryGauge."
    ]
  ];


(* ToSymmetricGauge *)
MyNotebookPrint[ dir_, fileName_, nbo_ ][ "TSG:init", { id_, ring_, FSymb_, optionList_,___ } ] :=
Module[{fn1, fn2},
  fn1 = dataFileName[ id, dir, "Arguments" ];
  safeExport[ fn1, { ring, FSymb, optionList } ];
  
  AddCell[
    fileName,
    nbo,
    startCell[
      id,
      dir,
      "ToSymmetricGauge",
      { "Ring", "FSymbols" },
      optionList,
      fn1
    ]
  ];
];


MyNotebookPrint[ dir_, fileName_, nbo_ ][ "TSG:already_symmetric", { id_} ] :=
AddCell[
  fileName,
  nbo,
  Cell[
    "The F-symbols are already in a symmetric gauge",
    "Text",
    CellTags -> { id, "Info" }
  ]
];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "TSG:constraints", { id_, symmetricConstr_, ___ } ] :=
Module[{fn1},
  fn1 = dataFileName[ id, dir, "SymmetricConstraints" ];
  safeExport[ fn1, symmetricConstr ];
  
  AddCell[
    fileName,
    nbo,
    Cell[
      TextData[{
        inputStyle[
          StringJoin[
            "The demands for a symmetric gauge is a system of ",
            ToString[Length[symmetricConstr]],
            " "
          ]
        ],
        hyperlinkBox[ "Binomial Equations", fn1 ]
      }],
      "Text",
      CellTags -> { id, "Info" }
    ]
  ];
];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "TSG:decomposition", data_ ] :=
  MyNotebookPrint[ dir, fileName, nbo ][ "SMZS:decomposition", data ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "TSG:nonone_coeff", data_ ] :=
  MyNotebookPrint[ dir, fileName, nbo ][ "SSES:nonone_coeff", data ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "TSG:sol_not_symmetric", { id_, ___ } ] :=
  AddCell[
    fileName,
    nbo,
    warningCell[
      id,
      "After performing the gauge transform, SymmetricGaugeQ still returns False. Best to double check the result manually. If the symbols are indeed not in a symmetric gauge, try adjusting the options for ToSymmetricGauge."
    ]
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "TSG:non_unitary_transform", { id_ } ] :=
  AddCell[
    fileName,
    nbo,
    warningCell[
      id,
      "The transformation to make the solution symmetric might put it in a non-unitary gauge. Best to check unitarity of results."
    ]
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "TSG:off_diagonal_zero", { id_ } ] :=
  AddCell[
    fileName,
    nbo,
    warningCell[
      id,
      "There are F-matrices with off-diagonal zero elements that do not appear symmetrically. Impossible to fix symmetric gauge."
    ]
  ];
(* SimplifyVariables *)
MyNotebookPrint[ dir_, fileName_, nbo_ ][ "SV:subs", { id_, subs_, ___ } ] :=
  Module[{fn},
    fn = dataFileName[ id, dir, "Substitution" ];
    safeExport[ fn, subs ];
    
    AddCell[
      fileName,
      nbo,
      Cell[
        TextData[{
          hyperlinkBox[ "Substituting", fn ],
          inputStyle[" variables."]
          }
        ],
        "Text",
        CellTags -> { id, "Info" }
      ]
    ]
  ];

(* SolveMultiplicityFreePentagonEquations *)
MyNotebookPrint[ dir_, fileName_, nbo_ ][ "SMFPE:init", { id_, ring_, optionList_ } ] :=
  Module[ { fn1 },
    fn1 = dataFileName[ id, dir, "Ring" ];
    safeExport[ fn1, ring ];
    
    AddCell[
      fileName,
      nbo,
      startCell[
        id,
        dir,
        "SolveMultiplicityFreePentagonEquations",
        { "Ring" },
        optionList,
        fn1
      ]
    ];
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "SMFPE:solutions", { id_, solutions_, ___ } ] :=
  AddCell[
    fileName,
    nbo,
    Cell[
      ToString[Length[solutions]] <> " solution(s) found.",
      "Text",
      CellTags -> { id, "Info" }
    ]
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "SMFPE:solving_systems", { id_ } ] :=
  AddCell[
    fileName,
    nbo,
    Cell[
      "Started search for roots of Groebner bases.",
      "Text",
      CellTags -> { id, "Info" }
    ]
  ];
  
(* MultiplicityFreePentagonGroebnerSystems *)
MyNotebookPrint[ dir_, fileName_, nbo_ ][ "MFPGS:init", { id_, ring_, var_, optionList_ } ] :=
  Module[ { fn1 },
    fn1 = dataFileName[ id, dir, "Arguments" ];
    safeExport[ fn1, { ring, var, optionList } ];
    
    AddCell[
      fileName,
      nbo,
      startCell[
        id,
        dir,
        "MultiplicityFreePentagonGroebnerSystems",
        { "Ring", "Var" },
        optionList,
        fn1
      ]
    ];
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "MFPGS:systems", { id_, systems_, ___ } ] :=
  Module[{fn},
    fn = dataFileName[ id, dir, "Systems" ];
    safeExport[ fn, systems ];
    
    AddCell[
      fileName,
      nbo,
      Cell[
        TextData[
          {
            inputStyle["Prepared "],
            hyperlinkBox[ "Systems", fn ],
            inputStyle[" for Groebner basis calculations"]
          }
        ],
        "Text",
        CellTags -> { id, "Info" }
      ]
    ];
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "MFPGS:quicksolve", { id_, systems_ } ] :=
  Module[{fn},
    fn = dataFileName[ id, dir, "quicksolve" ];
    safeExport[ fn, systems ];

    AddCell[
      fileName,
      nbo,
      Cell[
        TextData[
          {
            inputStyle["Reduced "],
            hyperlinkBox[ "Systems", fn ],
            inputStyle[" by solving those with only 1 variable."]
          }
        ],
        "Text",
        CellTags -> { id, "Info" }
      ]
    ];
  ];

(* MultiplicityFreeHexagonGroebnerSystems *)
MyNotebookPrint[ dir_, fileName_, nbo_ ][ "MFHGS:init", { id_, ring_, var_, optionList_ } ] :=
  Module[ { fn1 },
    fn1 = dataFileName[ id, dir, "Arguments" ];
    safeExport[ fn1, { ring, var, optionList } ];

    AddCell[
      fileName,
      nbo,
      startCell[
        id,
        dir,
        "MultiplicityFreeHexagonGroebnerSystems",
        { "Ring", "Var" },
        optionList,
        fn1
      ]
    ];
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "MFHGS:systems", { id_, systems_, x___ } ] :=
  MyNotebookPrint[ dir, fileName, nbo ][ "MFPGS:systems", { id, systems, x } ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "MFHGS:quicksolve", { id_, systems_ } ] :=
  MyNotebookPrint[ dir, fileName, nbo ][ "MFPGS:quicksolve", { id, systems } ];


(* PreparePentagonSolverInput *)
MyNotebookPrint[ dir_, fileName_, nbo_ ][ "PPSI:init", { id_, ring_, optionList_ } ] :=
  Module[ { fn1 },
    fn1 = dataFileName[ id, dir, "Arguments" ];
    safeExport[ fn1, { ring, optionList } ];
    
    AddCell[
      fileName,
      nbo,
      startCell[
        id,
        dir,
        "PreparePentagonSolverInput",
        { "Ring" },
        optionList,
        fn1
      ]
    ];
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "PPSI:original_system", { id_, pentEqns_, vars_, ___ } ] :=
  Module[{fn1,fn2},
    fn1 = dataFileName[ id, dir, "PentagonEquations" ];
    safeExport[ fn1, pentEqns ];
    fn2 = dataFileName[ id, dir, "Variables" ];
    safeExport[ fn2, vars ];
    
    AddCell[
      fileName,
      nbo,
      Cell[
        TextData[{
          inputStyle["Dealing with a total of " <> ToString[Length[pentEqns]] <> " " ],
          hyperlinkBox[ "pentagon equations", fn1 ],
          inputStyle[" in " <> ToString[Length[vars]]<> " "],
          hyperlinkBox[ "variables", fn2 ]
        }],
        "Text",
        CellTags -> { id, "Info" }
      ]
    ];
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "PPSI:zero_Fs", { id_ } ] :=
  AddCell[
    fileName,
    nbo,
    Cell[
      "Determining which F-symbols could be non-trivially 0",
      "Text",
      CellTags -> { id, "Info" }
    ]
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "PPSI:zero_Fs_results", { id_, zeros_, ___ } ] :=
  Module[{fn},
    fn = dataFileName[ id, dir, "ZeroFSymbols" ];
    safeExport[ fn, zeros ];
    
    AddCell[
      fileName,
      nbo,
      Cell[
        TextData[{
          inputStyle[ ToString[Length[zeros]] <>" " ],
          hyperlinkBox["configurations", fn ],
          inputStyle[ " found"]
        }],
        "Text",
        CellTags -> { id, "Info" }
      ]
    ];
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "PPSI:fixing_gauge", { id_, ___ } ] :=
  AddCell[
    fileName,
    nbo,
    Cell[
      "Using gauge symmetries to fix F-symbols that can't be 0",
      "Text",
      CellTags -> { id, "Info" }
    ]
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "PPSI:fixed_fs", { id_, fixedFs_, ___ } ] :=
  Module[{fn},
    fn = dataFileName[ id, dir, "FixedFs" ];
    safeExport[ fn, fixedFs ];

    AddCell[
      fileName,
      nbo,
      Cell[
        TextData[{
          inputStyle[ "The " ],
          hyperlinkBox[ "value(s)", fn ],
          inputStyle[ "of " <> ToString[Length[fixedFs]]<> " F-symbols have been fixed." ]
        }],
        "Text",
        CellTags -> { id, "Info" }
      ]
    ];
  ];


MyNotebookPrint[ dir_, fileName_, nbo_ ][ "PPSI:reducing_bin_eqns", { id_, ___ } ] :=
  AddCell[
    fileName,
    nbo,
    Cell[
      "Started reducing binomial equations that don't contain F-symbols that are possibly zero.",
      "Text",
      CellTags -> { id, "Info" }
    ]
  ];


MyNotebookPrint[ dir_, fileName_, nbo_ ][ "PPSI:fixing_extra_gauges", { id_, ___ } ] :=
  AddCell[
    fileName,
    nbo,
    Cell[
      "Fixing remaining gauges per configuration of 0 F's",
      "Text",
      CellTags -> { id, "Info" }
    ]
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "PPSI:no_gauge_freedom_left", { id_, ___ } ] :=
  AddCell[
    fileName,
    nbo,
    Cell[
      "No gauge freedom left. Substituting zeros, and updating system.",
      "Text",
      CellTags -> { id, "Info" }
    ]
  ];


MyNotebookPrint[ dir_, fileName_, nbo_ ][ "PPSI:gauge_freedom_left", { id_, ___ } ] :=
AddCell[
  fileName,
  nbo,
  Cell[
    "Extra symbols can be fixed.",
    "Text",
    CellTags -> { id, "Info" }
  ]
];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "PPSI:restricting_gauges", { id_ } ] :=
AddCell[
  fileName,
  nbo,
  Cell[
    "Restricting gauge symmetries to to take account of trivial F-symbols.",
    "Text",
    CellTags -> { id, "info" }
  ]
];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "PHSI:init", { id_, ring_, optionList_ } ] :=
  Module[ { fn1 },
    fn1 = dataFileName[ id, dir, "Ring" ];
    safeExport[ fn1, ring ];

    AddCell[
      fileName,
      nbo,
      startCell[
        id,
        dir,
        "PrepareHexagonSolverInput",
        { "Ring" },
        optionList,
        fn1
      ]
    ];
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "PHSI:knowns", { id_, knowns_, ___ } ] :=
  Module[{fn},
    fn = dataFileName[ id, dir, "Knowns" ];
    safeExport[ fn, knowns ];

    AddCell[
      fileName,
      nbo,
      Cell[
        TextData[{
          inputStyle[ "Assuming that some " ],
          hyperlinkBox[ "value(s)", fn ],
          inputStyle[ " are known."  ]
        }],
        "Text",
        CellTags -> { id, "Info" }
      ]
    ];
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "PHSI:symmetries", { id_, symmetries_, ___ } ] :=
  Module[{fn},
    fn = dataFileName[ id, dir, "Symmetries" ];
    safeExport[ fn, symmetries ];

    AddCell[
      fileName,
      nbo,
      Cell[
        TextData[{
          inputStyle[ "Generated reduced set of "],
          hyperlinkBox[ "symmetries", fn ],
          inputStyle[ " using the assumption that the known values are fixed." ]
        }],
        "Text",
        CellTags -> { id, "Info" }
      ]
    ];
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "RBL:init", { id_, systems_, optionList_ } ] :=
  Module[ { fn1 },
    fn1 = dataFileName[ id, dir, "RBLArguments" ];
    safeExport[ fn1, { systems, optionList } ];

    AddCell[
      fileName,
      nbo,
      startCell[
        id,
        dir,
        "ReduceByLinearity",
        { "Systems" },
        optionList,
        fn1
      ]
    ];
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "RBL:rules", { id_, rules_, nSplits_ } ] :=
  Module[ { fn1, ruletopol, nicerules },
    ruletopol[ rule_ ] :=
      { rule[[1]], rule[[2]], rule[[3]]*rule[[4]]+rule[[5]]};

    fn1 = dataFileName[ id, dir, "LinearRules" ];
    safeExport[ fn1, ruletopol/@rules ];

    nicerules[allrules_] :=  
      Module[{strRule},
        strRule[rule_]:=
            "\t"<>
            StringReplace[
              ToString @ InputForm[ rule[[3]] -> -rule[[5]]/rule[[4]] ],
              "*" -> " " 
            ];

        StringJoin[ 
          "{\n",
          StringRiffle[strRule/@allrules,",\n"],
          "\n}"
        ]
      ];


    AddCell[
      fileName,
      nbo,
      Cell[
        TextData[{
          inputStyle[ "Solving " <> ToString[ Length @ rules ] <> " " ], 
          hyperlinkBox[ "polynomials", fn1 ],
          inputStyle[ 
            StringJoin[ 
              " with disjoint variables. Solutions:\n",
              nicerules[rules], 
              "\n",
              ToString[ nSplits ],
              " denominators can be zero: ",
              ToString[ 2^nSplits ],
              " cases."
            ]
          ]
        }],
        "Text",
        CellTags -> { id, "Info" }
      ]
    ];
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "RBL:no_solutions", { id_ } ] :=
  AddCell[
    fileName,
    nbo,
    Cell[
      TextData[{
        inputStyle[
          "The system has no solutions: a polynomial that has to vanish is non-zero, or an assumption is false."
        ]
      }],
      "Text",
      CellTags -> { id, "Info" }
    ]
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "RBL:pol_problem", { id_, pol_, pols_ } ] :=
  Module[{fn1,fn2},
    fn1 = dataFileName[ id, dir, "Polynomials" ];
    safeExport[ fn1, pols ];

    fn2 = dataFileName[ id, dir, "PolProblem" ];
    safeExport[ fn2, pol ];

    AddCell[
      fileName,
      nbo,
      Cell[
        TextData[{
          inputStyle[ "The " ],
          hyperlinkBox[ "polynomial system", fn1 ],
          inputStyle[ " contains a non-zero "],
          hyperlinkBox["polynomial", fn2 ],
          inputStyle[ " and therefore it has no roots." ]
        }],
        "Text",
        CellTags -> { id, "Info" }
      ]
    ];
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "RBL:rule_problem", { id_, rules_ } ] :=
  Module[{fn1},
    fn1 = dataFileName[ id, dir, "Rules" ];
    safeExport[ fn1, rules ];

    AddCell[
      fileName,
      nbo,
      Cell[
        TextData[{
          inputStyle[ "The set of " ],
          hyperlinkBox[ "variables", fn1 ],
          inputStyle[ " contains a variable with value 0 which is not allowed by assumption."]
        }],
        "Text",
        CellTags -> { id, "Info" }
      ]
    ];
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "RBL:simplest_rule", { id_, rule_, s_ } ] :=
  Module[ { NiceForm },
    NiceForm[ a_ -> b_ ] :=
      With[{ sString = ToString[s] },
        StringReplace[
          ToString @ InputForm[ a -> b["Numerator"]/b["Denominator"] ],
          { "*" -> " ", sString -> StringReplace[ sString, x_ ~~ "$" ~~ __ :> x ] }
        ]
      ];
    AddCell[
      fileName,
      nbo,
      Cell[
        TextData[{
          inputStyle[ "Finished search for the simplest rule: " ],
          inputStyle[ NiceForm @ rule ]
        }],
        "Text",
        CellTags -> { id, "Info" }
      ]
    ]
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "RBL:memory_overflow", { id_ } ] :=
  AddCell[
    fileName,
    nbo,
    Cell[
      TextData[{
        inputStyle[ "More memory than the given bound was required to update the system. Sowing non-updated system. \nNote: this is not an error. The system returned is only not fully reduced." ]
      }],
      "Text",
      CellTags -> { id, "Info" }
    ]
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "RBL:no_rules_left", { id_ } ] :=
  AddCell[
    fileName,
    nbo,
    Cell[
      TextData[{
        inputStyle[ "No rules left. Sowing data." ]
      }],
      "Text",
      CellTags -> { id, "Info" }
    ]
  ];


MyNotebookPrint[ dir_, fileName_, nbo_ ][ "RBL:nonzero_denominator", { id_, rule_ } ] :=
  AddCell[
    fileName,
    nbo,
    Cell[
      TextData[{
        inputStyle[ "The variable has a non-zero denominator.\nThis is either trivially true or follows from previous assumptions." ]
      }],
      "Text",
      CellTags -> { id, "Info" }
    ]
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "RBL:assuming_nonzero_denominator", { id_, rule_ } ] :=
  Module[{fn1},
    fn1 = dataFileName[ id, dir, "SimplestRule" ];
    safeExport[ fn1, rule ];

    AddCell[
      fileName,
      nbo,
      Cell[
        TextData[{
          inputStyle[ "The variable has a non-monomial denominator.\n-> Started splitting cases." ]
        }],
        "Text",
        CellTags -> { id, "Info" }
      ]
    ];

    AddCell[
      fileName,
      nbo,
      Cell[
        TextData[{
          inputStyle[ "Assuming denominator is non-zero." ]
        }],
        "Text",
        CellTags -> { id, "Info" }
      ]
    ];
  ];

MyNotebookPrint[ dir_, fileName_, nbo_][ "RBL:reduction", { id_, denom_, s_ } ] :=
  Module[{NiceForm},
    NiceForm[expr_] :=
      With[{ sString = ToString[s] },
        StringReplace[
          ToString @ InputForm @ expr,
          { "*" -> " ", sString -> StringReplace[ sString, x_ ~~ "$" ~~ __ :> x ] }
        ]
      ];

    AddCell[
      fileName,
      nbo,
      Cell[
        TextData[{
          inputStyle[ "Reducing system modulo " ],
          inputStyle[ NiceForm @ denom ],
          inputStyle["."]
        }],
        "Text",
        CellTags -> { id, "Info" }
      ]
    ]
  ];


MyNotebookPrint[ dir_, fileName_, nbo_ ][ "RBS:init", { id_, equations_, vars_, optionList_ } ] :=
  Module[ { fn1 },
    fn1 = dataFileName[ id, dir, "RBSArguments" ];
    safeExport[ fn1, { equations, vars, optionList } ];

    AddCell[
      fileName,
      nbo,
      startCell[
        id,
        dir,
        "ReduceBinomialSystem",
        { "Equations", "Variables" },
        optionList,
        fn1
      ]
    ];
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "RBS:results", { id_, results_, time_ } ] :=
  Module[{fn},
    fn = dataFileName[ id, dir, "Results" ];
    safeExport[ fn, results ];
    AddCell[
      fileName,
      nbo,
      endCell[ id, "Results", fn, time ]
    ]
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "RBSVHD:init", { id_, eqns_, vars_, optionList___ } ] :=
  Module[{fn},
    fn = dataFileName[ id, dir, "RBSVHDArguments" ];
    safeExport[ fn, { eqns, vars, optionList } ];
    AddCell[
      fileName,
      nbo,
      startCell[
        id,
        dir,
        "ReduceBinSysHermite",
        { "Equations", "Variables" },
        optionList,
        fn
      ]
    ];
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "RBSVHD:hermitestart", { id_, var_ } ] :=
  AddCell[
    fileName,
    nbo,
    Cell[
      TextData[{
        inputStyle[ 
          "Started computing HermiteDecomposition using "<>
          "SparseHermiteDecomposition via JLINK."
        ]
      }],
      "Text",
      CellTags -> { id, "Info" }
    ]
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "RBSVHD:hermitefinish", { id_, time_, decomp_ } ] :=
  Module[ { fn1 },
    fn1 = dataFileName[ id, dir, "hermitedecomp" ];
    safeExport[ fn1, decomp ];

    AddCell[
      fileName,
      nbo,
      Cell[
        TextData[{
          inputStyle[ "Computed " ],
          hyperlinkBox[ "Hermite decomposition", fn1 ],
          inputStyle[ " in "<>ToString[time]<>" seconds."]
        }],
        "Text",
        CellTags -> { id, "Info" }
      ]  
    ];
  ];


MyNotebookPrint[ dir_, fileName_, nbo_ ][ "RBSVHD:reduction", { id_, n_ } ] :=
  AddCell[
    fileName,
    nbo,
    Cell[
      TextData[{
        inputStyle[ "Reduced system to one of "<> ToString[n] <> " equations." ]
      }],
      "Text",
      CellTags -> { id, "Info" }
    ]  
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "RBSVHD:toricresults", { id_, time_, length_ } ] :=
  AddCell[
    fileName,
    nbo,
    Cell[ 
      TextData[{
        inputStyle[ "Toric subsystem reduced to one of "
          <> ToString[length]
          <> " equations in " <> ToString[time] <> "s." 
        ]
      }],
      "Text",
      CellTags -> { id, "Info" }
    ]  
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "RBSVHD:nontoric", { id_, length_ } ] :=
  AddCell[
    fileName,
    nbo,
    Cell[ 
      TextData[{
        inputStyle[ "Started reduction of non-toric subsystem with "<> ToString[length] <> " non-equivalent equations." ]
      }],
      "Text",
      CellTags -> { id, "Info" }
    ]  
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "RBSVHD:nontoricresults", { id_, time_, length_ } ] :=
  AddCell[
    fileName,
    nbo,
    Cell[
      TextData[{
        inputStyle[ "Non-toric subsystem reduced to one of "
          <> ToString[length]
          <> " equations in " <> ToString[time] <> "s." 
        ]
      }],
      "Text",
      CellTags -> { id, "Info" }
    ]  
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "RBSVHD:intermediatereduction", { id_, mat } ] :=
  Module[ { fn1 },
    fn1 = dataFileName[ id, dir, "firstSmallerSystem" ];
    safeExport[ fn1, equations ];

    AddCell[
      fileName,
      nbo,
      Cell[ 
        TextData[{
          inputStyle[ "Combined toric reduced matrix and non-toric reduced matrix into a new " ],
          hyperlinkBox[ "matrix", fn1 ],
          inputStyle[ " with "<> ToString[Length@Normal@mat]<> " rows.\n"<>
          "Performing a final HermiteDecomposition."]
        }],
      "Text",
      CellTags -> { id, "Info" }
      ]  
    ]
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "RBSVHDJ:init", { id_, length_, n_ } ] :=
  AddCell[
    fileName,
    nbo,
    Cell[
      TextData[{
        inputStyle[ 
          "Reducing system of "<>ToString[length] <> 
          " equations via the hnf function of the julia package OSCAR." 
        ]
      }],
      "Text",
      CellTags -> { id, "Info" }
    ]
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "RBSVHDJ:intermediatereduction", { id_, nEqns_ } ] :=
  AddCell[
    fileName,
    nbo,
    Cell[
      TextData[{
        inputStyle[ 
          "Reducing combined system of reduced toric and non-toric systems with "<> 
          ToString[nEqns] <> " equations via the hnf function of the julia package OSCAR." 
        ]
      }],
      "Text",
      CellTags -> { id, "Info" }
    ]
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "PAR:init", { id_, length_, n_ } ] :=
  AddCell[
    fileName,
    nbo,
    Cell[
      TextData[{
        inputStyle[ 
          "Partitioning matrix with " <> ToString[length] <> 
          " nonzero rows into submatrices of at most " <> ToString[n] <> 
          " rows and reducing to equivalent matrix." 
        ]
      }],
      "Text",
      CellTags -> { id, "Info" }
    ]
  ];


MyNotebookPrint[ dir_, fileName_, nbo_ ][ "PAR:reduction", { id_, time_, n_ } ] :=
  AddCell[
    fileName,
    nbo,
    Cell[
      TextData[{
        inputStyle[ 
          "Reduced matrix with " <> ToString[n] <> 
          " nonzero rows obtained in " <> ToString[time] <> 
          "s." 
        ]
      }],
      "Text",
      CellTags -> { id, "Info" }
    ]
  ];
(*MyNotebookPrint[ dir_, fileName_, nbo_ ][ "SMFPE:systems", { id_, solverInput_, ___ } ] :=*)
(*  Module[{fn},*)
(*    fn = dataFileName[ id, dir, "SolverInput" ];*)
(*    safeExport[ fn, solverInput ];*)
(*    *)
(*    AddCell[*)
(*      fileName,*)
(*      nbo,*)
(*      Cell[*)
(*        TextData[{*)
(*          inputStyle["Equations will be solved for " <> ToString[Length[solverInput]] <> "" ],*)
(*          hyperlinkBox[ "systems", fn ]*)
(*        }],*)
(*        "Text",*)
(*        CellTags -> { id, "Info" }*)
(*      ]*)
(*    ];*)
(*  ];*)

(*MyNotebookPrint[ dir_, fileName_, nbo_ ][ "SMFPE:validity_check", { id_, validityCheck_, ___ } ] :=*)
(*  Module[{fn},*)
(*    fn = dataFileName[ id, dir, "ValidityCheck" ];*)
(*    safeExport[ fn, validityCheck ];*)
(*    *)
(*    AddCell[*)
(*      fileName,*)
(*      nbo,*)
(*      warningCell[*)
(*        id,*)
(*        "Not all solutions could be verified. Double check solutions " <>*)
(*        ToString[ Position[ validityCheck, False ] // Flatten ]*)
(*      ]*)
(*    ];*)
(*  ];*)


MyNotebookPrint[ dir_, fileName_, nbo_ ][ "SMFHE:init", { id_, ring_, optionList___ } ] :=
  Module[{fn},
    fn = dataFileName[ id, dir, "SMFHEArguments" ];
    safeExport[ fn, { ring, optionList } ];
    
    AddCell[
      fileName,
      nbo,
      startCell[
        id,
        dir,
        "SolveMultiplicityFreeHexagonEquations",
        { "Ring"  },
        optionList,
        fn
      ]
    ];
  ];

(* RestrictMultiplicativeSymmetries *)
MyNotebookPrint[ dir_, fileName_, nbo_ ][ "RMS:init", { id_, sym_, vars_, symbol_, optsList_ } ] :=
  Module[{fn1 },
    fn1 = dataFileName[ id, dir, "RMSArguments" ];
    safeExport[ fn1, { sym, vars, symbol, optsList } ];
    
    AddCell[
      fileName,
      nbo,
      startCell[
        id,
        dir,
        "RestrictMultiplicativeSymmetries",
        { "Symmetries", "Vars", "Symbol" },
        optsList,
        fn1
      ]
    ];
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "RMS:trivial_gauges", { id_ } ] :=
  AddCell[
    fileName,
    nbo,
    Cell[
      "All gauge transforms are trivial. Removing variables from list of symmetries.",
      "Text",
      CellTags -> { id, "Info" }
    ]
  ];


(* BinToSemiLin *)
(*MyNotebookPrint[ dir_, fileName_, nbo_ ][ "BTSL:init", { id_, eqns_, vars_, x_, optionList_ } ] :=
Module[{ fn1, fn2, fn3 },
  fn1 = dataFileName[ id, dir, "Equations" ];
  safeExport[ fn1, eqns ];
  fn2 = dataFileName[ id, dir, "Variables" ];
  safeExport[ fn2, vars ];
  fn3 = dataFileName[ id, dir, "Symbol" ];
  safeExport[ fn3, x ];
  
  AddCell[
    fileName,
    nbo,
    startCell[
      id,
      dir,
      "BinToSemiLin",
      { { "Equations", fn1 }, { "Variables", fn2 }, { "Symbol", fn3 } },
      optionList
    ]
  ];
];*)

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "DSES:trivial_gauge_transform", { id_ } ] :=
AddCell[
  fileName,
  nbo,
  Cell[
    "The gauge transform is trivial. Removing duplicates by automorphisms of the fusion ring.",
    "Text",
    CellTags -> { id, "Info" }
  ]
];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "DSES:groups", { id_, groups_ } ] :=
Module[{ fn },
  fn = dataFileName[ id, dir, "Groups" ];
  safeExport[ fn, groups ];
  AddCell[
    fileName,
    nbo,
    Cell[
      TextData[{
        inputStyle[ "The solutions are divided in " <> ToString @ Length[groups] <> " " ],
        hyperlinkBox[ "group(s)", fn ],
        inputStyle[ " based on the zero values of the F-symbols." ]
      }],
      "Text",
      CellTags -> { id, "Info" }
    ]
  ];
];


(* DeleteEquivalentSolutions *)
MyNotebookPrint[ dir_, fileName_, nbo_ ][ "DSES:init", { id_, soln_, ring_, sym_, optionList_ } ] :=
  Module[{fn1},
    fn1 = dataFileName[ id, dir, "DSESArguments" ];
    safeExport[ fn1, { soln, ring, sym, optionList } ];

    AddCell[
      fileName,
      nbo,
      startCell[
        id,
        dir,
        "DeleteEquivalentSolutions",
        { "Solutions", "Ring", "Symmetries" },
        optionList,
        fn1
      ]
    ];
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "DSES:trivial_gauge_transform", { id_ } ] :=
  AddCell[
    fileName,
    nbo,
    Cell[
      "The gauge transform is trivial. Removing duplicates by automorphisms of the fusion ring.",
      "Text",
      CellTags -> { id, "Info" }
    ]
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "DSES:groups", { id_, groups_ } ] :=
  Module[{ fn },
    fn = dataFileName[ id, dir, "Groups" ];
    safeExport[ fn, groups ];
    AddCell[
      fileName,
      nbo,
      Cell[
        TextData[{
          inputStyle[ "The solutions are divided in " <> ToString @ Length[groups] <> " " ],
          hyperlinkBox[ "group(s)", fn ],
          inputStyle[ " based on the zero values of the F-symbols." ]
        }],
        "Text",
        CellTags -> { id, "Info" }
      ]
    ];
  ];
    (*
(* GaugeSymmetryEquivalentQ *)
MyNotebookPrint[ dir_, fileName_, nbo_ ][ "GSEQ:init", { id_, mat_, sol1_, sol2_, optionList_ } ] :=
Module[{fn1, fn2, fn3},
  fn1 = dataFileName[ id, dir, "HermiteDecompOfGaugeMatrix" ];
  safeExport[ fn1, mat ];
  fn2 = dataFileName[ id, dir, "Solution1" ];
  safeExport[ fn2, sol1 ];
  fn3 = dataFileName[ id, dir, "Solution2" ];
  safeExport[ fn3, sol2 ];

  AddCell[
    fileName,
    nbo,
    startCell[
      id,
      dir,
      "GaugeSymmetryEquivalentQ",
      { { "HermiteDecompOfGaugeMatrix", fn1 }, { "Solution1", fn2 }, { "Solution2", fn3 } },
      optionList
    ]
  ];
];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "GSEQ:unitary_different_abs", { id_ } ] :=
  AddCell[
    fileName,
    nbo,
    Cell[
      "The solutions are not unitarily equivalent since the absolute values of some symbols differ.",
      "Text",
      CellTags -> { id, "Info" }
    ]
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "GSEQ:nonone_coeff", data_ ] :=
  MyNotebookPrint[ dir, fileName, nbo ][ "SSES:nonone_coeff", data ];
*)
MyNotebookPrint[ dir_, fileName_, nbo_ ][ "MZV:using_database", { procID_ } ] :=
  AddCell[
    fileName,
    nbo,
    Cell[
      "Using database of zero values",
      "Text",
      CellTags -> { procID, "Info" }
    ]
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "MZV:entry_not_found", { procID_ } ] :=
  AddCell[
    fileName,
    nbo,
    Cell[
      "Entry not found in database. Calculating zero values and adding result.",
      "Text",
      CellTags -> { procID, "Info" }
    ]
  ];
    (*
MyNotebookPrint[ dir_, fileName_, nbo_ ][ "GSEQ:init", { id_, mat_, sol1_, sol2_, optionList_ } ] :=
  Module[{fn1, fn2, fn3},
    fn1 = dataFileName[ id, dir, "HermiteDecompOfGaugeMatrix" ];
    safeExport[ fn1, mat ];
    fn2 = dataFileName[ id, dir, "Solution1" ];
    safeExport[ fn2, sol1 ];
    fn3 = dataFileName[ id, dir, "Solution2" ];
    safeExport[ fn3, sol2 ];
    
    AddCell[
      fileName,
      nbo,
      startCell[
        id,
        dir,
        "GaugeSymmetryEquivalentQ",
        { { "HermiteDecompOfGaugeMatrix", fn1 }, { "Solution1", fn2 }, { "Solution2", fn3 } },
        optionList
      ]
    ];
  ];
*)

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "CQ:init", { id_, rhs_, r_, test_, optionList_ } ] :=
  Module[{fn1},
    fn1 = dataFileName[ id, dir, "CQArguments" ];
    safeExport[ fn1, {rhs,r,test, optionList} ];
    
    AddCell[
      fileName,
      nbo,
      startCell[
        id,
        dir,
        "ConsistentQ",
        { "RHS", "Rank", "Test"},
        optionList,
        fn1
      ]
    ];
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "CQ:init", { id_, eqns_, test_, optionList_ } ] :=
  Module[{fn1},
    fn1 = dataFileName[ id, dir, "CQArguments" ];
    safeExport[ fn1, {eqns,test, optionList} ];
    
    AddCell[
      fileName,
      nbo,
      startCell[
        id,
        dir,
        "ConsistentQ",
        { "Equations", "Test"},
        optionList,
        fn1
      ]
    ];
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "CQ:failed", { procID_, rhs_, r_, test_, firstFail_ } ] :=
  Module[{ fn },
    fn = dataFileName[ procID, dir, "RHSVector" ];
    safeExport[ fn, rhs ];
    
    AddCell[
      fileName,
      nbo,
      warningCell[
        procID,
        TextData[{
          inputStyle["Warning! "],
          hyperlinkBox[ "RHS vector", fn],
          inputStyle[" contains an entry (= "<> ToString[InputForm @ firstFail] <>") at position greater than the rank"<>
          " (="<>ToString[r]<>") for which "<>
          ToString[InputForm[test]]<>" does not return True. Assuming system has no solutions. This could be"<>
          " because Mathematica doesn't "<>
          "simplify some expressions by default. In this case use the options \"SimplifyBy\" and/or \"IntegerCheck\" "<>
          "to resolve the issue."
          ]
          
        }]
      ]
    ];
  ];

MyNotebookPrint[ dir_, fileName_, nbo_ ][ "CQ:failed", { procID_, eqns_, test_, firstFail_ } ] :=
Module[{ fn },
  fn = dataFileName[ procID, dir, "RHSVector" ];
  safeExport[ fn, eqns ];
  
  AddCell[
    fileName,
    nbo,
    warningCell[
      procID,
      TextData[{
        inputStyle["Warning! "],
        hyperlinkBox[ "equations", fn],
        inputStyle[" contain an entry (= "<> ToString[InputForm @ firstFail] <>") for which "<>
        ToString[InputForm[test]]<>" does not return True. Assuming system has no solutions. This could be"<>
        " because Mathematica doesn't "<>
        "simplify some expressions by default. In this case use the options \"SimplifyBy\" and/or \"IntegerCheck\" "<>
        "to resolve the issue."
        ]
        
      }]
    ]
  ];
];
