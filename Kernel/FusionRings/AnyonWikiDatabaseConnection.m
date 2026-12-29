(* Mathematica Source File *)
(* :Date: 2026-11-19 *)

Package["Anyonica`"]

(*
+---------------------------------------------------------------------------+
|                 CONNECTION WITH THE ANYONWIKI DATABASE                    |
+---------------------------------------------------------------------------+

  Anyonica does not ship its own lists of fusion rings and fusion categories. They are taken from the
  AnyonWikiDatabase,

    https://github.com/anyonwiki/AnyonWikiDatabase

  which is also the source of the data on the AnyonWiki, so the two can not get out of sync. Anyonica uses two
  parts of the database: the files AlgebraicStructures/FusionRings.tar.gz and
  AlgebraicStructures/FusionCategories.tar.gz of that repository. For each of them this file

    1. downloads the tarball,
    2. checks, every time the package is loaded, whether the database has changed since the last download,
    3. has the JSON files of the tarball converted to FusionRing objects or to the data of FusionCategory objects,
       and stores the result in a .mx file, so that loading the package is fast.

  The fusion rings are converted in this file, which also defines FusionRingList, FRL and FRBCData, the association
  that FusionRingByCode uses. The fusion categories are converted in
  Kernel/FusionCategories/AnyonWikiFusionCategories.m, which defines FusionCategoryList, FCL and FCBCData.

  Everything is kept in $AnyonWikiDatabaseDirectory. With name equal to FusionRings or FusionCategories:

    [name].tar.gz                   the data, exactly as downloaded
    [name]-[system]-[version].mx    the converted data. There is one file per $SystemID and per version of the
                                    Wolfram Language, because .mx files can not be exchanged between those
    DatabaseInfo.m                  the versions of the database the files belong to, and the settings

  A download and the files extracted from it are first put in $TemporaryDirectory. The local copy is only replaced
  when everything in the download has been converted.

  The order in which the files of the package are loaded is not relied upon: the code that runs while this file is
  loaded only uses built-in functions and functions of this file, and the fusion categories are loaded by whichever
  of the two files is loaded last (see the end of both files).

  Whether a step worked is always decided by looking at its result (the file exists, the data has the expected
  form), never by whether a built-in function issued a message.
*)

PackageExport["$AnyonWikiDatabaseDirectory"]

$AnyonWikiDatabaseDirectory::usage =
  "$AnyonWikiDatabaseDirectory is the directory in which Anyonica keeps the files it downloads from the AnyonWiki " <>
  "database, together with the .mx files it creates from them. To use another directory, set the environment " <>
  "variable ANYONICA_DATABASE_DIRECTORY before loading Anyonica.";

PackageExport["AnyonWikiDatabaseInfo"]

AnyonWikiDatabaseInfo::usage =
  "AnyonWikiDatabaseInfo[] returns an association that describes the local copy of the AnyonWiki database: the " <>
  "directory in which it is kept and, for the fusion rings and for the fusion categories, the commit of the " <>
  "database they correspond to and when they were downloaded.";

PackageExport["UpdateAnyonWikiDatabase"]

UpdateAnyonWikiDatabase::usage =
  "UpdateAnyonWikiDatabase[] checks whether the AnyonWiki database contains a newer version of the fusion rings " <>
  "or of the fusion categories than the local copy and, if so, downloads it and updates FusionRingList and " <>
  "FusionCategoryList.\n" <>
  "UpdateAnyonWikiDatabase[\"Force\" -> True] downloads and converts the data even if nothing seems to have " <>
  "changed.\n" <>
  "UpdateAnyonWikiDatabase[file] uses a copy of the file FusionRings.tar.gz or FusionCategories.tar.gz that is " <>
  "already on this computer. The name of the file must contain FusionRings or FusionCategories.";

UpdateAnyonWikiDatabase::nodata =
  "The `1` of the AnyonWiki database are not available: they could not be downloaded and there is no earlier " <>
  "download in `2`. `3` is empty. Check the internet connection and evaluate UpdateAnyonWikiDatabase[] to try again.";

UpdateAnyonWikiDatabase::download =
  "Could not download `1`.";

UpdateAnyonWikiDatabase::install =
  "No `1` could be read from `2`, so it was not installed. If there is an earlier copy of the database, it is " <>
  "still in use.";

UpdateAnyonWikiDatabase::build =
  "No `1` could be read from `2`, the local copy of the AnyonWiki database. `3` is empty. Evaluate " <>
  "UpdateAnyonWikiDatabase[\"Force\" -> True] to download the database again.";

UpdateAnyonWikiDatabase::nodir =
  "Could not save the `1` in the directory `2`. They are available in this session, but they will have to be " <>
  "downloaded or converted again the next time Anyonica is loaded.";

UpdateAnyonWikiDatabase::nofile =
  "`1` is not a gzip-compressed archive whose name contains FusionRings or FusionCategories, such as the files " <>
  "FusionRings.tar.gz and FusionCategories.tar.gz of the AnyonWiki database.";

UpdateAnyonWikiDatabase::aborted =
  "The AnyonWiki database was not loaded completely, because the evaluation was aborted. FusionRingList or " <>
  "FusionCategoryList can be empty or out of date. Evaluate UpdateAnyonWikiDatabase[] to load them.";

UpdateAnyonWikiDatabase::files =
  "The following files of the database could not be read: `1`.";

UpdateAnyonWikiDatabase::rings =
  "`1` entries of the database do not contain a valid multiplication table and formal code. They were skipped.";

UpdateAnyonWikiDatabase::numbers =
  "For `1` fusion rings the exact Frobenius-Perron dimensions or characters that were constructed from the database " <>
  "do not agree with the numerical values the database provides. The first of these rings have formal codes `2`.";

UpdateAnyonWikiDatabase::references =
  "`1` sub fusion rings or tensor product decompositions refer to a fusion ring that is not in the database. They " <>
  "were left out.";

PackageExport["AnyonWikiDatabaseAutoUpdate"]

AnyonWikiDatabaseAutoUpdate::usage =
  "AnyonWikiDatabaseAutoUpdate[] returns True if Anyonica checks whether the AnyonWiki database has changed every " <>
  "time it is loaded.\n" <>
  "AnyonWikiDatabaseAutoUpdate[False] switches this check off and AnyonWikiDatabaseAutoUpdate[True] switches it on " <>
  "again. The setting is remembered between sessions.";

PackageExport["FusionRingList"]

FusionRingList::usage =
  "FusionRingList is a list of all saved FusionRing objects.";

PackageExport["FRL"]

FRL::usage =
  "Shorthand for FusionRingList.";

PackageScope["FRBCData"]

FRBCData::usage =
  "FRBCData is the association that maps a formal code to the fusion ring with that code.";

(* These are assigned at the end of this file *)
FRBCData = <||>;

FRL = FusionRingList = { };

(* What Kernel/FusionCategories/AnyonWikiFusionCategories.m uses of this file *)

PackageScope["AnyonWikiNumber"]

AnyonWikiNumber::usage =
  "AnyonWikiNumber[id] returns { exact value, machine precision value } of the algebraic number that the " <>
  "AnyonWiki database denotes by the string id, or { $Failed, Indeterminate }.";

PackageScope["AnyonWikiNumbers"]

AnyonWikiNumbers::usage =
  "AnyonWikiNumbers[ ids, numeric, dims ] returns { values, agree }. Here ids is an array with dimensions dims " <>
  "of strings that denote algebraic numbers in the AnyonWiki database, values is the array of their exact values, " <>
  "and agree is False if these differ from the numerical values numeric that the database provides. If ids is " <>
  "not such an array, values is Missing[].";

PackageScope["AnyonWikiNumbersAgreeQ"]

AnyonWikiNumbersAgreeQ::usage =
  "AnyonWikiNumbersAgreeQ[ approximate, numeric ] returns False if the array approximate of machine numbers " <>
  "differs from numeric, an array of the same dimensions of pairs { real part, imaginary part }.";

PackageScope["AnyonWikiNumberID"]

AnyonWikiNumberID::usage =
  "AnyonWikiNumberID[x] returns the string with which the AnyonWiki database denotes the exact algebraic number x, " <>
  "or $Failed if x is not such a number. AnyonWikiNumber[ AnyonWikiNumberID[x] ] returns x.";

PackageScope["AnyonWikiNames"]

AnyonWikiNames::usage =
  "AnyonWikiNames[entry] returns the names of the fusion ring or fusion category entry of the AnyonWiki database, " <>
  "as strings with typeset subscripts and superscripts.";

PackageScope["LoadAnyonWikiFusionCategories"]

LoadAnyonWikiFusionCategories::usage =
  "LoadAnyonWikiFusionCategories[] loads the fusion categories of the AnyonWiki database, in the same way as the " <>
  "fusion rings are loaded when the package is loaded.";

PackageScope["$AnyonWikiConnectionLoaded"]

$AnyonWikiConnectionLoaded::usage =
  "$AnyonWikiConnectionLoaded is True once the file AnyonWikiDatabaseConnection.m has been loaded.";


(*
+---------------------------------------------------------------------------+
|                         LOCATION OF THE DATA                              |
+---------------------------------------------------------------------------+

  In what follows, name is always "FusionRings" or "FusionCategories": the part of the database a function
  works on.
*)

$repository = "anyonwiki/AnyonWikiDatabase";

$branch = "main";

(* Number of seconds the check for a new version of the database may take *)
$checkTimeLimit = 5;

(* Number of seconds for which the answer of GitHub to such a check is remembered *)
$checkLifetime = 120;

(* Increase this number whenever the conversion of the fusion rings or of the fusion categories changes. The .mx
   files are then built again. *)
$cacheFormat = 4;

(* How the parts of the database are called in messages *)
objectsName[ "FusionRings" ] := "fusion rings";

objectsName[ "FusionCategories" ] := "fusion categories";

listName[ "FusionRings" ] := "FusionRingList";

listName[ "FusionCategories" ] := "FusionCategoryList";

downloadSize[ "FusionRings" ] := "11 MB";

downloadSize[ "FusionCategories" ] := "6 MB";

tarballPath[ name_String ] := "AlgebraicStructures/" <> name <> ".tar.gz";

(* ref is a commit or a branch of the database *)
tarballURL[ name_String, ref_String ] :=
  "https://raw.githubusercontent.com/" <> $repository <> "/" <> ref <> "/" <> tarballPath[name];

(* The newest commit of the database that changed this part of the data *)
commitsURL[ name_String ] :=
  "https://api.github.com/repos/" <> $repository <> "/commits?path=" <> tarballPath[name] <> "&sha=" <> $branch <>
  "&per_page=1";

$AnyonWikiDatabaseDirectory =
  With[{ dir = Environment["ANYONICA_DATABASE_DIRECTORY"] },
    If[
      StringQ[dir] && StringLength[dir] > 0,
      ExpandFileName[dir],
      FileNameJoin[{ $UserBaseDirectory, "ApplicationData", "Anyonica", "AnyonWikiDatabase" }]
    ]
  ];

databaseFile[ file_String ] := FileNameJoin[{ $AnyonWikiDatabaseDirectory, file }];

tarballFile[ name_String ] := databaseFile[ name <> ".tar.gz" ];

infoFile[] := databaseFile["DatabaseInfo.m"];

mxFile[ name_String ] :=
  databaseFile[ name <> "-" <> $SystemID <> "-" <> ToString[ Round[ 10 * $VersionNumber ] ] <> ".mx" ];

ensureDatabaseDirectory[] :=
  (
    If[
      !DirectoryQ[ $AnyonWikiDatabaseDirectory ],
      Quiet @ CreateDirectory[ $AnyonWikiDatabaseDirectory ]
    ];
    DirectoryQ[ $AnyonWikiDatabaseDirectory ]
  );

(* True for a file that starts with the two bytes that mark gzip-compressed data *)
gzipFileQ[ file_String ] :=
  TrueQ @ Quiet[
    FileExistsQ[file] && FileByteCount[file] > 1024 && BinaryReadList[ file, "Byte", 2 ] === { 31, 139 }
  ];

gzipFileQ[ ___ ] :=
  False;

(* The SHA-256 hash of a file as a string, or "unknown" *)
fileHash[ file_String ] :=
  With[{ hash = Quiet @ FileHash[ file, "SHA256" ] },
    If[ IntegerQ[hash], IntegerString[ hash, 16, 64 ], "unknown" ]
  ];

sameSizeQ[ file1_String, file2_String ] :=
  TrueQ @ Quiet[
    FileExistsQ[file1] && FileExistsQ[file2] && FileByteCount[file1] === FileByteCount[file2]
  ];

(* Copies the file from to the file to. True if to is a copy of from afterwards. The copy is first made under
   another name, and an existing file to is only removed when that copy is complete *)
replaceFile[ from_String, to_String ] :=
  If[
    ExpandFileName[from] === ExpandFileName[to],
    FileExistsQ[to],
    With[{ temporary = to <> "." <> ToString[$ProcessID] <> ".tmp" },
      Quiet[
        If[ FileExistsQ[temporary], DeleteFile[temporary] ];
        CopyFile[ from, temporary ];
        If[
          sameSizeQ[ from, temporary ],
          If[ FileExistsQ[to], DeleteFile[to] ];
          RenameFile[ temporary, to ]
        ];
        If[ FileExistsQ[temporary], DeleteFile[temporary] ]
      ];
      sameSizeQ[ from, to ]
    ]
  ];


(*
+---------------------------------------------------------------------------+
|                 VERSION OF THE LOCAL COPY, AND SETTINGS                   |
+---------------------------------------------------------------------------+

  DatabaseInfo.m contains an association with the key "AutoUpdate" and, for each part of the database that has
  been downloaded, a key with the name of that part. Its value is an association that describes the local copy:
  the commit of the database, the date of that commit, the hash of the tarball, when it was downloaded.
*)

readDatabaseInfo[] :=
  With[{ file = infoFile[] },
    If[
      FileExistsQ[file],
      With[{ info = Quiet @ Get[file] },
        If[ AssociationQ[info], info, <||> ]
      ],
      <||>
    ]
  ];

writeDatabaseInfo[ info_Association ] :=
  If[
    ensureDatabaseDirectory[],
    Quiet @ Put[ info, infoFile[] ];
    readDatabaseInfo[] === info,
    False
  ];

(* What is known about the local copy of one part of the database *)
partInfo[ name_String ] :=
  With[{ info = Lookup[ readDatabaseInfo[], name, <||> ] },
    If[ AssociationQ[info], info, <||> ]
  ];

writePartInfo[ name_String, info_Association ] :=
  writeDatabaseInfo[ Append[ readDatabaseInfo[], name -> info ] ];

autoUpdateQ[] :=
  Lookup[ readDatabaseInfo[], "AutoUpdate", True ] =!= False;

AnyonWikiDatabaseAutoUpdate[] :=
  autoUpdateQ[];

AnyonWikiDatabaseAutoUpdate[ setting:( True | False ) ] :=
  (
    writeDatabaseInfo[ Append[ readDatabaseInfo[], "AutoUpdate" -> setting ] ];
    autoUpdateQ[]
  );

(* list is the list of objects of this part of the database that is in use *)
partSummary[ name_String, list_ ] :=
  With[{ info = partInfo[name] },
    <|
      "Commit"     -> Lookup[ info, "Commit", Missing["Unknown"] ],
      "CommitDate" -> Lookup[ info, "CommitDate", Missing["Unknown"] ],
      "Downloaded" -> Lookup[ info, "Downloaded", Missing["Unknown"] ],
      "Number"     -> If[ ListQ[list], Length[list], 0 ]
    |>
  ];

AnyonWikiDatabaseInfo[] :=
  <|
    "Directory"        -> $AnyonWikiDatabaseDirectory,
    "Repository"       -> "https://github.com/" <> $repository,
    "AutoUpdate"       -> autoUpdateQ[],
    "FusionRings"      -> partSummary[ "FusionRings", FusionRingList ],
    "FusionCategories" -> partSummary[ "FusionCategories", FusionCategoryList ]
  |>;


(*
+---------------------------------------------------------------------------+
|                    VERSION OF THE DATABASE ON GITHUB                      |
+---------------------------------------------------------------------------+

  The tarballs of the database are rebuilt automatically, and only when the data changes. The last commit that
  touched a tarball therefore identifies the version of the data in it.

  The answers of GitHub are remembered for a short time, and after a check that failed no other check is tried
  for that time. Loading the package without an internet connection then waits for one check only, and loading
  the package again right away does not repeat the checks.
*)

(* name -> { time of the check, result of the check }. This is not emptied when the package is loaded again *)
If[
  !AssociationQ[ $recentChecks ],
  $recentChecks =
    <||>
];

(* The time of the last check that failed, or None *)
If[
  !NumericQ[ $failedCheck ],
  $failedCheck =
    None
];

forgetChecks[] :=
  (
    $recentChecks =
      <||>;
    $failedCheck =
      None
  );

recentQ[ time_ ] :=
  NumericQ[time] && AbsoluteTime[] - time < $checkLifetime;

(* Returns <| "Commit" -> hash, "CommitDate" -> date |> or $Failed if GitHub could not be reached *)
remoteVersion[ name_String ] :=
  With[{ known = Lookup[ $recentChecks, name, { None, $Failed } ] },
    Which[
      recentQ[ First[known] ],
        Last[known],
      recentQ[ $failedCheck ],
        $Failed,
      True,
        With[{ version = newRemoteVersion[name] },
          If[
            AssociationQ[version],
            $recentChecks =
              Append[ $recentChecks, name -> { AbsoluteTime[], version } ],
            $failedCheck =
              AbsoluteTime[]
          ];
          version
        ]
    ]
  ];

newRemoteVersion[ name_String ] :=
  Module[{ request, options, response, commits },
    request =
      HTTPRequest[
        commitsURL[name],
        <| "Headers" -> { "User-Agent" -> "Anyonica", "Accept" -> "application/vnd.github+json" } |>
      ];

    options =
      If[
        MemberQ[ Keys @ Options[ URLRead ], TimeConstraint ],
        { TimeConstraint -> $checkTimeLimit },
        { }
      ];

    response =
      Quiet @ TimeConstrained[ URLRead[ request, Sequence @@ options ], 3 * $checkTimeLimit, $Failed ];

    commits =
      If[
        Head[response] === HTTPResponse && response["StatusCode"] === 200,
        Quiet @ ImportString[ response["Body"], "RawJSON" ],
        $Failed
      ];

    If[
      MatchQ[ commits, { _Association, ___ } ],
      commitInfo[ First @ commits ],
      $Failed
    ]
  ];

commitInfo[ entry_Association ] :=
  With[{
    hash = Lookup[ entry, "sha" ],
    date = Quiet[ entry["commit"]["committer"]["date"] ]
    },
    If[
      StringQ[hash] && StringMatchQ[ hash, RegularExpression["[0-9a-f]{40}"] ],
      <| "Commit" -> hash, "CommitDate" -> If[ StringQ[date], date, Missing["Unknown"] ] |>,
      $Failed
    ]
  ];

(* Downloads version ref of a part of the database to file. Returns True if this worked *)
download[ name_String, ref_String, file_String ] :=
  (
    Quiet @ If[ FileExistsQ[file], DeleteFile[file] ];
    If[
      FileExistsQ[file],
      (* A file with this name is in the way; it is not the download *)
      False,
      Quiet @ URLDownload[ tarballURL[ name, ref ], file ];
      gzipFileQ[file]
    ]
  );


(*
+---------------------------------------------------------------------------+
|                           ALGEBRAIC NUMBERS                               |
+---------------------------------------------------------------------------+

  The database stores an algebraic number as a string "a0_a1_..._an__i": the i'th root of the polynomial
  a0 + a1 x + ... + an x^n, where the real roots come first, in increasing order, followed by the non-real roots,
  sorted by increasing real part and then by increasing imaginary part.

  Root[ f, i ] numbers the real roots in the same way, but not the other roots. The order is therefore always
  determined from the numerical values of the roots. If all roots of a polynomial are real, which is the case for
  almost all polynomials in the data of the fusion rings, machine precision shows that the roots Root[ f, 1 ],
  Root[ f, 2 ], ... increase and nothing has to be sorted. Only for the other polynomials the roots are computed
  with 30 digits and sorted. Roots whose real parts agree to 20 digits have the same real part: many of the
  polynomials in the data of the fusion categories have several roots on the imaginary axis.
*)

toInteger[ s_String ] :=
  If[ StringTake[ s, 1 ] === "-", -FromDigits[ StringDrop[ s, 1 ] ], FromDigits[s] ];

realRootQ[ z_ ] :=
  TrueQ[ Im[z] == 0 ];

(* True if the machine numbers in the list values are real, and each of them is clearly larger than the one before *)
increasingRealsQ[ values_List ] :=
  AllTrue[ values, realRootQ ] &&
  (
    Length[values] < 2 ||
    Min[ Differences[ Re[values] ] ] > 10^-8 * Max[ 1, Max[ Abs[values] ] ]
  );

(* True if the root a comes before the root b. The numbers a and b have 30 digits *)
rootBeforeQ[ a_, b_ ] :=
  Which[
    realRootQ[a] && realRootQ[b],
      Re[a] <= Re[b],
    realRootQ[a],
      True,
    realRootQ[b],
      False,
    Abs[ Re[a] - Re[b] ] > 10^-20 * Max[ 1, Abs[a], Abs[b] ],
      Re[a] < Re[b],
    True,
      Im[a] <= Im[b]
  ];

(* { exact roots, machine precision values of those roots }, in the order of the database. The results are
   remembered in rootCache, which is cleared after every conversion *)
orderedRoots[ coefficients_List ] :=
  With[{ known = rootCache[coefficients] },
    If[
      ListQ[known],
      known,
      rootCache[coefficients] = newOrderedRoots[coefficients]
    ]
  ];

newOrderedRoots[ coefficients_List ] :=
  Module[{ degree, polynomial, exact, approximate, order },
    degree =
      Length[coefficients] - 1;
    polynomial =
      Function @@ { coefficients . ( Slot[1]^Range[ 0, degree ] ) };
    exact =
      Table[ Root[ polynomial, k ], { k, degree } ];
    approximate =
      N[exact];

    If[
      increasingRealsQ[approximate],

      (* The roots are already in the order of the database *)
      { exact, approximate },

      (* There are roots that are not real, or real roots that are very close to each other *)
      approximate =
        N[ exact, 30 ];
      order =
        Sort[ Range[degree], rootBeforeQ[ approximate[[#1]], approximate[[#2]] ]& ];

      { exact[[order]], N[ approximate[[order]] ] }
    ]
  ];

(* { exact value, machine precision value } of the number with identifier id, or { $Failed, Indeterminate }. The
   results are remembered in numberCache, which is cleared together with rootCache *)
AnyonWikiNumber[ id_String ] :=
  With[{ known = numberCache[id] },
    If[
      ListQ[known],
      known,
      numberCache[id] = newAlgebraicNumber[id]
    ]
  ];

AnyonWikiNumber[ ___ ] :=
  { $Failed, Indeterminate };

newAlgebraicNumber[ id_String ] :=
  If[
    StringMatchQ[ id, RegularExpression["-?[0-9]+(_-?[0-9]+)+__[1-9][0-9]*"] ],
    With[{ parts = StringSplit[ id, "__" ] },
      With[{ coefficients = toInteger /@ StringSplit[ parts[[1]], "_" ], index = toInteger[ parts[[2]] ] },
        With[{ degree = Length[coefficients] - 1 },
          Which[
            Last[coefficients] == 0 || index > degree,
              { $Failed, Indeterminate },
            degree == 1,
              With[{ root = -coefficients[[1]] / coefficients[[2]] }, { root, N[root] } ],
            True,
              With[{ roots = orderedRoots[coefficients] }, { roots[[ 1, index ]], roots[[ 2, index ]] } ]
          ]
        ]
      ]
    ],
    { $Failed, Indeterminate }
  ];

clearNumbers[] :=
  Clear[ numberCache, rootCache ];

AnyonWikiNumberID[ x_Integer ] := numberID[ { -x, 1 }, 1 ];

AnyonWikiNumberID[ x_Rational ] := numberID[ { -Numerator[x], Denominator[x] }, 1 ];

AnyonWikiNumberID[ x_ ] := 
  Module[{ number, t, polynomial, coeffs, index },
    number = Quiet @ RootReduce @ x;
    polynomial = Quiet @ MinimalPolynomial[ number, t ];
    coeffs = If[ PolynomialQ[ polynomial, t ], CoefficientList[ polynomial, t ] ];
    Which[ 
      !VectorQ[ coeffs, IntegerQ ] || Length[coeffs] < 2,
        $Failed,
      Length[coeffs] == 2,
        numberID[ coeffs, 1 ],
      True, 
        index = 
          rootIndex[ number, First @ orderedRoots @ coeffs ];
        If[ IntegerQ @ index, numberID[ coeffs, index ], $Failed ]
    ]
  ];

numberID[ coeffs_List, index_Integer ] := 
  StringRiffle[ integerString /@ coeffs, "_" ] <> "__" <> IntegerString[index];

integerString[ n_Integer ] := 
  If[ n < 0, "-", "" ] <> IntegerString[n];

(* The position of the number x in the list roots of the roots of its minimal polynomial, or $Failed. RootReduce
   writes x in the same way as the roots are written, so x is normally found as it is. If not, x is the root
   that is numerically at least 20 orders of magnitude closer to x than every other root. *)

rootIndex[ x_, roots_List ] :=
  With[{ position = FirstPosition[ roots, x, None, { 1 }, Heads -> False ] },
    If[ position =!= None, First @ position , nearestRootIndex[ x, roots ] ]
  ];

nearestRootIndex[ x_, roots_List ] :=
  With[{ distances = Quiet @ Abs[ N[ roots, 50 ] - N[ x, 50 ] ] },
    With[{ nearest = Ordering[ distances, 2 ] },
      If[
        TrueQ[ 10^20 * distances[[ nearest[[1]] ]] < distances[[ nearest[[2]] ]] ],
        First @ nearest,
        $Failed
      ]
    ]
  ];

(* ids is an array of identifiers with dimensions dims. Returns { values, agree }: the array of exact values, and
   whether these agree with numeric, the numerical values of the database. The first element is Missing[] if ids
   is not an array of valid identifiers; agree is then True if the database simply does not provide them. *)
AnyonWikiNumbers[ ids_, numeric_, dims_List ] :=
  Module[{ values, exact, approximate },
    If[
      ArrayQ[ ids, Length[dims], StringQ ] && Dimensions[ids] === dims,

      (* Every identifier is replaced by a pair { exact value, machine precision value } *)
      values =
        Map[ AnyonWikiNumber, ids, { Length[dims] } ];
      exact =
        Map[ First, values, { Length[dims] } ];
      approximate =
        Map[ Last, values, { Length[dims] } ];

      If[
        FreeQ[ exact, $Failed ],
        { exact, AnyonWikiNumbersAgreeQ[ approximate, numeric ] },
        { Missing[], False }
      ],

      { Missing[], True }
    ]
  ];

(* The numerical values of the database are pairs { real part, imaginary part } *)
AnyonWikiNumbersAgreeQ[ approximate_List, numeric_ ] :=
  If[
    ArrayQ[ numeric, _, NumericQ ] && Dimensions[numeric] === Append[ Dimensions[approximate], 2 ],
    With[{ target = numeric . { 1, I } },
      TrueQ[
        Max[ Abs[ Flatten[ approximate - target ] ] ] <= 10^-6 * Max[ 1, Max[ Abs[ Flatten[target] ] ] ]
      ]
    ],
    (* The database has no numerical values to compare with *)
    True
  ];

(* The same for the Frobenius-Perron dimensions and the characters of the ring with formal code code: if the values
   do not agree, code is added to $suspectRings *)
algebraicNumbers[ ids_, numeric_, dims_List, code_ ] :=
  With[{ result = AnyonWikiNumbers[ ids, numeric, dims ] },
    If[ !Last[result], AppendTo[ $suspectRings, code ] ];
    First[result]
  ];


(*
+---------------------------------------------------------------------------+
|                                 NAMES                                     |
+---------------------------------------------------------------------------+

  The database stores the names of the rings and of the categories as LaTeX. Anyonica uses strings in which
  subscripts and superscripts are typeset, the kind of string one gets by typing a subscript inside a string in a
  notebook. typesetName translates the LaTeX that is used for these names to such a string. It is not a general
  LaTeX converter: LaTeX it does not know is shown as plain text.
*)

(* The keys under which the database stores names. The first name of a ring is the one that FusionRing objects
   display, so the best known names should come first *)
$nameCategories =
  { "physics", "group_like", "quantum_group_like", "miscellaneous" };

$boldDigitRules =
  Thread[ CharacterRange[ "0", "9" ] -> ( FromCharacterCode /@ ( 120782 + Range[ 0, 9 ] ) ) ];

(* "\\mathbb{A}" -> the double-struck capital A, and so on *)
$doubleStruckRules =
  Thread[
    ( "\\mathbb{" <> # <> "}" & /@ CharacterRange[ "A", "Z" ] ) ->
    Characters[
      "\[DoubleStruckCapitalA]\[DoubleStruckCapitalB]\[DoubleStruckCapitalC]\[DoubleStruckCapitalD]" <>
      "\[DoubleStruckCapitalE]\[DoubleStruckCapitalF]\[DoubleStruckCapitalG]\[DoubleStruckCapitalH]" <>
      "\[DoubleStruckCapitalI]\[DoubleStruckCapitalJ]\[DoubleStruckCapitalK]\[DoubleStruckCapitalL]" <>
      "\[DoubleStruckCapitalM]\[DoubleStruckCapitalN]\[DoubleStruckCapitalO]\[DoubleStruckCapitalP]" <>
      "\[DoubleStruckCapitalQ]\[DoubleStruckCapitalR]\[DoubleStruckCapitalS]\[DoubleStruckCapitalT]" <>
      "\[DoubleStruckCapitalU]\[DoubleStruckCapitalV]\[DoubleStruckCapitalW]\[DoubleStruckCapitalX]" <>
      "\[DoubleStruckCapitalY]\[DoubleStruckCapitalZ]"
    ]
  ];

(* LaTeX commands for the symbols that appear in names of fusion rings, and the corresponding characters *)
$operatorRules =
  Map[
    RegularExpression[ "\\\\" <> First[#] <> "(?![A-Za-z])" ] -> Last[#] &,
    {
      { "otimes", "\:2297" }, { "times", "\:00d7" }, { "rtimes", "\:22ca" }, { "ltimes", "\:22c9" },
      { "wr", "\:2240" }, { "trianglelefteq", "\:22b4" }, { "triangleleft", "\:22b2" }, { "oplus", "\:2295" },
      { "boxtimes", "\:22a0" }, { "cdot", "\:00b7" }
    }
  ];

(* Stands for a space that is written explicitly in the LaTeX code, until the other spaces have been removed *)
$spaceMark =
  "\:e000";

typesetName[ tex_String ] :=
  Module[{ s },
    s = StringReplace[ tex, "$" -> "" ];

    (* 1. Steps that need the LaTeX as it was written, where a command ends where its letters end *)
    s = StringReplace[ s, RegularExpression["([_^])(\\\\[A-Za-z]+\\{[^{}]*\\})"] -> "$1{$2}" ];
    s = StringReplace[ s, RegularExpression["\\\\(left|right)(?![A-Za-z])\\.?"] -> "" ];
    s = StringReplace[ s, RegularExpression["\\\\[,;:!]"] -> "" ];
    s = StringReplace[ s, RegularExpression["\\\\q?quad(?![A-Za-z])"] -> " " ];
    s = StringReplace[ s, RegularExpression["\\\\ |~"] -> $spaceMark ];
    s = StringReplace[ s, $operatorRules ];

    (* 2. Fonts *)
    s =
      FixedPoint[
        StringReplace[
          #,
          RegularExpression[
            "\\\\(text|textrm|textit|textsf|textbf|mathrm|mathit|mathsf|mathcal|mathfrak|operatorname)\\{([^{}]*)\\}"
          ] -> "$2"
        ]&,
        s,
        10
      ];
    s =
      StringReplace[
        s,
        ( "\\mathbf{" | "\\boldsymbol{" | "\\bm{" ) ~~ Shortest[ content___ ] ~~ "}" :>
        StringReplace[ content, $boldDigitRules ]
      ];
    s = StringReplace[ s, $doubleStruckRules ];

    (* 3. Spaces: only those between letters or digits are kept *)
    s = StringReplace[ s, RegularExpression["[ \\t\\r\\n]+"] -> " " ];
    s = StringReplace[ s, RegularExpression["(?<![A-Za-z0-9]) +| +(?![A-Za-z0-9])"] -> "" ];

    (* 4. Subscripts and superscripts. They are attached to the character in front of them, which is also what
          the front end does when a subscript is typed in a string *)
    s = StringReplace[ s, RegularExpression["([_^])([A-Za-z0-9])"] -> "$1{$2}" ];
    s =
      StringReplace[
        s,
        RegularExpression["(.)_\\{([^{}]*)\\}\\^\\{([^{}]*)\\}"] -> "\!\(\*SubsuperscriptBox[\($1\), \($2\), \($3\)]\)"
      ];
    s =
      StringReplace[
        s,
        RegularExpression["(.)\\^\\{([^{}]*)\\}_\\{([^{}]*)\\}"] -> "\!\(\*SubsuperscriptBox[\($1\), \($3\), \($2\)]\)"
      ];
    s = StringReplace[ s, RegularExpression["(.)_\\{([^{}]*)\\}"] -> "\!\(\*SubscriptBox[\($1\), \($2\)]\)" ];
    s = StringReplace[ s, RegularExpression["(.)\\^\\{([^{}]*)\\}"] -> "\!\(\*SuperscriptBox[\($1\), \($2\)]\)" ];

    (* 5. Whatever LaTeX is left is shown as plain text *)
    s = StringReplace[ s, RegularExpression["[\\\\{}]"] -> "" ];

    StringTrim @ StringReplace[ s, $spaceMark -> " " ]
  ];

(* Returns "" for names that are not used: the names of the form FR^{r,m,n}_i, which only repeat the formal code
   (rings without other names should have no names, they are then displayed as FR[r,m,n,i]), and names of which the
   LaTeX is incomplete *)
nameString[ tex_String ] :=
  Which[
    StringMatchQ[ tex, RegularExpression["\\s*\\\\text\\{FR\\}\\^\\{[0-9,\\s]*\\}_\\{[0-9\\s]*\\}\\s*"] ],
      "",
    StringCount[ tex, "{" ] =!= StringCount[ tex, "}" ],
      "",
    StringCount[ tex, RegularExpression["\\\\left(?![A-Za-z])"] ] =!=
    StringCount[ tex, RegularExpression["\\\\right(?![A-Za-z])"] ],
      "",
    True,
      typesetName[tex]
  ];

(* tex and plain are the values of the fields "tex_names" and "names" of a ring or a category *)
categoryNames[ tex_, plain_, category_String ] :=
  With[{
    texNames   = If[ AssociationQ[tex], Lookup[ tex, category ], Missing[] ],
    plainNames = If[ AssociationQ[plain], Lookup[ plain, category ], Missing[] ]
    },
    Which[
      VectorQ[ texNames, StringQ ] && texNames =!= { },
        texNames,
      VectorQ[ plainNames, StringQ ],
        plainNames,
      True,
        { }
    ]
  ];

AnyonWikiNames[ entry_Association ] :=
  With[{ tex = Lookup[ entry, "tex_names" ], plain = Lookup[ entry, "names" ] },
    DeleteDuplicates @
    DeleteCases[
      nameString /@ Flatten[ categoryNames[ tex, plain, # ]& /@ $nameCategories ],
      ""
    ]
  ];


(*
+---------------------------------------------------------------------------+
|                     FROM JSON TO FUSIONRING OBJECTS                       |
+---------------------------------------------------------------------------+

  The FusionRing objects are built directly. They have the keys that the function FusionRing creates, in the same
  order, followed by the key "UUID" with the identifier of the ring in the database.

  The database does not contain barcodes of fusion rings. These are Missing[], as they are for a ring that is
  created with FusionRing.
*)

(* What went wrong during a conversion; convertRings reports this *)
$skippedFiles =
  { };

$skippedRings =
  0;

$suspectRings =
  { };

$unknownReferences =
  0;

multiplicationTableQ[ table_ ] :=
  ArrayQ[ table, 3, IntegerQ ] && Equal @@ Dimensions[table] && Min[table] >= 0;

(* Same as in the function FusionRing *)
dualVector[ table_ ] :=
  With[{ n = Length[table] },
    If[
      n == 1,
      { 1 },
      Join[ { 1 }, table[[ 2;;, 2;;, 1 ]] . ( Range[ n - 1 ] + 1 ) ]
    ]
  ];

(* The default names of the elements that the function FusionRing uses: sans-serif bold numbers *)
defaultElementNames[ n_Integer ] :=
  Table[ StringJoin[ FromCharacterCode /@ ( 120812 + IntegerDigits[i] ) ], { i, n } ];

(* The default labels of the database: bold numbers. Labels are only used if they differ from these *)
defaultDatabaseLabels[ n_Integer ] :=
  Table[ StringJoin[ FromCharacterCode /@ ( 120782 + IntegerDigits[i] ) ], { i, n } ];

elementNames[ labels_, n_Integer ] :=
  If[
    VectorQ[ labels, StringQ ] && Length[labels] == n && DuplicateFreeQ[labels] &&
    labels =!= defaultDatabaseLabels[n],
    labels,
    defaultElementNames[n]
  ];

(* Anyonica's criteria for categorifiability expect the Frobenius-Perron dimensions in the first row of the
   character table *)
dimensionsFirst[ characters_List, dimensions_List ] :=
  With[{ k = SelectFirst[ Range @ Length[characters], characters[[#]] === dimensions &, 1 ] },
    If[
      k === 1,
      characters,
      Prepend[ Delete[ characters, k ], characters[[k]] ]
    ]
  ];

dimensionsFirst[ characters_, _ ] :=
  characters;

(* { { elements, uuid of the sub fusion ring }, ... } *)
subRingData[ list_List ] :=
  Cases[ list, { elements:{ __Integer }, uuid_String } :> { elements, uuid } ];

subRingData[ ___ ] :=
  Missing[];

(* { { uuid of the first factor, uuid of the second factor, ... }, ... } *)
decompositionData[ realizations_Association ] :=
  With[{ list = Lookup[ realizations, "tensor_product" ] },
    If[ ListQ[list], Cases[ list, { __String } ], Missing[] ]
  ];

decompositionData[ ___ ] :=
  Missing[];

(* The first step of the conversion of a ring. The sub fusion rings and the tensor product decompositions refer
   to other rings by uuid. These can only be replaced by formal codes after all files have been read. *)
ringRecord[ ring_Association, uuid_String ] :=
  With[{ table = Developer`ToPackedArray @ Lookup[ ring, "mult_tab" ], code = Lookup[ ring, "anyonwiki_code" ] },
    If[
      multiplicationTableQ[table] && MatchQ[ code, { _Integer, _Integer, _Integer, _Integer } ],
      ringRecord[ ring, uuid, table, code ],
      $skippedRings++;
      $Failed
    ]
  ];

ringRecord[ ring_Association, uuid_String, table_, code_ ] :=
  Module[{ n, dimensions, characters },
    n =
      Length[table];

    dimensions =
      algebraicNumbers[
        Lookup[ ring, "frobenius_perron_dimensions" ],
        Lookup[ ring, "numeric_frobenius_perron_dimensions" ],
        { n },
        code
      ];

    characters =
      dimensionsFirst[
        algebraicNumbers[ Lookup[ ring, "characters" ], Lookup[ ring, "numeric_characters" ], { n, n }, code ],
        dimensions
      ];

    <|
      "UUID"           -> uuid,
      "Code"           -> code,
      "SubRings"       -> subRingData[ Lookup[ ring, "non_trivial_sub_fusion_rings" ] ],
      "Decompositions" -> decompositionData[ Lookup[ ring, "realizations" ] ],
      "Data" ->
        <|
          "DirectProductDecompositions" -> Missing[],
          "Dual"                        -> AssociationThread[ Range[n], dualVector[table] ],
          "ElementNames"                -> elementNames[ Lookup[ ring, "labels" ], n ],
          "ElementsName"                -> None,
          "FormalParameters"            -> code,
          "MultiplicationTable"         -> table,
          "Names"                       -> AnyonWikiNames[ring],
          "SubFusionRings"              -> Missing[],
          "QuantumDimensions"           -> dimensions,
          "Characters"                  -> characters,
          "UUID"                        -> uuid,
          "TeXNames"                    -> Lookup[ ring, "tex_names", Missing[] ]
        |>
    |>
  ];

ringRecord[ ___ ] :=
  (
    $skippedRings++;
    $Failed
  );

(* Anyonica stores references to other rings as held expressions FRBC[code]: the rings are then only looked up
   when SubFusionRings or WhichDecompositions is used. reference is a symbol without definitions; it is replaced
   by FRBC inside Hold so that FRBC[code] is not evaluated here. *)
holdReferences[ list_List ] :=
  ReplaceAll[ Hold @@ { list }, reference[ code_ ] :> FRBC[ code ] ];

(* Hold[ { { elements, FRBC[code] }, ... } ] *)
heldSubRings[ subRings_List, codeOf_Association ] :=
  With[{ known = Select[ subRings, KeyExistsQ[ codeOf, Last[#] ]& ] },
    $unknownReferences += Length[subRings] - Length[known];
    holdReferences[ { First[#], reference[ codeOf[ Last[#] ] ] }& /@ known ]
  ];

heldSubRings[ ___ ] :=
  Missing[];

(* Hold[ { { FRBC[code1], FRBC[code2], ... }, ... } ] *)
heldDecompositions[ decompositions_List, codeOf_Association ] :=
  With[{ known = Select[ decompositions, Function[ uuids, AllTrue[ uuids, KeyExistsQ[ codeOf, # ]& ] ] ] },
    $unknownReferences += Length[decompositions] - Length[known];
    holdReferences[ Map[ reference[ codeOf[#] ]&, known, { 2 } ] ]
  ];

heldDecompositions[ ___ ] :=
  Missing[];

(* The second step of the conversion. codeOf is an association that maps the uuid of a ring to its formal code *)
finishRing[ record_Association, codeOf_Association ] :=
  FusionRing[
    Join[
      record["Data"],
      <|
        "DirectProductDecompositions" -> heldDecompositions[ record["Decompositions"], codeOf ],
        "SubFusionRings"              -> heldSubRings[ record["SubRings"], codeOf ]
      |>
    ]
  ];

(* The records of all rings in a JSON file of the database, in the order of the database *)
fileRecords[ file_String ] :=
  Module[{ json, data, order },
    json =
      Quiet @ Import[ file, "RawJSON" ];

    If[
      AssociationQ[json] && AssociationQ[ json["data"] ],

      data =
        json["data"];
      order =
        If[ ListQ[ json["order"] ], json["order"], { } ];
      order =
        DeleteDuplicates @ Join[ Select[ order, KeyExistsQ[ data, # ]& ], Complement[ Keys[data], order ] ];

      DeleteCases[ ringRecord[ data[#], # ]& /@ order, $Failed ],

      AppendTo[ $skippedFiles, FileNameTake[file] ];
      { }
    ]
  ];

convertRings[ { } ] :=
  $Failed;

(* The list of FusionRing objects for all rings in the JSON files files, or $Failed *)
convertRings[ files_List ] :=
  Module[{ records, codeOf, rings },
    $skippedFiles      = { };
    $skippedRings      = 0;
    $suspectRings      = { };
    $unknownReferences = 0;

    PrintTemporary[
      "Anyonica: converting the fusion rings of the AnyonWiki database. This takes a few minutes, but it is only " <>
      "needed once for every version of the database."
    ];

    records =
      Join @@
      Table[
        PrintTemporary[ "Anyonica: reading file " <> ToString[k] <> " of " <> ToString[ Length[files] ] <> " ..." ];
        fileRecords[ files[[k]] ],
        { k, Length[files] }
      ];

    codeOf =
      AssociationThread[ Lookup[ records, "UUID" ], Lookup[ records, "Code" ] ];

    rings =
      finishRing[ #, codeOf ]& /@ records;

    If[ $skippedFiles =!= { }, Message[ UpdateAnyonWikiDatabase::files, $skippedFiles ] ];
    If[ $skippedRings > 0, Message[ UpdateAnyonWikiDatabase::rings, $skippedRings ] ];
    If[
      $suspectRings =!= { },
      Message[
        UpdateAnyonWikiDatabase::numbers,
        Length @ DeleteDuplicates @ $suspectRings,
        Take[ DeleteDuplicates @ $suspectRings, UpTo[5] ]
      ]
    ];
    If[ $unknownReferences > 0, Message[ UpdateAnyonWikiDatabase::references, $unknownReferences ] ];

    (* Data of which a file is unreadable is not used: it would silently replace a complete copy by a partial one *)
    If[ rings === { } || $skippedFiles =!= { }, $Failed, rings ]
  ];


(*
+---------------------------------------------------------------------------+
|                     FROM A TARBALL TO CONVERTED DATA                      |
+---------------------------------------------------------------------------+

  The converted data of the fusion rings is the list of FusionRing objects. The converted data of the fusion
  categories is a list of associations, one per category, that ConvertAnyonWikiFusionCategories returns. See
  Kernel/FusionCategories/AnyonWikiFusionCategories.m.
*)

(* The files with fusion rings in the directory dir: mult1.json, mult2.json, ..., sorted by multiplicity *)
jsonFiles[ "FusionRings", dir_String ] :=
  SortBy[
    Select[
      FileNames[ "mult*.json", dir, Infinity ],
      StringMatchQ[ FileBaseName[#], RegularExpression["mult[0-9]+"] ]&
    ],
    FromDigits[ StringDrop[ FileBaseName[#], 4 ] ]&
  ];

(* The files with fusion categories in the directory dir *)
jsonFiles[ "FusionCategories", dir_String ] :=
  Sort @ FileNames[ "*.json", dir, Infinity ];

convertFiles[ "FusionRings", files_List ] :=
  convertRings[files];

convertFiles[ "FusionCategories", files_List ] :=
  ConvertAnyonWikiFusionCategories[files];

(* Extracts the tarball in the directory dir and returns the JSON files with the data. Returns { } if the tarball
   could not be extracted completely, which is what happens when a download was cut off *)
extractTarball[ name_String, tarball_String, dir_String ] :=
  Module[{ result, files },
    result =
      Quiet @ ExtractArchive[ tarball, dir ];
    files =
      jsonFiles[ name, dir ];

    (* In case only the compression was undone *)
    If[
      files === { },
      result =
        Quiet[ ExtractArchive[ #, dir ]& /@ FileNames[ "*.tar", dir ] ];
      files =
        jsonFiles[ name, dir ]
    ];

    If[ FreeQ[ result, $Failed | _Failure ], files, { } ]
  ];

(* The converted data of the file tarball, which is a non-empty list, or $Failed *)
buildData[ name_String, tarball_String ] :=
  Module[{ dir, files, result },
    dir =
      Quiet @ CreateDirectory[];

    If[
      StringQ[dir] && DirectoryQ[dir],

      result =
        CheckAbort[
          files =
            extractTarball[ name, tarball, dir ];
          If[ files === { }, $Failed, convertFiles[ name, files ] ],
          clearNumbers[];
          Quiet @ DeleteDirectory[ dir, DeleteContents -> True ];
          Abort[]
        ];
      clearNumbers[];
      Quiet @ DeleteDirectory[ dir, DeleteContents -> True ];
      If[ ListQ[result] && result =!= { }, result, $Failed ],

      $Failed
    ]
  ];


(*
+---------------------------------------------------------------------------+
|                               .MX FILES                                   |
+---------------------------------------------------------------------------+

  The .mx file contains the hash of the tarball it was built from. It is only used if that is the tarball in
  $AnyonWikiDatabaseDirectory.
*)

(* Returns True if the .mx file was written. The file is written under another name first, so that other
   kernels never read a file that is half written *)
saveData[ name_String, data_List, hash_String ] :=
  Module[{ file, temporary, saved },
    file =
      mxFile[name];
    temporary =
      file <> "." <> ToString[$ProcessID] <> ".tmp";
    saved =
      False;

    Quiet[
      If[ FileExistsQ[temporary], DeleteFile[temporary] ];
      Export[ temporary, <| "CacheFormat" -> $cacheFormat, "SHA256" -> hash, "Data" -> data |>, "MX" ];
      If[
        FileExistsQ[temporary],
        If[ FileExistsQ[file], DeleteFile[file] ];
        RenameFile[ temporary, file ];
        saved =
          FileExistsQ[file] && !FileExistsQ[temporary]
      ];
      If[ FileExistsQ[temporary], DeleteFile[temporary] ]
    ];

    saved
  ];

loadData[ name_String, hash_String ] :=
  With[{ file = mxFile[name] },
    If[
      FileExistsQ[file],
      With[{ stored = Quiet @ Import[ file, "MX" ] },
        If[
          AssociationQ[stored] && stored["CacheFormat"] === $cacheFormat && stored["SHA256"] === hash &&
          ListQ[ stored["Data"] ],
          stored["Data"],
          $Failed
        ]
      ],
      $Failed
    ]
  ];


(*
+---------------------------------------------------------------------------+
|                  DOWNLOADING, INSTALLING AND LOADING                      |
+---------------------------------------------------------------------------+
*)

(* remote is the result of remoteVersion *)
versionInfo[ remote_, source_String ] :=
  <|
    "Commit"     -> If[ AssociationQ[remote], remote["Commit"], Missing["Unknown"] ],
    "CommitDate" -> If[ AssociationQ[remote], remote["CommitDate"], Missing["Unknown"] ],
    "Source"     -> source
  |>;

versionString[ version_Association ] :=
  With[{ commit = version["Commit"], date = version["CommitDate"] },
    If[
      StringQ[commit],
      " (commit " <> StringTake[ commit, UpTo[7] ] <>
      If[ StringQ[date], " of " <> StringTake[ date, UpTo[10] ], "" ] <> ")",
      ""
    ]
  ];

(* Makes file, a copy of the tarball of a part of the database, the local copy of that part. Returns the converted
   data of that file, or $Failed if nothing changed: either because the local copy already contains the same data,
   or because the file could not be converted. The local copy is only replaced after the conversion. *)
installTarball[ name_String, file_String, version_Association, force_ ] :=
  Module[{ hash, target, data },
    hash =
      fileHash[file];
    target =
      tarballFile[name];

    If[
      !force && hash =!= "unknown" && gzipFileQ[target] && fileHash[target] === hash,

      (* Same data as before: only remember which version of the database it is *)
      writePartInfo[ name, Join[ partInfo[name], DeleteMissing[version] ] ];
      $Failed,

      data =
        buildData[ name, file ];

      If[
        ListQ[data],

        If[
          ensureDatabaseDirectory[] && replaceFile[ file, target ],
          writePartInfo[
            name,
            Join[
              partInfo[name],
              version,
              <| "SHA256" -> hash, "Downloaded" -> DateString["ISODateTime"], "Number" -> Length[data] |>
            ]
          ];
          If[
            !saveData[ name, data, hash ],
            Message[ UpdateAnyonWikiDatabase::nodir, objectsName[name], $AnyonWikiDatabaseDirectory ]
          ],
          Message[ UpdateAnyonWikiDatabase::nodir, objectsName[name], $AnyonWikiDatabaseDirectory ]
        ];
        Print[
          "Anyonica: " <> listName[name] <> " now contains " <> ToString[ Length[data] ] <> " " <>
          objectsName[name] <> " from the AnyonWiki database" <> versionString[version] <> "."
        ];
        data,

        Message[ UpdateAnyonWikiDatabase::install, objectsName[name], version["Source"] ];
        $Failed
      ]
    ]
  ];

(* A file name for a tarball that is not yet part of the local copy *)
temporaryTarball[ name_String ] :=
  FileNameJoin[{
    $TemporaryDirectory,
    "Anyonica-" <> ToString[$ProcessID] <> "-" <> ToString[$KernelID] <> "-" <> name <> ".tar.gz"
  }];

(* Downloads the version remote of a part of the database, or the newest version if remote is $Failed, and
   installs it *)
downloadAndInstall[ name_String, remote_, force_ ] :=
  Module[{ ref, file, result },
    ref =
      If[ AssociationQ[remote], remote["Commit"], $branch ];
    file =
      temporaryTarball[name];

    PrintTemporary[
      "Anyonica: downloading the " <> objectsName[name] <> " of the AnyonWiki database (" <> downloadSize[name] <>
      ") ..."
    ];

    (* The downloaded file is also removed when the conversion is aborted *)
    result =
      CheckAbort[
        If[
          download[ name, ref, file ],
          installTarball[ name, file, versionInfo[ remote, tarballURL[ name, ref ] ], force ],
          Message[ UpdateAnyonWikiDatabase::download, tarballURL[ name, ref ] ];
          $Failed
        ],
        Quiet @ If[ FileExistsQ[file], DeleteFile[file] ];
        Abort[]
      ];

    Quiet @ If[ FileExistsQ[file], DeleteFile[file] ];

    result
  ];

(* The converted data of the local copy of a part of the database: from the .mx file if there is one for this
   copy, and otherwise from the tarball, in which case the .mx file is created. { } if there is no usable copy *)
localData[ name_String ] :=
  Module[{ tarball, hash, data },
    tarball =
      tarballFile[name];

    If[
      !gzipFileQ[tarball],

      Message[ UpdateAnyonWikiDatabase::nodata, objectsName[name], $AnyonWikiDatabaseDirectory, listName[name] ];
      { },

      hash =
        fileHash[tarball];
      data =
        loadData[ name, hash ];

      If[
        ListQ[data],

        data,

        data =
          buildData[ name, tarball ];
        If[
          ListQ[data],
          If[
            !saveData[ name, data, hash ],
            Message[ UpdateAnyonWikiDatabase::nodir, objectsName[name], $AnyonWikiDatabaseDirectory ]
          ];
          data,
          Message[ UpdateAnyonWikiDatabase::build, objectsName[name], tarball, listName[name] ];
          { }
        ]
      ]
    ]
  ];

(* Returns the converted data of a part of the database, after downloading it if there is no local copy, or if
   check is True and the database has changed since the last download, or if force is True. *)
synchronize[ name_String, check_, force_ ] :=
  Module[{ info, haveData, remote, new },
    info =
      partInfo[name];
    haveData =
      gzipFileQ[ tarballFile[name] ];
    remote =
      If[ check || force || !haveData, remoteVersion[name], $Failed ];

    new =
      If[
        force || !haveData || ( AssociationQ[remote] && remote["Commit"] =!= Lookup[ info, "Commit", None ] ),
        downloadAndInstall[ name, remote, force ],
        $Failed
      ];

    If[ ListQ[new], new, localData[name] ]
  ];

useRings[ rings_List ] :=
  (
    FRBCData =
      AssociationThread[ Lookup[ rings[[ All, 1 ]], "FormalParameters" ], rings ];
    FRL =
      FusionRingList =
        rings;
    Length[rings]
  );

loadRings[ check_, force_ ] :=
  useRings[ synchronize[ "FusionRings", check, force ] ];

(* The fusion categories contain their fusion rings, so they are loaded after the rings, and again whenever the
   rings change. Nothing happens as long as the file that converts the fusion categories has not been loaded *)
loadCategories[ check_, force_ ] :=
  If[
    TrueQ[ $AnyonWikiFusionCategoriesLoaded ],
    UseAnyonWikiFusionCategories[ synchronize[ "FusionCategories", check, force ] ]
  ];

(* An abort is not passed on: it would stop the package from being loaded any further *)
loadDatabase[ check_, force_ ] :=
  CheckAbort[
    loadRings[ check, force ];
    loadCategories[ check, force ],
    Message[ UpdateAnyonWikiDatabase::aborted ]
  ];

(* Kernels that were launched for parallel computations do not check for a new version of the database: the main
   kernel has already done so *)
checkAtLoadQ[] :=
  autoUpdateQ[] && $KernelID === 0;

LoadAnyonWikiFusionCategories[] :=
  CheckAbort[
    loadCategories[ checkAtLoadQ[], False ],
    Message[ UpdateAnyonWikiDatabase::aborted ]
  ];

Options[ UpdateAnyonWikiDatabase ] =
  { "Force" -> False };

UpdateAnyonWikiDatabase[ opts:OptionsPattern[] ] :=
  (
    forgetChecks[];
    loadDatabase[ True, TrueQ @ OptionValue["Force"] ];
    AnyonWikiDatabaseInfo[]
  );

(* The part of the database that the file with name file contains, or None *)
partOfFile[ file_String ] :=
  With[{ base = FileNameTake[file] },
    Which[
      StringCount[ base, "FusionRings" ] > 0,
        "FusionRings",
      StringCount[ base, "FusionCategories" ] > 0,
        "FusionCategories",
      True,
        None
    ]
  ];

UpdateAnyonWikiDatabase[ file_String ] :=
  With[{ source = ExpandFileName[file] },
    With[{ name = partOfFile[source] },
      If[
        StringQ[name] && gzipFileQ[source],
        installFile[ name, source ];
        AnyonWikiDatabaseInfo[],
        Message[ UpdateAnyonWikiDatabase::nofile, file ];
        $Failed
      ]
    ]
  ];

(* The file is installed from a copy, so that the name of the copy has the extension of a compressed archive *)
installFile[ name_String, source_String ] :=
  Module[{ copy, data },
    copy =
      temporaryTarball[name];

    If[
      replaceFile[ source, copy ],

      data =
        CheckAbort[
          installTarball[ name, copy, versionInfo[ $Failed, source ], True ],
          Message[ UpdateAnyonWikiDatabase::aborted ];
          $Failed
        ];
      Quiet @ If[ FileExistsQ[copy], DeleteFile[copy] ];

      If[
        ListQ[data],
        CheckAbort[
          If[
            name === "FusionRings",
            useRings[data];
            loadCategories[ False, False ],
            UseAnyonWikiFusionCategories[data]
          ],
          Message[ UpdateAnyonWikiDatabase::aborted ]
        ]
      ],

      Message[ UpdateAnyonWikiDatabase::nofile, source ]
    ]
  ];


(*
+---------------------------------------------------------------------------+
|                    LOAD THE DATA WITH THE PACKAGE                         |
+---------------------------------------------------------------------------+

  The fusion rings are loaded here. The fusion categories are loaded here as well if the file that converts them,
  Kernel/FusionCategories/AnyonWikiFusionCategories.m, has already been loaded. If not, that file loads them when
  it is loaded: it then finds $AnyonWikiConnectionLoaded equal to True.
*)

$AnyonWikiConnectionLoaded =
  True;

loadDatabase[ checkAtLoadQ[], False ];
