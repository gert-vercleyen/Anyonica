Package["Anyonica`"]

PackageExport["FusionRingByCode"]

FusionRingByCode::usage =
	"FusionRingByCode[fourtuple] returns the fusion ring with formal code equal to fourtuple."<>
	"FusionRingByCode[threetuple] returns the multiplicity-free fusion ring with formal code equal to threetuple.";

FusionRingByCode::notthreeorfourtuple = 
	"The input `1` should be a three or fourtuple of natural numbers."

PackageExport["FRBC"]

FRBC::usage =
	"Shorthand for FusionRingByCode.";

PackageScope["FRBCData"]

FRBCData = OptimizedImport[ "FusionRingAssociation", importDirectory ];

FusionRingByCode[ tuple_List ] := 
		Switch[ Length @ tuple, 
			4, FRBCData @ tuple,
			3, FRBCData @ { tuple[[1]], 1, tuple[[2]], tuple[[3]] },
			_, Message[ FusionRingByCode::notthreeorfourtuple, tuple ]
		];

FRBC = FusionRingByCode;

PackageExport["FusionRingList"]

FusionRingList::usage =
	"FusionRingList is a list of all saved FusionRing objects.";


PackageExport["FRL"]

FRL::usage =
	"Shorthand for FusionRingList.";


PackageExport["AllFusionRingsQ"]

AllFusionRingsQ::usage =
	"AllFusionRingsQ[ r, m ] returns True if FusionRingList contains all fusion rings of rank r and multiplicity m, and False otherwise.";

AllFusionRingsQ[ r_Integer, m_Integer ] :=
	Or[
		r == 1,
		MemberQ[r] @ { 2, 3, 4 } && m <= 16,
		r == 5 && m <= 12,
		r == 6 && m <= 4,
		r == 7 && m <= 2,
		r == 8 && m == 1,
		r == 9 && m == 1
	];


PackageExport["AFRQ"]

AFRQ::usage =
"Shorthand for AllFusionRingsQ.";

AFRQ = AllFusionRingsQ;

(* Formatting *)

Format[ ring:FusionRing[r_Association], StandardForm ] :=
	If[ r["Names"] === {},
		If[
			r["FormalParameters"] =!= Missing[],
			"FR"[ Sequence @@ r["FormalParameters"] ],
			"FR"[ Rank[ring], Multiplicity[ring], NNSD[ring], "_" ]
		],
		"FR"[ r["Names"] // First ]
	];

Format[ FusionElement[ a_, el_Integer], StandardForm ] :=
	Format[ FusionElement[ a, el], StandardForm ] =
		If[ 1 <= el <= Rank[a],
			a["ElementNames"][[el]],
			Message[ FusionRing::eloutofbounds ]
		];

Format[ FusionElement[ a_, el_String], StandardForm ] :=
	Format[ FusionElement[ a, el], StandardForm ] =
		If[ MemberQ[a["ElementNames"], el ],
			el,
			Message[ FusionRing::elnotfound, el ]
		];

Format[ FusionElement[ a_, el_Symbol], StandardForm ] :=
	Format[ FusionElement[ a, el], StandardForm ] =
		If[ MemberQ[a["ElementNames"], ToString[el] ],
			ToString[el],
			Message[ FusionRing::elnotfound, el ]
		];
