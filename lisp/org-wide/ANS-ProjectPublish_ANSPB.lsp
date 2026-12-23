;; ANS PROJECT PUBLISH (ALL DISCIPLINES)
;; PUBLISHES PROJECT LAYOUTS / SHEET SET SHEETS TO PDF USING A TEMPORARY .DSD FILE AND -PUBLISH
;; ANSPB  : DIALOG PUBLISH (USER CAN REVIEW / OVERRIDE ALL DERIVED VALUES)
;; ANSQPB : QUICK PUBLISH (ONLY ASKS QC / DELIVERABLE, EVERYTHING ELSE IS DERIVED FROM THE DRAWING)
;;
;; DERIVED DATA
;; - DISCIPLINE ROOT : NEAREST PARENT FOLDER NAMED AFTER A DISCIPLINE ("05 STRUCTURAL"), ELSE THE FOLDER
;;                     2 LEVELS BELOW "Project Files" (...\Project Files\02 ENGINEERING\05 STRUCTURAL\)
;;                     CAD FOLDER NAMES ARE NOT USED (^DWG, 02_CAD, CAD, 03 - DWG ALL WORK)
;; - DISCIPLINE CODE : DISCIPLINE ROOT NAME ("05 STRUCTURAL" -> "STR"), OR "Discipline" DWGPROPS VALUE
;; - CLIENT / PROJECT : "Client" / "Project Name" DWGPROPS VALUES, ELSE THE PROJECT FOLDER ABOVE "Project Files"
;;                     ("400603 - Qcells - McCracken" -> CLIENT "Qcells", PROJECT "McCracken")
;; - PHASE / SCOPE   : "Design Phase" / "Design Scope" DWGPROPS VALUES
;; - REVISION        : "Revision" DWGPROPS VALUE, ELSE TITLE BLOCK ATTRIBUTE, ELSE "0"
;; - SHEET SETS      : WHEN A SHEET SET IS PUBLISHED, ITS PROPERTIES OVERRIDE PROJECT NAME, REVISION AND PHASE
;;                     (PROPERTY KEYS ARE MATCHED BY PATTERN, SEE 'SSKEYS OF ANSPB:Config)
;; - QC VERSION      : NEXT "_V#" FOUND IN THE OUTPUT FOLDER
;;
;; OUTPUT FOLDERS
;; - QC          : [DISCIPLINE ROOT]\QC\[PHASE]\[Internal Review / Client Review]\
;; - DELIVERABLE : [DISCIPLINE ROOT]\Deliverables\[PHASE]\
;; - FALLS BACK TO THE DRAWING FOLDER IF THE STANDARD FOLDER IS NOT FOUND
;;
;; SHEET SETS
;; - REQUIRES "ANS-ANSPB.SheetSetUtility.dll" (NETLOADED BY THE ACADDOC SUPPORT FILE)
;; - WITHOUT THE .DLL THE CURRENT DRAWING LAYOUTS ARE USED


(defun c:ANSPB ( / )
	(ECHO:LogWrapper "ANS-ProjectPublish_ANSPB.lsp" "ANSPB" ANSPB:Main)
) ;; DIALOG PUBLISH CALLBACK
;; COMMAND: ANSPB - OPENS THE PUBLISH DIALOG THROUGH ECHO:LogWrapper (USAGE TRACKING)
;; NO ARGUMENTS


(defun c:ANSQPB ( / )
	(ECHO:LogWrapper "ANS-ProjectPublish_ANSPB.lsp" "ANSQPB" ANSQPB:Main)
) ;; QUICK PUBLISH CALLBACK
;; COMMAND: ANSQPB - QUICK PUBLISH (ONLY ASKS QC / DELIVERABLE) THROUGH ECHO:LogWrapper (USAGE TRACKING)
;; NO ARGUMENTS



;;; SHARED (GLOBAL) FUNCTIONS - USED BY BOTH ANSPB:Main AND ANSQPB:Main ;;;

(defun ANSPB:Config ( key / )
	(cdr
		(assoc key
			'(
				(DEPTH   . 2)					;; FALLBACK: DISCIPLINE ROOT IS THIS MANY FOLDERS BELOW "Project Files"
				(PRJ     . "Project Files")		;; ACC "Project Files" FOLDER (PARENT = PROJECT FOLDER)
				(QC      . "QC")				;; QC OUTPUT FOLDER (IN DISCIPLINE ROOT)
				(DLV     . "Deliverables")		;; DELIVERABLE OUTPUT FOLDER (IN DISCIPLINE ROOT)
				(REVIEWS . (("INT" . "Internal Review") ("CLT" . "Client Review")))
				(REVIEW  . "INT")				;; DEFAULT QC REVIEW TYPE
				(MKDIR)							;; T = CREATE MISSING STANDARD FOLDERS, NIL = FALL BACK TO DRAWING FOLDER
				(QUICK   . "STANDARD")			;; ANSQPB OUTPUT: "STANDARD" OR "DWGFOLDER"
				(OPENLOC . T)					;; OPEN OUTPUT FOLDER WHEN FINISHED
				(DCLWRAP . 90)					;; DIALOG MESSAGE LINE LENGTH (CHARACTERS). TEXT TILES ARE 100 WIDE, THE GAP ALLOWS FOR WIDE CAPITALS / FONTS
				(DCLLINES . 3)					;; MESSAGE LINES SHOWN IN THE DIALOG, THE FULL TEXT IS ALWAYS AVAILABLE FROM "Details..."
				(PROPS
					(CLIENT  . "Client")
					(PROJECT . "Project Name")
					(PHASE   . "Design Phase")
					(SCOPE   . "Design Scope")
					(REV     . "Revision")
					(DISC    . "Discipline")
					(DST     . "Sheet Set")		;; OPTIONAL FULL PATH TO .DST FILE
				)
				(SSKEYS																	;; SHEET SET PROPERTY KEYS, MATCHED AFTER REMOVING SPACES / SYMBOLS AND UPPER CASING
																						;; ("Rev 1 #" -> "REV1", "DWG SET REVISION" -> "DWGSETREVISION", "REVISION#" -> "REVISION")
																						;; WCMATCH PATTERNS: # = ONE DIGIT, * = ANYTHING, `@ = A LITERAL @ (PROJECT CONTROL FIELDS)
					(CLIENT  "CLIENT" "CLIENTNAME" "OWNER")								;; FIRST KEY WITH A VALUE WINS
					(PROJECT "PROJECTNAME" "PROJECTNAME#" "TITLE1" "`@PROJECTNAME")
					(REV     "REVISION" "*REVISION")									;; CURRENT REVISION (NO ROW NUMBER)
					(REVNUM  "REV#" "REV##")											;; REVISION TABLE: NUMBER OF ROW n
					(REVDESC "DESCRIPTION#" "DESCRIPTION##" "REV#DESC*" "REV##DESC*")	;; REVISION TABLE: DESCRIPTION OF ROW n
					(PHASE   "`@PROJECTPHASE")											;; ONLY USED IF THE REVISION TABLE HAS NO MATCH
				)
				(EMPTY "" "-")							;; SHEET SET VALUES TREATED AS BLANK
				(REVMAX  . 4)							;; LONGEST VALID REVISION CODE ("A", "12", "B1"), LONGER TEXT OR TEXT WITH SPACES IS IGNORED
				(REVTAGS "REV" "REVISION" "REV_NO" "REVNO")
				(REVDEF  . "0")
				(PHASES									;; (FOLDER / DISPLAY NAME, FILE NAME TOKEN, WCMATCH PATTERN) - FIRST MATCH WINS
														;; PERCENT PATTERNS ONLY MATCH THE NUMBER ON ITS OWN, FOLLOWED BY "%" OR AT THE START OF THE TEXT:
														;; "10% DESIGN" "10 %" "10" "10 DESIGN" MATCH; "100%" "110%" "REV 10" "ISSUED 10/2026" DO NOT
					("10%"      "10"  "10%*,10 %*,*[~0-9]10%*,*[~0-9]10 %*,10,10 *")
					("30%"      "30"  "30%*,30 %*,*[~0-9]30%*,*[~0-9]30 %*,30,30 *")
					("60%"      "60"  "60%*,60 %*,*[~0-9]60%*,*[~0-9]60 %*,60,60 *")
					("90%"      "90"  "90%*,90 %*,*[~0-9]90%*,*[~0-9]90 %*,90,90 *")
					("IFP"      "IFP" "*IFP*,*PERMIT*")
					("IFC"      "IFC" "*IFC*,*CONSTRUCTION*")
					("As-Built" "AB"  "*BUILT*,*RECORD*")
				)
				(SCOPES ("CD" . "Construction") ("AB" . "As-Built") ("EXH" . "Exhibit"))
				(DISCIPLINES
					("STRUCTURAL" . "STR") ("CIVIL" . "CIV") ("ELECTRICAL" . "ELE") ("MECHANICAL" . "MEC")
					("GEOTECHNICAL" . "GEO") ("ENVIRONMENTAL" . "ENV") ("SURVEY" . "SRV") ("ARCHITECTURAL" . "ARC")
					("HV" . "HV") ("HIGH VOLTAGE" . "HV")
				)
				;; NAME TOKENS: {CLIENT} {PROJECT} {DISC} {PHASE} {SCOPE} {VER} {REV} {DWG} {DATE:<std:CurrentDateTime FORMAT>}
				(QCNAME  . "{DATE:YYYY-MM-DD}_{SCOPE}_{VER}")										;; 2026-12-02_CD_V0
				(DLVNAME . "{CLIENT}_{PROJECT}_{DISC}_{PHASE}_{SCOPE}_REV{REV}_{DATE:DDMMMYYYY}")	;; COVOLT_HERITAGE PRAIRIE_STR_30_CD_REVA_15DEC2026
				(DLVUPPER . T)					;; T = DELIVERABLE FILE NAMES IN UPPER CASE
				(QCSFX   . " - QC")				;; "ANS - STRUC.ctb" <-> "ANS - STRUC - QC.ctb" (OTHER PLOT STYLES ARE LEFT AS IS)
			)
		)
	)
)
;; RETURNS ONE PUBLISH SETTING. ALL STANDARDS (FOLDERS, NAMES, PHASES, PROPERTY KEYS) LIVE HERE SO NO GLOBAL VARIABLES ARE NEEDED
;; RETURNS: THE VALUE STORED UNDER [ key ] (STRING, INTEGER, T, OR A LIST), NIL IF THE KEY IS NOT LISTED
;; [ key ]	== SETTING NAME, EX. 'QC, 'PHASES, 'DLVNAME (SYMBOL)


(defun ANSPB:Ctx ( key ctx / )
	(cdr (assoc key ctx))
)
;; READS ONE VALUE FROM THE PROJECT CONTEXT BUILT BY ANSPB:GetContext
;; RETURNS: THE VALUE STORED UNDER [ key ] (STRING, LIST OR NIL)
;; [ key ]	== CONTEXT NAME: 'DWGDIR 'ROOT 'CLIENT 'PROJECT 'DISC 'PHASERAW 'PHASE 'SCOPE 'REV 'DST (SYMBOL)
;; [ ctx ]	== PROJECT CONTEXT FROM ANSPB:GetContext / ANSPB:ApplySheetSetProps (ASSOCIATION LIST)


(defun ANSPB:Ready ( / )
	(if (= (getvar "DWGTITLED") 1)
		t
		(progn (alert "Save the drawing file before publishing.") nil)
	)
)
;; CHECKS THE DRAWING HAS BEEN SAVED AT LEAST ONCE (PUBLISHING NEEDS A FILE PATH), ALERTS THE USER IF NOT
;; RETURNS: T IF SAVED, ELSE NIL
;; NO ARGUMENTS


(defun ANSPB:CleanName ( str / )
	(setq str (std:CleanFileName (std:ReplaceAll "-" "]" (std:ReplaceAll "-" "[" str)) "-")) ;; [ ] ARE VALID IN FILE NAMES BUT NOT IN .DSD SHEET NAMES
	(while (vl-string-search "__" str)
		(setq str (std:ReplaceAll "_" "__" str))
	)
	(vl-string-trim " _-." str)
)
;; MAKES A STRING SAFE AS A FILE NAME AND AS A .DSD SHEET NAME
;; INVALID FILE CHARACTERS AND [ ] BECOME "-", "__" LEFT BY A BLANK NAME TOKEN BECOMES "_", LEADING / TRAILING " _-." ARE REMOVED
;; RETURNS: CLEANED NAME (STRING)
;; [ str ]	== NAME TO CLEAN, EX. "QCELLS__STR_30" (STRING)


(defun ANSPB:Confirm ( msg dlg / res )
	(cond
		((setq res (wsh:ConfirmationDialog msg "ANS Publish" 0 (+ 4 48))) ;; YES/NO + WARNING, NO TIME-OUT
			(= res 6) ;; 6 == "YES", 7 == "NO"
		)
		(dlg (alert msg) t) ;; WSH UNAVAILABLE INSIDE DIALOG - INFORM AND CONTINUE
		( t
			(initget "Yes No")
			(/= "No" (getkword (strcat "\n" msg " [Yes/No] <Yes>: ")))
		)
	)
)
;; ASKS A YES / NO QUESTION WITH A WINDOWS POPUP (wsh:ConfirmationDialog), FALLS BACK TO THE COMMAND LINE IF WSH IS BLOCKED
;; RETURNS: T FOR YES, NIL FOR NO
;; [ msg ]	== QUESTION TO SHOW (STRING)
;; [ dlg ]	== T WHEN CALLED FROM INSIDE A DCL DIALOG, WHERE THE COMMAND LINE CANNOT BE USED (T / NIL)


(defun ANSPB:GetContext
	(
		/
		;Functions
		Prop Leaf Strip Ancestor DisciplineRoot DisciplineCode RevFromTitleBlock FolderParts
		;Variables
		dir pjf rot pts cln prj dsc raw phs scp rev
	)

	(defun Prop ( sym / val )
		(if
			(and
				(setq val (std:GetCustomPropertyValue (cdr (assoc sym (ANSPB:Config 'PROPS)))))
				(eq (type val) 'STR)
				(/= (setq val (vl-string-trim " \t" val)) "")
			)
			val
		)
	)
	;; READS A DWGPROPS CUSTOM PROPERTY USING ITS CONFIG NAME
	;; RETURNS: TRIMMED VALUE (STRING), NIL IF MISSING OR BLANK
	;; [ sym ]	== KEY IN (ANSPB:Config 'PROPS), EX. 'PROJECT (SYMBOL)

	(defun Leaf ( pth / pos )
		(if (setq pos (vl-string-position 92 pth nil t)) (substr pth (+ pos 2)) pth)
	)
	;; RETURNS: LAST FOLDER NAME OF A PATH, EX. "C:\A\B" -> "B" (STRING)
	;; [ pth ]	== FOLDER PATH WITHOUT A TRAILING "\" (STRING)

	(defun Strip ( str / )
		(strcase (vl-string-left-trim "0123456789 .-_^" str))
	)
	;; RETURNS: FOLDER NAME WITHOUT ITS NUMBER PREFIX, UPPER CASE, EX. "05 STRUCTURAL" -> "STRUCTURAL", "^DWG" -> "DWG" (STRING)
	;; [ str ]	== FOLDER NAME (STRING)

	(defun Ancestor ( pth tst / par )
		(setq pth (vl-string-right-trim "\\" pth))
		(while (and pth (not (apply tst (list (Strip (Leaf pth))))))
			(setq
				par (vl-filename-directory pth)
				pth (if (and par (/= par "") (/= par pth)) par)
			)
		)
		pth
	)
	;; WALKS UP FROM A FOLDER UNTIL A FOLDER NAME PASSES A TEST
	;; RETURNS: PATH OF THE NEAREST MATCHING FOLDER, INCLUDING [ pth ] ITSELF, WITHOUT A TRAILING "\" (STRING), NIL IF NONE MATCH
	;; [ pth ]	== FOLDER TO START FROM (STRING)
	;; [ tst ]	== TEST CALLED WITH EACH STRIPPED FOLDER NAME, RETURNS NON-NIL ON A MATCH (FUNCTION)

	(defun DisciplineRoot ( / pth par fnd rel pos cnt )
		(setq pth (vl-string-right-trim "\\" dir))
		(while pth
			(if (assoc (Strip (Leaf pth)) (ANSPB:Config 'DISCIPLINES)) (setq fnd pth)) ;; KEEPS THE HIGHEST MATCH
			(setq
				par (vl-filename-directory pth)
				pth (if (and par (/= par "") (/= par pth)) par)
			)
		)
		(cond
			(fnd ;; KNOWN DISCIPLINE NAME (HIGHEST MATCH, SO XREF FOLDERS LIKE "...\\XREF\\CIVIL\\" ARE IGNORED)
				(strcat fnd "\\")
			)
			((and pjf (= (strcase (substr dir 1 (1+ (strlen pjf)))) (strcase (strcat pjf "\\")))) ;; DEPTH BELOW "Project Files"
				(setq
					rel (substr dir (+ (strlen pjf) 2))
					pos 0
					cnt (ANSPB:Config 'DEPTH)
				)
				(while (and pos (> cnt 0))
					(if (setq pos (vl-string-search "\\" rel pos)) (setq pos (1+ pos)))
					(setq cnt (1- cnt))
				)
				(if pos (strcat pjf "\\" (substr rel 1 pos)))
			)
		)
	)
	;; FINDS THE DISCIPLINE ROOT FOLDER OF THE DRAWING, USES 'dir' AND 'pjf' FROM ANSPB:GetContext
	;; 1. HIGHEST PARENT FOLDER NAMED AFTER A DISCIPLINE IN (ANSPB:Config 'DISCIPLINES), SO XREF SUB-FOLDERS ARE IGNORED
	;; 2. ELSE THE FOLDER (ANSPB:Config 'DEPTH) LEVELS BELOW "Project Files"
	;; RETURNS: FOLDER PATH WITH A TRAILING "\" (STRING), NIL IF THE DRAWING IS OUTSIDE THE PROJECT STRUCTURE
	;; NO ARGUMENTS

	(defun DisciplineCode ( str / nam lst )
		(setq
			nam (Strip str) ;; "05 STRUCTURAL" -> "STRUCTURAL"
			lst (ANSPB:Config 'DISCIPLINES)
		)
		(cond
			((cdr (assoc nam lst)))
			((member nam (mapcar 'cdr lst)) nam)
			((<= (strlen nam) 3) nam)
			( t (substr nam 1 3))
		)
	)
	;; RETURNS: DISCIPLINE CODE FOR A FOLDER NAME OR PROPERTY VALUE, EX. "05 STRUCTURAL" -> "STR", UNKNOWN NAMES -> FIRST 3 LETTERS (STRING)
	;; [ str ]	== DISCIPLINE FOLDER NAME OR "Discipline" PROPERTY VALUE (STRING)

	(defun RevFromTitleBlock ( / tgs val )
		(setq tgs (mapcar 'strcase (ANSPB:Config 'REVTAGS)))
		(vlax-for lyt (vla-get-layouts (vla-get-activedocument (vlax-get-acad-object)))
			(if (and (not val) (= (vla-get-modeltype lyt) :vlax-false))
				(vlax-for obj (vla-get-block lyt)
					(if
						(and
							(not val)
							(= (vla-get-objectname obj) "AcDbBlockReference")
							(= (vla-get-hasattributes obj) :vlax-true)
						)
						(foreach att (vlax-invoke obj 'GetAttributes)
							(if
								(and
									(not val)
									(member (strcase (vla-get-tagstring att)) tgs)
									(/= "" (vl-string-trim " " (vla-get-textstring att)))
								)
								(setq val (vl-string-trim " " (vla-get-textstring att)))
							)
						)
					)
				)
			)
		)
		val
	)
	;; SEARCHES EVERY PAPER SPACE BLOCK FOR AN ATTRIBUTE TAGGED AS A REVISION (ANSPB:Config 'REVTAGS)
	;; RETURNS: FIRST NON-BLANK REVISION ATTRIBUTE VALUE (STRING), NIL IF NONE
	;; NO ARGUMENTS

	(defun FolderParts ( str / pos out )
		(while (setq pos (vl-string-search " - " str))
			(setq out (cons (vl-string-trim " " (substr str 1 pos)) out) str (substr str (+ pos 4)))
		)
		(reverse (cons (vl-string-trim " " str) out))
	)
	;; SPLITS AN ACC PROJECT FOLDER NAME INTO ITS PARTS
	;; RETURNS: PARTS IN ORDER, EX. "400603 - Qcells - McCracken" -> ("400603" "Qcells" "McCracken") (LIST OF STRINGS)
	;; [ str ]	== PROJECT FOLDER NAME (STRING)

	(setq
		dir (getvar "DWGPREFIX")
		pjf (Ancestor dir (function (lambda ( n ) (= n (strcase (ANSPB:Config 'PRJ))))))
		rot (DisciplineRoot)
		pts (if (and pjf (/= (vl-filename-directory pjf) "")) (FolderParts (Leaf (vl-filename-directory pjf)))) ;; ("400603" "Qcells" "McCracken")
	)
	(setq
		cln
			(cond
				((Prop 'CLIENT))
				((>= (length pts) 3) (cadr pts)) ;; NUMBER - CLIENT - PROJECT
				( t "")
			)
		prj
			(cond
				((Prop 'PROJECT))
				((>= (length pts) 2) (last pts)) ;; LAST PART OF THE PROJECT FOLDER NAME
				(pts (car pts))
				( t (vl-filename-base (getvar "DWGNAME")))
			)
		dsc
			(cond
				((Prop 'DISC) (DisciplineCode (Prop 'DISC)))
				(rot (DisciplineCode (Leaf (vl-string-right-trim "\\" rot))))
				( t "")
			)
		raw (Prop 'PHASE)
		phs (if raw (vl-some '(lambda ( p ) (if (wcmatch (strcase raw) (caddr p)) p)) (ANSPB:Config 'PHASES)))
		scp
			(cond
				((and (setq scp (Prop 'SCOPE)) (assoc (strcase scp) (ANSPB:Config 'SCOPES))) (strcase scp))
				((and scp (vl-some '(lambda ( s ) (if (= (strcase (cdr s)) (strcase scp)) (car s))) (ANSPB:Config 'SCOPES))))
				((and phs (= (cadr phs) "AB")) "AB")
				((and raw (wcmatch (strcase raw) "*EXHIBIT*")) "EXH")
				( t "CD")
			)
		rev
			(cond
				((Prop 'REV))
				((RevFromTitleBlock))
				( t (ANSPB:Config 'REVDEF))
			)
	)
	(list
		(cons 'DWGDIR   dir)
		(cons 'ROOT     rot)	;; DISCIPLINE ROOT, NIL IF NOT IN A STANDARD STRUCTURE
		(cons 'CLIENT   cln)
		(cons 'PROJECT  prj)
		(cons 'DISC     dsc)
		(cons 'PHASERAW raw)
		(cons 'PHASE    phs)	;; ENTRY FROM (ANSPB:Config 'PHASES) OR NIL
		(cons 'SCOPE    scp)
		(cons 'REV      rev)
		(cons 'DST      (Prop 'DST))
	)
)
;; COLLECTS EVERYTHING ABOUT THE PROJECT THAT CAN BE READ FROM THE CURRENT DRAWING: FOLDERS, DWGPROPS AND THE TITLE BLOCK
;; RETURNS: PROJECT CONTEXT (ASSOCIATION LIST, READ IT WITH ANSPB:Ctx)
;;	'DWGDIR		DRAWING FOLDER (STRING)
;;	'ROOT		DISCIPLINE ROOT FOLDER, NIL OUTSIDE THE PROJECT STRUCTURE (STRING / NIL)
;;	'CLIENT		CLIENT NAME, "" IF UNKNOWN (STRING)
;;	'PROJECT	PROJECT NAME (STRING)
;;	'DISC		DISCIPLINE CODE, EX. "STR", "" IF UNKNOWN (STRING)
;;	'PHASERAW	TEXT THE PHASE WAS READ FROM, EX. "30% DESIGN" (STRING / NIL)
;;	'PHASE		MATCHING ENTRY OF (ANSPB:Config 'PHASES), EX. ("30%" "30" "*30*") (LIST / NIL)
;;	'SCOPE		DESIGN SCOPE CODE "CD", "AB" OR "EXH" (STRING)
;;	'REV		DELIVERABLE REVISION, EX. "A" (STRING)
;;	'DST		"Sheet Set" DWGPROPS VALUE (STRING / NIL)
;; NO ARGUMENTS


(defun ANSPB:SamePath ( one two / )
	(and
		(= 'STR (type one))
		(= 'STR (type two))
		(= (strcase (vl-string-translate "/" "\\" one)) (strcase (vl-string-translate "/" "\\" two)))
	)
)
;; COMPARES TWO FILE PATHS, IGNORING LETTER CASE AND SLASH DIRECTION
;; RETURNS: T IF THEY ARE THE SAME PATH, ELSE NIL (ALSO NIL IF EITHER IS NOT A STRING)
;; [ one ]	== FIRST PATH (STRING)
;; [ two ]	== SECOND PATH (STRING)


(defun ANSPB:GetSheets ( ctx / FindDsts Label Records HasDwg dwg res lst msg dsts )

	(defun FindDsts ( / pth stp out )
		(setq
			pth (vl-string-right-trim "\\" (getvar "DWGPREFIX"))
			stp (if (ANSPB:Ctx 'ROOT ctx) (strcase (vl-string-right-trim "\\" (ANSPB:Ctx 'ROOT ctx))))
		)
		(while pth
			(foreach fil (vl-directory-files pth "*.dst" 1)
				(setq out (cons (strcat pth "\\" fil) out))
			)
			(setq pth
				(if (and stp (/= (strcase pth) stp) (/= pth (vl-filename-directory pth)))
					(vl-filename-directory pth)
				)
			)
		)
		(reverse out)
	)
	;; RETURNS: EVERY .DST FILE FROM THE DRAWING FOLDER UP TO THE DISCIPLINE ROOT, NEAREST FOLDER FIRST (LIST OF STRINGS)
	;; NO ARGUMENTS

	(defun Label ( num ttl lyt / )
		(cond
			((and (/= num "") (/= ttl "")) (strcat num " - " ttl))
			((/= num "") num)
			((/= ttl "") ttl)
			( t lyt)
		)
	)
	;; RETURNS: SHEET LABEL SHOWN IN THE DIALOG / USED AS THE PDF BOOKMARK, EX. "S-1001 - OVERALL SITE PLAN" (STRING)
	;; [ num ]	== SHEET NUMBER, "" IF NONE (STRING)
	;; [ ttl ]	== SHEET TITLE, "" IF NONE (STRING)
	;; [ lyt ]	== LAYOUT NAME, USED WHEN NUMBER AND TITLE ARE BOTH BLANK (STRING)

	(defun Records ( dst / out )
		(setq out (vl-catch-all-apply 'ANSPB:GetSheetSetSheets (list dst dwg)))
		(if (and (not (vl-catch-all-error-p out)) (vl-consp out) (cdddr out)) out)
	)
	;; CALLS THE .NET UTILITY (ANSPB:GetSheetSetSheets) FOR ONE SHEET SET
	;; RETURNS: ( <DST PATH> <SET NAME> <PROPERTIES> <SHEET RECORD> ... ) (LIST), NIL IF NOTHING USABLE
	;;	SHEET RECORD == ( NUMBER TITLE LAYOUT DWG INCLUDE )
	;; [ dst ]	== .DST PATH, OR "" FOR A SHEET SET ALREADY OPEN IN SHEET SET MANAGER THAT CONTAINS THIS DRAWING (STRING)

	(defun HasDwg ( out / nam )
		(setq nam (strcase (strcat (vl-filename-base dwg) (vl-filename-extension dwg))))
		(or
			(vl-some '(lambda ( r ) (ANSPB:SamePath (nth 3 r) dwg)) (cdddr out))
			(vl-some '(lambda ( r ) (= (strcase (strcat (vl-filename-base (nth 3 r)) (cond ((vl-filename-extension (nth 3 r))) ("")))) nam)) (cdddr out)) ;; SAME FILE NAME (MAPPED DRIVE VS NETWORK PATH)
		)
	)
	;; RETURNS: T IF A SHEET SET RESULT CONTAINS THE CURRENT DRAWING (SAME PATH, OR SAME FILE NAME FOR MAPPED DRIVE VS NETWORK PATH), ELSE NIL
	;; [ out ]	== RESULT FROM Records (LIST)

	(setq dwg (strcat (getvar "DWGPREFIX") (getvar "DWGNAME")))
	(cond
		((not (std:FunctionLoaded 'ANSPB:GetSheetSetSheets)) ;; .NET UTILITY NOT LOADED
			(if (or (ANSPB:Ctx 'DST ctx) (FindDsts))
				(setq msg "Sheet set found, but ANS-ANSPB.SheetSetUtility.dll is not loaded. Using this drawing's layouts.")
			)
		)
		((and (ANSPB:Ctx 'DST ctx) (findfile (ANSPB:Ctx 'DST ctx)) (setq res (Records (findfile (ANSPB:Ctx 'DST ctx))))))
		;; 1. "Sheet Set" PROPERTY - USED AS GIVEN
		((and (setq res (Records "")) (HasDwg res)))
		;; 2. A SHEET SET OPEN IN SHEET SET MANAGER THAT CONTAINS THIS DRAWING
		( t
			;; 3. FIRST .DST FOUND THAT CONTAINS THIS DRAWING
			(setq
				res  nil
				dsts (FindDsts)
			)
			(while (and dsts (not res))
				(if (not (and (setq res (Records (car dsts))) (HasDwg res)))
					(setq res nil)
				)
				(setq dsts (cdr dsts))
			)
			(if (and (null res) (FindDsts))
				(setq msg "Sheet set file(s) found, but none include this drawing. Using this drawing's layouts.")
			)
		)
	)
	(if res
		(foreach rec (cdddr res)
			(if (and (/= (nth 2 rec) "") (/= (nth 3 rec) ""))
				(setq lst (cons (list (nth 3 rec) (nth 2 rec) (Label (nth 0 rec) (nth 1 rec) (nth 2 rec)) (and (nth 4 rec) t)) lst))
			)
		)
	)
	(if msg (princ (strcat "\nNote: " msg)))
	(list
		(mapcar '(lambda ( n ) (list dwg n n t)) (std:GetLayoutNameList)) ;; PAPER SPACE LAYOUTS IN TAB ORDER
		(if lst (list (car res) (cadr res) (reverse lst) (caddr res)))
		msg
	)
)
;; FINDS THE SHEETS THAT CAN BE PUBLISHED: THE CURRENT DRAWING'S LAYOUTS AND, IF THE .NET UTILITY IS LOADED, ITS SHEET SET
;; SHEET SET ORDER: "Sheet Set" DWGPROPS VALUE, ELSE AN OPEN SHEET SET CONTAINING THIS DRAWING, ELSE THE FIRST .DST FOUND THAT CONTAINS IT
;; RETURNS: ( <DRAWING SHEETS> <SHEET SET> <NOTE> ) (LIST)
;;	DRAWING SHEETS	== LIST OF SHEETS IN TAB ORDER
;;	SHEET SET		== NIL, OR ( <DST PATH> <SET NAME> <ALL SHEETS> <PROPERTIES> )
;;	PROPERTIES		== (( "KEY" "VALUE" ) ...) FROM THE SHEET SET (KEYS IN UPPER CASE)
;;	NOTE			== WHY NO SHEET SET IS USED (STRING / NIL)
;;	SHEET			== ( <DWG FULL PATH> <LAYOUT NAME> <DISPLAY LABEL> <INCLUDE FOR PUBLISH: T / NIL> )
;; [ ctx ]	== PROJECT CONTEXT FROM ANSPB:GetContext, USED FOR 'ROOT AND 'DST (ASSOCIATION LIST)


(defun ANSPB:ApplySheetSetProps ( ctx props / Norm RowNumber Clean Matches Find kvs nums dscs rows rev raw cln prj phs )

	(defun Norm ( str / )
		(vl-list->string
			(vl-remove-if-not '(lambda ( c ) (or (<= 48 c 57) (<= 65 c 90) (= c 64))) (vl-string->list (strcase str))) ;; 0-9, A-Z, @
		)
	)
	;; RETURNS: KEY WITH ONLY 0-9, A-Z AND @ KEPT, UPPER CASE, EX. "Rev 1 Description" -> "REV1DESCRIPTION" (STRING)
	;; [ str ]	== PROPERTY KEY (STRING)

	(defun RowNumber ( key / )
		(atoi (vl-list->string (vl-remove-if-not '(lambda ( c ) (<= 48 c 57)) (vl-string->list key))))
	)
	;; RETURNS: REVISION TABLE ROW NUMBER IN A NORMALIZED KEY, EX. "REV12DESCRIPTION" -> 12 (INTEGER)
	;; [ key ]	== NORMALIZED KEY FROM Norm (STRING)

	(defun Clean ( val / )
		(if (and (= 'STR (type val)) (not (member (setq val (vl-string-trim " \t" val)) (ANSPB:Config 'EMPTY)))) val)
	)
	;; RETURNS: TRIMMED PROPERTY VALUE (STRING), NIL IF BLANK OR LISTED IN (ANSPB:Config 'EMPTY), EX. "-"
	;; [ val ]	== PROPERTY VALUE (STRING)

	(defun Matches ( key sym / )
		(vl-some '(lambda ( pat ) (wcmatch key pat)) (cdr (assoc sym (ANSPB:Config 'SSKEYS))))
	)
	;; RETURNS: T IF A NORMALIZED KEY MATCHES ONE OF THE 'SSKEYS PATTERNS FOR [ sym ], ELSE NIL
	;; [ key ]	== NORMALIZED KEY FROM Norm (STRING)
	;; [ sym ]	== 'SSKEYS NAME, EX. 'REVNUM (SYMBOL)

	(defun Find ( sym / )
		(vl-some
			'(lambda ( pat ) (cdr (vl-some '(lambda ( kv ) (if (wcmatch (car kv) pat) kv)) kvs)))
			(cdr (assoc sym (ANSPB:Config 'SSKEYS)))
		)
	)
	;; RETURNS: VALUE OF THE FIRST KEY MATCHING [ sym ], PATTERNS TRIED IN THE ORDER LISTED (STRING), NIL IF NONE
	;; [ sym ]	== 'SSKEYS NAME, EX. 'PROJECT (SYMBOL)

	(setq kvs (vl-remove-if-not 'cdr (mapcar '(lambda ( p ) (cons (Norm (car p)) (Clean (cadr p)))) props))) ;; KEYS WITH A VALUE ONLY
	(foreach kv kvs
		(cond
			((Matches (car kv) 'REVNUM)  (setq nums (cons (cons (RowNumber (car kv)) (cdr kv)) nums)))
			((Matches (car kv) 'REVDESC) (setq dscs (cons (cons (RowNumber (car kv)) (cdr kv)) dscs)))
		)
	)
	(setq
		rows (vl-sort (mapcar '(lambda ( n ) (list (car n) (cdr n) (cdr (assoc (car n) dscs)))) nums) '(lambda ( a b ) (< (car a) (car b))))
		;; ( ROW NUMBER  REVISION  DESCRIPTION ), ROWS WITHOUT A REVISION NUMBER ARE IGNORED
		cln (Find 'CLIENT)
		prj (Find 'PROJECT)
		rev (Find 'REV)
		rev (cond
				((and rev (<= (strlen rev) (ANSPB:Config 'REVMAX)) (not (wcmatch rev "* *"))) rev) ;; A REAL REVISION CODE
				((cadr (last rows))) ;; NO USABLE CURRENT REVISION (BLANK OR A NOTE): LAST FILLED TABLE ROW
			)
		raw (cond
				((if rev (caddr (vl-some '(lambda ( r ) (if (= (strcase (cadr r)) (strcase rev)) r)) rows)))) ;; if, NOT and: and WOULD RETURN T INSTEAD OF THE DESCRIPTION
				((Find 'PHASE))
			)
		phs (if raw (vl-some '(lambda ( p ) (if (wcmatch (strcase raw) (caddr p)) p)) (ANSPB:Config 'PHASES)))
	)
	(if cln (setq ctx (std:AssocSet ctx 'CLIENT cln)))
	(if prj (setq ctx (std:AssocSet ctx 'PROJECT prj)))
	(if rev (setq ctx (std:AssocSet ctx 'REV rev)))
	(if phs ;; ONLY A RECOGNISED PHASE REPLACES THE DRAWING'S
		(setq
			ctx (std:AssocSet ctx 'PHASE phs)
			ctx (std:AssocSet ctx 'PHASERAW raw)
			ctx (cond
					((= (cadr phs) "AB") (std:AssocSet ctx 'SCOPE "AB"))
					((wcmatch (strcase raw) "*EXHIBIT*") (std:AssocSet ctx 'SCOPE "EXH"))
					( t ctx)
				)
		)
	)
	ctx
)
;; REPLACES CONTEXT VALUES WITH THE SHEET SET'S WHEN A SHEET SET IS PUBLISHED. VALUES THE SET DOES NOT HAVE KEEP THE DRAWING'S
;; KEYS ARE MATCHED BY PATTERN ((ANSPB:Config 'SSKEYS)), SO "REV1" / "Rev 1 #" OR "REVISION#" / "DWG SET REVISION" ALL WORK
;; CLIENT / PROJECT:	FIRST MATCHING KEY WITH A VALUE
;; REVISION:			CURRENT REVISION KEY IF IT HOLDS A SHORT CODE, ELSE THE LAST FILLED REVISION TABLE ROW
;; PHASE:				DESCRIPTION OF THE REVISION TABLE ROW MATCHING THE REVISION ("30% DESIGN" -> 30%), ELSE PROJECT CONTROL PHASE
;; RETURNS: UPDATED PROJECT CONTEXT (ASSOCIATION LIST)
;; [ ctx ]		== PROJECT CONTEXT FROM ANSPB:GetContext (ASSOCIATION LIST)
;; [ props ]	== SHEET SET PROPERTIES FROM ANSPB:GetSheets: (( "KEY" "VALUE" ) ...) (LIST)


(defun ANSPB:OutputDir ( ctx qc rvw phs / rot std )
	(if (setq rot (ANSPB:Ctx 'ROOT ctx))
		(setq std
			(strcat
				rot
				(ANSPB:Config (if qc 'QC 'DLV)) "\\"
				(if phs (strcat (car phs) "\\") "")
				(if qc (strcat (cdr (assoc rvw (ANSPB:Config 'REVIEWS))) "\\") "")
			)
		)
	)
	(cons std (if (and std (or (vl-file-directory-p std) (ANSPB:Config 'MKDIR))) std))
)
;; WORKS OUT THE STANDARD OUTPUT FOLDER: [ROOT]\QC\[PHASE]\[REVIEW]\ OR [ROOT]\Deliverables\[PHASE]\
;; RETURNS: ( <EXPECTED FOLDER> . <USABLE FOLDER> ) (DOTTED PAIR OF STRINGS / NIL)
;;	EXPECTED == STANDARD FOLDER PATH, NIL OUTSIDE THE PROJECT STRUCTURE
;;	USABLE   == SAME PATH IF IT EXISTS (OR 'MKDIR IS ON), ELSE NIL
;; [ ctx ]	== PROJECT CONTEXT, USES 'ROOT (ASSOCIATION LIST)
;; [ qc ]	== T FOR QC, NIL FOR DELIVERABLE (T / NIL)
;; [ rvw ]	== QC REVIEW TYPE "INT" OR "CLT", IGNORED FOR DELIVERABLES (STRING)
;; [ phs ]	== PHASE ENTRY FROM (ANSPB:Config 'PHASES), NIL IF NOT SET (LIST / NIL)


(defun ANSPB:EnsureDir ( dir / )
	(and
		dir
		(/= dir "")
		(or
			(vl-file-directory-p dir)
			(and (ANSPB:Config 'MKDIR) (std:CreateDirectoryPath dir))
		)
	)
)
;; CHECKS AN OUTPUT FOLDER EXISTS, CREATING IT WHEN (ANSPB:Config 'MKDIR) IS ON
;; RETURNS: NON-NIL IF THE FOLDER EXISTS OR WAS CREATED, ELSE NIL
;; [ dir ]	== FOLDER PATH (STRING)


(defun ANSPB:NextQCVersion ( dir scp / key pos rst top )
	(setq top -1 key (strcat "_" (strcase scp) "_V"))
	(if (and dir (vl-file-directory-p dir))
		(foreach fil (vl-directory-files dir (strcat "*" key "*.pdf") 1)
			(setq fil (strcase (vl-filename-base fil)))
			(if
				(and
					(setq pos (vl-string-search key fil))
					(wcmatch (setq rst (substr fil (+ pos (strlen key) 1))) "#*")
					(> (atoi rst) top)
				)
				(setq top (atoi rst))
			)
		)
	)
	(strcat "V" (itoa (1+ top)))
)
;; FINDS THE NEXT QC VERSION BY LOOKING AT PDFS ALREADY IN THE OUTPUT FOLDER, EX. "*_CD_V3.pdf" -> "V4"
;; RETURNS: NEXT VERSION, "V0" IF NONE EXIST (STRING)
;; [ dir ]	== QC OUTPUT FOLDER (STRING)
;; [ scp ]	== DESIGN SCOPE CODE "CD", "AB" OR "EXH", VERSIONS ARE COUNTED PER SCOPE (STRING)


(defun ANSPB:BuildFileName ( ctx qc scp phs vrv / fmt pos end )
	(setq fmt (ANSPB:Config (if qc 'QCNAME 'DLVNAME)))
	(while
		(and
			(setq pos (vl-string-search "{DATE:" fmt))
			(setq end (vl-string-search "}" fmt pos))
		)
		(setq fmt
			(strcat
				(substr fmt 1 pos)
				(std:CurrentDateTime (substr fmt (+ pos 7) (- end pos 6))) ;; LIBRARY DATE FORMATS ONLY ("YYYY-MM-DD", "DDMMMYYYY", ...)
				(substr fmt (+ end 2))
			)
		)
	)
	(foreach tkn
		(list
			(cons "CLIENT"  (ANSPB:Ctx 'CLIENT ctx))
			(cons "PROJECT" (ANSPB:Ctx 'PROJECT ctx))
			(cons "DISC"    (ANSPB:Ctx 'DISC ctx))
			(cons "PHASE"   (if phs (cadr phs)))
			(cons "SCOPE"   scp)
			(cons "VER"     (if qc vrv))
			(cons "REV"     (if (not qc) vrv))
			(cons "DWG"     (vl-filename-base (getvar "DWGNAME")))
		)
		(setq fmt (std:ReplaceAll (cond ((cdr tkn)) ("")) (strcat "{" (car tkn) "}") fmt))
	)
	(if (and (not qc) (ANSPB:Config 'DLVUPPER)) (setq fmt (strcase fmt)))
	(ANSPB:CleanName fmt)
)
;; BUILDS THE OUTPUT FILE NAME (NO EXTENSION) FROM THE (ANSPB:Config 'QCNAME) OR 'DLVNAME TEMPLATE
;; TOKENS: {CLIENT} {PROJECT} {DISC} {PHASE} {SCOPE} {VER} {REV} {DWG} {DATE:<FORMAT>}, BLANK TOKENS ARE CLOSED UP
;; QC          EX. "2026-12-15_CD_V0"
;; DELIVERABLE EX. "COVOLT_HERITAGE PRAIRIE_STR_30_CD_REVA_15DEC2026" (UPPER CASE WHEN 'DLVUPPER IS T)
;; RETURNS: FILE NAME (STRING)
;; [ ctx ]	== PROJECT CONTEXT, USES 'CLIENT 'PROJECT 'DISC (ASSOCIATION LIST)
;; [ qc ]	== T FOR A QC NAME, NIL FOR A DELIVERABLE NAME (T / NIL)
;; [ scp ]	== DESIGN SCOPE CODE "CD", "AB" OR "EXH" (STRING)
;; [ phs ]	== PHASE ENTRY FROM (ANSPB:Config 'PHASES), ITS 2ND ITEM IS THE NAME TOKEN, EX. "30" (LIST / NIL)
;; [ vrv ]	== VERSION OR REVISION: THE QC VERSION ("V0") WHEN [ qc ] IS T, ELSE THE DELIVERABLE REVISION ("A") (STRING)


(defun ANSPB:Publish
	(
		dir fls mlt opn qc
		/
		;Functions
		*error*
		SheetNames Targets Restore NewDBX FindOpenDoc UnsavedDrawings FindPlotStyle TargetStyle BuildSetups WriteDSD
		;Variables
		sfx svr dbs stp stm dsd tgt lck uns mde
	)

	(defun *error* ( msg )
		(Restore)
		(if (not (member (strcase msg t) (list "function cancelled" "quit / exit abort")))
			(vl-bt)
		)
		(prompt (strcat "\nError: " msg))
		(princ)
	)
	;; ERROR HANDLER: CLEANS UP, PRINTS THE ERROR AND A BACKTRACE (EXCEPT WHEN THE USER CANCELLED)
	;; [ msg ]	== ERROR MESSAGE FROM AUTOCAD (STRING)

	(defun SheetNames ( shs nam / usd out bas str idx )
		(foreach sht shs
			(setq
				bas (ANSPB:CleanName (if mlt (strcat nam " - " (caddr sht)) (caddr sht)))
				str bas
				idx 1
			)
			(while (member (strcase str) usd)
				(setq str (strcat bas " (" (itoa (setq idx (1+ idx))) ")"))
			)
			(setq usd (cons (strcase str) usd) out (cons str out))
		)
		(reverse out)
	)
	;; RETURNS: UNIQUE .DSD SHEET NAMES, ONE PER SHEET, IN ORDER (LIST OF STRINGS)
	;;	ONE PDF:         SHEET LABELS (PDF BOOKMARKS)
	;;	ONE PDF / SHEET: "<FILE NAME> - <SHEET LABEL>" (PDF FILE NAMES)
	;; [ shs ]	== SHEETS (LIST)
	;; [ nam ]	== OUTPUT FILE NAME (STRING)

	(defun Targets ( fil / )
		(if mlt
			(mapcar '(lambda ( n ) (strcat dir n ".pdf")) (SheetNames (cdr fil) (car fil)))
			(list (strcat dir (car fil) ".pdf"))
		)
	)
	;; RETURNS: FULL PATHS OF THE PDFS ONE OUTPUT FILE ENTRY WILL CREATE (LIST OF STRINGS)
	;; [ fil ]	== OUTPUT FILE ENTRY: ( <FILE NAME> <SHEET> ... ) (LIST)

	(defun Restore ( / )
		(if svr (std:SetVariables svr))
		(std:ObjectRelease dbs)
		(foreach fil (list dsd stp)
			(if (and fil (findfile fil)) (vl-file-delete fil))
		)
		(setq svr nil dbs nil dsd nil stp nil)
	)
	;; PUTS SYSTEM VARIABLES BACK, RELEASES OBJECTDBX DOCUMENTS AND DELETES THE TEMPORARY .DSD AND PAGE SETUP FILES
	;; NO ARGUMENTS

	(defun NewDBX ( / obj )
		(if (setq obj (std:CreateObjectDBX))
			(progn (setq dbs (cons obj dbs)) obj) ;; TRACKED IN 'dbs' SO IT IS ALWAYS RELEASED
		)
	)
	;; RETURNS: NEW OBJECTDBX DOCUMENT, TRACKED IN 'dbs' SO IT IS ALWAYS RELEASED (VLA-OBJECT), NIL IF OBJECTDBX IS UNAVAILABLE
	;; NO ARGUMENTS

	(defun FindOpenDoc ( pth / res nam sam )
		(setq nam (strcase (strcat (vl-filename-base pth) (cond ((vl-filename-extension pth)) ("")))))
		(vlax-for doc (vla-get-documents (vlax-get-acad-object))
			(cond
				((ANSPB:SamePath (vla-get-fullname doc) pth) (setq res doc))
				((= (strcase (vla-get-name doc)) nam) (setq sam (cons doc sam)))
			)
		)
		(cond
			(res)
			((= (length sam) 1) (car sam)) ;; ONE OPEN DRAWING WITH THE SAME FILE NAME (MAPPED DRIVE VS NETWORK PATH)
		)
	)
	;; RETURNS: DOCUMENT OBJECT IF THE DRAWING IS OPEN IN THIS AUTOCAD SESSION (VLA-OBJECT), ELSE NIL
	;; MATCHES THE FULL PATH, OR ONE OPEN DRAWING WITH THE SAME FILE NAME (MAPPED DRIVE VS NETWORK PATH)
	;; [ pth ]	== DRAWING FULL PATH (STRING)

	(defun UnsavedDrawings ( shs / act doc out )
		(setq act (vla-get-activedocument (vlax-get-acad-object)))
		(foreach dwg (std:Unique (mapcar 'car shs))
			(if
				(and
					(setq doc (FindOpenDoc dwg))
					(not (equal doc act)) ;; THE CURRENT DRAWING IS PUBLISHED AS IT IS IN MEMORY
					(= (vla-get-saved doc) :vlax-false)
				)
				(setq out (cons (vla-get-name doc) out))
			)
		)
		(reverse out)
	)
	;; RETURNS: NAMES OF OTHER OPEN DRAWINGS ON THE PUBLISH LIST WITH UNSAVED CHANGES (LIST OF STRINGS)
	;; THE CURRENT DRAWING IS LEFT OUT, IT IS PUBLISHED AS IT IS IN MEMORY
	;; [ shs ]	== SHEETS (LIST)

	(defun FindPlotStyle ( nam / str pos lst )
		(if (setq str (getenv "PrinterStyleSheetDir"))
			(progn
				(while (setq pos (vl-string-search ";" str))
					(setq lst (cons (substr str 1 pos) lst) str (substr str (+ pos 2)))
				)
				(setq lst (reverse (cons str lst)))
				(vl-some '(lambda ( d ) (if (/= d "") (findfile (strcat (vl-string-right-trim "\\" d) "\\" nam)))) lst)
			)
		)
	)
	;; RETURNS: FULL PATH OF A PLOT STYLE IN THE PLOT STYLE SEARCH FOLDERS (STRING), NIL IF NOT FOUND
	;; [ nam ]	== PLOT STYLE FILE NAME, EX. "ANS - STRUC - QC.ctb" (STRING)

	(defun TargetStyle ( ctb / bas dsc isq new )
		(setq bas (cond ((vl-filename-base ctb)) ("")))
		(if
			(and
				(wcmatch (strcase ctb) "ANS - *.CTB")
				(setq
					dsc (substr bas 7) ;; TEXT AFTER "ANS - "
					isq (wcmatch (strcase dsc) (strcat "*" (strcase sfx)))
					dsc (if isq (substr dsc 1 (- (strlen dsc) (strlen sfx))) dsc)
				)
				(/= dsc "")
				(not (wcmatch dsc "* *,*-*")) ;; ONE WORD DISCIPLINE ONLY: "STRUC", "ELECT", "CIVIL"
			)
			(cond
				((eq qc isq) t) ;; ALREADY THE RIGHT STYLE
				((FindPlotStyle (setq new (strcat "ANS - " dsc (if qc sfx "") ".ctb"))) new)
			)
		)
	)
	;; DECIDES WHICH PLOT STYLE A LAYOUT NEEDS FOR THIS PUBLISH. ONLY "ANS - [DISC].ctb" <-> "ANS - [DISC] - QC.ctb" ARE SWITCHED
	;; RETURNS: PLOT STYLE NAME TO SWITCH TO (STRING), T IF ALREADY CORRECT, NIL IF NON-STANDARD OR THE OTHER STYLE IS MISSING
	;; [ ctb ]	== LAYOUT'S CURRENT PLOT STYLE NAME (STRING)

	(defun BuildSetups ( shs / dbx pcs doc lay ctb new pcf idx out skp )
		(setq
			dbx (NewDBX)
			pcs (if dbx (vla-get-plotconfigurations dbx))
			idx 0
		)
		(foreach dwg (if dbx (vl-sort (std:Unique (mapcar 'car shs)) '<))
			(setq doc
				(cond
					((FindOpenDoc dwg))
					((and (setq doc (NewDBX)) (not (vl-catch-all-error-p (vl-catch-all-apply 'vla-open (list doc dwg))))) doc)
				)
			)
			(foreach sht (vl-remove-if-not '(lambda ( s ) (= (car s) dwg)) shs)
				(cond
					((not doc)
						(setq skp (cons (caddr sht) skp)) ;; DRAWING COULD NOT BE READ (LOCKED / MISSING)
					)
					((not (setq lay (std:ReturnCollectionItem (vla-get-layouts doc) (cadr sht))))
						(setq skp (cons (caddr sht) skp))
					)
					((not (setq new (TargetStyle (setq ctb (vla-get-stylesheet lay)))))
						(if qc (setq skp (cons (strcat (caddr sht) " (" (if (= ctb "") "no plot style" ctb) ")") skp)))
					)
					((/= new t)
						(setq pcf (vla-add pcs (strcat "ANSPB-" (itoa (setq idx (1+ idx)))) :vlax-false)) ;; PAPER SPACE PAGE SETUP
						(if (vl-catch-all-error-p (vl-catch-all-apply 'vla-copyfrom (list pcf lay)))
							(setq skp (cons (caddr sht) skp))
							(progn
								(vl-catch-all-apply 'vla-put-name (list pcf (strcat "ANSPB-" (itoa idx))))
								(vla-put-stylesheet pcf new) ;; ONLY THE PLOT STYLE CHANGES
								(setq out (cons (cons sht (vla-get-name pcf)) out))
							)
						)
					)
				)
			)
			(if (and doc (member doc dbs)) ;; RELEASE READ-ONLY COPIES BEFORE -PUBLISH OPENS THE DRAWINGS
				(progn (std:ObjectRelease (list doc)) (setq dbs (vl-remove doc dbs)))
			)
		)
		(if skp
			(princ
				(strcat "\nNote: " (itoa (length skp)) " sheet(s) published with their own plot style:"
					(apply 'strcat (mapcar '(lambda ( s ) (strcat "\n  - " s)) (reverse skp)))
				)
			)
		)
		(if out
			(progn
				(vla-saveas dbx (setq stp (vl-filename-mktemp "ANSPB" nil ".dwg")))
				(mapcar '(lambda ( p ) (cons (car p) (strcat (cdr p) "|" stp))) out)
			)
		)
	)
	;; COPIES EACH SHEET'S PLOT SETTINGS INTO A TEMPORARY PAGE SETUP WITH ONLY THE PLOT STYLE CHANGED
	;; DRAWINGS THAT ARE NOT OPEN ARE READ WITH OBJECTDBX AND NEVER SAVED. SKIPPED SHEETS ARE LISTED IN A NOTE
	;; RETURNS: (( <SHEET> . "<PAGE SETUP>|<TEMP .DWG>" ) ...) FOR SHEETS THAT NEED A DIFFERENT PLOT STYLE (LIST)
	;; [ shs ]	== SHEETS (LIST)

	(defun WriteDSD ( fil / pth des )
		(setq pth (vl-filename-mktemp "ANSPB" nil ".dsd"))
		(if (setq des (open pth "w"))
			(progn
				(foreach str (list "[DWF6Version]" "Ver=1" "[DWF6MinorVersion]" "MinorVer=1")
					(write-line str des)
				)
				(mapcar
					'(lambda ( sht nam )
						(write-line (strcat "[DWF6Sheet:" nam "]") des)
						(write-line (strcat "DWG=" (car sht)) des)
						(write-line (strcat "Layout=" (cadr sht)) des)
						(write-line (strcat "Setup=" (cond ((cdr (assoc sht stm))) (""))) des) ;; BLANK = LAYOUT'S OWN SETTINGS
						(write-line (strcat "OriginalSheetPath=" (car sht)) des)
						(write-line "Has Plot Port=0" des)
						(write-line "Has3DDWF=0" des)
					)
					(cdr fil)
					(SheetNames (cdr fil) (car fil))
				)
				(foreach str
					(list
						"[Target]"
						(if mlt "Type=5" "Type=6") ;; 5 = ONE PDF PER SHEET, 6 = SINGLE MULTI-SHEET PDF
						(strcat "DWF=" dir (car fil) ".pdf")
						(strcat "OUT=" dir)
						"PWD="
					)
					(write-line str des)
				)
				(close des)
				pth
			)
		)
	)
	;; WRITES A TEMPORARY .DSD (PUBLISH LIST) FOR ONE OUTPUT FILE ENTRY
	;; RETURNS: .DSD PATH (STRING), NIL IF IT COULD NOT BE WRITTEN
	;; [ fil ]	== OUTPUT FILE ENTRY: ( <FILE NAME> <SHEET> ... ) (LIST)

	;;;MAIN;;;
	(setq
		dir (if (= (substr dir (strlen dir)) "\\") dir (strcat dir "\\"))
		sfx (ANSPB:Config 'QCSFX)
		tgt (apply 'append (mapcar 'Targets fls))
		lck (vl-remove-if-not 'std:IsFileLocked tgt) ;; PDFS OPEN IN ANOTHER PROGRAM
	)
	(cond
		(lck
			(alert
				(strcat "These PDFs are open in another program. Close them and publish again:\n"
					(apply 'strcat (mapcar '(lambda ( p ) (strcat "\n" (vl-filename-base p) ".pdf")) lck))
				)
			)
		)
		((and
				(setq uns (UnsavedDrawings (apply 'append (mapcar 'cdr fls))))
				(not
					(ANSPB:Confirm
						(strcat
							"These drawings have unsaved changes. The PDF will use their last saved version:\n"
							(apply 'strcat (mapcar '(lambda ( n ) (strcat "\n" n)) uns))
							"\n\nContinue without saving?"
						)
						nil
					)
				)
			)
			(princ "\nPublish cancelled. Save the drawings listed and publish again.")
		)
		((and
				(vl-some 'findfile tgt)
				(not (ANSPB:Confirm (strcat "PDF(s) already exist in:\n" dir "\n\nOverwrite?") nil))
			)
			(princ "\nPublish cancelled.")
		)
		( t
			(setq stm (BuildSetups (apply 'append (mapcar 'cdr fls))))
			(setq svr (std:SetVariables (list (cons "FILEDIA" 0) (cons "CMDECHO" 0) (cons "BACKGROUNDPLOT" 0))))
			;; BACKGROUNDPLOT IS ALREADY 0 FROM Load:SetSystemVariables, FORCED HERE IN CASE A USER CHANGED IT
			;; FOREGROUND PUBLISHING IS REQUIRED SO THE TEMPORARY PAGE SETUP FILE IS NOT DELETED BEFORE PLOTTING FINISHES

			(foreach fil fls
				(if (setq dsd (WriteDSD fil))
					(progn
						(command "_.-PUBLISH" dsd)
						(while (> (getvar "CMDACTIVE") 0) (command ""))
						(vl-file-delete dsd)
						(setq dsd nil)
					)
					(princ (strcat "\nUnable to write the publish list for \"" (car fil) "\"."))
				)
			)
			(Restore)

			(setq mde (vl-remove-if-not 'findfile tgt))
			(princ (strcat "\nPublished " (itoa (length mde)) " of " (itoa (length tgt)) " PDF(s) to: " dir))
			(if (and opn mde)
				(startapp "explorer" (strcat "\"" (vl-string-right-trim "\\" dir) "\""))
			)
		)
	)
	(princ)
)
;; PUBLISHES PDFS: CHECKS LOCKED / EXISTING / UNSAVED FILES, SETS QC OR NORMAL PLOT STYLES THROUGH TEMPORARY PAGE SETUPS,
;; RUNS -PUBLISH ONCE PER OUTPUT FILE, THEN RESTORES SETTINGS AND REMOVES TEMPORARY FILES. NO DRAWING IS MODIFIED
;; RETURNS: NOTHING USEFUL (PRINTS A SUMMARY)
;; [ dir ]	== OUTPUT FOLDER (STRING)
;; [ fls ]	== OUTPUT FILES: (( <FILE NAME> <SHEET> ... ) ...), ONE ENTRY PER PDF (LIST)
;; [ mlt ]	== T TO PUBLISH EACH SHEET AS ITS OWN PDF, NIL FOR ONE PDF PER ENTRY (T / NIL)
;; [ opn ]	== T TO OPEN THE OUTPUT FOLDER WHEN FINISHED (T / NIL)
;; [ qc ]	== T FOR QC PLOT STYLES ("ANS - [DISC] - QC.ctb"), NIL FOR DELIVERABLE ("ANS - [DISC].ctb") (T / NIL)



;;; ANSQPB - QUICK PUBLISH ;;;

(defun ANSQPB:Main
	(
		/
		;Functions
		*error*
		;Variables
		typ qc ctx shs ssm src out dir vrv nam
	)

	(defun *error* ( msg )
		(if (not (member (strcase msg t) (list "function cancelled" "quit / exit abort")))
			(vl-bt)
		)
		(prompt (strcat "\nError: " msg))
		(princ)
	)
	;; ERROR HANDLER: CLEANS UP, PRINTS THE ERROR AND A BACKTRACE (EXCEPT WHEN THE USER CANCELLED)
	;; [ msg ]	== ERROR MESSAGE FROM AUTOCAD (STRING)

	(if (ANSPB:Ready)
		(progn
			(initget "QC Deliverable")
			(setq
				typ (cond ((getkword "\nPublish type [QC/Deliverable] <QC>: ")) ("QC"))
				qc  (= typ "QC")
				ctx (ANSPB:GetContext)
				shs (ANSPB:GetSheets ctx)
				ssm (cadr shs)
				ctx (if ssm (ANSPB:ApplySheetSetProps ctx (cadddr ssm)) ctx) ;; SHEET SET VALUES WIN WHEN PUBLISHING A SET
				src (vl-remove-if-not 'cadddr (if ssm (caddr ssm) (car shs))) ;; ONLY SHEETS FLAGGED "INCLUDE FOR PUBLISH"
			)
			(if (null src)
				(princ "\nNo layouts found to publish.")
				(progn
					(setq
						out (ANSPB:OutputDir ctx qc (ANSPB:Config 'REVIEW) (ANSPB:Ctx 'PHASE ctx))
						dir
							(if (and (= (ANSPB:Config 'QUICK) "STANDARD") (ANSPB:EnsureDir (cdr out)))
								(cdr out)
								(getvar "DWGPREFIX")
							)
						vrv (if qc (ANSPB:NextQCVersion dir (ANSPB:Ctx 'SCOPE ctx)) (ANSPB:Ctx 'REV ctx))
						nam (ANSPB:BuildFileName ctx qc (ANSPB:Ctx 'SCOPE ctx) (ANSPB:Ctx 'PHASE ctx) vrv)
					)
					(princ
						(strcat
							"\n" typ " publish: " (itoa (length src)) " sheet(s) from "
							(if ssm (strcat "sheet set \"" (cadr ssm) "\"") "the current drawing")
							(if (ANSPB:Ctx 'PHASE ctx) "" "\nNote: \"Design Phase\" property is not set or not recognized.")
							(if (and (= (ANSPB:Config 'QUICK) "STANDARD") (/= dir (cdr out)))
								(strcat "\nNote: standard folder not found" (if (car out) (strcat " (" (car out) ")") "") ", using the drawing folder.")
								""
							)
							"\nOutput: " dir nam ".pdf"
						)
					)
					(ANSPB:Publish dir (list (cons nam src)) nil (ANSPB:Config 'OPENLOC) qc)
				)
			)
		)
	)
	(princ)
)
;; QUICK PUBLISH: ASKS QC / DELIVERABLE, DERIVES EVERYTHING ELSE, PUBLISHES THE SHEET SET (OR THIS DRAWING'S LAYOUTS) AS ONE PDF
;; ONLY SHEETS FLAGGED "INCLUDE FOR PUBLISH" ARE USED. OUTPUT GOES TO THE STANDARD FOLDER, ELSE THE DRAWING FOLDER
;; NO ARGUMENTS



;;; ANSPB - DIALOG PUBLISH ;;;

(defun ANSPB:Main
	(
		/
		;Functions
		*error*
		;DCL Functions
		DCL:FillList DCL:FillSheets DCL:FillFiles DCL:Selected DCL:SelectAll DCL:SelectIncluded DCL:SetSource DCL:SetContext DCL:Refresh
		DCL:Wrap DCL:FillLines DCL:ShowNotes DCL:NoteDetails
		DCL:Browse DCL:DrawingFolder DCL:Reset DCL:AddFile DCL:ClearFiles DCL:Individual DCL:RunDialogChecks
		;DCL (Global Variables)
		ttl dcl tmp des dch rtn
		aDir aNam aVer vDir vNam vVer	;; AUTO FLAGS / LAST AUTO VALUES (DIRECTORY, NAME, VERSION) [a = AUTO FLAG, v = LAST AUTO VALUE]
		;Variables
		ctx cxd cxs shs ssm src avl fls phl	;; ctx = CONTEXT IN USE, cxd = FROM THE DRAWING, cxs = WITH SHEET SET VALUES
		oDir oFls oMlt oOpn oQC			;; DIALOG RESULTS [o = OUTPUT]
		ssn fdn nts						;; DIALOG MESSAGES: SHEET SET NOTE, FOLDER NOTE, FULL TEXT FOR "Details..."
	)

	(defun *error* ( msg )
		(if (and dch (< 0 dch)) (unload_dialog dch))
		(if (and (eq (type des) 'FILE)) (close des))
		(if (and tmp (findfile tmp)) (vl-file-delete tmp))
		(if (not (member (strcase msg t) (list "function cancelled" "quit / exit abort")))
			(vl-bt)
		)
		(prompt (strcat "\nError: " msg))
		(princ)
	)
	;; ERROR HANDLER: CLEANS UP, PRINTS THE ERROR AND A BACKTRACE (EXCEPT WHEN THE USER CANCELLED)
	;; [ msg ]	== ERROR MESSAGE FROM AUTOCAD (STRING)


	(setq ttl "ANSPB")
	(setq dcl
		(list
			"// Temporary DCL file;"
			(strcat ttl " : dialog {")
			"	label = \"ANS Project Publish\";"
			"	: boxed_column {"
			"		label = \"Project\";"
			"		: text { key = \"inf1\"; width = 100; }"
			"		: text { key = \"inf2\"; width = 100; }"
			"	}"
			"	: boxed_column {"
			"		label = \"Messages\";"
			"		: text { key = \"msg1\"; width = 100; }"
			"		: text { key = \"msg2\"; width = 100; }"
			"		: text { key = \"msg3\"; width = 100; }"
			"		: button { label = \"Details...\"; key = \"msgall\"; fixed_width = true; alignment = right; }"
			"	}"
			"	: row {"
			"		: column {"
			"			: boxed_radio_row {"
			"				label = \"Publish Type\";"
			"				key = \"typ\";"
			"				: radio_button { label = \"QC (highlights plot in color)\"; key = \"QC\"; }"
			"				: radio_button { label = \"Deliverable\"; key = \"DLV\"; }"
			"			}"
			"			: boxed_column {"
			"				label = \"Project Data\";"
			"				: popup_list { label = \"Design Phase:\"; key = \"phs\"; edit_width = 14; fixed_width = true; }"
			"				: boxed_radio_row {"
			"					label = \"Design Scope\";"
			"					key = \"scp\";"
			"					: radio_button { label = \"Construction (CD)\"; key = \"CD\"; }"
			"					: radio_button { label = \"As-Built (AB)\"; key = \"AB\"; }"
			"					: radio_button { label = \"Exhibit (EXH)\"; key = \"EXH\"; }"
			"				}"
			"				: row {"
			"					: edit_box { label = \"QC Version:\"; key = \"ver\"; edit_width = 6; edit_limit = 6; fixed_width = true; }"
			"					: radio_row {"
			"						key = \"rvw\";"
			"						: radio_button { label = \"Internal Review\"; key = \"INT\"; }"
			"						: radio_button { label = \"Client Review\"; key = \"CLT\"; }"
			"					}"
			"				}"
			"				: edit_box { label = \"Deliverable Revision:\"; key = \"rev\"; edit_width = 8; edit_limit = 10; fixed_width = true; }"
			"			}"
			"			: boxed_column {"
			"				label = \"Output\";"
			"				: edit_box { label = \"Folder:\"; key = \"dir\"; edit_width = 52; }"
			"				: row {"
			"					: button { label = \"Browse...\"; key = \"brws\"; fixed_width = true; }"
			"					: button { label = \"Drawing Folder\"; key = \"dwgdir\"; fixed_width = true; }"
			"					: button { label = \"Reset to Standard\"; key = \"reset\"; fixed_width = true; }"
			"				}"
			"				: edit_box { label = \"File name:\"; key = \"fnm\"; edit_width = 52; }"
			"				: row {"
			"					: toggle { label = \"Publish each sheet as a separate PDF\"; key = \"mlt\"; }"
			"					: toggle { label = \"Open folder when done\"; key = \"opn\"; }"
			"				}"
			"			}"
			"		}"
			"		: boxed_column {"
			"			label = \"Sheets\";"
			"			: radio_row {"
			"				key = \"src\";"
			"				: radio_button { label = \"Current drawing\"; key = \"DWG\"; }"
			"				: radio_button { label = \"Sheet set\"; key = \"SSM\"; }"
			"			}"
			"			: list_box { label = \"Sheets to publish:\"; key = \"shts\"; multiple_select = true; width = 44; height = 14; }"
			"			: row {"
			"				: button { label = \"Select All\"; key = \"selall\"; }"
			"				: button { label = \"Add Selection as File\"; key = \"add\"; }"
			"			}"
			"			: list_box { label = \"Separate output files (optional):\"; key = \"fls\"; width = 44; height = 5; }"
			"			: button { label = \"Clear Files\"; key = \"clr\"; fixed_width = true; alignment = centered; }"
			"		}"
			"	}"
			"	errtile;"
			"	ok_cancel;"
			"}"
		)
	)

	(if (ANSPB:Ready)
		(progn
			;; GATHER EVERYTHING BEFORE THE DIALOG OPENS
			(setq
				cxd (ANSPB:GetContext)
				shs (ANSPB:GetSheets cxd)
				ssm (cadr shs)
				cxs (if ssm (ANSPB:ApplySheetSetProps cxd (cadddr ssm)))
				ctx cxd
				phl (cons nil (ANSPB:Config 'PHASES)) ;; INDEX 0 = "(not set)"
			)
			(if
				(and
					(setq tmp (vl-filename-mktemp "ANSPB" nil ".dcl"))
					(setq des (open tmp "w"))
					(foreach line dcl (write-line line des))
					(not (setq des (close des)))
					(> (setq dch (load_dialog tmp)) 0)
					(new_dialog ttl dch)
				)
				(progn
					;; ONLY LOAD FUNCTIONS FOR DIALOG CONTROLS IF DIALOG BOX CAN BE CREATED
					(defun DCL:FillList ( key lst / )
						(start_list key)
						(foreach itm lst (add_list itm))
						(end_list)
					)
					;; FILLS A LIST BOX OR POPUP LIST
					;; [ key ]	== TILE KEY (STRING)
					;; [ lst ]	== ITEMS TO SHOW (LIST OF STRINGS)

					(defun DCL:FillSheets ( / )
						(DCL:FillList "shts" (mapcar '(lambda ( s ) (if (cadddr s) (caddr s) (strcat (caddr s) "  (not in publish list)"))) avl))
					)
					;; FILLS THE SHEET LIST FROM 'avl', MARKING SHEETS WITH "INCLUDE FOR PUBLISH" OFF AS "(not in publish list)"
					;; NO ARGUMENTS

					(defun DCL:FillFiles ( / )
						(DCL:FillList "fls" (mapcar '(lambda ( f ) (strcat (car f) ".pdf  [" (itoa (length (cdr f))) " sheets]")) fls))
					)
					;; FILLS THE SEPARATE OUTPUT FILES LIST FROM 'fls', EX. "PACKAGE A.pdf  [3 sheets]"
					;; NO ARGUMENTS

					(defun DCL:Selected ( / str )
						(if (/= (setq str (get_tile "shts")) "")
							(mapcar '(lambda ( i ) (nth i avl)) (read (strcat "(" str ")")))
						)
					)
					;; RETURNS: SHEETS CURRENTLY SELECTED IN THE SHEET LIST (LIST), NIL IF NONE
					;; NO ARGUMENTS

					(defun DCL:SelectAll ( / idx str )
						(setq idx -1 str "")
						(foreach sht avl (setq str (strcat str " " (itoa (setq idx (1+ idx))))))
						(set_tile "shts" (vl-string-trim " " str))
					)
					;; SELECTS EVERY SHEET IN THE SHEET LIST
					;; NO ARGUMENTS

					(defun DCL:SelectIncluded ( / idx str )
						(setq idx -1 str "")
						(foreach sht avl
							(setq idx (1+ idx))
							(if (cadddr sht) (setq str (strcat str " " (itoa idx))))
						)
						(set_tile "shts" (vl-string-trim " " str))
					)
					;; SELECTS ONLY SHEETS FLAGGED "INCLUDE FOR PUBLISH" (THE DEFAULT SELECTION)
					;; NO ARGUMENTS

					(defun DCL:SetSource ( / )
						(setq
							src (if (= (get_tile "src") "SSM") (caddr ssm) (car shs))
							avl src
							fls nil
						)
						(DCL:FillSheets)
						(DCL:FillFiles)
						(DCL:SelectIncluded)
						(DCL:SetContext)
					)
					;; LOADS SHEETS FROM THE CURRENT DRAWING OR THE SHEET SET (PER THE SHEETS RADIO BUTTONS), CLEARS OUTPUT FILES, UPDATES PROJECT VALUES
					;; NO ARGUMENTS

					(defun DCL:Wrap ( str / wid pos brk out )
						(setq wid (ANSPB:Config 'DCLWRAP))
						(while (> (strlen str) wid)
							(setq pos wid brk nil)
							(while (and (not brk) (> pos (/ wid 2)))
								(if (member (substr str pos 1) (list " " "\\")) (setq brk pos) (setq pos (1- pos)))
							)
							(if (not brk) (setq brk wid)) ;; NO SPACE OR "\\" NEAR THE END: HARD BREAK
							(setq
								out (cons (vl-string-right-trim " " (substr str 1 brk)) out)
								str (vl-string-left-trim " " (substr str (1+ brk)))
							)
						)
						(reverse (cons str out))
					)
					;; SPLITS TEXT INTO LINES OF AT MOST (ANSPB:Config 'DCLWRAP) CHARACTERS, BREAKING AFTER A SPACE OR "\" SO PATHS WRAP CLEANLY
					;; RETURNS: LINES (LIST OF STRINGS)
					;; [ str ]	== TEXT TO WRAP (STRING)

					(defun DCL:FillLines ( keys lns / )
						(foreach key keys
							(set_tile key
								(cond
									((null lns) "")
									((and (cdr lns) (equal key (last keys))) (strcat (car lns) " ...")) ;; MORE LINES THAN TILES
									( t (car lns))
								)
							)
							(setq lns (cdr lns))
						)
					)
					;; WRITES LINES INTO TEXT TILES, THE LAST TILE ENDS WITH "..." WHEN THERE ARE MORE LINES THAN TILES
					;; [ keys ]	== TEXT TILE KEYS, TOP TO BOTTOM (LIST OF STRINGS)
					;; [ lns ]		== LINES TO SHOW (LIST OF STRINGS)

					(defun DCL:ShowNotes ( / lst )
						(setq
							lst (vl-remove nil (list ssn fdn))
							nts (if lst (substr (apply 'strcat (mapcar '(lambda ( n ) (strcat "\n\n" n)) lst)) 3))
						)
						(DCL:FillLines
							(mapcar '(lambda ( i ) (strcat "msg" i)) (std:CountList (ANSPB:Config 'DCLLINES))) ;; ("msg1" "msg2" "msg3")
							(apply 'append (mapcar 'DCL:Wrap lst))
						)
						(mode_tile "msgall" (if nts 0 1))
					)
					;; SHOWS THE SHEET SET NOTE ('ssn') AND OUTPUT FOLDER NOTE ('fdn') IN THE MESSAGES BOX, WRAPPED TO FIT ANY SCREEN
					;; STORES THE FULL TEXT IN 'nts' FOR "Details..." AND ENABLES THAT BUTTON ONLY WHEN THERE IS A MESSAGE
					;; NO ARGUMENTS

					(defun DCL:NoteDetails ( / )
						(if nts (alert nts)) ;; ALERT BOXES WRAP AND SIZE THEMSELVES
					)
					;; SHOWS THE FULL MESSAGE TEXT IN AN ALERT BOX (ALERT BOXES WRAP AND SIZE THEMSELVES)
					;; NO ARGUMENTS

					(defun DCL:SetContext ( / )
						(setq ctx (if (and cxs (= (get_tile "src") "SSM")) cxs cxd))
						(DCL:FillLines
							(list "inf1" "inf2")
							(append
								(DCL:Wrap
									(strcat
										"Client: " (if (= (ANSPB:Ctx 'CLIENT ctx) "") "<unknown>" (ANSPB:Ctx 'CLIENT ctx))
										"     Project: " (ANSPB:Ctx 'PROJECT ctx)
										"     Discipline: " (if (= (ANSPB:Ctx 'DISC ctx) "") "<unknown>" (ANSPB:Ctx 'DISC ctx))
										"     Phase from: " (cond ((ANSPB:Ctx 'PHASERAW ctx)) ("<not set>"))
									)
								)
								(if ssm (list (strcat "Sheet set: " (cadr ssm))))
							)
						)
						(setq ssn (if (not ssm) (caddr shs))) ;; WHY NO SHEET SET IS USED
						(set_tile "scp" (ANSPB:Ctx 'SCOPE ctx))
						(set_tile "phs"
							(itoa
								(if (ANSPB:Ctx 'PHASE ctx)
									(1+ (vl-position (car (ANSPB:Ctx 'PHASE ctx)) (mapcar 'car (cdr phl))))
									0
								)
							)
						)
						(set_tile "rev" (ANSPB:Ctx 'REV ctx))
						(DCL:Refresh)
					)
					;; PICKS THE PROJECT CONTEXT FOR THE CHOSEN SOURCE (SHEET SET VALUES ONLY WHEN PUBLISHING THE SHEET SET)
					;; AND SHOWS IT: PROJECT BOX, DESIGN SCOPE, PHASE, REVISION, THEN REFRESHES DERIVED FIELDS
					;; NO ARGUMENTS

					(defun DCL:Refresh ( / qc phs scp out )
						(setq
							qc  (= (get_tile "typ") "QC")
							phs (nth (atoi (get_tile "phs")) phl)
							scp (get_tile "scp")
						)
						(mode_tile "ver" (if qc 0 1))
						(mode_tile "rvw" (if qc 0 1))
						(mode_tile "rev" (if qc 1 0))
						(if aDir
							(progn
								(setq out (ANSPB:OutputDir ctx qc (get_tile "rvw") phs))
								(setq fdn
									(cond
										((cdr out) nil)
										((car out) (strcat "Standard folder not found, using the drawing folder: " (car out)))
										( t "Discipline folder could not be found from the drawing location, using the drawing folder.")
									)
								)
								(set_tile "dir" (setq vDir (cond ((cdr out)) ((getvar "DWGPREFIX")))))
							)
							(setq fdn nil) ;; FOLDER CHOSEN BY THE USER - NO FOLDER NOTE
						)
						(if (and qc aVer)
							(set_tile "ver" (setq vVer (ANSPB:NextQCVersion (get_tile "dir") scp)))
						)
						(if aNam
							(set_tile "fnm" (setq vNam (ANSPB:BuildFileName ctx qc scp phs (strcase (get_tile (if qc "ver" "rev"))))))
						)
						(DCL:ShowNotes)
					)
					;; RE-DERIVES THE OUTPUT FOLDER, QC VERSION AND FILE NAME FROM THE CURRENT DIALOG CHOICES
					;; FIELDS THE USER EDITED ('aDir' 'aVer' 'aNam' OFF) ARE LEFT ALONE UNTIL "Reset to Standard"
					;; NO ARGUMENTS

					(defun DCL:Browse ( / pth )
						(if (setq pth (wsh:ReturnFolder "Select output folder" 512 0)) ;; 512 = NO "NEW FOLDER" BUTTON
							(progn
								(set_tile "dir" (strcat (vl-string-right-trim "\\" pth) "\\"))
								(setq aDir nil)
								(DCL:Refresh)
							)
						)
					)
					;; LETS THE USER PICK THE OUTPUT FOLDER (wsh:ReturnFolder), THEN STOPS AUTO-FILLING THE FOLDER
					;; NO ARGUMENTS

					(defun DCL:DrawingFolder ( / )
						(set_tile "dir" (getvar "DWGPREFIX"))
						(setq aDir nil fdn nil)
						(DCL:Refresh)
					)
					;; SETS THE OUTPUT FOLDER TO THE DRAWING FOLDER, THEN STOPS AUTO-FILLING THE FOLDER
					;; NO ARGUMENTS

					(defun DCL:Reset ( / )
						(setq aDir t aNam t aVer t)
						(set_tile "error" "")
						(DCL:Refresh)
					)
					;; TURNS AUTO-FILL BACK ON FOR THE FOLDER, VERSION AND FILE NAME AND RE-DERIVES THEM
					;; NO ARGUMENTS

					(defun DCL:AddFile ( / nam sel )
						(setq
							nam (ANSPB:CleanName (get_tile "fnm"))
							sel (DCL:Selected)
						)
						(cond
							((= nam "")
								(set_tile "error" "Error: File name cannot be blank.")
							)
							((null sel)
								(set_tile "error" "Error: Select the sheets to add to this file.")
							)
							((vl-some '(lambda ( f ) (= (strcase (car f)) (strcase nam))) fls)
								(set_tile "error" "Error: Duplicate file name. Change the file name or clear the file list.")
							)
							( t
								(set_tile "error" "")
								(setq
									fls (append fls (list (cons nam sel)))
									avl (vl-remove-if '(lambda ( s ) (member s sel)) avl)
								)
								(DCL:FillSheets)
								(DCL:FillFiles)
							)
						)
					)
					;; GROUPS THE SELECTED SHEETS INTO A SEPARATE OUTPUT FILE NAMED FROM THE FILE NAME BOX, REMOVES THEM FROM THE SHEET LIST
					;; NO ARGUMENTS

					(defun DCL:ClearFiles ( / )
						(set_tile "error" "")
						(setq fls nil avl src)
						(DCL:FillSheets)
						(DCL:FillFiles)
						(DCL:SelectIncluded)
					)
					;; REMOVES ALL SEPARATE OUTPUT FILES AND PUTS THEIR SHEETS BACK IN THE SHEET LIST
					;; NO ARGUMENTS

					(defun DCL:Individual ( / flg )
						(if (setq flg (= (get_tile "mlt") "1")) (DCL:ClearFiles))
						(foreach key (list "add" "fls" "clr")
							(mode_tile key (if flg 1 0))
						)
					)
					;; "PUBLISH EACH SHEET AS A SEPARATE PDF" TOGGLE: CLEARS AND DISABLES SEPARATE OUTPUT FILES WHILE IT IS ON
					;; NO ARGUMENTS

					(defun DCL:RunDialogChecks ( / dir nam qc vsn rev sel )
						(setq
							dir (vl-string-trim " " (get_tile "dir"))
							dir (if (and (/= dir "") (/= (substr dir (strlen dir)) "\\")) (strcat dir "\\") dir)
							nam (ANSPB:CleanName (get_tile "fnm"))
							qc  (= (get_tile "typ") "QC")
							vsn (strcase (vl-string-trim " " (get_tile "ver")))
							rev (vl-string-trim " " (get_tile "rev"))
							sel (DCL:Selected)
						)
						(cond
							((not (ANSPB:EnsureDir dir))
								(set_tile "error" "Error: Invalid output directory.")
							)
							((and (null fls) (= nam ""))
								(set_tile "error" "Error: File name cannot be blank.")
							)
							((and qc (not (wcmatch vsn "V#,V##,V###,V#@,V##@,V###@")))
								(set_tile "error" "Error: QC version must look like V0, V12 or V3A.")
							)
							((and (not qc) (= rev ""))
								(set_tile "error" "Error: Enter a deliverable revision.")
							)
							((and (null fls) (null sel))
								(set_tile "error" "Error: No sheets selected.")
							)
							((and fls avl
									(not
										(ANSPB:Confirm
											(strcat (itoa (length avl)) " sheet(s) are not assigned to a file and will not be published. Continue?")
											t
										)
									)
								)
								nil
							)
							( t
								(setq
									oDir dir
									oQC  qc
									oMlt (= (get_tile "mlt") "1")
									oOpn (= (get_tile "opn") "1")
									oFls (if fls fls (list (cons nam sel)))
								)
								(done_dialog 1)
							)
						)
					)
					;; OK BUTTON: VALIDATES FOLDER, FILE NAME, VERSION / REVISION AND SHEETS, SHOWS AN ERROR IN THE DIALOG IF ANY ARE WRONG
					;; OTHERWISE STORES THE RESULTS IN 'oDir' 'oFls' 'oMlt' 'oOpn' 'oQC' AND CLOSES THE DIALOG
					;; NO ARGUMENTS

					;;;INITIALIZE;;;
					(setq aDir t aNam t aVer t)
					(set_tile "typ" "QC")
					(set_tile "rvw" (ANSPB:Config 'REVIEW))
					(DCL:FillList "phs" (mapcar '(lambda ( p ) (if p (car p) "(not set)")) phl))
					(set_tile "opn" (if (ANSPB:Config 'OPENLOC) "1" "0"))
					(set_tile "mlt" "0")
					(set_tile "src" (if ssm "SSM" "DWG"))
					(mode_tile "SSM" (if ssm 0 1))
					(DCL:SetSource)
					(DCL:Refresh)

					;;;ACTIONS;;;
					(foreach key (list "typ" "scp" "rvw" "phs" "rev")
						(action_tile key "(DCL:Refresh)")
					)
					(action_tile "dir"    "(progn (if (/= $value vDir) (setq aDir nil)) (DCL:Refresh))")
					(action_tile "ver"    "(progn (if (/= (strcase $value) vVer) (setq aVer nil)) (DCL:Refresh))")
					(action_tile "fnm"    "(if (/= $value vNam) (setq aNam nil))")
					(action_tile "brws"   "(DCL:Browse)")
					(action_tile "dwgdir" "(DCL:DrawingFolder)")
					(action_tile "reset"  "(DCL:Reset)")
					(action_tile "msgall" "(DCL:NoteDetails)")
					(action_tile "src"    "(DCL:SetSource)")
					(action_tile "selall" "(DCL:SelectAll)")
					(action_tile "add"    "(DCL:AddFile)")
					(action_tile "clr"    "(DCL:ClearFiles)")
					(action_tile "mlt"    "(DCL:Individual)")
					(action_tile "accept" "(DCL:RunDialogChecks)")
					(action_tile "cancel" "(done_dialog 0)")

					(setq rtn (start_dialog))
					(unload_dialog dch)
					(setq dch nil)
				)
				(prompt "\nError loading dialog box.")
			)
			(if (and tmp (findfile tmp)) (vl-file-delete tmp))

			(if (= rtn 1)
				(ANSPB:Publish oDir oFls oMlt oOpn oQC) ;; PUBLISH AFTER THE DIALOG IS CLOSED
			)
		)
	)
	(princ)
)
;; DIALOG PUBLISH: SHOWS ALL DERIVED VALUES PRE-FILLED, LETS THE USER CHANGE THEM, THEN PUBLISHES AFTER THE DIALOG CLOSES
;; NO ARGUMENTS


;; DISCRIPTION LOGGER
;(Load:DescriptionLog "ANSPB" "Publish project to PDF with dialog (QC / Deliverable, sheet sets).")
;(Load:DescriptionLog "ANSQPB" "Quick publish project to PDF (only asks QC / Deliverable).")
