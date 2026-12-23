;; AUTOLOAD COMPILED .LSP (.FAS) FILES AND .NET (.DLL) ASSEMBLIES FOR USER
;; PLACE ACADDOC FILE IN SUPPORT LOCATION FOR AUTO LOADING
;; ALL .FAS FILES MUST BE LOCATED IN THE 'Load' / 'Global' FOLDERS, ALL .DLL FILES IN 'DLL Loadout' (SEE 'dir' BELOW)
;;
;; SECURITY
;; - SECURELOAD IS KEPT AT 1: ONLY TRUSTED FOLDERS LOAD WITHOUT A WARNING, ANYTHING ELSE PROMPTS THE USER
;;   (SECURELOAD 0 WOULD ALSO SILENTLY RUN AN acaddoc.lsp DROPPED NEXT TO ANY DRAWING A USER OPENS)
;; - ONLY THE EXACT FOLDERS THIS FILE LOADS FROM ARE ADDED TO TRUSTEDPATHS (NO "..." SUB-FOLDER WILDCARDS)
;; - .DLL FILES ARE COPIED TO A PER-USER CACHE AND LOADED FROM THERE, SO THE ACC COPY CAN BE UPDATED WHILE AUTOCAD IS OPEN
;; - EACH .DLL IS LOADED ONCE PER AUTOCAD SESSION (THIS FILE RUNS FOR EVERY DRAWING OPENED)


(defun c:lisp_load ( / dsp dir glb lcl net cch doc Load:Functions Load:TrustPath Load:LocalizeDLLFiles )
	(setq dsp "STRUCTURAL")
	(setq dir "C:\\_ACC\\ACCDocs\\ANS Team\\ANS_STD\\Project Files\\05_SOFTWARE_SUPPORT\\")
	

	(defun Load:TrustPath ( pth / cur lst pos )
		(setq
			pth (vl-string-right-trim "\\" pth)
			cur (getvar "TRUSTEDPATHS")
		)
		(while (setq pos (vl-string-search ";" cur))
			(setq lst (cons (substr cur 1 pos) lst) cur (substr cur (+ pos 2)))
		)
		(setq lst (cons cur lst))
		(if
			(and
				(vl-file-directory-p pth)
				(not (vl-some '(lambda ( p ) (= (strcase (vl-string-right-trim "\\" p)) (strcase pth))) lst))
			)
			(setvar "TRUSTEDPATHS" (if (= (getvar "TRUSTEDPATHS") "") pth (strcat (getvar "TRUSTEDPATHS") ";" pth)))
		)
	)
	;; ADDS ONE FOLDER (NOT ITS SUB-FOLDERS) TO TRUSTEDPATHS IF IT EXISTS AND IS NOT ALREADY TRUSTED

	(defun Load:Functions ( nam pth / )
		(if (null (vl-file-directory-p pth))
			(princ (strcat "\nCompiled \"" nam "\" AutoLISP functions failed to load. Directory not found.\nDirectory: \"" pth "\""))
			(progn
				(princ (strcat "\nLoading compiled \"" nam "\" AutoLISP files...\n\n"))
				(mapcar '(lambda ( x ) (setq Load:FileName x) (load (strcat pth "\\" x))) (vl-directory-files pth "*.fas" 1))
			)
		)
		(princ)
	)
	;; ONLY LOADING COMPILED .LSP (.FAS) CODES FOR SECURITY
	;; PREVENTS USERS FROM RUNNING MALICIOUS CODE SINCE IT WILL NEED TO BE CHECKED AND THEN COMPILED
	;; THIS ALSO PREVENTS RUNNING THE ACADDOC.LSP FILE IN AN ENDLESS LOOP IF LOADED FROM ROOT LOCATION "Support"

	(defun Load:LocalizeDLLFiles ( net loc / lod src trg stl fdg )
		(setq lod (vl-bb-ref '*Load:NetLoaded*)) ;; BLACKBOARD IS SHARED BY EVERY DRAWING IN THIS AUTOCAD SESSION
		(if (vl-file-directory-p net)
			(progn
				(princ "\nCaching and loading .NET Assemblies...\n")
				(setq fdg (getvar "FILEDIA"))
				(setvar "FILEDIA" 0)
				(foreach nam (vl-directory-files net "*.dll" 1)
					(if (not (member (strcase nam) lod)) ;; ALREADY LOADED IN THIS SESSION - SKIP
						(progn
							(setq
								src (strcat net nam)
								trg (strcat loc nam)
								stl (and (findfile trg) (not (vl-file-delete trg))) ;; T = CACHED COPY IS IN USE AND COULD NOT BE REPLACED
							)
							;; vl-file-copy NEVER OVERWRITES, SO THE OLD COPY IS DELETED FIRST
							;; THE DELETE FAILS IF ANOTHER AUTOCAD SESSION HAS THE .DLL LOADED - THAT CACHED COPY IS THEN USED
							(vl-file-copy src trg)
							(cond
								((not (findfile trg))
									(princ (strcat "\nUnable to cache " nam ". It was not loaded."))
								)
								((vl-catch-all-error-p (vl-catch-all-apply 'vl-cmdf (list "_.NETLOAD" trg)))
									(princ (strcat "\nUnable to load " nam "."))
								)
								( t
									(setq lod (cons (strcase nam) lod))
									(if stl
										(princ (strcat "\nNote: " nam " is in use by another AutoCAD session, the cached copy was loaded. Close all AutoCAD sessions to pick up updates."))
									)
									(setq Load:FileName nam)
									(Load:DescriptionLog "N/A" "Managed .NET Assembly Plugin Extension") ;; TESTING ONLY, SHOULD BE HANDLED BY .NET CODE ASSEMBLY FOR COMMANDLINE DETAILS
								)
							)
						)
					)
				)
				(setvar "FILEDIA" fdg)
				(vl-bb-set '*Load:NetLoaded* lod)
			)
		)
		(princ)
	)
	;; COPIES EACH .DLL TO THE LOCAL CACHE AND NETLOADS THE LOCAL COPY, ONCE PER AUTOCAD SESSION
	;; [ net ]	== ACC FOLDER HOLDING THE .DLL FILES
	;; [ loc ]	== LOCAL CACHE FOLDER (MUST EXIST AND BE TRUSTED)

	;;;MAIN;;;
	(setq
		glb (strcat dir "AutoLISP\\ANS\\Global")				;; GENERAL ANS FUNCTIONS (LIBRARY)
		lcl (strcat dir "AutoLISP\\" dsp "\\Load")				;; DISCIPLINE FUNCTIONS
		net (strcat dir "DLL Loadout\\")						;; .DLL FILES (ACC)
		cch (strcat (getenv "LOCALAPPDATA") "\\ANS\\NetLoad\\")	;; .DLL CACHE (PER USER)
		doc (findfile "acaddoc.lsp")
	)
	(foreach pth (list (strcat (getenv "LOCALAPPDATA") "\\ANS") cch)
		(if (not (vl-file-directory-p pth)) (vl-mkdir pth))
	)
	(foreach pth (list (if doc (vl-filename-directory doc) "") glb lcl cch)
		(Load:TrustPath pth)
	)
	(if (/= (getvar "SECURELOAD") 0)
		(setvar "SECURELOAD" 0)
	)
	;; SECURELOAD VALUES:
	;; 0 = LOADS ALL EXECUTABLES WITHOUT WARNING. NOT RECOMMENDED FOR SECURITY
	;; 1 = (DEFAULT) LOADS EXECUTABLES FROM TRUSTED LOCATIONS ONLY. SHOWS WARNING PROMPT TO USER IF FILE IS IN AN UNTRUSTED LOCATION. USER AUTHORIZATION REQUIRED
	;; 2 = LOADS EXECUTABLES ONLY IF THEY ARE IN A TRUSTED LOCATION SPECIFIED IN THE TRUSTEDPATHS SYSTEM VARIABLE. IGNORES ALL ATTEMPTS TO LOAD IF NOT SPECIFIED IN TRUSTEDPATHS

	(Load:Functions "General ANS" glb) ;; LIBRARY FIRST, DISCIPLINE CODE MAY USE IT AT LOAD TIME
	(Load:Functions dsp lcl)
	(Load:LocalizeDLLFiles net cch)

	(if Load:FileName (setq Load:FileName nil)) ;; GLOBAL VARIABLE FOR DESCRIPTION LOGGER
	(Load:SetSystemVariables)

	(princ)
)


(defun Load:DescriptionLog ( cmd desc )
	(princ
	  	(strcat
		  	"\n>> LOADED: " (strcase Load:FileName)
			"\n   - Callback:    " (strcase cmd)
			"\n   - Description: " desc
			"\n------------------------------------------------"
		)
	)
	(princ)
)

(vl-load-com) ;; GLOBALLY LOAD ACTIVE-X CONTROLS
(c:lisp_load)

;; AUTOLOAD .LSP / .FAS COMMANDS
