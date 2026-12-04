;;; ============================================================================
;;; PID Instrument & Pipe Line Unified Extractor (AutoLISP / Visual LISP) - v6.5
;;; Pure ASCII version - compatible with ANSI / GBK / UTF-8 in all CAD versions
;;; Merged EXINST + EXLINE + Package Scope + Hidden-Layer Filter + EXLINE_MARK
;;;
;;; Core Commands (8 unified commands, 1 file):
;;;   EXLINE         - Continuous pipe-line matcher (auto-adds hidden LINE.NO.)
;;;   EXLINE_CHECK   - Check LINE.NO. coverage, conflicts, highlight missing & CSV
;;;   EXLINE_CLEAR   - Clear LINE.NO. (attr + XDATA) by selection or by lineNo
;;;   EXLINE_MARK    - Draw non-plotting green/red/yellow circles for visual QC
;;;   EXLINE_UNMARK  - Remove all temporary _EXLINE_MARK circles
;;;   EXINST         - Extract instruments + PID + LINE.NO. + scope + interlocks
;;;   EXINST_FRAMES  - Diagnose sheet frame <-> PID binding & package polygons
;;;   EXINST_INSPECT - Inspect INSERT ([Tag|Prompt], LINE.NO.), TEXT/MTEXT, POLY
;;; Compat Commands: EXLINE_ADDATTR / EXLINE_INSPECT / EXINST_RAW
;;; ============================================================================

(vl-load-com)

;; ---- Configurable Rules (overridable by exinst_config.lsp) ----
(setq *PID-INST-KEYWORDS* '("SBWL INSTR." "TCC INSTR."))
(setq *PID-INTERLOCK-KEYWORDS* '("INTERLOCK" "LOGIC"))
(setq *PID-EQUIP-EXCLUDE-FUNCS* '("P" "V" "E" "R" "C" "K" "M" "B" "AG" "SRY" "TK" "PU" "BL"))
(setq *PID-FAIL-ACTION-TAGS*
  '("FAILACTION" "OPENACTION" "CLOSEACTION" "FAIL_ACTION" "OPEN_ACTION"
    "CLOSE_ACTION" "FAIL.ACTION" "OPEN.ACTION" "FAILPOS" "FAIL_POS"
    "FAILMODE" "FAIL_MODE" "AIRFAIL" "AIR_FAIL" "FAIL" "ACTION")
)
(setq *PID-VALVE-BODY-KEYWORDS* '("VALVE" "BODY" "ACTUATOR" "DIAPHRAGM" "PISTON" "CYLINDER"))
(setq *PID-FRAME-NO-TAGS*
  '("P&ID.NO." "P&ID. NO." "P&ID NO." "P&ID_NO" "PID_NO" "PIDNO"
    "DWG_NO" "DWG.NO." "DWG. NO." "DWGNO" "DRAWING_NO" "DRAWINGNO"
    "SHEET_NO" "SHEETNO" "DOC_NO" "DOCNO")
)

;; ---- v6.4 Custom PID Recognition Rules ----
(setq *PID-EXTRACT-MODE* "auto")
(setq *PID-TITLE-BLOCK-KEYWORDS* nil)
(setq *PID-CUSTOM-ATT-TAGS* nil)
(setq *PID-CUSTOM-ATT-PROMPTS* nil)
(setq *PID-CUSTOM-VALUE-PREFIX* "")
(setq *PID-NO-PREFIXES* '("P&ID" "PID"))
(setq *PID-OPC-BLOCK-KEYWORDS* '("CONNECTOR" "OPC" "OFFPAGE" "OFF-PAGE" "ARROW" "SIGNAL" "CONTINU" "FROM" "TO"))
(setq *PID-FRAME-KEYWORDS* nil)
(setq *PID-SCAN-TEXT-PID* T)
(setq *PID-TEXT-TITLE-ZONE-ONLY* T)
(setq *PID-TITLE-ZONE-X* 0.50)
(setq *PID-TITLE-ZONE-Y* 0.45)
(setq *PID-SCAN-POLYLINE-FRAMES* T)
(setq *PID-FRAME-MIN-ASPECT* 0.35)
(setq *PID-FRAME-MAX-ASPECT* 4.5)
(setq *PID-SINGLE-PID-FALLBACK* T)
(setq *PID-PREFER-FRAME-PID* T)
(setq *PID-FRAME-MARGIN-FALLBACK* T)
(setq *PID-FRAME-MARGIN-RATIO* 0.15)
(setq *PID-VALVE-SEARCH-RADIUS* 45.0)
(setq *PID-MAX-SERIES-DIGITS* 2)
(setq *PID-SCAN-NESTED* T)
(setq *PID-MAX-NEST-DEPTH* 8)
(setq *PID-FRAME-ALLOW-NEAREST* nil)
(setq *PID-FRAME-MAX-NEAREST-DIST* 2500.0)

;; ---- v6.5 Layer Visibility, Package Scope & Visual Mark Rules ----
(setq *PID-SKIP-HIDDEN-LAYERS* T)
(setq *PID-PACKAGE-LAYERS* '("SBWL PACKAGE SCOPE"))
(setq *PID-STITCH-PACKAGE-CHAINS* T)
(setq *PID-PACKAGE-STITCH-TOL* 0.5)
(setq *EX:MARK-LAYER* "_EXLINE_MARK")

;; ---- v6.5 Pipe Line Number (EXLINE) Rules ----
(setq *EX:TAG*          "LINE.NO.")
(setq *EX:LINE-TAGS*    '("LINE.NO." "LINE_NO" "LINENO" "PIPE.NO." "PIPE_NO"))
(setq *EX:XDATA*        "EXLINE")
(setq *EX:SKIPXREF*     T)
(setq *EX:SKIPLOCK*     T)
(setq *EX:AUTO-ADDATTR* T)
(setq *EX:H*            2.0)
(setq *PID-BR-ANCHOR-FALLBACK* T)
(setq *PID-BR-ANCHOR-TOL*      35.0)

;; ---- Pure-ASCII Unicode Entity Decoder (GBK & UTF-8 CAD Cross-Compatible) ----
;; Decodes XML numeric character entities (e.g. (pid:u "@&#x56FE;&#x7B7E;"))
;; into native AutoCAD strings via Windows MSXML DOM COM BSTR marshaling.
;; Plain strings without "&#x" are returned directly with zero COM overhead.
(defun pid:u (s / xml docEl txt)
  (if (and (= (type s) 'STR) (vl-string-search "&#x" s))
    (progn
      (setq txt nil)
      (vl-catch-all-apply
        '(lambda ()
           (setq xml (vlax-create-object "MSXML2.DOMDocument.6.0"))
           (if (not xml) (setq xml (vlax-create-object "MSXML2.DOMDocument.3.0")))
           (if (not xml) (setq xml (vlax-create-object "MSXML2.DOMDocument")))
           (if (not xml) (setq xml (vlax-create-object "Microsoft.XMLDOM")))
           (if xml
             (progn
               (vlax-invoke xml 'loadXML (strcat "<r>" s "</r>"))
               (setq docEl (vlax-get-property xml 'documentElement))
               (if docEl
                 (setq txt (vlax-get-property docEl 'text))
               )
               (vlax-release-object xml)
             )
           )
         )
      )
      (if (and txt (= (type txt) 'STR)) txt s)
    )
    s
  )
)

;; Append common Chinese title-block tags & OPC block keywords (GBK/UTF-8 safe via pid:u)
(setq *PID-FRAME-NO-TAGS*
  (append *PID-FRAME-NO-TAGS*
    (list (pid:u "&#x56FE;&#x53F7;")
          (pid:u "&#x56FE;&#x7EB8;&#x7F16;&#x53F7;")
          (pid:u "&#x6D41;&#x7A0B;&#x56FE;&#x53F7;")
          (pid:u "&#x56FE;&#x7EB8;&#x4EE3;&#x53F7;")
          (pid:u "PID&#x53F7;")
          (pid:u "P&amp;ID&#x53F7;")
          (pid:u "&#x9875;&#x53F7;"))
  )
)
(setq *PID-OPC-BLOCK-KEYWORDS*
  (append *PID-OPC-BLOCK-KEYWORDS*
    (list (pid:u "&#x53BB;&#x5F80;")
          (pid:u "&#x6765;&#x81EA;")
          (pid:u "&#x63A5;&#x7EED;")
          (pid:u "&#x7BAD;&#x5934;")
          (pid:u "&#x8DE8;&#x9875;")
          (pid:u "&#x8FDE;&#x63A5;&#x7B26;"))
  )
)
(setq *PID-CN-REF-BAN-WORDS*
  (list (pid:u "&#x53BB;")
        (pid:u "&#x6765;")
        (pid:u "&#x63A5;")
        (pid:u "&#x89C1;")
        (pid:u "&#x7EED;")
        (pid:u "&#x81F3;")
        (pid:u "&#x8F6C;"))
)

;; ---- String & JSON Utility Functions ----
(defun pid:str-trim (s)
  (if s
    (vl-string-trim (strcat " " (chr 9) (chr 13) (chr 10)) (vl-princ-to-string s))
    ""
  )
)

(defun pid:replace-all (str old new / pos res)
  (setq res "" pos (vl-string-search old str))
  (while pos
    (setq res (strcat res (substr str 1 pos) new)
          str (substr str (+ pos (strlen old) 1))
          pos (vl-string-search old str))
  )
  (strcat res str)
)

(defun pid:json-escape (str / bs qt)
  (setq bs (chr 92) qt (chr 34))
  (if (not str)
    ""
    (pid:replace-all
      (pid:replace-all
        (pid:replace-all
          (pid:replace-all
            (pid:replace-all str bs (strcat bs bs))
            qt (strcat bs qt))
          (chr 13) (strcat bs "r"))
        (chr 10) (strcat bs "n"))
      (chr 9) (strcat bs "t"))
  )
)

(defun pid:json-kv (key val / qt)
  (setq qt (chr 34))
  (strcat qt key qt ":" qt (pid:json-escape val) qt)
)

(defun pid:join-strings (strList sep / buf cnt chunks s)
  (if (null strList)
    ""
    (progn
      (setq buf '() cnt 0 chunks '())
      (foreach s strList
        (if (or chunks buf)
          (setq buf (cons sep buf))
        )
        (setq buf (cons s buf)
              cnt (1+ cnt))
        (if (>= cnt 32)
          (progn
            (setq chunks (cons (apply 'strcat (reverse buf)) chunks)
                  buf '()
                  cnt 0)
          )
        )
      )
      (if buf
        (setq chunks (cons (apply 'strcat (reverse buf)) chunks))
      )
      (apply 'strcat (reverse chunks))
    )
  )
)

(defun pid:match-any-exact-or-wc (target patternList / upT pat upP hit)
  (setq upT (strcase (pid:str-trim target))
        hit nil)
  (if (and (/= upT "") patternList)
    (foreach pat patternList
      (setq upP (strcase (pid:str-trim pat)))
      (if (and (not hit) (/= upP ""))
        (if (or (vl-string-search "*" upP) (vl-string-search "?" upP))
          (if (wcmatch upT upP) (setq hit T))
          (if (= upT upP) (setq hit T))
        )
      )
    )
  )
  hit
)

(defun pid:apply-custom-prefix (val pref / v p)
  (setq v (pid:str-trim val)
        p (pid:str-trim pref))
  (if (or (= v "") (= p ""))
    v
    (if (and (>= (strlen v) (strlen p))
             (= (strcase (substr v 1 (strlen p))) (strcase p)))
      v
      (strcat p v)
    )
  )
)

;; ---- MTEXT Formatting Cleaner & PID Number Pattern Parser (Pure ASCII) ----
(defun pid:strip-mtext (raw / s len i res ch nxt semi nl bs)
  (setq s   (if raw (vl-princ-to-string raw) "")
        len (strlen s)
        i   1
        res ""
        nl  (chr 10)
        bs  (chr 92))
  (while (<= i len)
    (setq ch (substr s i 1))
    (cond
      ((and (= ch bs) (< i len))
       (setq nxt (substr s (1+ i) 1))
       (cond
         ((= nxt "P")
          (setq res (strcat res nl) i (+ i 2)))
         ((= nxt "~")
          (setq res (strcat res " ") i (+ i 2)))
         ((member nxt (list bs "{" "}"))
          (setq res (strcat res nxt) i (+ i 2)))
         ((member nxt '("L" "l" "O" "o" "K" "k"))
          (setq i (+ i 2)))
         ((member nxt '("f" "F" "C" "c" "H" "h" "T" "t" "Q" "q" "W" "w" "A" "a" "p" "S" "s"))
          (setq semi (vl-string-search ";" s (+ i 1)))
          (if semi
            (setq i (+ semi 2))
            (setq i (+ i 2))
          ))
         (T
          (setq i (+ i 2)))
       ))
      ((or (= ch "{") (= ch "}"))
       (setq i (1+ i)))
      (T
       (setq res (strcat res ch) i (1+ i)))
    )
  )
  res
)

(defun pid:split-lines (str / s lf cr lines cur i len ch)
  (setq s (if str str "")
        lf (chr 10)
        cr (chr 13)
        lines '()
        cur ""
        i 1
        len (strlen s))
  (while (<= i len)
    (setq ch (substr s i 1))
    (if (or (= ch lf) (= ch cr))
      (progn
        (setq cur (pid:str-trim cur))
        (if (/= cur "") (setq lines (cons cur lines)))
        (setq cur "")
      )
      (setq cur (strcat cur ch))
    )
    (setq i (1+ i))
  )
  (setq cur (pid:str-trim cur))
  (if (/= cur "") (setq lines (cons cur lines)))
  (reverse lines)
)

(defun pid:norm-pid-dashes (s / out)
  (setq out s)
  (setq out (pid:replace-all out (strcat (chr 163) (chr 173)) "-"))
  (setq out (pid:replace-all out (strcat (chr 239) (chr 188) (chr 141)) "-"))
  (setq out (pid:replace-all out (strcat (chr 161) (chr 170)) "-"))
  (setq out (pid:replace-all out (strcat (chr 226) (chr 128) (chr 148)) "-"))
  out
)

(defun pid:is-valid-pid-chars-p (s / len i ok hasDigit ch code)
  (setq len (strlen s) i 1 ok (> len 0) hasDigit nil)
  (while (and ok (<= i len))
    (setq ch (substr s i 1) code (ascii ch))
    (cond
      ((and (>= code 48) (<= code 57)) (setq hasDigit T))
      ((or (and (>= code 65) (<= code 90)) (member ch '("-" "_" "." "/"))) nil)
      (T (setq ok nil))
    )
    (setq i (1+ i))
  )
  (and ok hasDigit)
)

(defun pid:parse-pure-pid (rawLine / up len matchedPref pref rest embeddedPos)
  (setq up (strcase (pid:str-trim (pid:norm-pid-dashes rawLine))))
  (while (and (>= (strlen up) 2)
              (or (and (= (substr up 1 1) "(") (= (substr up (strlen up) 1) ")"))
                  (and (= (substr up 1 1) "[") (= (substr up (strlen up) 1) "]"))))
    (setq up (pid:str-trim (substr up 2 (- (strlen up) 2))))
  )
  (if (or (= up "") (> (strlen up) 40) (vl-string-search "XX" up) (vl-string-search "NO." up))
    ""
    (progn
      (setq matchedPref nil)
      (foreach pref *PID-NO-PREFIXES*
        (if (and (not matchedPref)
                 (>= (strlen up) (strlen pref))
                 (= (substr up 1 (strlen pref)) (strcase pref)))
          (setq matchedPref (strcase pref))
        )
      )
      (cond
        (matchedPref
         (setq rest (substr up (1+ (strlen matchedPref))))
         (while (and (> (strlen rest) 0)
                     (member (substr rest 1 1) '(" " "-" "_" "." ":")))
           (setq rest (substr rest 2))
         )
         (setq rest (pid:str-trim rest) len (strlen rest))
         (if (and (> len 0) (<= len 32) (not (vl-string-search " " rest))
                  (pid:is-valid-pid-chars-p rest))
           (strcat matchedPref "-" rest)
           ""
         ))
        ;; Embedded prefix in structured drawing number (e.g. E23007-PID-001 or 100-P&ID-01A)
        ((and (not (vl-string-search " " up)) (<= (strlen up) 36))
         (setq embeddedPos nil)
         (foreach pref *PID-NO-PREFIXES*
           (if (and (not embeddedPos)
                    (or (vl-string-search (strcat "-" (strcase pref) "-") up)
                        (vl-string-search (strcat "_" (strcase pref) "_") up)
                        (vl-string-search (strcat "-" (strcase pref)) up)))
             (setq embeddedPos T)
           )
         )
         (if (and embeddedPos (pid:is-valid-pid-chars-p up)) up ""))
        (T "")
      )
    )
  )
)

(defun pid:find-last-label-sep (str / seps bestPos bestLen sep idx offset sub)
  (setq seps (list ":" "="
                   (strcat (chr 163) (chr 186))
                   (strcat (chr 239) (chr 188) (chr 154)))
        bestPos nil
        bestLen 1)
  (foreach sep seps
    (setq offset 0
          sub str
          idx (vl-string-search sep sub))
    (while idx
      (if (or (not bestPos) (> (+ offset idx) bestPos))
        (setq bestPos (+ offset idx) bestLen (strlen sep))
      )
      (setq offset (+ offset idx (strlen sep))
            sub (substr str (1+ offset))
            idx (vl-string-search sep sub))
    )
  )
  (if bestPos (list bestPos bestLen) nil)
)

(defun pid:has-ref-ban-word-p (lhsUp / ban hit)
  (setq hit nil)
  (foreach ban (append '("FROM" "TO" "SEE" "CONT" "REF" "NEXT" "PREV") *PID-CN-REF-BAN-WORDS*)
    (if (and ban (/= ban "") (vl-string-search ban lhsUp)) (setq hit T))
  )
  hit
)

(defun pid:extract-pid-token (rawStr / cleaned lines line tok sepInfo lhs rhs bestLabeled)
  (setq cleaned (pid:strip-mtext rawStr)
        lines (pid:split-lines cleaned)
        bestLabeled nil)
  (foreach line lines
    (if (and (not (and bestLabeled (= (cadr bestLabeled) "exact")))
             (<= (strlen line) 80))
      (progn
        (setq tok (pid:parse-pure-pid line))
        (if (/= tok "")
          (setq bestLabeled (list tok "exact"))
          (if (not bestLabeled)
            (progn
              (setq sepInfo (pid:find-last-label-sep line))
              (if sepInfo
                (progn
                  (setq lhs (strcase (substr line 1 (car sepInfo)))
                        rhs (pid:str-trim (substr line (+ (car sepInfo) (cadr sepInfo) 1))))
                  (if (and (not (pid:has-ref-ban-word-p lhs)) (/= rhs ""))
                    (progn
                      (setq tok (pid:parse-pure-pid rhs))
                      (if (/= tok "")
                        (setq bestLabeled (list tok "labeled"))
                      )
                    )
                  )
                )
              )
            )
          )
        )
      )
    )
  )
  bestLabeled
)

;; ---- Block, Attribute & Prompt Helpers ----
(defun pid:get-eff-name (vlaObj / res)
  (if (vlax-property-available-p vlaObj 'EffectiveName)
    (progn
      (setq res (vl-catch-all-apply 'vla-get-EffectiveName (list vlaObj)))
      (if (vl-catch-all-error-p res)
        (vla-get-Name vlaObj)
        res
      )
    )
    (vla-get-Name vlaObj)
  )
)

(defun pid:get-raw-name (vlaObj / res)
  (setq res (vl-catch-all-apply 'vla-get-Name (list vlaObj)))
  (if (vl-catch-all-error-p res) "" res)
)

(defun pid:match-any-kw (name kwList / upName hit)
  (setq upName (strcase (if name name "")) hit nil)
  (foreach kw kwList
    (if (and kw (/= (pid:str-trim kw) "")
             (vl-string-search (strcase (pid:str-trim kw)) upName))
      (setq hit T)
    )
  )
  hit
)

(defun pid:get-atts (vlaObj / res attList tag val hasAtts)
  (setq res nil)
  (setq hasAtts (vl-catch-all-apply 'vla-get-HasAttributes (list vlaObj)))
  (if (and (not (vl-catch-all-error-p hasAtts)) (= :vlax-true hasAtts))
    (progn
      (setq attList (vl-catch-all-apply 'vlax-invoke (list vlaObj 'GetAttributes)))
      (if (and (not (vl-catch-all-error-p attList)) (listp attList))
        (foreach att attList
          (setq tag (strcase (pid:str-trim (vla-get-TagString att)))
                val (pid:str-trim (vla-get-TextString att)))
          (if (/= val "")
            (setq res (cons (cons tag val) res))
          )
        )
      )
    )
  )
  res
)

;; Cache ordered (TAG . PROMPT) list from AcDbAttributeDefinition entities in block definition
(defun pid:get-blk-attdef-prompts (rawName / rawKey hit blkDef defs tag prm)
  (setq rawKey (strcase rawName)
        hit (assoc rawKey *pid-scan-prompt-cache*))
  (if hit
    (cdr hit)
    (progn
      (setq defs '())
      (if (and *pid-scan-blocks* (/= rawName ""))
        (progn
          (setq blkDef (vl-catch-all-apply 'vla-Item (list *pid-scan-blocks* rawName)))
          (if (not (vl-catch-all-error-p blkDef))
            (vl-catch-all-apply
              '(lambda ()
                 (vlax-for subObj blkDef
                   (if (= "AcDbAttributeDefinition" (vla-get-ObjectName subObj))
                     (progn
                       (setq tag (strcase (pid:str-trim (vla-get-TagString subObj)))
                             prm (pid:str-trim (vla-get-PromptString subObj)))
                       (setq defs (cons (cons tag prm) defs))
                     )
                   )
                 )
               )
            )
          )
        )
      )
      (setq defs (reverse defs))
      (setq *pid-scan-prompt-cache* (cons (cons rawKey defs) *pid-scan-prompt-cache*))
      defs
    )
  )
)

;; Find the occIdx-th (0-based) prompt string matching tag in defs
(defun pid:nth-prompt-for-tag (tag occIdx defs / cnt found pair)
  (setq cnt 0 found "")
  (foreach pair defs
    (if (and (= found "") (= (car pair) tag))
      (progn
        (if (= cnt occIdx)
          (setq found (cdr pair))
        )
        (setq cnt (1+ cnt))
      )
    )
  )
  found
)

;; Collect ALL non-empty attributes with (list tag prompt val attWcsPt) in natural order.
;; Counts duplicate tags BEFORE skipping empty values so prompts stay 100% aligned!
(defun pid:get-atts-full (vlaObj rawName mat depth fallbackPt
                          / res attList hasAtts defs tagCounts att tag hit curIdx val prm ag pt)
  (setq res nil)
  (setq hasAtts (vl-catch-all-apply 'vla-get-HasAttributes (list vlaObj)))
  (if (and (not (vl-catch-all-error-p hasAtts)) (= :vlax-true hasAtts))
    (progn
      (setq attList (vl-catch-all-apply 'vlax-invoke (list vlaObj 'GetAttributes)))
      (if (and (not (vl-catch-all-error-p attList)) (listp attList))
        (progn
          (setq defs (pid:get-blk-attdef-prompts rawName)
                tagCounts '())
          (foreach att attList
            (setq tag (strcase (pid:str-trim (vla-get-TagString att)))
                  hit (assoc tag tagCounts)
                  curIdx (if hit (cdr hit) 0))
            (if hit
              (setq tagCounts (subst (cons tag (1+ curIdx)) hit tagCounts))
              (setq tagCounts (cons (cons tag 1) tagCounts))
            )
            (setq val (pid:str-trim (vla-get-TextString att)))
            (if (/= val "")
              (progn
                (setq prm (pid:nth-prompt-for-tag tag curIdx defs)
                      ag  (pid:get-entity-geom att mat depth)
                      pt  (if (and ag (car ag)) (car ag) fallbackPt))
                (setq res (cons (list tag prm val pt) res))
              )
            )
          )
        )
      )
    )
  )
  (reverse res)
)

(defun pid:assoc-first (atts tagList / hit found)
  (foreach tg tagList
    (if (and (not found) (setq hit (assoc (strcase tg) atts)))
      (setq found (cdr hit))
    )
  )
  (if found found "")
)

(defun pid:split-tag (rawTag / s pos fPart nPart)
  (setq s (pid:str-trim rawTag))
  (setq pos (vl-string-search "-" s))
  (if (and pos (> pos 0) (< (1+ pos) (strlen s)))
    (progn
      (setq fPart (pid:str-trim (substr s 1 pos))
            nPart (pid:str-trim (substr s (+ pos 2))))
      (list fPart nPart)
    )
    (list "" s)
  )
)

;; ---- 4x4 Affine Transform & Geometry Helpers ----
(defun pid:mat-identity ()
  '((1.0 0.0 0.0 0.0)
    (0.0 1.0 0.0 0.0)
    (0.0 0.0 1.0 0.0)
    (0.0 0.0 0.0 1.0))
)

(defun pid:mat-col (m c)
  (list (nth c (nth 0 m))
        (nth c (nth 1 m))
        (nth c (nth 2 m))
        (nth c (nth 3 m)))
)

(defun pid:vec4-dot (a b)
  (+ (* (nth 0 a) (nth 0 b))
     (* (nth 1 a) (nth 1 b))
     (* (nth 2 a) (nth 2 b))
     (* (nth 3 a) (nth 3 b)))
)

(defun pid:mat-mul (m1 m2 / c0 c1 c2 c3)
  (setq c0 (pid:mat-col m2 0)
        c1 (pid:mat-col m2 1)
        c2 (pid:mat-col m2 2)
        c3 (pid:mat-col m2 3))
  (mapcar
    '(lambda (row)
       (list (pid:vec4-dot row c0)
             (pid:vec4-dot row c1)
             (pid:vec4-dot row c2)
             (pid:vec4-dot row c3)))
    m1
  )
)

(defun pid:mat-apply-pt (m pt / x y z r0 r1 r2)
  (setq x (float (car pt))
        y (float (cadr pt))
        z (float (if (caddr pt) (caddr pt) 0.0))
        r0 (nth 0 m)
        r1 (nth 1 m)
        r2 (nth 2 m))
  (list
    (+ (* (nth 0 r0) x) (* (nth 1 r0) y) (* (nth 2 r0) z) (nth 3 r0))
    (+ (* (nth 0 r1) x) (* (nth 1 r1) y) (* (nth 2 r1) z) (nth 3 r1))
    (+ (* (nth 0 r2) x) (* (nth 1 r2) y) (* (nth 2 r2) z) (nth 3 r2))
  )
)

(defun pid:get-scale (vlaObj effProp rawProp / res)
  (if (vlax-property-available-p vlaObj effProp)
    (setq res (vl-catch-all-apply 'vlax-get-property (list vlaObj effProp)))
    (setq res (vl-catch-all-apply 'vlax-get-property (list vlaObj rawProp)))
  )
  (if (or (vl-catch-all-error-p res) (not (numberp res))) 1.0 (float res))
)

(defun pid:get-ins-pt (vlaObj / res)
  (setq res (vl-catch-all-apply
              '(lambda ()
                 (vlax-safearray->list (vlax-variant-value (vla-get-InsertionPoint vlaObj))))))
  (if (or (vl-catch-all-error-p res) (not (listp res)))
    '(0.0 0.0 0.0)
    (list (float (car res))
          (float (cadr res))
          (float (if (caddr res) (caddr res) 0.0)))
  )
)

(defun pid:get-blk-origin (blkDef / res)
  (setq res (vl-catch-all-apply
              '(lambda ()
                 (vlax-safearray->list (vlax-variant-value (vla-get-Origin blkDef))))))
  (if (or (vl-catch-all-error-p res) (not (listp res)))
    '(0.0 0.0 0.0)
    (list (float (car res))
          (float (cadr res))
          (float (if (caddr res) (caddr res) 0.0)))
  )
)

(defun pid:insert-xform (vlaObj blkOrigin / ins sx sy sz rot c s r00 r01 r10 r11 ox oy oz dx dy dz)
  (setq ins (pid:get-ins-pt vlaObj)
        sx  (pid:get-scale vlaObj 'XEffectiveScaleFactor 'XScaleFactor)
        sy  (pid:get-scale vlaObj 'YEffectiveScaleFactor 'YScaleFactor)
        sz  (pid:get-scale vlaObj 'ZEffectiveScaleFactor 'ZScaleFactor)
        rot (vl-catch-all-apply 'vla-get-Rotation (list vlaObj)))
  (if (or (vl-catch-all-error-p rot) (not (numberp rot))) (setq rot 0.0))
  (setq c   (cos rot)
        s   (sin rot)
        r00 (* c sx)
        r01 (* (- s) sy)
        r10 (* s sx)
        r11 (* c sy)
        ox  (car blkOrigin)
        oy  (cadr blkOrigin)
        oz  (caddr blkOrigin)
        dx  (- (car ins)   (+ (* r00 ox) (* r01 oy)))
        dy  (- (cadr ins)  (+ (* r10 ox) (* r11 oy)))
        dz  (- (caddr ins) (* sz oz)))
  (list
    (list r00 r01 0.0 dx)
    (list r10 r11 0.0 dy)
    (list 0.0 0.0 sz  dz)
    (list 0.0 0.0 0.0 1.0)
  )
)

(defun pid:get-bbox (vlaObj / minPt maxPt p1 p2)
  (if (not (vl-catch-all-error-p
             (vl-catch-all-apply 'vla-GetBoundingBox (list vlaObj 'minPt 'maxPt))))
    (progn
      (setq p1 (vlax-safearray->list minPt)
            p2 (vlax-safearray->list maxPt))
      (list (list (float (car p1)) (float (cadr p1)))
            (list (float (car p2)) (float (cadr p2))))
    )
    nil
  )
)

(defun pid:get-entity-geom (vlaObj mat depth / localBbox p1 p2 corners wcsPts xs ys minX maxX minY maxY insPt wcsIns)
  (setq localBbox (pid:get-bbox vlaObj))
  (if localBbox
    (if (= depth 0)
      (progn
        (setq p1 (car localBbox) p2 (cadr localBbox))
        (list
          (list (* 0.5 (+ (car p1) (car p2)))
                (* 0.5 (+ (cadr p1) (cadr p2))))
          localBbox
          "bbox"
        )
      )
      (progn
        (setq p1 (car localBbox) p2 (cadr localBbox)
              corners (list (list (car p1) (cadr p1) 0.0)
                            (list (car p2) (cadr p1) 0.0)
                            (list (car p2) (cadr p2) 0.0)
                            (list (car p1) (cadr p2) 0.0))
              wcsPts (mapcar '(lambda (c) (pid:mat-apply-pt mat c)) corners)
              xs (mapcar 'car wcsPts)
              ys (mapcar 'cadr wcsPts)
              minX (apply 'min xs)
              maxX (apply 'max xs)
              minY (apply 'min ys)
              maxY (apply 'max ys))
        (list
          (list (* 0.5 (+ minX maxX))
                (* 0.5 (+ minY maxY)))
          (list (list minX minY) (list maxX maxY))
          "bbox"
        )
      )
    )
    (progn
      (setq insPt (pid:get-ins-pt vlaObj)
            wcsIns (if (= depth 0) insPt (pid:mat-apply-pt mat insPt)))
      (list (list (car wcsIns) (cadr wcsIns)) nil "ins")
    )
  )
)

(defun pid:pt-in-bbox-tol-p (pt bbox tolRatio / x y p1 p2 dx dy)
  (if (and pt bbox)
    (progn
      (setq x (car pt) y (cadr pt)
            p1 (car bbox) p2 (cadr bbox)
            dx (* tolRatio (abs (- (car p2) (car p1))))
            dy (* tolRatio (abs (- (cadr p2) (cadr p1)))))
      (and (>= x (- (car p1) dx)) (<= x (+ (car p2) dx))
           (>= y (- (cadr p1) dy)) (<= y (+ (cadr p2) dy)))
    )
    nil
  )
)

;; Check whether pt lies inside the bottom-right titleblock quadrant of bbox
(defun pid:pt-in-title-zone-p (pt bbox / p1 p2 w h zx zy)
  (if (and pt bbox)
    (progn
      (setq p1 (car bbox) p2 (cadr bbox)
            w  (abs (- (car p2) (car p1)))
            h  (abs (- (cadr p2) (cadr p1)))
            zx (+ (car p1) (* *PID-TITLE-ZONE-X* w))
            zy (+ (cadr p1) (* *PID-TITLE-ZONE-Y* h)))
      (and (>= (car pt) zx) (<= (car pt) (+ (car p2) (* 0.01 w)))
           (>= (cadr pt) (- (cadr p1) (* 0.01 h))) (<= (cadr pt) zy))
    )
    nil
  )
)

;; Check whether pt lies inside the bottom strip (y <= minY + 0.38*H) of bbox
(defun pid:pt-in-bottom-strip-p (pt bbox / p1 p2 h)
  (if (and pt bbox)
    (progn
      (setq p1 (car bbox) p2 (cadr bbox)
            h  (abs (- (cadr p2) (cadr p1))))
      (<= (cadr pt) (+ (cadr p1) (* 0.38 h)))
    )
    nil
  )
)

(defun pid:dist-2d (p1 p2 / dx dy)
  (setq dx (- (car p2) (car p1))
        dy (- (cadr p2) (cadr p1)))
  (sqrt (+ (* dx dx) (* dy dy)))
)

(defun pid:bbox-area (bbox / p1 p2)
  (if bbox
    (progn
      (setq p1 (car bbox) p2 (cadr bbox))
      (* (abs (- (car p2) (car p1))) (abs (- (cadr p2) (cadr p1))))
    )
    0.0
  )
)

(defun pid:valid-frame-aspect-p (bbox / p1 p2 w h ratio)
  (if bbox
    (progn
      (setq p1 (car bbox) p2 (cadr bbox)
            w (abs (- (car p2) (car p1)))
            h (abs (- (cadr p2) (cadr p1))))
      (if (and (> w 0.0) (> h 0.0))
        (progn
          (setq ratio (/ w h))
          (and (>= ratio *PID-FRAME-MIN-ASPECT*)
               (<= ratio *PID-FRAME-MAX-ASPECT*))
        )
        nil
      )
    )
    nil
  )
)

(defun pid:lwpoly-frame-geom (dxf / vcnt flag pts pair pFirst pLast closed xs ys minX maxX minY maxY bbox area)
  (setq vcnt (cdr (assoc 90 dxf))
        flag (cdr (assoc 70 dxf)))
  (if (and vcnt (>= vcnt 4) (<= vcnt 24))
    (progn
      (setq pts '())
      (foreach pair dxf
        (if (= (car pair) 10)
          (setq pts (cons (list (float (cadr pair)) (float (caddr pair))) pts))
        )
      )
      (setq pts (reverse pts))
      (if (>= (length pts) 4)
        (progn
          (setq pFirst (car pts)
                pLast  (last pts)
                closed (or (and flag (= 1 (logand 1 flag)))
                           (<= (pid:dist-2d pFirst pLast) 1.0)))
          (if closed
            (progn
              (setq xs (mapcar 'car pts)
                    ys (mapcar 'cadr pts)
                    minX (apply 'min xs)
                    maxX (apply 'max xs)
                    minY (apply 'min ys)
                    maxY (apply 'max ys)
                    bbox (list (list minX minY) (list maxX maxY)))
              (if (pid:valid-frame-aspect-p bbox)
                (progn
                  (setq area (pid:bbox-area bbox))
                  (list bbox
                        (list (* 0.5 (+ minX maxX)) (* 0.5 (+ minY maxY)))
                        area)
                )
                nil
              )
            )
            nil
          )
        )
        nil
      )
    )
    nil
  )
)

;; ---- Decoupled Sheet Frame <-> PID Label Binding Engine (v6.4) ----
;; geoFrame shape: (list layout bbox centerPt area name kind handle)
;; pidCand  shape: (list layout pt pidStr priority srcDesc candKind)
;;   priority: 0=custom Tag/Prompt, 1=att exact PID, 2=text exact / att labeled, 3=text labeled, 4=legacy tag
;; boundFr  shape: (list layout bbox pidStr centerPt area name kind srcDesc pri)
(defun pid:pick-best-cand-in-bbox (cands bbox / p1 p2 midX midY brCorner best bestScore c pri pt inBR d score)
  (setq p1 (car bbox) p2 (cadr bbox)
        midX (* 0.5 (+ (car p1) (car p2)))
        midY (* 0.5 (+ (cadr p1) (cadr p2)))
        brCorner (list (car p2) (cadr p1))
        best nil
        bestScore nil)
  (foreach c cands
    (setq pri (nth 3 c)
          pt  (nth 1 c)
          inBR (and (>= (car pt) midX) (<= (cadr pt) midY))
          d   (pid:dist-2d pt brCorner)
          score (+ (* pri 1.0e12) (if inBR 0.0 1.0e11) d))
    (if (or (not bestScore) (< score bestScore))
      (setq bestScore score best c)
    )
  )
  best
)

(defun pid:distinct-pids (cands / res c u)
  (setq res '())
  (foreach c cands
    (setq u (strcase (nth 2 c)))
    (if (not (member u res))
      (setq res (cons u res))
    )
  )
  res
)

(defun pid:pt-in-tight-corner-p (pt bbox / p1 p2 w h)
  (if (and pt bbox)
    (progn
      (setq p1 (car bbox) p2 (cadr bbox)
            w  (abs (- (car p2) (car p1)))
            h  (abs (- (cadr p2) (cadr p1))))
      (and (>= (car pt) (+ (car p1) (* 0.62 w)))
           (<= (car pt) (+ (car p2) (* 0.02 w)))
           (>= (cadr pt) (- (cadr p1) (* 0.02 h)))
           (<= (cadr pt) (+ (cadr p1) (* 0.32 h))))
    )
    nil
  )
)

(defun pid:bind-frames-to-pids (geoFrames pidCands
                                / maxByLay lay hit curMax prunedFrames
                                  rawBound gf layout bbox inside minPri topCands
                                  subCands hiSet c best isSuperFrame gf2
                                  noSuper frA frB childPids
                                  finalBound dominated)
  ;; Speed optimization: prune tiny noise boxes (table cells, valve boxes, etc.) < 0.5% of max frame area per layout
  (setq maxByLay '())
  (foreach gf geoFrames
    (setq lay (nth 0 gf) hit (assoc lay maxByLay))
    (if hit
      (if (> (nth 3 gf) (cdr hit))
        (setq maxByLay (subst (cons lay (nth 3 gf)) hit maxByLay))
      )
      (setq maxByLay (cons (cons lay (nth 3 gf)) maxByLay))
    )
  )
  (setq prunedFrames '())
  (foreach gf geoFrames
    (setq curMax (cdr (assoc (nth 0 gf) maxByLay)))
    (if (and curMax (>= (nth 3 gf) (* 0.005 curMax)))
      (setq prunedFrames (cons gf prunedFrames))
    )
  )
  (setq geoFrames prunedFrames)
  (setq rawBound '())
  (foreach gf geoFrames
    (setq layout (nth 0 gf)
          bbox   (nth 1 gf)
          inside '())
    (foreach c pidCands
      (if (and (= (nth 0 c) layout)
               (pid:pt-in-bbox-tol-p (nth 1 c) bbox 0.015)
               (or (not *PID-TEXT-TITLE-ZONE-ONLY*)
                   (/= (nth 5 c) "TEXT")
                   (pid:pt-in-title-zone-p (nth 1 c) bbox)))
        (setq inside (cons c inside))
      )
    )
    (if inside
      (progn
        ;; Strict best-priority isolation
        (setq minPri 99)
        (foreach c inside
          (if (< (nth 3 c) minPri) (setq minPri (nth 3 c)))
        )
        (setq topCands '())
        (foreach c inside
          (if (= (nth 3 c) minPri)
            (setq topCands (cons c topCands))
          )
        )
        (setq hiSet (pid:distinct-pids topCands))

        ;; Tiered Anti-OPC disambiguation when multiple PIDs appear in one frame
        ;; Step A: Prefer bottom-right titleblock quadrant (filters left/mid OPC arrows)
        (if (> (length hiSet) 1)
          (progn
            (setq subCands '())
            (foreach c topCands
              (if (pid:pt-in-title-zone-p (nth 1 c) bbox)
                (setq subCands (cons c subCands))
              )
            )
            (if subCands
              (setq topCands subCands hiSet (pid:distinct-pids topCands))
            )
          )
        )
        ;; Step B: Prefer tight bottom-right corner (X>=62%, Y<=32%)
        (if (> (length hiSet) 1)
          (progn
            (setq subCands '())
            (foreach c topCands
              (if (pid:pt-in-tight-corner-p (nth 1 c) bbox)
                (setq subCands (cons c subCands))
              )
            )
            (if subCands
              (setq topCands subCands hiSet (pid:distinct-pids topCands))
            )
          )
        )
        ;; Step C: Prefer real titleblocks (attCount >= 4) over small 1-3 attr OPC blocks
        (if (> (length hiSet) 1)
          (progn
            (setq subCands '())
            (foreach c topCands
              (if (and (nth 6 c) (>= (nth 6 c) 4))
                (setq subCands (cons c subCands))
              )
            )
            (if subCands
              (setq topCands subCands hiSet (pid:distinct-pids topCands))
            )
          )
        )

        ;; Check if gf is obviously a multi-sheet super-container enclosing >=2 smaller geoFrames
        ;; that each contain distinct PIDs; if NOT, allow best bottom-right pick even if len(hiSet)>1
        (setq isSuperFrame nil)
        (if (> (length hiSet) 1)
          (progn
            (setq childPids '())
            (foreach gf2 geoFrames
              (if (and (not (equal gf2 gf))
                       (= (nth 0 gf2) layout)
                       (< (nth 3 gf2) (* 0.85 (nth 3 gf)))
                       (> (nth 3 gf2) (* 0.02 (nth 3 gf)))
                       (pid:pt-in-bbox-tol-p (nth 2 gf2) bbox 0.01))
                (foreach c inside
                  (if (pid:pt-in-bbox-tol-p (nth 1 c) (nth 1 gf2) 0.01)
                    (if (not (member (strcase (nth 2 c)) childPids))
                      (setq childPids (cons (strcase (nth 2 c)) childPids))
                    )
                  )
                )
              )
            )
            (if (>= (length childPids) 2) (setq isSuperFrame T))
          )
        )

        (if (and (not isSuperFrame) (or (= (length hiSet) 1) (> (length topCands) 0)))
          (progn
            (setq best (pid:pick-best-cand-in-bbox topCands bbox))
            (if best
              (setq rawBound
                (cons (list layout
                            bbox
                            (nth 2 best)
                            (nth 2 gf)
                            (nth 3 gf)
                            (nth 4 gf)
                            (nth 5 gf)
                            (nth 4 best)
                            (nth 3 best))
                      rawBound))
            )
          )
        )
      )
    )
  )

  ;; Prune any super-frame that strictly encloses >= 2 smaller bound frames with distinct PIDs
  (setq noSuper '())
  (foreach frB rawBound
    (setq childPids '())
    (foreach frA rawBound
      (if (and (not (equal frA frB))
               (= (nth 0 frA) (nth 0 frB))
               (< (nth 4 frA) (nth 4 frB))
               (pid:pt-in-bbox-tol-p (nth 3 frA) (nth 1 frB) 0.01))
        (if (not (member (strcase (nth 2 frA)) childPids))
          (setq childPids (cons (strcase (nth 2 frA)) childPids))
        )
      )
    )
    (if (<= (length childPids) 1)
      (setq noSuper (cons frB noSuper))
    )
  )

  ;; Deduplicate nested sub-frames (drop small @titleblock or inner margin inside outer sheet frame)
  (setq finalBound '())
  (foreach frA noSuper
    (setq dominated nil)
    (foreach frB noSuper
      (if (and (not dominated)
               (not (equal frA frB))
               (= (nth 0 frA) (nth 0 frB))
               (< (nth 4 frA) (nth 4 frB))
               (pid:pt-in-bbox-tol-p (nth 3 frA) (nth 1 frB) 0.01)
               (or (= (strcase (nth 2 frA)) (strcase (nth 2 frB)))
                   (and (<= (nth 4 frA) (* 0.20 (nth 4 frB)))
                        (>= (nth 8 frA) (nth 8 frB)))))
        (setq dominated T)
      )
    )
    (if (not dominated)
      (setq finalBound (cons frA finalBound))
    )
  )
  finalBound
)

;; Build per-layout unique-PID fallback map using strictly best priority per layout
(defun pid:build-layout-unique-pids (pidCands / layouts lay c minPri uniq lastPid res)
  (setq layouts '() res '())
  (foreach c pidCands
    (if (not (member (car c) layouts))
      (setq layouts (cons (car c) layouts))
    )
  )
  (foreach lay layouts
    (setq minPri 99)
    (foreach c pidCands
      (if (and (= (car c) lay) (< (nth 3 c) minPri))
        (setq minPri (nth 3 c))
      )
    )
    (setq uniq '() lastPid "")
    (foreach c pidCands
      (if (and (= (car c) lay) (= (nth 3 c) minPri))
        (if (not (member (strcase (nth 2 c)) uniq))
          (setq uniq (cons (strcase (nth 2 c)) uniq)
                lastPid (nth 2 c))
        )
      )
    )
    (if (= (length uniq) 1)
      (setq res (cons (cons lay lastPid) res))
    )
  )
  res
)


;; ---- v6.4: Bottom-Right Titleblock Anchor Engine ----
;; Build unique bottom-right titleblock anchors per layout from title-block grade PID candidates
;; Each anchor: (list layout brX brY pidStr srcDesc pri)
(defun pid:build-br-anchors (boundFrames pidCands / anchors fr bbox c pri attCnt pt key seen)
  (setq anchors '() seen '())
  ;; 1) From bound frames (use bottom-right corner of each bound frame)
  (foreach fr boundFrames
    (setq bbox (nth 1 fr))
    (if bbox
      (progn
        (setq key (strcat (nth 0 fr) "|" (strcase (nth 2 fr)) "|" (rtos (car (cadr bbox)) 2 0) "|" (rtos (cadr (car bbox)) 2 0)))
        (if (not (member key seen))
          (setq seen (cons key seen)
                anchors (cons (list (nth 0 fr) (car (cadr bbox)) (cadr (car bbox)) (nth 2 fr) (nth 7 fr) (nth 8 fr)) anchors))
        )
      )
    )
  )
  ;; 2) From high-confidence titleblock PID candidates (P0 CUSTOM, or P1/P2 ATT with attCount >= 4)
  ;;    This covers exploded outer borders where only @titleblock exists!
  (foreach c pidCands
    (setq pri    (nth 3 c)
          attCnt (if (nth 6 c) (nth 6 c) 0)
          pt     (nth 1 c))
    (if (and pt (or (= pri 0) (and (<= pri 2) (>= attCnt 4))))
      (progn
        (setq key (strcat (nth 0 c) "|" (strcase (nth 2 c)) "|" (rtos (car pt) 2 0) "|" (rtos (cadr pt) 2 0)))
        (if (not (member key seen))
          (setq seen (cons key seen)
                anchors (cons (list (nth 0 c) (car pt) (cadr pt) (nth 2 c) (nth 4 c) pri) anchors))
        )
      )
    )
  )
  anchors
)


(defun pid:pt-to-bbox-edge-dist (pt bbox / x y p1 p2 dx dy)
  (setq x (car pt) y (cadr pt) p1 (car bbox) p2 (cadr bbox))
  (setq dx (cond ((< x (car p1)) (- (car p1) x))
                 ((> x (car p2)) (- x (car p2)))
                 (T 0.0)))
  (setq dy (cond ((< y (cadr p1)) (- (cadr p1) y))
                 ((> y (cadr p2)) (- y (cadr p2)))
                 (T 0.0)))
  (sqrt (+ (* dx dx) (* dy dy)))
)

(defun pid:find-pid-by-pos (layout pt frames layoutUniquePids brAnchors
                            / maxArea minValidArea matched src bestArea bestDist fr curArea d hit bbox p1 p2 fw fh maxMargin
                              anc rx by dx dy score bestPri)
  (setq maxArea 0.0 matched nil src "")
  (foreach fr frames
    (if (and (= (nth 0 fr) layout) (> (nth 4 fr) maxArea))
      (setq maxArea (nth 4 fr))
    )
  )
  (setq minValidArea (* 0.005 maxArea))

  ;; Pass 1: enclosing bound frame bbox (2% tolerance, smallest enclosing sheet wins)
  (foreach fr frames
    (if (and (= (nth 0 fr) layout)
             (nth 1 fr)
             (pid:pt-in-bbox-tol-p pt (nth 1 fr) 0.02))
      (progn
        (setq curArea (nth 4 fr))
        (if (and (> curArea 0.0)
                 (>= curArea minValidArea)
                 (or (not bestArea) (< curArea bestArea)))
          (setq bestArea curArea matched (nth 2 fr) src "frame")
        )
      )
    )
  )

  ;; Pass 1.5: margin-nearest bound frame (instruments placed just outside frame border)
  (if (and (not matched) *PID-FRAME-MARGIN-FALLBACK*)
    (progn
      (setq bestDist nil)
      (foreach fr frames
        (if (and (= (nth 0 fr) layout) (nth 1 fr) (>= (nth 4 fr) minValidArea))
          (progn
            (setq bbox (nth 1 fr) p1 (car bbox) p2 (cadr bbox)
                  fw (abs (- (car p2) (car p1)))
                  fh (abs (- (cadr p2) (cadr p1)))
                  maxMargin (* *PID-FRAME-MARGIN-RATIO* (max fw fh))
                  d (pid:pt-to-bbox-edge-dist pt bbox))
            (if (and (<= d maxMargin) (or (not bestDist) (< d bestDist)))
              (setq bestDist d matched (nth 2 fr) src "frame-margin")
            )
          )
        )
      )
    )
  )

  ;; Pass 1.8: Bottom-Right Titleblock Anchor matching (works even when outer sheet border is exploded into LINEs!)
  ;; Any instrument in sheet K sits upper-left of sheet K's bottom-right @titleblock (rx >= x - tol, by <= y + tol)
  (if (and (not matched) *PID-BR-ANCHOR-FALLBACK* brAnchors)
    (progn
      (setq bestDist nil bestPri 99)
      (foreach anc brAnchors
        (if (= (nth 0 anc) layout)
          (progn
            (setq rx (nth 1 anc) by (nth 2 anc))
            (if (and (>= rx (- (car pt) *PID-BR-ANCHOR-TOL*))
                     (<= by (+ (cadr pt) *PID-BR-ANCHOR-TOL*)))
              (progn
                (setq dx (max 0.0 (- rx (car pt)))
                      dy (max 0.0 (- (cadr pt) by))
                      score (+ dx dy))
                (if (or (not bestDist) (< score bestDist))
                  (setq bestDist score matched (nth 3 anc) src "br-anchor")
                )
              )
            )
          )
        )
      )
    )
  )

  ;; Pass 2: single-PID layout fallback (exploded outer border on single-sheet drawings)
  (if (and (not matched) *PID-SINGLE-PID-FALLBACK*)
    (if (setq hit (assoc layout layoutUniquePids))
      (setq matched (cdr hit) src "layout")
    )
  )

  ;; Pass 3: optional bounded nearest-frame fallback
  (if (and (not matched) *PID-FRAME-ALLOW-NEAREST*)
    (progn
      (setq bestDist nil)
      (foreach fr frames
        (if (= (nth 0 fr) layout)
          (progn
            (setq d (pid:dist-2d pt (nth 3 fr)))
            (if (and (<= d *PID-FRAME-MAX-NEAREST-DIST*)
                     (or (not bestDist) (< d bestDist)))
              (setq bestDist d matched (nth 2 fr) src "nearest")
            )
          )
        )
      )
    )
  )
  (list (if matched matched "") src)
)

;; ---- Domain Validation & Normalization ----
(defun pid:clean-fail-action (raw / up)
  (setq up (strcase (pid:str-trim raw)))
  (cond
    ((= up "F0")   (setq up "FO"))
    ((= up "FL0")  (setq up "FLO"))
    ((= up "F.O.") (setq up "FO"))
    ((= up "F.C.") (setq up "FC"))
    ((= up "F.L.") (setq up "FL"))
    ((= up "F/O")  (setq up "FO"))
    ((= up "F/C")  (setq up "FC"))
    ((= up "AFO")  (setq up "FO"))
    ((= up "AFC")  (setq up "FC"))
  )
  (if (member up '("FO" "FC" "FL" "FLC" "FLO" "FI" "FA" "FAI" "FAO" "FAC" "FIP" "LOCK"))
    up
    ""
  )
)

(defun pid:extract-fail-action (effName atts / val pair tg cand)
  (setq val (pid:clean-fail-action (pid:assoc-first atts *PID-FAIL-ACTION-TAGS*)))
  (if (and (= val "")
           atts
           (pid:match-any-kw effName *PID-VALVE-BODY-KEYWORDS*))
    (foreach pair atts
      (if (= val "")
        (progn
          (setq tg (car pair))
          (if (not (member tg '("SIZE" "DN" "SPEC" "CLASS" "LINE" "PIPE" "SERVICE" "FLUID" "MEDIUM" "TAG" "INSTR.NO." "INSTR.FUNCTION" "INSTR.FUNC.")))
            (progn
              (setq cand (pid:clean-fail-action (cdr pair)))
              (if (/= cand "") (setq val cand))
            )
          )
        )
      )
    )
  )
  val
)

(defun pid:is-valve-func-p (func / up len lastCh)
  (setq up (strcase (pid:str-trim func))
        len (strlen up))
  (if (< len 2)
    nil
    (progn
      (setq lastCh (substr up len 1))
      (or (= lastCh "V")
          (member up '("PSV" "PRV" "PCV" "TCV" "FCV" "LCV" "BDV" "SDV" "ESDV" "XV" "XZV" "FV" "PV" "TV" "LV" "HV" "MOV" "ROV")))
    )
  )
)

(defun pid:is-digit-char-p (c) (and (>= c 48) (<= c 57)))

(defun pid:is-alpha-char-p (c)
  (or (and (>= c 65) (<= c 90))
      (and (>= c 97) (<= c 122)))
)

(defun pid:all-alpha-p (s / i len ok)
  (setq len (if s (strlen s) 0) i 1 ok (> len 0))
  (while (and ok (<= i len))
    (if (not (pid:is-alpha-char-p (ascii (substr s i 1))))
      (setq ok nil)
    )
    (setq i (1+ i))
  )
  ok
)

(defun pid:starts-with-digit-p (s)
  (if (and s (> (strlen s) 0))
    (pid:is-digit-char-p (ascii (substr s 1 1)))
    nil
  )
)

(defun pid:split-series-func (rawFunc / s len i rest)
  (setq s (pid:str-trim rawFunc)
        len (strlen s)
        i 0)
  (while (and (< i len) (pid:is-digit-char-p (ascii (substr s (1+ i) 1))))
    (setq i (1+ i))
  )
  (if (and (> i 0) (<= i *PID-MAX-SERIES-DIGITS*) (< i len))
    (progn
      (setq rest (substr s (1+ i)))
      (if (pid:all-alpha-p rest)
        (list (substr s 1 i) rest)
        (list "" s)
      )
    )
    (list "" s)
  )
)

(defun pid:is-equip-func-p (func / upFunc)
  (setq upFunc (strcase (pid:str-trim func)))
  (if (member upFunc *PID-EQUIP-EXCLUDE-FUNCS*) T nil)
)

(defun pid:valid-inst-p (func num / upFunc upNum)
  (setq upFunc (strcase (pid:str-trim func))
        upNum  (strcase (pid:str-trim num)))
  (cond
    ((or (= upFunc "") (= upNum "")) nil)
    ((or (vl-string-search "XXXX" upNum)
         (vl-string-search "INSTR" upNum)
         (vl-string-search "NO." upNum)
         (vl-string-search "XXXX" upFunc)) nil)
    ((pid:starts-with-digit-p upFunc) nil)
    (T T)
  )
)

(defun pid:classify-location (blockName / up)
  (setq up (strcase blockName))
  (cond
    ((vl-string-search "DCS" up) "DCS")
    ((vl-string-search "SIS" up) "SIS")
    ((vl-string-search "FIELD" up) "FIELD")
    ((vl-string-search "AUX" up) "AUX")
    ((vl-string-search "TAG" up) "TAG")
    (T "FIELD")
  )
)

(defun pid:find-nearest-fail (layout pt failList radius / bestDist bestFail px py rec rpt dx dy d)
  (setq bestDist radius bestFail "" px (car pt) py (cadr pt))
  (foreach rec failList
    (if (= (car rec) layout)
      (progn
        (setq rpt (cadr rec)
              dx  (abs (- px (car rpt))))
        (if (<= dx bestDist)
          (progn
            (setq dy (abs (- py (cadr rpt))))
            (if (<= dy bestDist)
              (progn
                (setq d (sqrt (+ (* dx dx) (* dy dy))))
                (if (<= d bestDist)
                  (setq bestDist d bestFail (caddr rec))
                )
              )
            )
          )
        )
      )
    )
  )
  bestFail
)

;; ---- v6.5 Layer Visibility & Package Scope Polygon Helpers ----
(defun pid:layer-visible-p (layNm / up hit rec col flg vis)
  (if (not *PID-SKIP-HIDDEN-LAYERS*)
    T
    (if (or (not layNm) (= (pid:str-trim layNm) ""))
      T
      (progn
        (setq up (strcase (pid:str-trim layNm))
              hit (assoc up *pid-scan-layer-vis-cache*))
        (if hit
          (cdr hit)
          (progn
            (setq rec (tblsearch "LAYER" layNm)
                  vis T)
            (if rec
              (progn
                (setq col (cdr (assoc 62 rec))
                      flg (cdr (assoc 70 rec)))
                (if (or (and col (< col 0))
                        (and flg (= 1 (logand 1 flg))))
                  (setq vis nil)
                )
              )
            )
            (setq *pid-scan-layer-vis-cache* (cons (cons up vis) *pid-scan-layer-vis-cache*))
            vis
          )
        )
      )
    )
  )
)

(defun pid:match-layer-p (layNm patList / up pat upP hit)
  (setq up (strcase (pid:str-trim layNm))
        hit nil)
  (if (and (/= up "") patList)
    (foreach pat patList
      (setq upP (strcase (pid:str-trim pat)))
      (if (and (not hit) (/= upP ""))
        (if (or (vl-string-search "*" upP) (vl-string-search "?" upP))
          (if (wcmatch up upP) (setq hit T))
          (if (vl-string-search upP up) (setq hit T))
        )
      )
    )
  )
  hit
)

(defun pid:poly-bbox-from-verts (verts / xs ys minX maxX minY maxY)
  (if (and verts (>= (length verts) 3))
    (progn
      (setq xs (mapcar 'car verts)
            ys (mapcar 'cadr verts)
            minX (apply 'min xs) maxX (apply 'max xs)
            minY (apply 'min ys) maxY (apply 'max ys))
      (if (and (> (- maxX minX) 0.1) (> (- maxY minY) 0.1))
        (list (list minX minY) (list maxX maxY))
        nil
      )
    )
    nil
  )
)

;; Extract closed or open polygon chain from LWPOLYLINE DXF (handles mirrored OCS)
(defun pid:lwpoly-pkg-geom (ent dxf / flag extr needTrans pts pair pt wpt pFirst pLast closed bbox)
  (setq flag (cdr (assoc 70 dxf))
        extr (cdr (assoc 210 dxf))
        needTrans (and extr (not (equal extr '(0.0 0.0 1.0) 1e-6)))
        pts '())
  (foreach pair dxf
    (if (= (car pair) 10)
      (progn
        (setq pt (list (float (cadr pair)) (float (caddr pair)) 0.0))
        (setq wpt (if needTrans (trans pt ent 0) pt))
        (setq pts (cons (list (float (car wpt)) (float (cadr wpt))) pts))
      )
    )
  )
  (setq pts (reverse pts))
  (if (>= (length pts) 2)
    (progn
      (setq pFirst (car pts)
            pLast  (last pts)
            closed (and (>= (length pts) 3)
                        (or (and flag (= 1 (logand 1 flag)))
                            (<= (pid:dist-2d pFirst pLast) 2.0))))
      (if closed
        (progn
          (setq bbox (pid:poly-bbox-from-verts pts))
          (if bbox (list "CLOSED" bbox pts) nil)
        )
        (list "OPEN" nil pts)
      )
    )
    nil
  )
)

;; Extract closed or open polygon chain from legacy 2D POLYLINE entity
(defun pid:2dpoly-pkg-geom (ent dxf / flag pts nxt ndxf p10 wpt pFirst pLast closed bbox)
  (setq flag (cdr (assoc 70 dxf))
        pts  '()
        nxt  (entnext ent))
  (while nxt
    (setq ndxf (entget nxt))
    (cond
      ((= (cdr (assoc 0 ndxf)) "VERTEX")
       (setq p10 (cdr (assoc 10 ndxf)))
       (if p10
         (progn
           (setq wpt (trans (list (float (car p10)) (float (cadr p10)) 0.0) ent 0))
           (setq pts (cons (list (float (car wpt)) (float (cadr wpt))) pts))
         )
       )
       (setq nxt (entnext nxt)))
      ((= (cdr (assoc 0 ndxf)) "SEQEND")
       (setq nxt nil))
      (T
       (setq nxt (entnext nxt)))
    )
  )
  (setq pts (reverse pts))
  (if (>= (length pts) 2)
    (progn
      (setq pFirst (car pts)
            pLast  (last pts)
            closed (and (>= (length pts) 3)
                        (or (and flag (= 1 (logand 1 flag)))
                            (<= (pid:dist-2d pFirst pLast) 2.0))))
      (if closed
        (progn
          (setq bbox (pid:poly-bbox-from-verts pts))
          (if bbox (list "CLOSED" bbox pts) nil)
        )
        (list "OPEN" nil pts)
      )
    )
    nil
  )
)

;; Extract closed or open polygon chain from VLA AcDbPolyline / AcDb2dPolyline inside block/XREF
(defun pid:vla-poly-pkg-geom (vlaObj mat / objNm stride coords sa lst n i wpt pts pFirst pLast closed isCl bbox)
  (setq pts '()
        objNm (vla-get-ObjectName vlaObj)
        stride (if (= objNm "AcDb2dPolyline") 3 2))
  (vl-catch-all-apply
    '(lambda ()
       (setq sa (vlax-variant-value (vla-get-Coordinates vlaObj))
             lst (vlax-safearray->list sa)
             n (length lst)
             i 0)
       (while (< (+ i 1) n)
         (setq wpt (pid:mat-apply-pt mat (list (float (nth i lst)) (float (nth (1+ i) lst)) 0.0)))
         (setq pts (cons (list (car wpt) (cadr wpt)) pts))
         (setq i (+ i stride))
       )
     )
  )
  (setq pts (reverse pts))
  (if (>= (length pts) 2)
    (progn
      (setq pFirst (car pts)
            pLast  (last pts)
            isCl   (vl-catch-all-apply 'vla-get-Closed (list vlaObj))
            closed (and (>= (length pts) 3)
                        (or (and (not (vl-catch-all-error-p isCl)) (= :vlax-true isCl))
                            (<= (pid:dist-2d pFirst pLast) 2.0))))
      (if closed
        (progn
          (setq bbox (pid:poly-bbox-from-verts pts))
          (if bbox (list "CLOSED" bbox pts) nil)
        )
        (list "OPEN" nil pts)
      )
    )
    nil
  )
)

;; Stitch open LWPOLYLINE / POLYLINE / LINE chains on package layers into closed polygons
(defun pid:stitch-chains-to-polys (chains tol / used idx n res curVerts startPt curPt progressed
                                                 i ch a b addVerts bbox)
  (setq n (length chains)
        used '()
        res '()
        idx 0)
  (while (< idx n)
    (if (not (member idx used))
      (progn
        (setq ch (nth idx chains)
              used (cons idx used)
              startPt (car ch)
              curPt (last ch)
              curVerts ch
              progressed T)
        (while (and progressed (> (pid:dist-2d startPt curPt) tol))
          (setq progressed nil i 0)
          (while (and (not progressed) (< i n))
            (if (not (member i used))
              (progn
                (setq ch (nth i chains)
                      a (car ch)
                      b (last ch)
                      addVerts nil)
                (cond
                  ((<= (pid:dist-2d curPt a) tol)
                   (setq curPt b addVerts (cdr ch)))
                  ((<= (pid:dist-2d curPt b) tol)
                   (setq curPt a addVerts (cdr (reverse ch))))
                )
                (if addVerts
                  (setq curVerts (append curVerts addVerts)
                        used (cons i used)
                        progressed T)
                )
              )
            )
            (setq i (1+ i))
          )
          ;; Also attempt prepending onto startPt if forward end hit a fork/dead-end
          (if (and (not progressed) (> (pid:dist-2d startPt curPt) tol))
            (progn
              (setq i 0)
              (while (and (not progressed) (< i n))
                (if (not (member i used))
                  (progn
                    (setq ch (nth i chains)
                          a (car ch)
                          b (last ch)
                          addVerts nil)
                    (cond
                      ((<= (pid:dist-2d startPt b) tol)
                       (setq startPt a addVerts (reverse (cdr (reverse ch)))))
                      ((<= (pid:dist-2d startPt a) tol)
                       (setq startPt b addVerts (reverse (cdr ch))))
                    )
                    (if addVerts
                      (setq curVerts (append addVerts curVerts)
                            used (cons i used)
                            progressed T)
                    )
                  )
                )
                (setq i (1+ i))
              )
            )
          )
        )
        (if (and (>= (length curVerts) 4)
                 (<= (pid:dist-2d startPt curPt) tol))
          (progn
            (setq bbox (pid:poly-bbox-from-verts curVerts))
            (if bbox (setq res (cons (list bbox curVerts) res)))
          )
        )
      )
    )
    (setq idx (1+ idx))
  )
  res
)

;; O(V) Ray-Casting point-in-polygon check (handles arbitrary concave/L-shaped polylines)
(defun pid:pt-in-poly-p (pt verts / px py p1 pN prev cur xi yi xj yj inside cond1 xInt)
  (setq inside nil)
  (if (and pt verts (>= (length verts) 3))
    (progn
      (setq px (float (car pt))
            py (float (cadr pt))
            p1 (car verts)
            pN (last verts)
            prev pN)
      (foreach cur verts
        (setq xi (float (car cur))
              yi (float (cadr cur))
              xj (float (car prev))
              yj (float (cadr prev))
              cond1 (or (and (> yi py) (<= yj py))
                        (and (> yj py) (<= yi py))))
        (if cond1
          (progn
            (setq xInt (+ xi (/ (* (- py yi) (- xj xi)) (- yj yi))))
            (if (< px xInt)
              (setq inside (not inside))
            )
          )
        )
        (setq prev cur)
      )
    )
  )
  inside
)

;; Return "VENDOR" if pt falls inside any package scope polygon on same layout
(defun pid:find-package-scope (layout pt pkgPolys / hit poly bbox verts)
  (setq hit "")
  (if (and pt pkgPolys)
    (foreach poly pkgPolys
      (if (and (= hit "") (= (nth 0 poly) layout))
        (progn
          (setq bbox (nth 1 poly)
                verts (nth 2 poly))
          (if (and (pid:pt-in-bbox-tol-p pt bbox 0.005)
                   (pid:pt-in-poly-p pt verts))
            (setq hit "VENDOR")
          )
        )
      )
    )
  )
  hit
)

;; ---- Fast Pure-DXF Helpers (v6.5 Performance Optimization) ----
;; Walk DXF ATTRIB sub-entities in native C speed: returns (list ((TAG . VAL) ...) firstAttPt)
(defun pid:dxf-get-atts (ent / res firstPt cur ed typ tg val p10)
  (setq res '()
        firstPt nil
        cur (entnext ent))
  (while cur
    (setq ed (entget cur)
          typ (cdr (assoc 0 ed)))
    (cond
      ((= typ "ATTRIB")
       (setq tg  (strcase (pid:str-trim (cdr (assoc 2 ed))))
             val (pid:str-trim (cdr (assoc 1 ed))))
       (if (/= val "")
         (progn
           (setq res (cons (cons tg val) res))
           (if (and (null firstPt) (setq p10 (cdr (assoc 10 ed))))
             (setq firstPt (list (float (car p10)) (float (cadr p10))))
           )
         )
       )
       (setq cur (entnext cur)))
      ((= typ "SEQEND")
       (setq cur nil))
      (T
       (setq cur (entnext cur)))
    )
  )
  (list res firstPt)
)

;; Read XDATA lineNo directly from DXF ename (no COM round-trip)
(defun pid:get-xdata-lineno-ent (ent / ed g d v)
  (setq v "")
  (if ent
    (progn
      (setq ed (entget ent (list *EX:XDATA*)))
      (if (and ed (= "INSERT" (cdr (assoc 0 ed))))
        (foreach g (cdr (assoc -3 ed))
          (if (= (strcase (car g)) (strcase *EX:XDATA*))
            (foreach d (cdr g)
              (if (= (car d) 1000) (setq v (pid:str-trim (cdr d))))
            )
          )
        )
      )
    )
  )
  v
)

;; Fast pre-check: can this attribute list possibly produce a PID candidate?
;; Avoids expensive pid:get-atts-full COM calls on 5,000+ pipe-spec / equipment / label blocks!
(defun pid:dxf-atts-may-have-pid-p (atts blockName / modeUp hit pair tg valUp pref)
  (setq modeUp (strcase (pid:str-trim *PID-EXTRACT-MODE*))
        hit nil)
  (if (and atts (/= modeUp "TEXT"))
    (if (and *PID-CUSTOM-ATT-PROMPTS*
             (or (= modeUp "AUTO") (= modeUp "ATTR"))
             (or (null *PID-TITLE-BLOCK-KEYWORDS*)
                 (pid:match-any-kw blockName *PID-TITLE-BLOCK-KEYWORDS*)))
      (setq hit T)
      (foreach pair atts
        (if (not hit)
          (progn
            (setq tg (car pair)
                  valUp (strcase (cdr pair)))
            (cond
              ((and *PID-CUSTOM-ATT-TAGS*
                    (or (= modeUp "AUTO") (= modeUp "ATTR"))
                    (pid:match-any-exact-or-wc tg *PID-CUSTOM-ATT-TAGS*))
               (setq hit T))
              ((and (= modeUp "AUTO")
                    (member tg *PID-FRAME-NO-TAGS*)
                    (not (vl-string-search "NO." valUp)))
               (setq hit T))
              ((or (= modeUp "AUTO") (= modeUp "PREFIX"))
               (foreach pref *PID-NO-PREFIXES*
                 (if (and (not hit) (vl-string-search (strcase pref) valUp))
                   (setq hit T)
                 )
               ))
            )
          )
        )
      )
    )
  )
  hit
)

;; Pre-index ALL layer visibility + package layer names + ONLY recursive/frame block definitions via pure DXF tblnext
;; Eliminates 10,000+ slow COM vla-Item / vlax-for / O(N^2) assoc calls!
(defun pid:preindex-layers-and-blocks (/ lr ln col flg vis pkgCsv
                                         modeAllowsText bn bnKey bflg isXref
                                         be bd etyp blay hasIns hasText hasPkg hasXrefPoly
                                         lineOrPolyCnt minX maxX minY maxY p10 p11 pair isFrameCand)
  (setq *pid-scan-layer-vis-cache* '()
        *pid-scan-pkg-layer-names* '()
        *pid-scan-has-hidden-layers* nil
        *pid-scan-recurse-set* '()
        *pid-scan-frame-defs* '()
        *pid-scan-preindexed* T
        pkgCsv ""
        modeAllowsText (pid:mode-allows-text-p))

  ;; 1. Layer table pass
  (setq lr (tblnext "LAYER" T))
  (while lr
    (setq ln  (cdr (assoc 2 lr))
          col (cdr (assoc 62 lr))
          flg (cdr (assoc 70 lr))
          vis (not (and *PID-SKIP-HIDDEN-LAYERS*
                        (or (and col (< col 0))
                            (and flg (= 1 (logand 1 flg)))))))
    (setq *pid-scan-layer-vis-cache* (cons (cons (strcase ln) vis) *pid-scan-layer-vis-cache*))
    (if (not vis) (setq *pid-scan-has-hidden-layers* T))
    (if (and vis (pid:match-layer-p ln *PID-PACKAGE-LAYERS*))
      (progn
        (setq *pid-scan-pkg-layer-names* (cons (strcase ln) *pid-scan-pkg-layer-names*))
        (setq pkgCsv (if (= pkgCsv "") ln (strcat pkgCsv "," ln)))
      )
    )
    (setq lr (tblnext "LAYER"))
  )

  ;; 2. Block definition table pass (pure DXF entity walk)
  (setq lr (tblnext "BLOCK" T))
  (while lr
    (setq bn    (cdr (assoc 2 lr))
          bnKey (strcase bn)
          bflg  (cdr (assoc 70 lr)))
    (if (not (pid:skip-def-name-p bnKey))
      (progn
        (setq isXref (and bflg (= 4 (logand 4 bflg)))
              hasIns nil hasText nil hasPkg nil hasXrefPoly nil
              lineOrPolyCnt 0
              minX 1e30 maxX -1e30 minY 1e30 maxY -1e30)
        (if isXref
          (setq *pid-scan-recurse-set* (cons (cons bnKey T) *pid-scan-recurse-set*))
          (progn
            (setq be (cdr (assoc -2 lr)))
            (while be
              (setq bd (entget be)
                    etyp (cdr (assoc 0 bd)))
              (cond
                ((= etyp "INSERT")
                 (setq hasIns T))
                ((or (= etyp "TEXT") (= etyp "MTEXT"))
                 (if modeAllowsText (setq hasText T)))
                ((or (= etyp "LWPOLYLINE") (= etyp "POLYLINE"))
                 (setq lineOrPolyCnt (1+ lineOrPolyCnt))
                 (if *pid-scan-pkg-layer-names*
                   (progn
                     (setq blay (strcase (cdr (assoc 8 bd))))
                     (if (member blay *pid-scan-pkg-layer-names*) (setq hasPkg T))
                   )
                 )
                 (if (= etyp "LWPOLYLINE")
                   (foreach pair bd
                     (if (= (car pair) 10)
                       (progn
                         (if (< (cadr pair) minX) (setq minX (cadr pair)))
                         (if (> (cadr pair) maxX) (setq maxX (cadr pair)))
                         (if (< (caddr pair) minY) (setq minY (caddr pair)))
                         (if (> (caddr pair) maxY) (setq maxY (caddr pair)))
                       )
                     )
                   )
                 ))
                ((= etyp "LINE")
                 (setq lineOrPolyCnt (1+ lineOrPolyCnt))
                 (if *pid-scan-pkg-layer-names*
                   (progn
                     (setq blay (strcase (cdr (assoc 8 bd))))
                     (if (member blay *pid-scan-pkg-layer-names*) (setq hasPkg T))
                   )
                 )
                 (setq p10 (cdr (assoc 10 bd)) p11 (cdr (assoc 11 bd)))
                 (if p10
                   (progn
                     (if (< (car p10) minX) (setq minX (car p10)))
                     (if (> (car p10) maxX) (setq maxX (car p10)))
                     (if (< (cadr p10) minY) (setq minY (cadr p10)))
                     (if (> (cadr p10) maxY) (setq maxY (cadr p10)))
                   )
                 )
                 (if p11
                   (progn
                     (if (< (car p11) minX) (setq minX (car p11)))
                     (if (> (car p11) maxX) (setq maxX (car p11)))
                     (if (< (cadr p11) minY) (setq minY (cadr p11)))
                     (if (> (cadr p11) maxY) (setq maxY (cadr p11)))
                   )
                 ))
              )
              (setq be (entnext be))
            )
            (if (or hasIns hasText hasPkg)
              (setq *pid-scan-recurse-set* (cons (cons bnKey T) *pid-scan-recurse-set*))
            )
            (setq isFrameCand
              (or (and *PID-FRAME-KEYWORDS* (pid:match-any-kw bn *PID-FRAME-KEYWORDS*))
                  (and (null *PID-FRAME-KEYWORDS*)
                       (>= lineOrPolyCnt 4)
                       (> (- maxX minX) 100.0)
                       (> (- maxY minY) 80.0))))
            (if isFrameCand
              (setq *pid-scan-frame-defs* (cons (cons bnKey T) *pid-scan-frame-defs*))
            )
          )
        )
      )
    )
    (setq lr (tblnext "BLOCK"))
  )
  pkgCsv
)

;; ---- Nested Block Recursion Helpers ----
;; Cache block-definition scan profile ONCE per unique block definition:
;; Returns: (list blkDef isLayout isXref hasChildInsert hasScanEntity blkOrigin)
(defun pid:get-blk-scan-info (rawName rawKey / hit blkDef isLayout isXref cnt hasIns hasScan orig objNm cl subLay info)
  (if (and *pid-scan-preindexed* (not (assoc rawKey *pid-scan-recurse-set*)))
    (list nil nil nil nil nil '(0.0 0.0 0.0))
    (progn
      (setq hit (assoc rawKey *pid-scan-child-cache*))
      (if hit
        (cdr hit)
        (progn
          (setq blkDef nil isLayout nil isXref nil hasIns nil hasScan nil orig '(0.0 0.0 0.0))
          (setq blkDef (vl-catch-all-apply 'vla-Item (list *pid-scan-blocks* rawName)))
          (if (and blkDef (not (vl-catch-all-error-p blkDef)))
            (progn
              (setq isLayout (= :vlax-true (vl-catch-all-apply 'vla-get-IsLayout (list blkDef)))
                    isXref   (= :vlax-true (vl-catch-all-apply 'vla-get-IsXRef (list blkDef)))
                    cnt      (vl-catch-all-apply 'vla-get-Count (list blkDef)))
              (if (and isXref (or (vl-catch-all-error-p cnt) (= cnt 0)))
                (if (not (member rawName *pid-scan-unloaded-xrefs*))
                  (setq *pid-scan-unloaded-xrefs* (cons rawName *pid-scan-unloaded-xrefs*))
                )
                (if (and (not isLayout) (not (vl-catch-all-error-p cnt)) (> cnt 0))
                  (progn
                    (setq orig (pid:get-blk-origin blkDef))
                    (vl-catch-all-apply
                      '(lambda ()
                         (vlax-for subObj blkDef
                           (if (not (and hasIns hasScan))
                             (progn
                               (setq objNm (vla-get-ObjectName subObj))
                               (cond
                                 ((= objNm "AcDbBlockReference") (setq hasIns T hasScan T))
                                 ((or (= objNm "AcDbText") (= objNm "AcDbMText")) (setq hasScan T))
                                 ((or (= objNm "AcDbPolyline") (= objNm "AcDb2dPolyline"))
                                  (setq subLay (vl-catch-all-apply 'vla-get-Layer (list subObj)))
                                  (if (vl-catch-all-error-p subLay) (setq subLay ""))
                                  (if (pid:match-layer-p subLay *PID-PACKAGE-LAYERS*)
                                    (setq hasScan T)
                                    (if isXref
                                      (progn
                                        (setq cl (vl-catch-all-apply 'vla-get-Closed (list subObj)))
                                        (if (and (not (vl-catch-all-error-p cl)) (= :vlax-true cl)) (setq hasScan T))
                                      )
                                    )
                                  ))
                                 ((= objNm "AcDbLine")
                                  (if *pid-scan-pkg-layer-names*
                                    (progn
                                      (setq subLay (vl-catch-all-apply 'vla-get-Layer (list subObj)))
                                      (if (and (not (vl-catch-all-error-p subLay))
                                               (pid:match-layer-p subLay *PID-PACKAGE-LAYERS*))
                                        (setq hasScan T)
                                      )
                                    )
                                  ))
                               )
                             )
                           )
                         )
                       )
                    )
                  )
                )
              )
            )
            (setq blkDef nil)
          )
          (setq info (list blkDef isLayout isXref hasIns hasScan orig))
          (setq *pid-scan-child-cache* (cons (cons rawKey info) *pid-scan-child-cache*))
          info
        )
      )
    )
  )
)

(defun pid:skip-def-name-p (rawKey)
  (or (= rawKey "")
      (wcmatch rawKey "`*D*,`*X*,`*A*,`*MODEL_SPACE,`*PAPER_SPACE*"))
)

;; Check whether current *PID-EXTRACT-MODE* allows TEXT/MTEXT scanning
(defun pid:mode-allows-text-p (/ m)
  (setq m (strcase (pid:str-trim *PID-EXTRACT-MODE*)))
  (and *PID-SCAN-TEXT-PID*
       (or (= m "AUTO") (= m "PREFIX") (= m "TEXT")))
)

;; Inspect a TEXT/MTEXT VLA object (top-level or nested) for PID number candidate
(defun pid:scan-text-obj (vlaObj layout mat depth srcTag / rawTxt pidHit geom pt pri)
  (if (pid:mode-allows-text-p)
    (progn
      (setq rawTxt (vl-catch-all-apply 'vla-get-TextString (list vlaObj)))
      (if (and (not (vl-catch-all-error-p rawTxt)) (= (type rawTxt) 'STR) (/= rawTxt ""))
        (progn
          (setq pidHit (pid:extract-pid-token rawTxt))
          (if pidHit
            (progn
              (setq geom (pid:get-entity-geom vlaObj mat depth)
                    pt   (nth 0 geom)
                    pri  (if (= (cadr pidHit) "exact") 2 3))
              (setq *pid-scan-pid-cands*
                (cons (list layout pt (car pidHit) pri srcTag "TEXT" 0) *pid-scan-pid-cands*))
            )
          )
        )
      )
    )
  )
)

;; Recursive block scanner (top-level & nested INSERTs + loaded XREFs)
(defun pid:scan-insert (vlaObj layout mat depth handlePath visitedStack
                        / insLay effName rawName rawKey atts attsFull geom pt wcsBbox coordSrc
                          isInterlock isInst isOpc titleBlkOk modeUp
                          failVal fChk nChk area
                          attEntry tg prm val attPt pidHit customHit customVal
                          blkDef isXref isLayout cnt hasChildren blkOrigin childMat
                          subHandle subType subLay subGeom subBbox subClosed pkgG sp ep wsp wep)
  (setq insLay (vl-catch-all-apply 'vla-get-Layer (list vlaObj)))
  (if (or (vl-catch-all-error-p insLay) (/= (type insLay) 'STR)) (setq insLay "0"))
  (if (or (= depth 0) (= (strcase insLay) "0") (pid:layer-visible-p insLay))
    (progn
      (setq effName (pid:get-eff-name vlaObj)
            rawName (pid:get-raw-name vlaObj)
            rawKey  (strcase rawName)
            atts    (pid:get-atts vlaObj)
            geom    (pid:get-entity-geom vlaObj mat depth)
            pt      (nth 0 geom)
            wcsBbox (nth 1 geom)
            coordSrc (nth 2 geom)
            isInterlock (pid:match-any-kw effName *PID-INTERLOCK-KEYWORDS*)
            isOpc       (pid:match-any-kw effName *PID-OPC-BLOCK-KEYWORDS*)
            modeUp      (strcase (pid:str-trim *PID-EXTRACT-MODE*))
            isInst nil)

      ;; 0. Independently collect valve-body FAILACTION from ANY block without valid tag
      (if atts
        (progn
          (setq failVal (pid:extract-fail-action effName atts))
          (if (/= failVal "")
            (progn
              (setq fChk (cadr (pid:split-series-func (pid:assoc-first atts '("INSTR.FUNCTION" "INSTR.FUNC." "FG"))))
                    nChk (pid:assoc-first atts '("INSTR.NO." "XXXX")))
              (if (not (pid:valid-inst-p fChk nChk))
                (setq *pid-scan-fails*
                  (cons (list layout pt failVal effName handlePath depth coordSrc)
                        *pid-scan-fails*))
              )
            )
          )
        )
      )

      ;; 1. Match instrument / valve / interlock leaf block
      (if (or (pid:match-any-kw effName *PID-INST-KEYWORDS*)
              isInterlock
              (assoc "INSTR.NO." atts)
              (assoc "INSTR.FUNCTION" atts)
              (assoc "INSTR.FUNC." atts)
              (assoc "INSTR.FUNCTION." atts)
              (and (assoc "FG" atts) (assoc "XXXX" atts)))
        (progn
          (setq isInst T)
          (if (> depth 0)
            (setq *pid-scan-nested-cnt* (1+ *pid-scan-nested-cnt*))
          )
          (setq *pid-scan-insts*
            (cons (list effName layout pt handlePath atts depth coordSrc isInterlock (pid:get-xdata-lineno vlaObj) insLay)
                  *pid-scan-insts*))
        )
      )

      ;; 2. Decoupled PID label extraction from ALL attributes (fast pre-filtered)
      (setq titleBlkOk (or (null *PID-TITLE-BLOCK-KEYWORDS*)
                           (pid:match-any-kw effName *PID-TITLE-BLOCK-KEYWORDS*)))
      (if (and (not isInst)
               (not isOpc)
               (/= modeUp "TEXT")
               titleBlkOk
               atts
               (pid:dxf-atts-may-have-pid-p atts effName))
        (progn
          (setq attsFull (pid:get-atts-full vlaObj rawName mat depth pt))
          (foreach attEntry attsFull
            (setq tg    (nth 0 attEntry)
                  prm   (nth 1 attEntry)
                  val   (nth 2 attEntry)
                  attPt (nth 3 attEntry))

            ;; Priority 0: Custom Tag / Prompt match (explicitly configured by user)
            (setq customHit
              (or (and *PID-CUSTOM-ATT-TAGS* (pid:match-any-exact-or-wc tg *PID-CUSTOM-ATT-TAGS*))
                  (and *PID-CUSTOM-ATT-PROMPTS* (pid:match-any-exact-or-wc prm *PID-CUSTOM-ATT-PROMPTS*))))
            (if (and customHit (or (= modeUp "AUTO") (= modeUp "ATTR")))
              (progn
                (setq customVal (pid:apply-custom-prefix val *PID-CUSTOM-VALUE-PREFIX*))
                (if (/= customVal "")
                  (setq *pid-scan-pid-cands*
                    (cons (list layout attPt customVal 0
                                (strcat "CUSTOM:" effName "[" (if (/= prm "") prm tg) "]")
                                "CUSTOM" (length attsFull))
                          *pid-scan-pid-cands*))
                )
              )
            )

            ;; Priority 1/2: Prefix-based PID pattern match (e.g. PID-30 / P&ID-30)
            (if (or (= modeUp "AUTO") (= modeUp "PREFIX"))
              (progn
                (setq pidHit (pid:extract-pid-token val))
                (if pidHit
                  (setq *pid-scan-pid-cands*
                    (cons (list layout attPt (car pidHit)
                                (if (= (cadr pidHit) "exact") 1 2)
                                (strcat "ATT:" effName)
                                "ATT" (length attsFull))
                          *pid-scan-pid-cands*))
                )
              )
            )

            ;; Priority 4: Legacy explicit tag fallback (only in AUTO mode)
            (if (and (= modeUp "AUTO")
                     (member tg *PID-FRAME-NO-TAGS*)
                     (not (vl-string-search "NO." (strcase val))))
              (setq *pid-scan-pid-cands*
                (cons (list layout attPt val 4
                            (strcat "TAG:" effName "[" tg "]")
                            "TAG" (length attsFull))
                      *pid-scan-pid-cands*))
            )
          )
        )
      )

      ;; 3. Lookup CACHED block-definition scan profile (O(1) fast reject via preindex!)
      (setq isXref nil hasChildren nil blkDef nil isLayout nil cnt nil blkOrigin '(0.0 0.0 0.0))
      (if (and (not isInst)
               (not (pid:skip-def-name-p rawKey)))
        (progn
          (setq subGeom (pid:get-blk-scan-info rawName rawKey)
                blkDef      (nth 0 subGeom)
                isLayout    (nth 1 subGeom)
                isXref      (nth 2 subGeom)
                hasChildren (nth 3 subGeom)
                cnt         (nth 4 subGeom)
                blkOrigin   (nth 5 subGeom))
          (if (and isXref cnt)
            (setq *pid-scan-xref-cnt* (1+ *pid-scan-xref-cnt*))
          )
        )
      )

      ;; 4. Collect candidate sheet border bbox (decoupled: does NOT require attributes on outer frame!)
      (if (and (not isInst)
               (not isOpc)
               wcsBbox
               (not (and isXref hasChildren))
               (or (null *PID-FRAME-KEYWORDS*)
                   (pid:match-any-kw effName *PID-FRAME-KEYWORDS*))
               (pid:valid-frame-aspect-p wcsBbox))
        (progn
          (setq area (pid:bbox-area wcsBbox))
          (if (> area 0.0)
            (setq *pid-scan-geo-frames*
              (cons (list layout wcsBbox pt area effName "BLOCK" handlePath)
                    *pid-scan-geo-frames*))
          )
        )
      )

      ;; 5. Recurse ONLY if block definition actually contains INSERT / TEXT / MTEXT / closed LWPOLYLINE / package scope!
      ;; Checks subType BEFORE querying Layer COM property to avoid wasted COM overhead!
      (if (and *PID-SCAN-NESTED*
               (not isInst)
               blkDef
               (not isLayout)
               cnt
               (< depth *PID-MAX-NEST-DEPTH*)
               (not (member rawKey visitedStack)))
        (progn
          (setq childMat (pid:mat-mul mat (pid:insert-xform vlaObj blkOrigin)))
          (vl-catch-all-apply
            '(lambda ()
               (vlax-for subObj blkDef
                 (setq subType (vla-get-ObjectName subObj))
                 (if (or (= "AcDbBlockReference" subType)
                         (= "AcDbPolyline" subType)
                         (= "AcDb2dPolyline" subType)
                         (and (pid:mode-allows-text-p)
                              (or (= "AcDbText" subType) (= "AcDbMText" subType)))
                         (and (= "AcDbLine" subType) *pid-scan-pkg-layer-names*))
                   (progn
                     (setq subLay (vl-catch-all-apply 'vla-get-Layer (list subObj)))
                     (if (or (vl-catch-all-error-p subLay) (/= (type subLay) 'STR)) (setq subLay "0"))
                     (if (or (= (strcase subLay) "0") (pid:layer-visible-p subLay))
                       (cond
                         ((= "AcDbBlockReference" subType)
                          (setq subHandle (vl-catch-all-apply 'vla-get-Handle (list subObj)))
                          (if (vl-catch-all-error-p subHandle) (setq subHandle "?"))
                          (pid:scan-insert
                            subObj
                            layout
                            childMat
                            (1+ depth)
                            (strcat handlePath "/" subHandle)
                            (cons rawKey visitedStack)))
                         ((or (= "AcDbText" subType) (= "AcDbMText" subType))
                          (pid:scan-text-obj subObj layout childMat (1+ depth) (strcat "NTEXT:" effName)))
                         ((or (= "AcDbPolyline" subType) (= "AcDb2dPolyline" subType))
                          (if (and *pid-scan-pkg-layer-names* (member (strcase subLay) *pid-scan-pkg-layer-names*))
                            (progn
                              (setq pkgG (pid:vla-poly-pkg-geom subObj childMat))
                              (if pkgG
                                (if (= (car pkgG) "CLOSED")
                                  (setq *pid-scan-pkg-polys*
                                    (cons (list layout (nth 1 pkgG) (nth 2 pkgG) subLay)
                                          *pid-scan-pkg-polys*))
                                  (setq *pid-scan-pkg-chains*
                                    (cons (list layout (nth 2 pkgG))
                                          *pid-scan-pkg-chains*))
                                )
                              )
                            )
                            (if (and *PID-SCAN-POLYLINE-FRAMES* isXref (= "AcDbPolyline" subType))
                              (progn
                                (setq subClosed (vl-catch-all-apply 'vla-get-Closed (list subObj)))
                                (if (and (not (vl-catch-all-error-p subClosed)) (= :vlax-true subClosed))
                                  (progn
                                    (setq subGeom (pid:get-entity-geom subObj childMat (1+ depth))
                                          subBbox (nth 1 subGeom))
                                    (if (and subBbox (pid:valid-frame-aspect-p subBbox))
                                      (setq *pid-scan-geo-frames*
                                        (cons (list layout subBbox (nth 0 subGeom) (pid:bbox-area subBbox)
                                                    (strcat "NPOLY:" effName) "POLYLINE" handlePath)
                                              *pid-scan-geo-frames*))
                                    )
                                  )
                                )
                              )
                            )
                          ))
                         ((and (= "AcDbLine" subType)
                               *pid-scan-pkg-layer-names*
                               (member (strcase subLay) *pid-scan-pkg-layer-names*))
                          (setq sp (vlax-safearray->list (vlax-variant-value (vla-get-StartPoint subObj)))
                                ep (vlax-safearray->list (vlax-variant-value (vla-get-EndPoint subObj)))
                                wsp (pid:mat-apply-pt childMat sp)
                                wep (pid:mat-apply-pt childMat ep))
                          (setq *pid-scan-pkg-chains*
                            (cons (list layout (list (list (car wsp) (cadr wsp)) (list (car wep) (cadr wep))))
                                  *pid-scan-pkg-chains*))
                         )
                       )
                     )
                   )
                 )
               )
             )
          )
        )
      )
    )
  )
)

;; Shared drawing scanner used by EXINST, EXINST_RAW, and EXINST_FRAMES

;; Ultra-fast pure-DXF TEXT/MTEXT reader (avoids COM vlax-ename->vla-object & GetBoundingBox on 50,000+ texts!)
(defun pid:dxf-text-string (dxf / chunks pair s)
  (setq chunks '())
  (foreach pair dxf
    (if (or (= (car pair) 3) (= (car pair) 1))
      (setq chunks (cons (cdr pair) chunks))
    )
  )
  (if chunks (apply 'strcat (reverse chunks)) "")
)

(defun pid:fast-scan-dxf-text (dxf layout srcTag / rawTxt up maybePid pidHit pt pri p10)
  (setq rawTxt (pid:dxf-text-string dxf))
  (if (and (>= (strlen rawTxt) 4) (<= (strlen rawTxt) 300))
    (progn
      (setq up (strcase rawTxt) maybePid nil)
      (foreach pref *PID-NO-PREFIXES*
        (if (and (not maybePid) (vl-string-search (strcase pref) up))
          (setq maybePid T)
        )
      )
      (if maybePid
        (progn
          (setq pidHit (pid:extract-pid-token rawTxt))
          (if pidHit
            (progn
              (setq p10 (cdr (assoc 10 dxf))
                    pt  (if p10 (list (float (car p10)) (float (cadr p10))) '(0.0 0.0))
                    pri (if (= (cadr pidHit) "exact") 2 3))
              (setq *pid-scan-pid-cands*
                (cons (list layout pt (car pidHit) pri srcTag "TEXT" 0) *pid-scan-pid-cands*))
            )
          )
        )
      )
    )
  )
)

(defun pid:get-blocks (/ app doc ss ent db res)
  (setq res nil
        app (vlax-get-acad-object))
  (if app
    (progn
      (setq doc (vl-catch-all-apply 'vla-get-ActiveDocument (list app)))
      (if (and doc (not (vl-catch-all-error-p doc)))
        (setq res (vl-catch-all-apply 'vla-get-Blocks (list doc)))
      )
    )
  )
  (if (or (not res) (vl-catch-all-error-p res))
    (progn
      (setq ent (entlast))
      (if (and (not ent) (setq ss (ssget "_X")))
        (setq ent (ssname ss 0))
      )
      (if ent
        (progn
          (setq db (vl-catch-all-apply 'vla-get-Database (list (vlax-ename->vla-object ent))))
          (if (and db (not (vl-catch-all-error-p db)))
            (setq res (vl-catch-all-apply 'vla-get-Blocks (list db)))
          )
        )
      )
    )
  )
  (if (or (not res) (vl-catch-all-error-p res)) nil res)
)

(defun pid:scan-drawing-all (/ pkgLayCsv ss i n ent dxf layout handle lay rawName rawKey f66
                               isDynU dxfAttRes atts firstAttPt p10ins insPt hasInstAtt mayBeInstOrIlk
                               vlaObj effName isInterlock isInst geom pt coordSrc
                               failVal hasShortVal pair candF fChk nChk
                               etype plGeom pkgG p10 p11 layChains grp hit stitched poly
                               textScanCnt polyScanCnt skippedLayCnt)
  (setq *pid-scan-blocks* (pid:get-blocks)
        *pid-scan-geo-frames* '()
        *pid-scan-pid-cands* '()
        *pid-scan-insts* '()
        *pid-scan-fails* '()
        *pid-scan-br-anchors* '()
        *pid-scan-pkg-polys* '()
        *pid-scan-pkg-chains* '()
        *pid-scan-child-cache* '()
        *pid-scan-prompt-cache* '()
        *pid-scan-nested-cnt* 0
        *pid-scan-xref-cnt* 0
        *pid-scan-unloaded-xrefs* '()
        textScanCnt 0
        polyScanCnt 0
        skippedLayCnt 0)

  ;; 0. Pure-DXF layer & block pre-indexing (zero COM overhead on non-recursive defs)
  (setq pkgLayCsv (pid:preindex-layers-and-blocks))

  ;; 1. Scan all visible INSERT blocks (pure-DXF fast path for flat blocks; full path for frames/nested/XREFs)
  (setq ss (ssget "_X" '((0 . "INSERT"))))
  (if ss
    (progn
      (setq n (sslength ss) i 0)
      (while (< i n)
        (setq ent (ssname ss i)
              dxf (entget ent)
              lay (cdr (assoc 8 dxf)))
        (if (and *pid-scan-has-hidden-layers* (not (pid:layer-visible-p lay)))
          (setq skippedLayCnt (1+ skippedLayCnt))
          (progn
            (setq layout (cdr (assoc 410 dxf))
                  handle (cdr (assoc 5 dxf))
                  rawName (cdr (assoc 2 dxf))
                  rawKey  (strcase rawName)
                  f66     (cdr (assoc 66 dxf)))
            (if (or (assoc rawKey *pid-scan-recurse-set*)
                    (assoc rawKey *pid-scan-frame-defs*))
              (progn
                (setq vlaObj (vlax-ename->vla-object ent))
                (pid:scan-insert vlaObj layout (pid:mat-identity) 0 handle '())
              )
              (if (= 1 f66)
                (progn
                  (setq dxfAttRes (pid:dxf-get-atts ent)
                        atts (car dxfAttRes)
                        firstAttPt (cadr dxfAttRes)
                        isDynU (wcmatch rawKey "`*U*")
                        hasInstAtt (or (assoc "INSTR.NO." atts)
                                       (assoc "INSTR.FUNCTION" atts)
                                       (assoc "INSTR.FUNC." atts)
                                       (assoc "INSTR.FUNCTION." atts)
                                       (and (assoc "FG" atts) (assoc "XXXX" atts)))
                        mayBeInstOrIlk
                          (or hasInstAtt
                              (and (not isDynU)
                                   (or (pid:match-any-kw rawName *PID-INST-KEYWORDS*)
                                       (pid:match-any-kw rawName *PID-INTERLOCK-KEYWORDS*)))
                              (assoc "TAG" atts)
                              (assoc "INTERLOCK" atts)
                              (assoc "INTERLOCK_NO" atts)
                              (assoc "INTERLOCK.NO." atts)
                              (assoc "ILK_NO" atts)
                              (assoc "ILK" atts)
                              (assoc "LOGIC_TAG" atts)
                              (assoc "LOGIC" atts)))
                  (if mayBeInstOrIlk
                    (progn
                      (if isDynU
                        (setq vlaObj (vlax-ename->vla-object ent)
                              effName (pid:get-eff-name vlaObj))
                        (setq vlaObj nil
                              effName rawName)
                      )
                      (setq isInterlock (pid:match-any-kw effName *PID-INTERLOCK-KEYWORDS*)
                            isInst (or hasInstAtt
                                       isInterlock
                                       (pid:match-any-kw effName *PID-INST-KEYWORDS*)))
                      (if isInst
                        (progn
                          (setq p10ins (cdr (assoc 10 dxf))
                                insPt  (if p10ins (list (float (car p10ins)) (float (cadr p10ins))) nil))
                          (if (and insPt firstAttPt (<= (pid:dist-2d insPt firstAttPt) 12.0))
                            (setq pt insPt coordSrc "ins")
                            (progn
                              (if (not vlaObj) (setq vlaObj (vlax-ename->vla-object ent)))
                              (setq geom (pid:get-entity-geom vlaObj (pid:mat-identity) 0)
                                    pt (nth 0 geom)
                                    coordSrc (nth 2 geom))
                            )
                          )
                          (if atts
                            (progn
                              (setq failVal (pid:extract-fail-action effName atts))
                              (if (/= failVal "")
                                (progn
                                  (setq fChk (cadr (pid:split-series-func (pid:assoc-first atts '("INSTR.FUNCTION" "INSTR.FUNC." "FG"))))
                                        nChk (pid:assoc-first atts '("INSTR.NO." "XXXX")))
                                  (if (not (pid:valid-inst-p fChk nChk))
                                    (setq *pid-scan-fails*
                                      (cons (list layout pt failVal effName handle 0 coordSrc)
                                            *pid-scan-fails*))
                                  )
                                )
                              )
                            )
                          )
                          (setq *pid-scan-insts*
                            (cons (list effName layout pt handle atts 0 coordSrc isInterlock (pid:get-xdata-lineno-ent ent) lay)
                                  *pid-scan-insts*))
                        )
                        ;; Not actually inst/interlock: handle rare failAction or PID candidate
                        (progn
                          (if (and atts (pid:dxf-atts-may-have-pid-p atts effName))
                            (progn
                              (if (not vlaObj) (setq vlaObj (vlax-ename->vla-object ent)))
                              (pid:scan-insert vlaObj layout (pid:mat-identity) 0 handle '())
                            )
                            (if atts
                              (progn
                                (setq failVal (pid:extract-fail-action effName atts))
                                (if (/= failVal "")
                                  (progn
                                    (if (not vlaObj) (setq vlaObj (vlax-ename->vla-object ent)))
                                    (setq geom (pid:get-entity-geom vlaObj (pid:mat-identity) 0))
                                    (setq *pid-scan-fails*
                                      (cons (list layout (nth 0 geom) failVal effName handle 0 (nth 2 geom))
                                            *pid-scan-fails*))
                                  )
                                )
                              )
                            )
                          )
                        )
                      )
                    )
                    ;; Non-instrument attributed block (pipe labels / valve bodies / title blocks)
                    (if atts
                      (if (pid:dxf-atts-may-have-pid-p atts rawName)
                        (progn
                          (setq vlaObj (vlax-ename->vla-object ent))
                          (pid:scan-insert vlaObj layout (pid:mat-identity) 0 handle '())
                        )
                        (progn
                          (setq failVal (pid:extract-fail-action (if isDynU "" rawName) atts))
                          (if (and (= failVal "") isDynU *PID-VALVE-BODY-KEYWORDS*)
                            (progn
                              (setq hasShortVal nil)
                              (foreach pair atts
                                (if (and (not hasShortVal) (<= (strlen (cdr pair)) 4))
                                  (if (/= (pid:clean-fail-action (cdr pair)) "")
                                    (setq hasShortVal T)
                                  )
                                )
                              )
                              (if hasShortVal
                                (progn
                                  (setq vlaObj (vlax-ename->vla-object ent)
                                        effName (pid:get-eff-name vlaObj)
                                        failVal (pid:extract-fail-action effName atts))
                                )
                              )
                            )
                          )
                          (if (/= failVal "")
                            (progn
                              (if (not vlaObj)
                                (setq vlaObj (vlax-ename->vla-object ent)
                                      effName (if isDynU (pid:get-eff-name vlaObj) rawName))
                              )
                              (setq geom (pid:get-entity-geom vlaObj (pid:mat-identity) 0))
                              (setq *pid-scan-fails*
                                (cons (list layout (nth 0 geom) failVal effName handle 0 (nth 2 geom))
                                      *pid-scan-fails*))
                            )
                          )
                        )
                      )
                    )
                  )
                )
                ;; Non-attributed flat block matching inst/interlock keyword directly
                (if (and (not (wcmatch rawKey "`*U*"))
                         (or (pid:match-any-kw rawName *PID-INST-KEYWORDS*)
                             (pid:match-any-kw rawName *PID-INTERLOCK-KEYWORDS*)))
                  (progn
                    (setq vlaObj (vlax-ename->vla-object ent))
                    (pid:scan-insert vlaObj layout (pid:mat-identity) 0 handle '())
                  )
                )
              )
            )
            (setq vlaObj nil)
          )
        )
        (setq i (1+ i))
      )
    )
  )

  ;; 2. Scan visible standalone TEXT & MTEXT entities (pure DXF fast path - zero COM overhead!)
  (if (pid:mode-allows-text-p)
    (progn
      (setq ss (ssget "_X" '((0 . "TEXT,MTEXT"))))
      (if ss
        (progn
          (setq n (sslength ss) textScanCnt n i 0)
          (while (< i n)
            (setq ent (ssname ss i)
                  dxf (entget ent)
                  lay (cdr (assoc 8 dxf)))
            (if (pid:layer-visible-p lay)
              (progn
                (setq etype (cdr (assoc 0 dxf))
                      layout (cdr (assoc 410 dxf))
                      handle (cdr (assoc 5 dxf)))
                (pid:fast-scan-dxf-text dxf layout (strcat etype "#" handle))
              )
            )
            (setq i (1+ i))
          )
        )
      )
    )
  )

  ;; 3A. Scan package scope entities ONLY on matching visible layers via C++ ssget filter!
  ;; Supports closed LWPOLYLINE, closed 2D POLYLINE, and mixed open LWPOLYLINE / POLYLINE / LINE chains
  (if (/= pkgLayCsv "")
    (progn
      (setq ss (ssget "_X" (list '(0 . "LWPOLYLINE,POLYLINE,LINE") (cons 8 pkgLayCsv))))
      (if ss
        (progn
          (setq n (sslength ss) i 0)
          (while (< i n)
            (setq ent (ssname ss i)
                  dxf (entget ent)
                  etype (cdr (assoc 0 dxf))
                  lay (cdr (assoc 8 dxf))
                  layout (cdr (assoc 410 dxf)))
            (cond
              ((= etype "LWPOLYLINE")
               (setq pkgG (pid:lwpoly-pkg-geom ent dxf))
               (if pkgG
                 (if (= (car pkgG) "CLOSED")
                   (setq *pid-scan-pkg-polys*
                     (cons (list layout (nth 1 pkgG) (nth 2 pkgG) lay) *pid-scan-pkg-polys*))
                   (setq *pid-scan-pkg-chains*
                     (cons (list layout (nth 2 pkgG)) *pid-scan-pkg-chains*))
                 )
               ))
              ((= etype "POLYLINE")
               (setq pkgG (pid:2dpoly-pkg-geom ent dxf))
               (if pkgG
                 (if (= (car pkgG) "CLOSED")
                   (setq *pid-scan-pkg-polys*
                     (cons (list layout (nth 1 pkgG) (nth 2 pkgG) lay) *pid-scan-pkg-polys*))
                   (setq *pid-scan-pkg-chains*
                     (cons (list layout (nth 2 pkgG)) *pid-scan-pkg-chains*))
                 )
               ))
              ((= etype "LINE")
               (setq p10 (cdr (assoc 10 dxf))
                     p11 (cdr (assoc 11 dxf)))
               (if (and p10 p11)
                 (setq *pid-scan-pkg-chains*
                   (cons (list layout (list (list (float (car p10)) (float (cadr p10)))
                                            (list (float (car p11)) (float (cadr p11)))))
                         *pid-scan-pkg-chains*))
               ))
            )
            (setq i (1+ i))
          )
        )
      )
    )
  )

  ;; Stitch open LWPOLYLINE / POLYLINE / LINE chains per layout into closed polygons (default 0.5 tol)
  (if (and *PID-STITCH-PACKAGE-CHAINS* *pid-scan-pkg-chains*)
    (progn
      (setq layChains '())
      (foreach seg *pid-scan-pkg-chains*
        (setq hit (assoc (nth 0 seg) layChains))
        (if hit
          (setq layChains (subst (cons (nth 0 seg) (cons (nth 1 seg) (cdr hit))) hit layChains))
          (setq layChains (cons (list (nth 0 seg) (nth 1 seg)) layChains))
        )
      )
      (foreach grp layChains
        (setq stitched (pid:stitch-chains-to-polys (cdr grp) *PID-PACKAGE-STITCH-TOL*))
        (foreach poly stitched
          (setq *pid-scan-pkg-polys*
            (cons (list (car grp) (nth 0 poly) (nth 1 poly) "PACKAGE-CHAIN") *pid-scan-pkg-polys*))
        )
      )
    )
  )

  ;; 3B. Scan closed LWPOLYLINE sheet frames ONLY via C++ bitmask filter (-4 . "&=") (70 . 1)
  (if *PID-SCAN-POLYLINE-FRAMES*
    (progn
      (setq ss (ssget "_X" '((0 . "LWPOLYLINE") (-4 . "&=") (70 . 1))))
      (if ss
        (progn
          (setq n (sslength ss) polyScanCnt n i 0)
          (while (< i n)
            (setq ent (ssname ss i)
                  dxf (entget ent)
                  lay (cdr (assoc 8 dxf))
                  layout (cdr (assoc 410 dxf)))
            (if (and (pid:layer-visible-p lay)
                     (not (and *pid-scan-pkg-layer-names* (member (strcase lay) *pid-scan-pkg-layer-names*))))
              (progn
                (setq plGeom (pid:lwpoly-frame-geom dxf))
                (if plGeom
                  (setq *pid-scan-geo-frames*
                    (cons (list layout
                                (nth 0 plGeom)
                                (nth 1 plGeom)
                                (nth 2 plGeom)
                                (strcat "LWPOLY#" (cdr (assoc 5 dxf)))
                                "POLYLINE"
                                (cdr (assoc 5 dxf)))
                          *pid-scan-geo-frames*))
                )
              )
            )
            (setq i (1+ i))
          )
        )
      )
    )
  )

  ;; 4. Bind sheet frames to best enclosed PID candidates, build BR-anchors & unique-PID fallback
  (setq *pid-scan-frames* (pid:bind-frames-to-pids *pid-scan-geo-frames* *pid-scan-pid-cands*)
        *pid-scan-br-anchors* (pid:build-br-anchors *pid-scan-frames* *pid-scan-pid-cands*)
        *pid-scan-layout-pids* (pid:build-layout-unique-pids *pid-scan-pid-cands*))
  (list textScanCnt polyScanCnt skippedLayCnt)
)

;; ---- Write true UTF-8 (no BOM) with fixed ADODB.Stream COM calls ----
(defun pid:write-utf8 (filepath content / stm bin err fp ok)
  (setq ok nil)
  (setq err
    (vl-catch-all-apply
      '(lambda ()
         (setq stm (vlax-create-object "ADODB.Stream"))
         (vlax-put-property stm 'Type 2)
         (vlax-put-property stm 'Charset "utf-8")
         (vlax-invoke stm 'Open)
         (vlax-invoke stm 'WriteText content 0)
         (vlax-put-property stm 'Position 0)
         (vlax-put-property stm 'Type 1)
         (if (> (vlax-get-property stm 'Size) 3)
           (progn
             (vlax-put-property stm 'Position 3)
             (setq bin (vlax-create-object "ADODB.Stream"))
             (vlax-put-property bin 'Type 1)
             (vlax-invoke bin 'Open)
             (vlax-invoke stm 'CopyTo bin -1)
             (vlax-invoke bin 'SaveToFile filepath 2)
             (vlax-invoke bin 'Close)
             (vlax-release-object bin)
           )
           (vlax-invoke stm 'SaveToFile filepath 2)
         )
         (vlax-invoke stm 'Close)
         (vlax-release-object stm)
         (setq ok T)
       )
    )
  )
  (if (or (vl-catch-all-error-p err) (not ok))
    (progn
      (if (vl-catch-all-error-p err)
        (princ (strcat "\n[EXINST] UTF-8 stream fallback (ANSI/GBK): " (vl-catch-all-error-message err)))
      )
      (setq fp (open filepath "w"))
      (if fp
        (progn (write-line content fp) (close fp) T)
        nil
      )
    )
    T
  )
)

;; ---- Command 1: EXINST_INSPECT ----
(defun C:EXINST_INSPECT (/ *pid-scan-blocks* *pid-scan-prompt-cache*
                           sel ent dxf etype vlaObj effName rawName atts attsFull geom insPt centerPt offsetDist
                           blkDef isXref childCnt rawF sfPair entry tg prm val pidHit customHit
                           rawTxt plGeom bbox p1 p2 w h)
  (setq *pid-scan-blocks* (pid:get-blocks)
        *pid-scan-prompt-cache* '())
  (setq sel (entsel "\n[EXINST_INSPECT] Pick an INSERT block, TEXT/MTEXT, or LWPOLYLINE frame: "))
  (if sel
    (progn
      (setq ent (car sel)
            dxf (entget ent)
            etype (cdr (assoc 0 dxf))
            vlaObj (vlax-ename->vla-object ent))
      (cond
        ((= etype "INSERT")
         (setq effName (pid:get-eff-name vlaObj)
               rawName (pid:get-raw-name vlaObj)
               atts (pid:get-atts vlaObj)
               geom (pid:get-entity-geom vlaObj (pid:mat-identity) 0)
               centerPt (nth 0 geom)
               bbox (nth 1 geom)
               attsFull (pid:get-atts-full vlaObj rawName (pid:mat-identity) 0 centerPt)
               insPt (pid:get-ins-pt vlaObj)
               offsetDist (pid:dist-2d insPt centerPt)
               blkDef (vl-catch-all-apply 'vla-Item (list *pid-scan-blocks* rawName))
               isXref "No"
               childCnt 0)
         (if (not (vl-catch-all-error-p blkDef))
           (progn
             (if (= :vlax-true (vl-catch-all-apply 'vla-get-IsXRef (list blkDef)))
               (setq isXref "Yes")
             )
             (vl-catch-all-apply
               '(lambda ()
                  (vlax-for subObj blkDef
                    (if (= "AcDbBlockReference" (vla-get-ObjectName subObj))
                      (setq childCnt (1+ childCnt))
                    )
                  )
                )
             )
           )
         )
         (princ "\n================ BLOCK INSPECT (v6.5) ")
         (princ (strcat "\nEffectiveName : " effName))
         (princ (strcat "\nRawName       : " rawName))
         (princ (strcat "\nLayout/Layer  : " (cdr (assoc 410 dxf)) " / " (cdr (assoc 8 dxf))))
         (princ (strcat "\nIsXRef        : " isXref "   NestedInserts: " (itoa childCnt)))
         (princ (strcat "\nInsertionPt   : (" (rtos (car insPt) 2 2) ", " (rtos (cadr insPt) 2 2) ")"))
         (princ (strcat "\nBBoxCenter    : (" (rtos (car centerPt) 2 2) ", " (rtos (cadr centerPt) 2 2) ") [" (nth 2 geom) "]"))
         (if bbox
           (progn
             (setq p1 (car bbox) p2 (cadr bbox)
                   w (abs (- (car p2) (car p1)))
                   h (abs (- (cadr p2) (cadr p1))))
             (princ (strcat "\nBBoxSize      : " (rtos w 2 1) " x " (rtos h 2 1)
                            " (Area=" (rtos (* w h) 2 1) ")"))
           )
         )
         (princ (strcat "\nOffsetDist    : " (rtos offsetDist 2 2)))
         (setq rawF (pid:assoc-first atts '("INSTR.FUNCTION" "INSTR.FUNC." "FG")))
         (if (/= rawF "")
           (progn
             (setq sfPair (pid:split-series-func rawF))
             (if (/= (car sfPair) "")
               (princ (strcat "\nSeries/Func   : Series=" (car sfPair) "  PureFunc=" (cadr sfPair)))
             )
           )
         )
         (if attsFull
           (foreach entry attsFull
             (setq tg  (nth 0 entry)
                   prm (nth 1 entry)
                   val (nth 2 entry)
                   pidHit (pid:extract-pid-token val)
                   customHit (or (and *PID-CUSTOM-ATT-TAGS* (pid:match-any-exact-or-wc tg *PID-CUSTOM-ATT-TAGS*))
                                 (and *PID-CUSTOM-ATT-PROMPTS* (pid:match-any-exact-or-wc prm *PID-CUSTOM-ATT-PROMPTS*))))
             (princ (strcat "\n  [" tg (if (and (/= prm "") (/= (strcase prm) tg)) (strcat " | " prm) "") "] = " val
                            (if customHit (strcat "   <-- CUSTOM PID=" (pid:apply-custom-prefix val *PID-CUSTOM-VALUE-PREFIX*)) "")
                            (if pidHit (strcat "   <-- PID=" (car pidHit) " (" (cadr pidHit) ")") "")))
           )
           (princ "\n  (No non-empty attributes found - can still act as outer sheet frame)")
         )
         (setq rawF (pid:assoc-first atts *EX:LINE-TAGS*))
         (if (= rawF "") (setq rawF (pid:get-xdata-lineno vlaObj)))
         (princ (strcat "\nLINE.NO.      : " (if (/= rawF "") rawF "(Empty)")))
         (princ "\n======================================\n"))

        ((or (= etype "TEXT") (= etype "MTEXT"))
         (setq rawTxt (vla-get-TextString vlaObj)
               geom (pid:get-entity-geom vlaObj (pid:mat-identity) 0)
               centerPt (nth 0 geom)
               pidHit (pid:extract-pid-token rawTxt))
         (princ "\n================ TEXT INSPECT (v6.4) ")
         (princ (strcat "\nEntityType    : " etype "   Layout: " (cdr (assoc 410 dxf))))
         (princ (strcat "\nCenterPt      : (" (rtos (car centerPt) 2 2) ", " (rtos (cadr centerPt) 2 2) ")"))
         (princ (strcat "\nRawText       : " rawTxt))
         (princ (strcat "\nStrippedText  : " (pid:replace-all (pid:strip-mtext rawTxt) (chr 10) " | ")))
         (princ (strcat "\nMatchedPID    : " (if pidHit (strcat (car pidHit) " (" (cadr pidHit) ")") "(None)")))
         (princ "\n=====================================\n"))

        ((= etype "LWPOLYLINE")
         (setq plGeom (pid:lwpoly-frame-geom dxf))
         (princ "\n================ LWPOLYLINE INSPECT (v6.4) ")
         (princ (strcat "\nLayout        : " (cdr (assoc 410 dxf))
                        "   Vertices: " (itoa (cdr (assoc 90 dxf)))))
         (if plGeom
           (progn
             (setq bbox (nth 0 plGeom) p1 (car bbox) p2 (cadr bbox)
                   w (abs (- (car p2) (car p1))) h (abs (- (cadr p2) (cadr p1))))
             (princ (strcat "\nValidFrame    : YES  Size=" (rtos w 2 1) " x " (rtos h 2 1)
                            "  Area=" (rtos (nth 2 plGeom) 2 1)))
           )
           (princ "\nValidFrame    : NO (must be closed, 4-12 vertices, aspect 0.35-4.5)")
         )
         (princ "\n===========================================\n"))

        (T
         (princ (strcat "\nUnsupported entity type for EXINST_INSPECT: " etype "\n")))
      )
    )
  )
  (princ)
)

;; ---- Command 2: EXINST_FRAMES ----
(defun C:EXINST_FRAMES (/ *pid-scan-blocks* *pid-scan-geo-frames* *pid-scan-pid-cands*
                          *pid-scan-frames* *pid-scan-br-anchors* *pid-scan-layout-pids*
                          *pid-scan-pkg-polys* *pid-scan-pkg-chains* *pid-scan-pkg-layer-names*
                          *pid-scan-layer-vis-cache* *pid-scan-has-hidden-layers*
                          *pid-scan-recurse-set* *pid-scan-frame-defs* *pid-scan-preindexed*
                          *pid-scan-insts* *pid-scan-fails*
                          *pid-scan-child-cache* *pid-scan-prompt-cache*
                          *pid-scan-nested-cnt* *pid-scan-xref-cnt* *pid-scan-unloaded-xrefs*
                          scanStats cnt fr bbox p1 p2 w h c unboundCnt covered lp)
  (princ "\n[EXINST_FRAMES v6.5] Scanning frames, title blocks, package scopes, TEXT/MTEXT & LWPOLYLINEs...")
  (setq scanStats (pid:scan-drawing-all)
        cnt 0)
  (princ (strcat "\n================ DETECTED SHEET FRAMES & PIDs (v6.5) ================"
                 "\n  Mode=" *PID-EXTRACT-MODE*
                 "  TitleZoneOnly=" (if *PID-TEXT-TITLE-ZONE-ONLY* "YES" "NO")
                 "  SkipHiddenLayers=" (if *PID-SKIP-HIDDEN-LAYERS* "YES" "NO")
                 "  TitleBlkFilter=" (if *PID-TITLE-BLOCK-KEYWORDS* (pid:join-strings *PID-TITLE-BLOCK-KEYWORDS* ",") "(All)")
                 "\n  Scanned TEXT/MTEXT: " (itoa (car scanStats))
                 ", LWPOLYLINEs: " (itoa (cadr scanStats))
                 ", HiddenLayerSkipped: " (itoa (caddr scanStats))
                 ", PackagePolys: " (itoa (length *pid-scan-pkg-polys*))
                 "\n  GeoFrames: " (itoa (length *pid-scan-geo-frames*))
                 ", PID Cands: " (itoa (length *pid-scan-pid-cands*))
                 ", BR-Anchors: " (itoa (length *pid-scan-br-anchors*))))

  (foreach fr (reverse *pid-scan-frames*)
    (setq cnt (1+ cnt)
          bbox (nth 1 fr)
          p1 (car bbox) p2 (cadr bbox)
          w (abs (- (car p2) (car p1)))
          h (abs (- (cadr p2) (cadr p1))))
    (princ (strcat "\n  #" (itoa cnt) " [" (nth 0 fr) "] PID=" (nth 2 fr)
                   "  Frame=" (nth 5 fr) " (" (nth 6 fr) ")"
                   "  Src=" (nth 7 fr) " [P" (itoa (nth 8 fr)) "]"
                   "  Size=" (rtos w 2 1) "x" (rtos h 2 1)))
  )
  (if (= cnt 0)
    (princ "\n  (No bound sheet frames found.)")
  )

  ;; Show high-priority PID candidates (P0..P2) not enclosed by a bound frame
  (setq unboundCnt 0)
  (foreach c (reverse *pid-scan-pid-cands*)
    (if (<= (nth 3 c) 2)
      (progn
        (setq covered nil)
        (foreach fr *pid-scan-frames*
          (if (and (= (nth 0 fr) (nth 0 c))
                   (pid:pt-in-bbox-tol-p (nth 1 c) (nth 1 fr) 0.01))
            (setq covered T)
          )
        )
        (if (not covered)
          (progn
            (setq unboundCnt (1+ unboundCnt))
            (princ (strcat "\n  [UNBOUND PID] [" (nth 0 c) "] PID=" (nth 2 c)
                           "  Src=" (nth 4 c) " [P" (itoa (nth 3 c)) "]"
                           "  At=(" (rtos (car (nth 1 c)) 2 1) "," (rtos (cadr (nth 1 c)) 2 1) ")"))
          )
        )
      )
    )
  )

  (if *pid-scan-layout-pids*
    (foreach lp *pid-scan-layout-pids*
      (princ (strcat "\n  [Single-PID Layout Fallback Ready] Layout=" (car lp) " -> PID=" (cdr lp)))
    )
  )
  (princ "\n=====================================================================\n")
  (princ)
)

;; ---- Core Extractor Routine ----
(defun pid:run-extract (cleanMode
                        / *pid-scan-blocks* *pid-scan-geo-frames* *pid-scan-pid-cands*
                          *pid-scan-frames* *pid-scan-br-anchors* *pid-scan-layout-pids*
                          *pid-scan-pkg-polys* *pid-scan-pkg-chains* *pid-scan-pkg-layer-names*
                          *pid-scan-layer-vis-cache* *pid-scan-has-hidden-layers*
                          *pid-scan-recurse-set* *pid-scan-frame-defs* *pid-scan-preindexed*
                          *pid-scan-insts* *pid-scan-fails*
                          *pid-scan-child-cache* *pid-scan-prompt-cache*
                          *pid-scan-nested-cnt* *pid-scan-xref-cnt* *pid-scan-unloaded-xrefs*
                          tStart tScan tBuild elapsedSec
                          scanStats effName layout atts
                          pt handle depth coordSrc isInterlock insLay scopeStr
                          rawFunc series func num sfPair tagAtt splitPair tagStr locStr pidNo pidSrc pidRes
                          lineNo lineSrc xdataLine lineMatched
                          hVal hhVal hhhVal hhhhVal lVal llVal lllVal llllVal failVal
                          dwgName dwgBase defaultOut outPath
                          jsonItems ilkItems bodyItems vb item jsonStr
                          frameMatched failMatched vendorMatched skippedNoise skippedEquip qt nl)
  (setq qt (chr 34) nl (chr 10)
        tStart (getvar "MILLISECS"))
  (princ (if cleanMode
           "\n[EXINST v6.5] Scanning visible blocks + PID frames + package scopes + LINE.NO. + interlocks + valveBodies..."
           "\n[EXINST_RAW v6.5] Scanning all raw visible blocks..."))

  (setq dwgName (getvar "DWGNAME")
        dwgBase (vl-filename-base dwgName)
        scanStats (pid:scan-drawing-all)
        tScan (getvar "MILLISECS"))

  (if *pid-scan-unloaded-xrefs*
    (princ (strcat "\n[EXINST] WARNING - Unloaded/unresolved XREFs skipped: "
                   (pid:join-strings (reverse *pid-scan-unloaded-xrefs*) ", ")))
  )
  (princ (strcat "\n[EXINST] Mode=" *PID-EXTRACT-MODE*
                 " (" (rtos (/ (- tScan tStart) 1000.0) 2 2) "s scan)"
                 " | Bound Frames: " (itoa (length *pid-scan-frames*))
                 " (PID cands: " (itoa (length *pid-scan-pid-cands*))
                 ", TEXT/MTEXT: " (itoa (car scanStats))
                 ", LWPOLY: " (itoa (cadr scanStats))
                 ", PackagePolys: " (itoa (length *pid-scan-pkg-polys*))
                 ", HiddenSkipped: " (itoa (caddr scanStats)) ")"
                 " | Matched blocks: " (itoa (length *pid-scan-insts*))
                 " (nested: " (itoa *pid-scan-nested-cnt*)
                 ", loaded XREFs: " (itoa *pid-scan-xref-cnt*) ")"
                 " | Valve bodies: " (itoa (length *pid-scan-fails*))))

  (if (= (length *pid-scan-insts*) 0)
    (princ "\n[EXINST] 0 instrument blocks matched. Run EXINST_INSPECT on a block to check its tags.\n")
    (progn
      (setq jsonItems '()
            ilkItems '()
            bodyItems '()
            frameMatched 0
            lineMatched 0
            failMatched 0
            vendorMatched 0
            skippedNoise 0
            skippedEquip 0)

      ;; Build dedicated valveBodies array for dynamic spatial matching in pid_inst_tool
      (foreach vb (reverse *pid-scan-fails*)
        (setq item
          (strcat
            "  {"
            (pid:json-kv "blockName" (nth 3 vb)) ","
            (pid:json-kv "failAction" (nth 2 vb)) ","
            (pid:json-kv "layout" (nth 0 vb)) ","
            (pid:json-kv "handle" (nth 4 vb)) ","
            qt "depth" qt ":" (itoa (nth 5 vb)) ","
            (pid:json-kv "coordSrc" (nth 6 vb)) ","
            qt "x" qt ":" (rtos (car (nth 1 vb)) 2 2) ","
            qt "y" qt ":" (rtos (cadr (nth 1 vb)) 2 2)
            "}"
          )
        )
        (setq bodyItems (cons item bodyItems))
      )

      (foreach rec (reverse *pid-scan-insts*)
        (setq effName     (nth 0 rec)
              layout      (nth 1 rec)
              pt          (nth 2 rec)
              handle      (nth 3 rec)
              atts        (nth 4 rec)
              depth       (nth 5 rec)
              coordSrc    (nth 6 rec)
              isInterlock (nth 7 rec)
              xdataLine   (nth 8 rec)
              insLay      (if (nth 9 rec) (nth 9 rec) "0"))

        (setq rawFunc (pid:assoc-first atts '("INSTR.FUNCTION" "INSTR.FUNC." "INSTR.FUNCTION." "FG"))
              num     (pid:assoc-first atts '("INSTR.NO." "XXXX"))
              tagAtt  (pid:assoc-first atts '("TAG" "INTERLOCK" "INTERLOCK_NO" "INTERLOCK.NO." "ILK_NO" "ILK" "LOGIC_TAG" "LOGIC")))

        (if (and (= rawFunc "") (= num "") (/= tagAtt ""))
          (progn
            (setq splitPair (pid:split-tag tagAtt))
            (if (/= (car splitPair) "")
              (setq rawFunc (car splitPair) num (cadr splitPair))
              (if isInterlock
                (setq rawFunc "ILK" num tagAtt)
              )
            )
          )
        )

        (setq sfPair (pid:split-series-func rawFunc)
              series (car sfPair)
              func   (cadr sfPair))

        ;; Skip equipment / noise early BEFORE spatial frame & package polygon lookups
        (cond
          ((and cleanMode (not isInterlock) (pid:is-equip-func-p func))
           (setq skippedEquip (1+ skippedEquip)))
          ((and cleanMode (not isInterlock) (not (pid:valid-inst-p func num)))
           (setq skippedNoise (1+ skippedNoise)))
          ((and isInterlock cleanMode (not (or (/= tagAtt "") (pid:valid-inst-p func num))))
           (setq skippedNoise (1+ skippedNoise)))
          (T
           (setq pidNo   (pid:assoc-first atts '("P&ID.NO." "PID_NO"))
                 lineNo  (pid:assoc-first atts *EX:LINE-TAGS*)
                 hVal    (pid:assoc-first atts '("H"))
                 hhVal   (pid:assoc-first atts '("HH"))
                 hhhVal  (pid:assoc-first atts '("HHH"))
                 hhhhVal (pid:assoc-first atts '("HHHH"))
                 lVal    (pid:assoc-first atts '("L"))
                 llVal   (pid:assoc-first atts '("LL"))
                 lllVal  (pid:assoc-first atts '("LLL"))
                 llllVal (pid:assoc-first atts '("LLLL"))
                 failVal (pid:extract-fail-action effName atts)
                 lineSrc (if (/= lineNo "") "attr" ""))
           (if (and (= lineNo "") xdataLine (/= xdataLine ""))
             (setq lineNo xdataLine lineSrc "xdata")
           )
           (setq scopeStr (pid:find-package-scope layout pt *pid-scan-pkg-polys*))

           (setq pidSrc "")
           (if (or *PID-PREFER-FRAME-PID* (= pidNo "") (vl-string-search "NO." (strcase pidNo)))
             (progn
               (setq pidRes (pid:find-pid-by-pos layout pt *pid-scan-frames* *pid-scan-layout-pids* *pid-scan-br-anchors*))
               (if (/= (car pidRes) "")
                 (setq pidNo (car pidRes) pidSrc (cadr pidRes) frameMatched (1+ frameMatched))
                 (if (and (/= pidNo "") (not (vl-string-search "NO." (strcase pidNo))))
                   (setq pidSrc "attr")
                   (setq pidNo (if (/= (strcase layout) "MODEL") layout dwgBase) pidSrc "dwg")
                 )
               )
             )
             (setq pidSrc "attr")
           )

           (if (and isInterlock cleanMode)
             (progn
               (setq tagStr (if (/= tagAtt "")
                              tagAtt
                              (if (and (/= func "") (/= num ""))
                                (strcat series func "-" num)
                                (strcat series func num))))
               (setq item
                 (strcat
                   "  {"
                   (pid:json-kv "tag" tagStr) ","
                   (pid:json-kv "series" series) ","
                   (pid:json-kv "func" func) ","
                   (pid:json-kv "num" num) ","
                   (pid:json-kv "location" (pid:classify-location effName)) ","
                   (pid:json-kv "blockName" effName) ","
                   (pid:json-kv "layer" insLay) ","
                   (pid:json-kv "scope" scopeStr) ","
                   (pid:json-kv "pid" pidNo) ","
                   (pid:json-kv "pidSrc" pidSrc) ","
                   (pid:json-kv "lineNo" lineNo) ","
                   (pid:json-kv "layout" layout) ","
                   (pid:json-kv "handle" handle) ","
                   qt "depth" qt ":" (itoa depth) ","
                   (pid:json-kv "coordSrc" coordSrc) ","
                   qt "x" qt ":" (rtos (car pt) 2 2) ","
                   qt "y" qt ":" (rtos (cadr pt) 2 2)
                   "}"
                 )
               )
               (setq ilkItems (cons item ilkItems))
             )
             (progn
               (if (and (= failVal "") (pid:is-valve-func-p func))
                 (progn
                   (setq failVal (pid:find-nearest-fail layout pt *pid-scan-fails* *PID-VALVE-SEARCH-RADIUS*))
                   (if (/= failVal "")
                     (setq failMatched (1+ failMatched))
                   )
                 )
               )

               (setq tagStr (if (and (/= func "") (/= num ""))
                              (strcat series func "-" num)
                              (if (/= tagAtt "") tagAtt (strcat series func num)))
                     locStr (pid:classify-location effName))

               (setq item
                 (strcat
                   "  {"
                   (pid:json-kv "tag" tagStr) ","
                   (pid:json-kv "series" series) ","
                   (pid:json-kv "func" func) ","
                   (pid:json-kv "num" num) ","
                   (pid:json-kv "location" locStr) ","
                   (pid:json-kv "blockName" effName) ","
                   (pid:json-kv "layer" insLay) ","
                   (pid:json-kv "scope" scopeStr) ","
                   (pid:json-kv "pid" pidNo) ","
                   (pid:json-kv "pidSrc" pidSrc) ","
                   (pid:json-kv "lineNo" lineNo) ","
                   (pid:json-kv "lineSrc" lineSrc) ","
                   (pid:json-kv "H" hVal) ","
                   (pid:json-kv "HH" hhVal) ","
                   (pid:json-kv "HHH" hhhVal) ","
                   (pid:json-kv "HHHH" hhhhVal) ","
                   (pid:json-kv "L" lVal) ","
                   (pid:json-kv "LL" llVal) ","
                   (pid:json-kv "LLL" lllVal) ","
                   (pid:json-kv "LLLL" llllVal) ","
                   (pid:json-kv "failAction" failVal) ","
                   qt "count" qt ":1,"
                   (pid:json-kv "layout" layout) ","
                   (pid:json-kv "handle" handle) ","
                   qt "depth" qt ":" (itoa depth) ","
                   (pid:json-kv "coordSrc" coordSrc) ","
                   qt "x" qt ":" (rtos (car pt) 2 2) ","
                   qt "y" qt ":" (rtos (cadr pt) 2 2)
                   "}"
                 )
               )
               (if (/= lineNo "") (setq lineMatched (1+ lineMatched)))
               (if (= scopeStr "VENDOR") (setq vendorMatched (1+ vendorMatched)))
               (setq jsonItems (cons item jsonItems))
               (if (and isInterlock (not cleanMode))
                 (setq ilkItems (cons item ilkItems))
               )
             )
           )
          )
        )
      )

      (setq defaultOut (strcat (getvar "DWGPREFIX") dwgBase
                               (if cleanMode "_PID_Inst.json" "_PID_Inst_RAW.json")))
      (setq jsonStr
        (strcat
          "{" nl
          "  " (pid:json-kv "source" (if cleanMode "AutoLISP_EXINST_v6.5" "AutoLISP_EXINST_RAW_v6.5")) "," nl
          "  " (pid:json-kv "dwg" dwgName) "," nl
          "  " qt "total" qt ":" (itoa (length jsonItems)) "," nl
          "  " qt "interlockTotal" qt ":" (itoa (length ilkItems)) "," nl
          "  " qt "valveBodyTotal" qt ":" (itoa (length bodyItems)) "," nl
          "  " qt "packagePolyTotal" qt ":" (itoa (length *pid-scan-pkg-polys*)) "," nl
          "  " qt "vendorTotal" qt ":" (itoa vendorMatched) "," nl
          "  " qt "items" qt ":[" nl
          (if jsonItems (pid:join-strings (reverse jsonItems) (strcat "," nl)) "")
          nl "  ]," nl
          "  " qt "interlocks" qt ":[" nl
          (if ilkItems (pid:join-strings (reverse ilkItems) (strcat "," nl)) "")
          nl "  ]," nl
          "  " qt "valveBodies" qt ":[" nl
          (if bodyItems (pid:join-strings (reverse bodyItems) (strcat "," nl)) "")
          nl "  ]" nl "}" nl
        )
      )
      (setq tBuild (getvar "MILLISECS")
            elapsedSec (rtos (/ (- tBuild tStart) 1000.0) 2 2))

      (setq outPath (getfiled "Save PID Instrument JSON" defaultOut "json" 1))
      (if outPath
        (if (pid:write-utf8 outPath jsonStr)
          (princ (strcat "\n[EXINST v6.5] Success in " elapsedSec "s! Exported " (itoa (length jsonItems))
                         " instruments, " (itoa (length ilkItems)) " interlocks, "
                         (itoa (length bodyItems)) " valveBodies"
                         " (lineNo: " (itoa lineMatched) "/" (itoa (length jsonItems))
                         ", vendor: " (itoa vendorMatched)
                         ", frame PID: " (itoa frameMatched)
                         ", valve fail: " (itoa failMatched)
                         ", skipped noise: " (itoa skippedNoise)
                         ", equip: " (itoa skippedEquip) ")."
                         "\nFile: " outPath "\n"))
          (princ "\n[EXINST v6.5] Error: Failed to write file.\n")
        )
        (princ "\n[EXINST v6.5] Cancelled.\n")
      )
    )
  )
  (princ)
)

(defun C:EXINST () (pid:run-extract T))
(defun C:EXINST_RAW () (pid:run-extract nil))


;;; ============================================================================
;;;  UNIFIED PIPE LINE NUMBER MODULE (EXLINE v6.4 - Pure ASCII, Merged)
;;;  Fixes all legacy EXLINE.lsp bugs:
;;;    1. Fixed vla-AddAttribute argument order (InsertionPoint is 5th arg!)
;;;    2. Unified instrument block detection with EXINST (supports EffectiveName)
;;;    3. EXLINE auto-adds hidden LINE.NO. attribute on-the-fly (zero extra step)
;;;    4. Continuous loop for rapid multi-pipeline tagging + UndoMark per line
;;;    5. Fixed EXLINE_CHECK integer division bug + CSV escaping + highlights
;;;    6. Global case-insensitive %% control-code & MTEXT cleaning
;;; ============================================================================

;; Read XDATA lineNo from VLA object (delegates to pure-DXF pid:get-xdata-lineno-ent)
(defun pid:get-xdata-lineno (vlaObj / ent)
  (if vlaObj
    (progn
      (setq ent (vl-catch-all-apply 'vlax-vla-object->ename (list vlaObj)))
      (if (and (not (vl-catch-all-error-p ent)) ent)
        (pid:get-xdata-lineno-ent ent)
        ""
      )
    )
    ""
  )
)

;; Unified instrument block check (matches EXINST criteria, handles dynamic blocks)
(defun ex:is-inst-obj-p (vlaObj / effName atts rawFunc sfPair func)
  (if (and vlaObj (= "AcDbBlockReference" (vla-get-ObjectName vlaObj)))
    (progn
      (setq effName (pid:get-eff-name vlaObj)
            atts    (pid:get-atts vlaObj))
      (if (or (pid:match-any-kw effName *PID-INST-KEYWORDS*)
              (assoc "INSTR.NO." atts)
              (assoc "INSTR.FUNCTION" atts)
              (assoc "INSTR.FUNC." atts)
              (assoc "INSTR.FUNCTION." atts)
              (and (assoc "FG" atts) (assoc "XXXX" atts)))
        (progn
          (setq rawFunc (pid:assoc-first atts '("INSTR.FUNCTION" "INSTR.FUNC." "INSTR.FUNCTION." "FG"))
                sfPair  (pid:split-series-func rawFunc)
                func    (cadr sfPair))
          (not (pid:is-equip-func-p func))
        )
        nil
      )
    )
    nil
  )
)

(defun ex:blocks ()
  (vla-get-Blocks (vla-get-ActiveDocument (vlax-get-acad-object)))
)

(defun ex:blockdef (nm / b)
  (setq b (vl-catch-all-apply 'vla-Item (list (ex:blocks) nm)))
  (if (vl-catch-all-error-p b) nil b)
)

(defun ex:xref-p (nm / rec)
  (setq rec (tblsearch "BLOCK" nm))
  (if (and rec (= 4 (logand 4 (cdr (assoc 70 rec))))) T nil)
)

(defun ex:locked-p (layNm / rec)
  (setq rec (tblsearch "LAYER" layNm))
  (if (and rec (= 4 (logand 4 (cdr (assoc 70 rec))))) T nil)
)

(defun ex:hasattrdef (blk tag / n i o hit)
  (if blk
    (progn
      (setq n (vla-get-Count blk) i 0)
      (while (< i n)
        (setq o (vla-Item blk i))
        (if (and (= (vla-get-ObjectName o) "AcDbAttributeDefinition")
                 (= (strcase (vla-get-TagString o)) (strcase tag)))
          (setq hit T)
        )
        (setq i (1+ i))
      )
    )
  )
  hit
)

(defun ex:hasattr (obj tag / hit attList)
  (if (and obj (= :vlax-true (vla-get-HasAttributes obj)))
    (progn
      (setq attList (vl-catch-all-apply 'vlax-invoke (list obj 'GetAttributes)))
      (if (and (not (vl-catch-all-error-p attList)) (listp attList))
        (foreach a attList
          (if (= (strcase (vla-get-TagString a)) (strcase tag)) (setq hit T))
        )
      )
    )
  )
  hit
)

(defun ex:setattr (obj tag val / hit attList)
  (if (and obj
           (= (vla-get-ObjectName obj) "AcDbBlockReference")
           (= :vlax-true (vla-get-HasAttributes obj)))
    (progn
      (setq attList (vl-catch-all-apply 'vlax-invoke (list obj 'GetAttributes)))
      (if (and (not (vl-catch-all-error-p attList)) (listp attList))
        (foreach a attList
          (if (= (strcase (vla-get-TagString a)) (strcase tag))
            (progn (vla-put-TextString a val) (setq hit T))
          )
        )
      )
    )
  )
  (if hit (vla-Update obj))
  hit
)

(defun ex:read-lineno (obj / atts v)
  (setq atts (pid:get-atts obj)
        v    (pid:assoc-first atts *EX:LINE-TAGS*))
  (if (= v "") (setq v (pid:get-xdata-lineno obj)))
  v
)

(defun ex:inst-tag (obj / atts f n)
  (setq atts (pid:get-atts obj)
        n    (pid:assoc-first atts '("INSTR.NO." "XXXX"))
        f    (pid:assoc-first atts '("INSTR.FUNCTION" "INSTR.FUNC." "INSTR.FUNCTION." "FG")))
  (cond
    ((and (/= f "") (/= n "")) (strcat f "-" n))
    ((/= n "") n)
    (T "")
  )
)

;; Remove AutoCAD %% control codes globally (case-insensitive)
(defun ex:strip-pct-codes (s / out p)
  (setq out (if s s ""))
  (foreach p '("%%d" "%%D" "%%p" "%%P" "%%c" "%%C" "%%u" "%%U" "%%o" "%%O" "%%%")
    (setq out (pid:replace-all out p ""))
  )
  (pid:str-trim out)
)

;; Extract clean lines from TEXT / MTEXT / INSERT for pipe line number
(defun ex:read-source-lines (ent / ed typ vlaObj raw cleaned lines v)
  (setq ed (entget ent) typ (cdr (assoc 0 ed)) vlaObj (vlax-ename->vla-object ent))
  (cond
    ((= typ "INSERT")
     (setq v (ex:read-lineno vlaObj))
     (if (/= v "") (list v) nil))
    ((or (= typ "TEXT") (= typ "MTEXT"))
     (setq raw (vl-catch-all-apply 'vla-get-TextString (list vlaObj)))
     (if (and (not (vl-catch-all-error-p raw)) (= (type raw) 'STR))
       (progn
         (setq cleaned (pid:strip-mtext raw)
               lines   (mapcar 'ex:strip-pct-codes (pid:split-lines cleaned))
               lines   (vl-remove-if '(lambda (x) (= x "")) lines))
         lines
       )
       nil
     ))
    (T nil)
  )
)

;; Ensure hidden LINE.NO. attribute exists on given list of EffectiveName block definitions
;; Uses FIXED vla-AddAttribute argument order: (blk Height Mode Prompt InsertionPoint Tag Value)
(defun ex:set-xdata-lineno (ent ln / ed xdata)
  (if (and ent (= (type ent) 'ENAME))
    (progn
      (regapp *EX:XDATA*)
      (setq ed (entget ent)
            xdata (list (list -3 (list *EX:XDATA* (cons 1000 ln)))))
      (if (entmod (append ed xdata)) T nil)
    )
    nil
  )
)

(defun ex:clear-xdata-lineno (ent / ed)
  (if (and ent (= (type ent) 'ENAME))
    (progn
      (setq ed (entget ent (list *EX:XDATA*)))
      (if (assoc -3 ed)
        (if (entmod (list (cons -1 ent) (list -3 (list *EX:XDATA*)))) T nil)
        nil
      )
    )
    nil
  )
)

(defun ex:clear-block-lineno (ent obj / c1 c2)
  (setq c1 (ex:setattr obj *EX:TAG* "")
        c2 (ex:clear-xdata-lineno ent))
  (or c1 c2)
)

;; ---- v6.5 Visual Mark Layer Helpers (_EXLINE_MARK, non-plotting) ----
(defun ex:ensure-mark-layer (/ doc layers layObj layRec flg oldc)
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object))
        layers (vla-get-Layers doc)
        layRec (tblsearch "LAYER" *EX:MARK-LAYER*))
  (if (not layRec)
    (setq layObj (vl-catch-all-apply 'vla-Add (list layers *EX:MARK-LAYER*)))
    (setq layObj (vl-catch-all-apply 'vla-Item (list layers *EX:MARK-LAYER*)))
  )
  (if (and layObj (not (vl-catch-all-error-p layObj)))
    (progn
      (vl-catch-all-apply 'vla-put-LayerOn (list layObj :vlax-true))
      (vl-catch-all-apply 'vla-put-Freeze (list layObj :vlax-false))
      (vl-catch-all-apply 'vla-put-Lock (list layObj :vlax-false))
      (vl-catch-all-apply 'vla-put-Plottable (list layObj :vlax-false))
    )
  )
  *EX:MARK-LAYER*
)

(defun ex:clear-mark-layer (/ ss i n ent cnt)
  (setq ss (ssget "_X" (list (cons 8 *EX:MARK-LAYER*)))
        cnt 0)
  (if ss
    (progn
      (setq n (sslength ss) i 0)
      (while (< i n)
        (setq ent (ssname ss i) i (1+ i))
        (if (entdel ent) (setq cnt (1+ cnt)))
      )
    )
  )
  cnt
)

(defun ex:draw-mark-circle (layout pt rad color / cx cy)
  (setq cx (float (car pt))
        cy (float (cadr pt)))
  (entmakex
    (list
      '(0 . "CIRCLE")
      '(100 . "AcDbEntity")
      (cons 410 layout)
      (cons 8 *EX:MARK-LAYER*)
      (cons 62 color)
      '(100 . "AcDbCircle")
      (list 10 cx cy 0.0)
      (cons 40 (float rad))
    )
  )
  (if (or (= color 1) (= color 2))
    (entmakex
      (list
        '(0 . "CIRCLE")
        '(100 . "AcDbEntity")
        (cons 410 layout)
        (cons 8 *EX:MARK-LAYER*)
        (cons 62 color)
        '(100 . "AcDbCircle")
        (list 10 cx cy 0.0)
        (cons 40 (* 1.28 (float rad)))
      )
    )
  )
)

(defun ex:block-mark-geom (obj ed / geom cpt bbox p1 p2 w h rad layout)
  (setq geom (pid:get-entity-geom obj (pid:mat-identity) 0)
        cpt  (nth 0 geom)
        bbox (nth 1 geom)
        layout (cdr (assoc 410 ed))
        rad 8.0)
  (if bbox
    (progn
      (setq p1 (car bbox) p2 (cadr bbox)
            w (abs (- (car p2) (car p1)))
            h (abs (- (cadr p2) (cadr p1)))
            rad (max 3.0 (min 35.0 (* 0.65 (max w h)))))
    )
  )
  (list layout cpt rad)
)

(defun ex:refresh-mark-for-entities (ents / ss n i mEnt mdxf mLay mPt e ed obj mg lay cpt rad tol)
  (setq ss (ssget "_X" (list (cons 0 "CIRCLE") (cons 8 *EX:MARK-LAYER*))))
  (if (and ss ents)
    (progn
      (ex:ensure-mark-layer)
      (foreach e ents
        (setq ed (entget e)
              obj (vlax-ename->vla-object e)
              mg (ex:block-mark-geom obj ed)
              lay (nth 0 mg)
              cpt (nth 1 mg)
              rad (nth 2 mg)
              tol (* 1.6 rad)
              n (sslength ss)
              i 0)
        (while (< i n)
          (setq mEnt (ssname ss i) i (1+ i))
          (if (entget mEnt)
            (progn
              (setq mdxf (entget mEnt)
                    mLay (cdr (assoc 410 mdxf))
                    mPt  (cdr (assoc 10 mdxf)))
              (if (and (= mLay lay) mPt (<= (pid:dist-2d cpt mPt) tol))
                (entdel mEnt)
              )
            )
          )
        )
        (ex:draw-mark-circle lay cpt rad 3)
      )
    )
  )
)

;; Shared instrument collector for EXLINE_CHECK and EXLINE_MARK
(defun ex:collect-check-items (/ *pid-scan-layer-vis-cache* ss i e obj effName atts rawFunc sfPair func num tg
                                 ed lay ln hasA mg total own empty noattr items tagLines hit conflicts)
  (setq *pid-scan-layer-vis-cache* '()
        ss (ssget "_X" '((0 . "INSERT")))
        items '() tagLines '() total 0 own 0 empty 0 noattr 0)
  (if ss
    (progn
      (setq i 0)
      (repeat (sslength ss)
        (setq e (ssname ss i) i (1+ i)
              ed (entget e)
              lay (cdr (assoc 8 ed)))
        (if (pid:layer-visible-p lay)
          (progn
            (setq obj (vlax-ename->vla-object e)
                  effName (pid:get-eff-name obj))
            (if (and (not (ex:xref-p effName))
                     (not (pid:match-any-kw effName *PID-INTERLOCK-KEYWORDS*))
                     (ex:is-inst-obj-p obj))
              (progn
                (setq atts (pid:get-atts obj)
                      rawFunc (pid:assoc-first atts '("INSTR.FUNCTION" "INSTR.FUNC." "INSTR.FUNCTION." "FG"))
                      num (pid:assoc-first atts '("INSTR.NO." "XXXX"))
                      sfPair (pid:split-series-func rawFunc)
                      func (cadr sfPair))
                (if (pid:valid-inst-p func num)
                  (progn
                    (setq tg (strcat (car sfPair) func "-" num)
                          total (1+ total)
                          ln (ex:read-lineno obj)
                          hasA (ex:hasattr obj *EX:TAG*)
                          mg (ex:block-mark-geom obj ed))
                    (cond
                      ((/= ln "")
                       (setq own (1+ own))
                       (setq hit (assoc tg tagLines))
                       (if hit
                         (if (not (member ln (cdr hit)))
                           (setq tagLines (subst (cons tg (cons ln (cdr hit))) hit tagLines))
                         )
                         (setq tagLines (cons (list tg ln) tagLines))
                       ))
                      ((not hasA)
                       (setq noattr (1+ noattr)))
                      (T
                       (setq empty (1+ empty)))
                    )
                    (setq items (cons (list e obj effName tg ln lay (nth 0 mg) (nth 1 mg) (nth 2 mg) hasA) items))
                  )
                )
              )
            )
          )
        )
      )
    )
  )
  (setq conflicts '())
  (foreach c tagLines
    (if (> (length (cdr c)) 1)
      (setq conflicts (cons c conflicts))
    )
  )
  (list (reverse items) (reverse conflicts) total own empty noattr)
)

(defun ex:ensure-attr-on-defs (effNames / *error* added nm blk oldc err)
  (defun *error* (msg)
    (if oldc (setvar "CMDECHO" oldc))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n  [Auto-AddAttr] Error: " msg))
    )
    (princ)
  )
  (setq added '())
  (foreach nm effNames
    (setq blk (ex:blockdef nm))
    (if (and blk (not (ex:xref-p nm)) (not (ex:hasattrdef blk *EX:TAG*)))
      (progn
        (setq err (vl-catch-all-apply 'vla-AddAttribute
                    (list blk *EX:H* 1 *EX:TAG* (vlax-3d-point 0.0 0.0 0.0) *EX:TAG* "")))
        (if (vl-catch-all-error-p err)
          (princ (strcat "\n  [Auto-AddAttr] Warn on " nm ": " (vl-catch-all-error-message err) " (will use XDATA fallback)"))
          (progn
            (setq added (cons nm added))
            (princ (strcat "\n  [Auto-AddAttr] Added hidden " *EX:TAG* " to block: " nm))
          )
        )
      )
    )
  )
  (if added
    (progn
      (setq oldc (getvar "CMDECHO"))
      (setvar "CMDECHO" 0)
      (foreach nm (reverse added)
        (vl-catch-all-apply 'command (list "_.-ATTSYNC" "_N" nm))
      )
      (setvar "CMDECHO" oldc)
      (princ (strcat "\n  [Auto-AddAttr] Synced " (itoa (length added)) " block definition(s)."))
    )
  )
  (length added)
)

(defun ex:csv-esc (s / out)
  (setq out (if s (vl-princ-to-string s) ""))
  (if (or (vl-string-search "," out) (vl-string-search "\"" out) (vl-string-search "\n" out))
    (strcat "\"" (pid:replace-all out "\"" "\"\"") "\"")
    out
  )
)

;; ---- Command: EXLINE (Continuous Pipe Line Matcher with Auto-AddAttr & Live Mark Refresh) ----
(defun C:EXLINE (/ *error* doc inUndo loopActive src lines firstLine fullLine ln newInp ss i e obj effName lay
                   lst needDefs skip noxref nolock noattr diff old ans w skipped sel writtenEnts)
  (defun *error* (msg)
    (if (and inUndo doc) (vl-catch-all-apply 'vla-EndUndoMark (list doc)))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[EXLINE] Error: " msg))
      (princ "\n[EXLINE] Finished.")
    )
    (princ)
  )
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object))
        inUndo nil
        loopActive T)
  (princ "\n[EXLINE v6.5] Continuous mode: pick pipe-line TEXT/MTEXT -> box-select instruments (Enter/Esc to exit).")
  (while loopActive
    (setq src (car (entsel "\n\n[EXLINE] Pick pipe-line TEXT / MTEXT / Block (Enter to finish): ")))
    (if (not src)
      (progn
        (setq loopActive nil)
        (princ "\n[EXLINE] Finished.")
      )
      (progn
        (setq lines (ex:read-source-lines src))
        (cond
          ((null lines)
           (princ "\n  No text parsed. Enter pipe line number manually (blank to skip): ")
           (setq ln (pid:str-trim (getstring T ""))))
          ((= (length lines) 1)
           (setq ln (car lines))
           (princ (strcat "\n  Parsed Line No = [" ln "]"))
           (setq newInp (getstring T (strcat "\n  Enter to accept, or type override <" ln ">: ")))
           (if (/= (pid:str-trim newInp) "") (setq ln (pid:str-trim newInp))))
          (T
           (setq firstLine (car lines)
                 fullLine  (pid:join-strings lines " "))
           (princ (strcat "\n  Multi-line MTEXT detected (" (itoa (length lines)) " lines):"))
           (princ (strcat "\n    Line 1 (default): [" firstLine "]"))
           (princ (strcat "\n    Full joined     : [" fullLine "]"))
           (setq newInp (getstring T (strcat "\n  Enter=Line1 / type ALL=Full / or type custom <" firstLine ">: ")))
           (cond
             ((= (pid:str-trim newInp) "") (setq ln firstLine))
             ((= (strcase (pid:str-trim newInp)) "ALL") (setq ln fullLine))
             (T (setq ln (pid:str-trim newInp)))
           ))
        )
        (if (= ln "")
          (princ "\n  [EXLINE] Empty line number, skipped.")
          (progn
            (princ (strcat "\n  [EXLINE] Box-select instruments on line [" ln "] (non-instruments auto-skipped): "))
            (setq ss (ssget '((0 . "INSERT"))))
            (if (not ss)
              (princ "\n  [EXLINE] Nothing selected.")
              (progn
                (setq i 0 lst '() needDefs '() skip 0 noxref 0 nolock 0 noattr 0 diff 0)
                (repeat (sslength ss)
                  (setq e (ssname ss i) i (1+ i)
                        obj (vlax-ename->vla-object e)
                        effName (pid:get-eff-name obj)
                        lay (cdr (assoc 8 (entget e))))
                  (cond
                    ((not (ex:is-inst-obj-p obj)) (setq skip (1+ skip)))
                    ((and *EX:SKIPXREF* (ex:xref-p effName)) (setq noxref (1+ noxref)))
                    ((and *EX:SKIPLOCK* (ex:locked-p lay)) (setq nolock (1+ nolock)))
                    (T
                     (if (not (ex:hasattr obj *EX:TAG*))
                       (progn
                         (setq noattr (1+ noattr))
                         (if (not (member effName needDefs)) (setq needDefs (cons effName needDefs)))
                       )
                     )
                     (setq lst (cons e lst)))
                  )
                )
                ;; Auto-add hidden LINE.NO. attribute on-the-fly if missing
                (if (and needDefs *EX:AUTO-ADDATTR*)
                  (progn
                    (ex:ensure-attr-on-defs (reverse needDefs))
                    (setq noattr 0)
                  )
                )
                ;; Recount diff after potential ATTSYNC
                (setq diff 0)
                (foreach e lst
                  (setq old (ex:read-lineno (vlax-ename->vla-object e)))
                  (if (and (/= old "") (/= (strcase old) (strcase ln)))
                    (setq diff (1+ diff))
                  )
                )
                (if (> skip 0)   (princ (strcat "\n  Skipped non-instrument blocks: " (itoa skip))))
                (if (> noxref 0) (princ (strcat "\n  Skipped XREF blocks: " (itoa noxref))))
                (if (> nolock 0) (princ (strcat "\n  Skipped locked-layer blocks: " (itoa nolock))))
                (cond
                  ((= (length lst) 0)
                   (princ "\n  [EXLINE] 0 valid instrument blocks selected."))
                  ((> noattr 0)
                   (princ (strcat "\n  [EXLINE] " (itoa noattr) " block(s) missing LINE.NO. Run EXLINE_ADDATTR first.")))
                  (T
                   (princ (strcat "\n  Ready to write [" ln "] -> " (itoa (length lst)) " instrument(s)"
                                  (if (> diff 0) (strcat " (" (itoa diff) " already have different lineNo)") "")))
                   (if (> diff 0)
                     (progn
                       (initget "O S C")
                       (setq ans (getkword "\n  [O]verwrite all / [S]kip existing / [C]ancel <S>: "))
                       (if (null ans) (setq ans "S"))
                     )
                     (setq ans "S")
                   )
                   (if (= ans "C")
                     (princ "\n  [EXLINE] Cancelled for this line.")
                     (progn
                       (vla-StartUndoMark doc)
                       (setq inUndo T w 0 skipped 0 sel (ssadd) writtenEnts '())
                       (foreach e lst
                         (setq obj (vlax-ename->vla-object e)
                               old (ex:read-lineno obj))
                         (if (or (= ans "O") (= old ""))
                           (if (or (ex:setattr obj *EX:TAG* ln) (ex:set-xdata-lineno e ln))
                             (progn
                               (setq w (1+ w) writtenEnts (cons e writtenEnts))
                               (ssadd e sel)
                             )
                           )
                           (setq skipped (1+ skipped))
                         )
                       )
                       (if writtenEnts
                         (ex:refresh-mark-for-entities writtenEnts)
                       )
                       (vla-EndUndoMark doc)
                       (setq inUndo nil)
                       (princ (strcat "\n  [OK] " ln " -> " (itoa w) " written"
                                      (if (> skipped 0) (strcat ", " (itoa skipped) " kept existing") "")
                                      " (Ctrl+Z to undo)."))
                       (if (> (sslength sel) 0) (sssetfirst nil sel))
                     )
                   ))
                )
              )
            )
          )
        )
      )
    )
  )
  (princ)
)

;; ---- Command: EXLINE_ADDATTR (Standalone, filtered to instrument blocks only) ----
(defun C:EXLINE_ADDATTR (/ ss i e obj effName names cnt)
  (princ "\n[EXLINE_ADDATTR v6.5] Select instrument blocks (non-instruments auto-ignored): ")
  (if (setq ss (ssget '((0 . "INSERT"))))
    (progn
      (setq i 0 names '())
      (repeat (sslength ss)
        (setq e (ssname ss i) i (1+ i)
              obj (vlax-ename->vla-object e))
        (if (ex:is-inst-obj-p obj)
          (progn
            (setq effName (pid:get-eff-name obj))
            (if (not (member effName names)) (setq names (cons effName names)))
          )
        )
      )
      (if names
        (progn
          (setq cnt (ex:ensure-attr-on-defs (reverse names)))
          (princ (strcat "\n[EXLINE_ADDATTR] Checked " (itoa (length names))
                         " instrument block def(s), updated " (itoa cnt) "."))
        )
        (princ "\n[EXLINE_ADDATTR] No instrument blocks found in selection.")
      )
    )
    (princ "\n[EXLINE_ADDATTR] Cancelled.")
  )
  (princ)
)

;; ---- Command: EXLINE_CLEAR (Clear LINE.NO. attr + XDATA by selection or by line number) ----
(defun C:EXLINE_CLEAR (/ doc mode ss i e obj lines ln ln2 cnt)
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))
  (initget "S U")
  (setq mode (getkword "\n[EXLINE_CLEAR] Clear by [S]election / by [U]nique lineNo <S>: "))
  (if (null mode) (setq mode "S"))
  (if (= mode "S")
    (progn
      (princ "\n[EXLINE_CLEAR] Box-select blocks to clear LINE.NO.: ")
      (if (setq ss (ssget '((0 . "INSERT"))))
        (progn
          (vla-StartUndoMark doc)
          (setq i 0 cnt 0)
          (repeat (sslength ss)
            (setq e (ssname ss i) i (1+ i) obj (vlax-ename->vla-object e))
            (if (ex:clear-block-lineno e obj) (setq cnt (1+ cnt)))
          )
          (vla-EndUndoMark doc)
          (princ (strcat "\n[EXLINE_CLEAR] Cleared " (itoa cnt) " block(s) (attr + XDATA, Ctrl+Z to undo)."))
        )
      )
    )
    (progn
      (setq e (car (entsel "\n[EXLINE_CLEAR] Pick TEXT/MTEXT/Block with target lineNo: ")))
      (setq lines (if e (ex:read-source-lines e) nil)
            ln    (if lines (car lines) ""))
      (if (= ln "")
        (princ "\n[EXLINE_CLEAR] No lineNo parsed.")
        (progn
          (setq ss (ssget "_X" '((0 . "INSERT"))) i 0 cnt 0)
          (if ss
            (repeat (sslength ss)
              (setq e (ssname ss i) i (1+ i)
                    ln2 (ex:read-lineno (vlax-ename->vla-object e)))
              (if (and (/= ln2 "") (= (strcase ln2) (strcase ln))) (setq cnt (1+ cnt)))
            )
          )
          (if (= cnt 0)
            (princ (strcat "\n[EXLINE_CLEAR] 0 blocks found with lineNo [" ln "]."))
            (progn
              (initget "Y N")
              (if (= (getkword (strcat "\n[EXLINE_CLEAR] Clear [" ln "] from " (itoa cnt) " block(s)? [Y/N] <N>: ")) "Y")
                (progn
                  (vla-StartUndoMark doc)
                  (setq i 0 cnt 0)
                  (repeat (sslength ss)
                    (setq e (ssname ss i) i (1+ i)
                          obj (vlax-ename->vla-object e)
                          ln2 (ex:read-lineno obj))
                    (if (and (/= ln2 "") (= (strcase ln2) (strcase ln)))
                      (if (ex:clear-block-lineno e obj) (setq cnt (1+ cnt)))
                    )
                  )
                  (vla-EndUndoMark doc)
                  (princ (strcat "\n[EXLINE_CLEAR] Cleared " (itoa cnt) " block(s) (attr + XDATA)."))
                )
                (princ "\n[EXLINE_CLEAR] Cancelled.")
              )
            )
          )
        )
      )
    )
  )
  (princ)
)

;; ---- Command: EXLINE_CHECK (Coverage, Conflicts, Highlight Missing & CSV) ----
(defun C:EXLINE_CHECK (/ res items conflicts total own empty noattr
                         missingSel rows item e effName tg ln lay pt hasA c l pct path f)
  (setq res       (ex:collect-check-items)
        items     (nth 0 res)
        conflicts (nth 1 res)
        total     (nth 2 res)
        own       (nth 3 res)
        empty     (nth 4 res)
        noattr    (nth 5 res))
  (if (= total 0)
    (princ "\n[EXLINE_CHECK] No valid visible instrument blocks in drawing.")
    (progn
      (setq missingSel (ssadd) rows '())
      (foreach item items
        (setq e       (nth 0 item)
              effName (nth 2 item)
              tg      (nth 3 item)
              ln      (nth 4 item)
              lay     (nth 5 item)
              pt      (nth 7 item)
              hasA    (nth 9 item))
        (cond
          ((/= ln "")
           (setq rows (cons (list "TAG" tg ln effName lay (rtos (car pt) 2 2) (rtos (cadr pt) 2 2) (if hasA "ok" "ok-xdata")) rows)))
          ((not hasA)
           (ssadd e missingSel)
           (setq rows (cons (list "TAG" tg "" effName lay (rtos (car pt) 2 2) (rtos (cadr pt) 2 2) "no-attr") rows)))
          (T
           (ssadd e missingSel)
           (setq rows (cons (list "TAG" tg "" effName lay (rtos (car pt) 2 2) (rtos (cadr pt) 2 2) "no-line") rows)))
        )
      )
      (foreach c conflicts
        (foreach l (cdr c)
          (setq rows (cons (list "CONFLICT" (car c) l "" "" "" "" "multi-line") rows))
        )
      )
      (setq pct (if (> total 0) (* 100.0 (/ (float own) total)) 0.0))
      (princ "\n================ EXLINE_CHECK (v6.5) ================")
      (princ (strcat "\n  Instruments: " (itoa total)
                     " | Assigned: " (itoa own)
                     " | Missing: " (itoa empty)
                     " | No-Attr: " (itoa noattr)
                     " | Coverage: " (rtos pct 2 1) "%"))
      (if conflicts
        (progn
          (princ (strcat "\n  [!] CONFLICTS (" (itoa (length conflicts)) " tags assigned multiple lineNos):"))
          (foreach c conflicts
            (princ (strcat "\n      " (car c) " -> " (pid:join-strings (cdr c) " / ")))
          )
        )
      )
      (if (> (sslength missingSel) 0)
        (progn
          (sssetfirst nil missingSel)
          (princ (strcat "\n  Highlighted " (itoa (sslength missingSel)) " unassigned instrument(s) in drawing."))
        )
      )
      (princ "\n=====================================================")
      (setq path (getfiled "Save EXLINE_CHECK CSV" "EXLINE_CHECK" "csv" 1))
      (if path
        (progn
          (setq f (open path "w"))
          (if f
            (progn
              (write-line "TYPE,TAG,LINE_NO,BLOCK,LAYER,X,Y,NOTE" f)
              (foreach r (reverse rows)
                (write-line (pid:join-strings (mapcar 'ex:csv-esc r) ",") f)
              )
              (close f)
              (princ (strcat "\n[EXLINE_CHECK] Exported CSV -> " path))
            )
            (princ (strcat "\n[EXLINE_CHECK] Error: Cannot write CSV (close it in Excel first): " path))
          )
        )
      )
    )
  )
  (princ)
)

;; ---- Command: EXLINE_MARK (Non-plotting visual circles: Green=OK, Red=Missing, Yellow=Conflict) ----
(defun C:EXLINE_MARK (/ *error* doc inUndo res items conflicts total own empty noattr
                        conflictTags c cntOk cntMiss cntConf item tg ln layout pt rad pct)
  (defun *error* (msg)
    (if (and inUndo doc) (vl-catch-all-apply 'vla-EndUndoMark (list doc)))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[EXLINE_MARK] Error: " msg))
    )
    (princ)
  )
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object))
        inUndo nil)
  (vla-StartUndoMark doc)
  (setq inUndo T)
  (ex:ensure-mark-layer)
  (ex:clear-mark-layer)
  (setq res       (ex:collect-check-items)
        items     (nth 0 res)
        conflicts (nth 1 res)
        total     (nth 2 res)
        own       (nth 3 res)
        empty     (nth 4 res)
        noattr    (nth 5 res)
        conflictTags '())
  (foreach c conflicts
    (setq conflictTags (cons (car c) conflictTags))
  )
  (setq cntOk 0 cntMiss 0 cntConf 0)
  (foreach item items
    (setq tg     (nth 3 item)
          ln     (nth 4 item)
          layout (nth 6 item)
          pt     (nth 7 item)
          rad    (nth 8 item))
    (cond
      ((= ln "")
       (ex:draw-mark-circle layout pt rad 1)
       (setq cntMiss (1+ cntMiss)))
      ((member tg conflictTags)
       (ex:draw-mark-circle layout pt rad 2)
       (setq cntConf (1+ cntConf)))
      (T
       (ex:draw-mark-circle layout pt rad 3)
       (setq cntOk (1+ cntOk)))
    )
  )
  (vla-EndUndoMark doc)
  (setq inUndo nil)
  (setq pct (if (> total 0) (* 100.0 (/ (float own) total)) 0.0))
  (princ "\n================ EXLINE_MARK (v6.5) ================")
  (princ (strcat "\n  Layer: " *EX:MARK-LAYER* " (Non-plotting)"
                 "\n  Total=" (itoa total) " | Coverage=" (rtos pct 2 1) "%"
                 "\n  [Green]  Assigned : " (itoa cntOk)
                 "\n  [Red]    Missing  : " (itoa cntMiss)
                 "\n  [Yellow] Conflict : " (itoa cntConf)
                 "\n  Run EXLINE to clear red circles live, or EXLINE_UNMARK to remove all marks."))
  (princ "\n====================================================")
  (princ)
)

;; ---- Command: EXLINE_UNMARK (Remove all _EXLINE_MARK temporary visual circles) ----
(defun C:EXLINE_UNMARK (/ doc cnt)
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))
  (vla-StartUndoMark doc)
  (setq cnt (ex:clear-mark-layer))
  (vla-EndUndoMark doc)
  (princ (strcat "\n[EXLINE_UNMARK] Removed " (itoa cnt) " temporary mark entity(s) from layer " *EX:MARK-LAYER* ".\n"))
  (princ)
)

;; ---- Command: EXLINE_INSPECT (Block inventory using EffectiveName) ----
(defun C:EXLINE_INSPECT (/ ss i e obj effName d hit instHit)
  (setq ss (ssget "_X" '((0 . "INSERT"))))
  (if (not ss)
    (princ "\n[EXLINE_INSPECT] No blocks in drawing.")
    (progn
      (setq i 0 d '())
      (repeat (sslength ss)
        (setq e (ssname ss i) i (1+ i)
              obj (vlax-ename->vla-object e)
              effName (pid:get-eff-name obj)
              hit (assoc effName d))
        (if hit
          (setq d (subst (cons effName (1+ (cdr hit))) hit d))
          (setq d (cons (cons effName 1) d))
        )
      )
      (princ "\n================ EXLINE_INSPECT (v6.5) ================")
      (foreach hit (vl-sort d '(lambda (a b) (> (cdr a) (cdr b))))
        (setq instHit (pid:match-any-kw (car hit) *PID-INST-KEYWORDS*))
        (princ (strcat "\n  [" (itoa (cdr hit)) "] " (if instHit "[KW] " "     ") (car hit)))
      )
      (princ "\n=======================================================")
    )
  )
  (princ)
)

(princ "\n[EXINST+EXLINE v6.5] Unified Plugin Loaded! Commands: EXLINE / EXLINE_CHECK / EXLINE_MARK / EXLINE_UNMARK / EXLINE_CLEAR / EXINST / EXINST_FRAMES / EXINST_INSPECT\n")
(princ)

