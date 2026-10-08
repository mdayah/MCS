DEFINT A-Z: DEFDBL T: DEFLNG L
DECLARE SUB WinMssg (f$)
DECLARE SUB HitKey (f$)
DECLARE SUB KeyHit (f$)
DECLARE SUB OpenFiles ()
DECLARE SUB TimeDate ()

DECLARE FUNCTION Confirm ()
DECLARE FUNCTION WinProd ()
DECLARE FUNCTION WinMatr ()
DECLARE SUB Heading ()
DECLARE SUB HJobCos ()
DECLARE SUB HProRpt ()
DECLARE SUB HMatSrt ()
DECLARE SUB HMatSum ()
DECLARE SUB HProSum ()
DECLARE SUB HReorder ()
DECLARE SUB HCount (T$)
DECLARE SUB HSheet (f$)

DECLARE SUB MatInit ()
DECLARE SUB ProInit ()
DECLARE SUB ProChky (e)
DECLARE SUB ProChkm (e)
DECLARE SUB Material ()
DECLARE SUB Products ()

'$INCLUDE: '..\BI\Library.DEC'
'$INCLUDE: '..\BI\Accounts.REC'
'$INCLUDE: '..\BI\Products.REC'
'$INCLUDE: '..\BI\ProIndex.REC'
'$INCLUDE: '..\BI\Material.REC'
'$INCLUDE: '..\BI\MatIndex.REC'
'$INCLUDE: '..\BI\Recipes.REC'
'$INCLUDE: '..\BI\JobCost.REC'

	COMMON SHARED Pro AS Products
	COMMON SHARED Pnx AS ProIndex
	COMMON SHARED Mat AS Material
	COMMON SHARED Mnx AS MatIndex
	COMMON SHARED Rcp AS Recipes

	DIM SHARED Acc AS Accounts
	DIM SHARED Job AS Jobcost

	DIM oNm(40) AS STRING * 3
	DIM oQu(40) AS STRING * 7
	DIM oPr(40) AS STRING * 8
	DIM Old(999, 2) AS LONG
	
	CONST ProLab = 12
	CONST ProOvh = 26.5

	ON ERROR GOTO Errors

   'load purchase & job numbers
	OPEN "INVENTOR.NUM" FOR INPUT AS #1
	INPUT #1, LastPur, EOMpur, EOYpur, LastJob, EOMjob, EOYjob
	CLOSE

KEY OFF
	KEY 1, "1"
	KEY 2, "2"
	KEY 3, "3"
	KEY 4, "4"
	KEY 5, "5"
	KEY 6, "6"
	KEY 7, "7"
	KEY 8, "8"
	KEY 9, "9"
	KEY 10, "0"

   'screen initialize
	WIDTH 80, 50: SCREEN 0, 0, 1, 1
	PCOPY 0, 1:   SCREEN 0, 0, 0, 0
	CALL MhShadowOn(0, 8)
	CALL MhBlinkOff

   'initialize products & materials modules
	CALL ProInit
	CALL MatInit

'OpenFiles
'FOR x = 71 TO LOF(6) \ LEN(Job)
'    GET #6, x, Job
'    T1 = 0
'    FOR y = 1 TO 40
'    IF Job.Itm(y) > "  0" THEN
'       T1 = T1 + VAL(Job.Prc(y))
'    ELSE
'       Job.Itm(y) = "   "
'       Job.Qty(y) = "          "
'       Job.Prc(y) = "          "
'    END IF
'    NEXT
'    LOCATE 2, 67: PRINT USING "#####.##"; T1;
'    LOCATE 3, 67: PRINT USING "#####.##"; T1 * ProLab / 100;
'    LOCATE 4, 67: PRINT USING "#####.##"; T1 * ProOvh / 100;
'    Picture 2, 67, 8, Job.Mat
'    Picture 3, 67, 8, Job.Lab
'    Picture 4, 67, 8, Job.Ovh
'    PUT #6, x, Job
'
'    GET #1, VAL(Job.Pro), Pro
'    Pro.Mpp = Pro.Mpp + VAL(Job.Mat) * 100
'    Pro.Ypp = Pro.Ypp + VAL(Job.Mat) * 100
'    Pro.Mlc = Pro.Mlc + VAL(Job.Lab) * 100
'    Pro.Ylc = Pro.Ylc + VAL(Job.Lab) * 100
'    Pro.Moc = Pro.Moc + VAL(Job.Ovh) * 100
'    Pro.Yoc = Pro.Yoc + VAL(Job.Ovh) * 100
'    PUT #1, VAL(Job.Pro), Pro   '--------------[Post Products    ]
'NEXT
'CLOSE
'STOP

Menu: 'ÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍ
1   CALL MhOpenScreenLib("..\IN\INS.SLB" + CHR$(0), e)
2   CALL MhDisplayByName(0, 0, "InvMenu", e)
	CLOSE
	HitKey f$
	IF f$ = CHR$(27) GOTO Terminate
	IF f$ = "0" THEN f$ = "10"
	OpenFiles
	ON VAL(f$) GOTO 10, 20, 30, 40, 50, Material, Products, Recipes, eMonth, eYear
	GOTO 1

10  CALL MhDisplayByName(0, 0, "JobMenu", e)
	HitKey f$
	IF f$ = CHR$(27) GOTO 2
	IF f$ = "0" THEN f$ = "10"
	ON VAL(f$) GOTO EntJob, LstJob, ChkJobm, ChkJoby
	GOTO 10
20  CALL MhDisplayByName(0, 0, "PrcMenu", e)
	HitKey f$
	IF f$ = CHR$(27) GOTO 2
	IF f$ = "0" THEN f$ = "10"
	ON VAL(f$) GOTO MatRef, ProRef
	GOTO 20
30  CALL MhDisplayByName(0, 0, "WstMenu", e)
	HitKey f$
	IF f$ = CHR$(27) GOTO 2
	IF f$ = "0" THEN f$ = "10"
	ON VAL(f$) GOTO MatWst, ProWst
	GOTO 30
40  CALL MhDisplayByName(0, 0, "CntMenu", e)
	HitKey f$
	IF f$ = CHR$(27) GOTO 2
	IF f$ = "0" THEN f$ = "10"
	ON VAL(f$) GOTO MatCnt, ProCnt
	GOTO 40
50  CALL MhDisplayByName(0, 0, "RptMenu", e)
	HitKey f$
	IF f$ = CHR$(27) GOTO 2
	IF f$ = "0" THEN f$ = "10"
	ERASE Old
	ON VAL(f$) GOSUB MProdt, YProdt, MatSum, ProSum, MatSht, ProSht, PrtInv, PrtPro, PrtRcp, Reorder
	GOTO 50

Products: CALL Products
		  GOTO 2
Material: CALL Material
		  GOTO 2
ChkJobm: '---------------------------------------------------------------------
	   ProChkm EOMjob
	   GOTO 10
ChkJoby: '---------------------------------------------------------------------
	   ProChky EOYjob
	   GOTO 10
MatRef: '---------------------------------------------------------------------
	IF Confirm THEN
	   CALL MhDisplayByName(0, 0, "MatPrc", e)
	   COLOR 16, 2
	   FOR x = 1 TO LOF(4) \ LEN(Mnx)
	   GET #4, x, Mnx
	   GET #3, Mnx.Num, Mat
	   IF Mat.Nam > "!" THEN
		  IF Mat.Ypp > 0 AND Mat.Ypq > 0 THEN Tup = Mat.Ypp / Mat.Ypq ELSE GOSUB MatOH
		  CALL scroll(2, 3, 53, 30, 1)
		  LOCATE 30, 2: PRINT USING "&³&³&³##.###"; Mat.Typ + Mat.Num; Mat.Nam; Mat.Ref; Tup;
		  Picture 30, 48, 6, Mat.Ref
		  PUT #3, Mnx.Num, Mat
	   END IF
	   NEXT
	END IF
	GOTO 20
ProRef: '---------------------------------------------------------------------
	IF Confirm THEN
	   CALL MhDisplayByName(0, 0, "ProPrc", e)
	   COLOR 25, 3
	   FOR x = 1 TO LOF(2) \ LEN(Pnx)
	   GET #2, x, Pnx
	   GET #1, Pnx.Num, Pro
	   IF Pro.Nam > "!" THEN
		  IF Pro.Ypp > 0 AND Pro.Ypq > 0 THEN Tup = Pro.Ypp / Pro.Ypq ELSE GOSUB ProOH
		  CALL scroll(2, 3, 55, 30, 1)
		  LOCATE 30, 2: PRINT USING "&³&³&³###.###"; Pro.Typ + Pro.Num; Pro.Nam; Pro.Ref; Tup;
		  Picture 30, 49, 7, Pro.Ref
		  PUT #1, Pnx.Num, Pro
	   END IF
	   NEXT
	END IF
	GOTO 20
MatWst: '----------------------------------------------------------------------
	CALL MhDisplayByName(0, 0, "MatWst", e)
	q$ = "   0.00"
150 EntryN 39, 5, 3, 0, e, b, Mat.Num: IF e THEN 30 ELSE IF b THEN 150
	IF Mat.Num > "  0" THEN GET #3, VAL(Mat.Num), Mat ELSE IF WinMatr THEN 150
	IF Mat.Nam < "!" THEN BEEP: GOTO 150
	GOSUB MatOH
	COLOR 14, 0
	LOCATE 39, 5:  PRINT Mat.Num;
	LOCATE 39, 9:  PRINT Mat.Nam;
	LOCATE 39, 50: PRINT Mat.Mes;
152 EntryN 39, 42, 7, 2, e, b, q$: IF e THEN 30 ELSE IF b THEN 150
	IF VAL(q$) * Tup > 99999.99 THEN WinMssg "Maximum cost exceeded": GOTO 152
	LOCATE 39, 56: PRINT USING "#####.##"; VAL(q$) * Tup;
	IF Confirm THEN
	   Picture 39, 56, 8, c$
	   Mat.Mwq = Mat.Mwq + VAL(q$) * 100
	   Mat.Ywq = Mat.Ywq + VAL(q$) * 100
	   Mat.Mwp = Mat.Mwp + VAL(c$) * 100
	   Mat.Ywp = Mat.Ywp + VAL(c$) * 100
	   PUT #3, VAL(Mat.Num), Mat '------------[Update Materials]
	   GET #8, 30, Acc
	   Acc.Mcr = Acc.Mcr + VAL(c$) * 100
	   Acc.Ycr = Acc.Ycr + VAL(c$) * 100
	   PUT #8, 30, Acc '----------------------[Credit Materials]
	   GET #8, 31, Acc
	   Acc.Mdb = Acc.Mdb + VAL(c$) * 100
	   Acc.Ydb = Acc.Ydb + VAL(c$) * 100
	   PUT #8, 31, Acc '----------------------[Debit Cost of Goods]
	   GOTO MatWst
	END IF
	GOTO 150
ProWst: '---------------------------------------------------------------------
	CALL MhDisplayByName(0, 0, "ProWst", e)
	q$ = "   0.00"
250 EntryN 39, 5, 3, 0, e, b, Pro.Num: IF e THEN 30 ELSE IF b THEN 250
	IF Pro.Num > "  0" THEN GET #1, VAL(Pro.Num), Pro ELSE IF WinProd THEN 250
	IF Pro.Nam < "!" THEN BEEP: GOTO 250
	GOSUB ProOH
	COLOR 14, 0
	LOCATE 39, 5:  PRINT Pro.Num;
	LOCATE 39, 9:  PRINT Pro.Nam;
	LOCATE 39, 50: PRINT Pro.Mes;
252 EntryN 39, 42, 7, 2, e, b, q$: IF e THEN 30 ELSE IF b THEN 250
	IF VAL(q$) * Tup > 99999.99 THEN WinMssg "Maximum cost exceeded": GOTO 252
	LOCATE 39, 57: PRINT USING "#####.##"; VAL(q$) * Tup;
	IF Confirm THEN
	   Picture 39, 57, 8, c$
	   Pro.Mwq = Pro.Mwq + VAL(q$) * 100
	   Pro.Ywq = Pro.Ywq + VAL(q$) * 100
	   Pro.Mwp = Pro.Mwp + VAL(c$) * 100
	   Pro.Ywp = Pro.Ywp + VAL(c$) * 100
	   PUT #1, VAL(Pro.Num), Pro '------------[Update Product Waste]
	   GET #8, 33, Acc
	   Acc.Mcr = Acc.Mcr + VAL(c$) * 100
	   Acc.Ycr = Acc.Ycr + VAL(c$) * 100
	   PUT #8, 33, Acc '----------------------[Credit Products]
	   GET #8, 31, Acc
	   Acc.Mdb = Acc.Mdb + VAL(c$) * 100
	   Acc.Ydb = Acc.Ydb + VAL(c$) * 100
	   PUT #8, 31, Acc '----------------------[Debit Cost of Goods]
	   GOTO ProWst
	END IF
	GOTO 250
MatCnt: '---------------------------------------------------------------------
	CALL MhDisplayByName(0, 0, "Count", e)
	COLOR 16, 3
	n = 0: Top = LOF(4) \ LEN(Mnx)
	FOR r = 5 TO 24: n = n + 1: GOSUB MatLin: NEXT
	n = 1: r = 5: LOCATE r
950 COLOR 15, 1: GOSUB MatLin
	EntryN r, 56, 8, 2, e, b, Mat.Cnt: IF e THEN 40
	PUT #3, Mnx.Num, Mat
	COLOR 16, 3: GOSUB MatLin
	IF b THEN
	   r = r - 1: IF r < 5 THEN CALL BkScroll(2, 5, 63, 24, 1): r = 5
	   n = n - 1: IF n < 1 THEN n = Top
	ELSE
	   r = r + 1: IF r > 24 THEN CALL scroll(2, 5, 63, 24, 1): r = 24
	   n = n + 1: IF n > Top THEN n = 1
	END IF
	GOTO 950
MatLin:
	GET #4, n, Mnx
	GET #3, Mnx.Num, Mat
	IF Mat.Nam > "!" THEN
	   GOSUB MatOH: LOCATE r, 2
	   PRINT USING "&³&³######.## &³&"; Mat.Typ + Mat.Num; Mat.Nam; Lqt / 100 / VAL(Mat.Fra); Mat.Con; Mat.Cnt
	ELSE
	   n = n - 1: Top = n: GOTO MatLin
	END IF
	RETURN
ProCnt: '---------------------------------------------------------------------
	CALL MhDisplayByName(0, 0, "Count", e)
	COLOR 16, 3
	n = 0: Top = LOF(2) \ LEN(Pnx)
	FOR r = 5 TO 24: n = n + 1: GOSUB ProLin: NEXT
	n = 1: r = 5: LOCATE r
960 COLOR 15, 1: GOSUB ProLin
	EntryN r, 56, 8, 2, e, b, Pro.Cnt: IF e THEN 40
	PUT #1, Pnx.Num, Pro
	COLOR 16, 3: GOSUB ProLin
	IF b THEN
	   r = r - 1: IF r < 5 THEN CALL BkScroll(2, 5, 63, 24, 1): r = 5
	   n = n - 1: IF n < 1 THEN n = Top
	ELSE
	   r = r + 1: IF r > 24 THEN CALL scroll(2, 5, 63, 24, 1): r = 24
	   n = n + 1: IF n > Top THEN n = 1
	END IF
	GOTO 960
ProLin:
	GET #2, n, Pnx
	GET #1, Pnx.Num, Pro
	IF Pro.Nam > "!" THEN
	   GOSUB ProOH: LOCATE r, 2
	   PRINT USING "&³&³######.## &³&"; Pro.Typ + Pro.Num; Pro.Nam; Lqt / 100 / VAL(Pro.Fra); Pro.Con; Pro.Cnt
	ELSE
	   n = n - 1: Top = n: GOTO ProLin
	END IF
	RETURN
PrtInv: '---------------------------------------------------------------------
	L1 = 0
	COLOR 17, 7: LOCATE 49, 29: PRINT "MATERIALS COUNT SHEET [     ]";
	PageNum = 0: HCount "MATERIALS INVENTORY"
	FOR x = 1 TO LOF(4) \ LEN(Mnx)
	GET #4, x, Mnx
	GET #3, Mnx.Num, Mat
	IF INKEY$ = CHR$(27) THEN EXIT FOR
	IF Mat.Nam > "!" THEN
	   GOSUB MatOH: LOCATE 49, 52: PRINT Mat.Typ + Mat.Num;
	   LPRINT USING "& "; Mat.Typ + Mat.Num; Mat.Nam; Mat.Fra; RTRIM$(Mat.Mes) + "/" + Mat.Con;
	   LPRINT TAB(67);
	   LPRINT USING " #######.## & ##.### &"; Lqt / VAL(Mat.Fra) / 100; Mat.Con; Tup; Mat.Ref
	   LPRINT CHR$(27); "-"; "1"; SPACE$(96)
	   LPRINT CHR$(27); "-"; "0"
	   LineNum = LineNum + 2: IF LineNum > 50 THEN HCount "MATERIALS INVENTORY"
	   L1 = L1 + Lpr
	END IF
	NEXT
	LPRINT USING "Total Inventory Worth:  $########,.##"; L1 / 100
	RETURN
PrtPro: '---------------------------------------------------------------------
	L1 = 0
	COLOR 17, 7: LOCATE 49, 29: PRINT "PRODUCTS COUNT SHEETS [     ]";
	PageNum = 0: HCount "PRODUCTS  INVENTORY"
	FOR x = 1 TO LOF(2) \ LEN(Pnx)
	GET #2, x, Pnx
	GET #1, Pnx.Num, Pro
	IF INKEY$ = CHR$(27) THEN EXIT FOR
	IF Pro.Nam > "!" THEN
	   GOSUB ProOH: LOCATE 49, 52: PRINT Pro.Typ + Pro.Num;
	   LPRINT USING "& "; Pro.Typ + Pro.Num; Pro.Nam; Pro.Fra; RTRIM$(Pro.Mes) + "/" + Pro.Con;
	   LPRINT TAB(66);
	   LPRINT USING " #######.## & ##.### &"; Lqt / VAL(Pro.Fra) / 100; Pro.Con; Tup; Pro.Ref
	   LPRINT CHR$(27); "-"; "1"; SPACE$(96)
	   LPRINT CHR$(27); "-"; "0"
	   LineNum = LineNum + 2: IF LineNum > 50 THEN HCount "PRODUCTS  INVENTORY"
	   L1 = L1 + Lpr
	END IF
	NEXT
	LPRINT USING "Total Inventory Worth:  $########,.##"; L1 / 100
	RETURN
PrtRcp: '---------------------------------------------------------------------
	CALL MhDisplayByName(0, 0, "Recipe", e)
740 EntryN 3, 20, 3, 0, e, b, Pro.Num: IF e THEN RETURN 50 ELSE IF b THEN 740
	IF Pro.Num < "  1" THEN IF WinProd THEN 730
	GET #5, VAL(Pro.Num), Rcp: GET #1, VAL(Pro.Num), Pro
	IF Pro.Nam > "!" AND Rcp.Num = Pro.Num THEN
	   COLOR 15, 3
	   LOCATE 3, 20: PRINT Pro.Num;
	   LOCATE 4, 20: PRINT Pro.Nam;
	   LOCATE 5, 20: PRINT Pro.Fra; " "; Pro.Mes; "/"; Pro.Con;
	   LOCATE 6, 26: PRINT Pro.Mes;
	   COLOR 14, 0
	   FOR x = 1 TO 40
	   LOCATE x + 9, 2: PRINT Rcp.Ins(x);
	   IF Rcp.Itm(x) > "  0" THEN
		  GET #3, VAL(Rcp.Itm(x)), Mat
		  LOCATE , 30: PRINT Rcp.Itm(x);
		  LOCATE , 34: PRINT Mat.Nam;
		  LOCATE , 67: PRINT Rcp.Qty(x);
		  LOCATE , 75: PRINT Mat.Mes;
	   ELSE
		  LOCATE , 30: PRINT "   ³                                ³             ";
	   END IF
	   NEXT
	   IF Confirm THEN
		  LPRINT
		  LPRINT
		  LPRINT
		  LPRINT CHR$(14); "  ", Pro.Nam; CHR$(20)
		  LPRINT
		  LPRINT
		  LPRINT
		  LPRINT TAB(15); "Recipe Number: "; Rcp.Num
		  LPRINT TAB(15); "  Batch Yield: "; Rcp.Yld; " "; Pro.Mes
		  LPRINT TAB(15); "         Date: "; DATE$
		  LPRINT
		  LPRINT
		  LPRINT
		  LPRINT CHR$(27); CHR$(45); "1"; "       INSTRUCTIONS          ITM        DESCRIPTION               QUANTITY  "
		  LPRINT CHR$(27); CHR$(45); "0"
		  FOR x = 1 TO 40
		  LPRINT Rcp.Ins(x); "   ";
		  IF Rcp.Itm(x) > "  0" THEN
			 GET #3, VAL(Rcp.Itm(x)), Mat
			 LPRINT Mat.Num; " "; Mat.Nam; " "; Rcp.Qty(x); " "; Mat.Mes
		  ELSE
			 LPRINT
		  END IF
		  NEXT
	   ELSE
		  GOTO 740
	   END IF
	ELSE
	   WinMssg "No Recipe": GOTO 740
	END IF
	RETURN
Recipes: '--------------------------------------------------------------------
	CALL MhDisplayByName(0, 0, "Recipe", e)
730 EntryN 3, 20, 3, 0, e, b, Pro.Num: IF e THEN 2 ELSE IF b THEN 730
	IF Pro.Num < "  1" THEN IF WinProd THEN 730
	GET #5, VAL(Pro.Num), Rcp: GET #1, VAL(Pro.Num), Pro
	IF Pro.Nam > "!" THEN
	   IF Rcp.Num <> Pro.Num THEN Rcp.Yld = "": ERASE Rcp.Ins, Rcp.Itm, Rcp.Qty
	   COLOR 15, 3
	   LOCATE 3, 20: PRINT Pro.Num;
	   LOCATE 4, 20: PRINT Pro.Nam;
	   LOCATE 5, 20: PRINT Pro.Fra; " "; Pro.Mes; "/"; Pro.Con;
	   LOCATE 6, 26: PRINT Pro.Mes;
	   COLOR 14, 0
	   FOR x = 1 TO 40
	   LOCATE x + 9, 2: PRINT Rcp.Ins(x);
	   IF Rcp.Itm(x) > "  0" THEN
		  GET #3, VAL(Rcp.Itm(x)), Mat
		  LOCATE , 30: PRINT Rcp.Itm(x);
		  LOCATE , 34: PRINT Mat.Nam;
		  LOCATE , 67: PRINT Rcp.Qty(x);
		  LOCATE , 75: PRINT Mat.Mes;
	   ELSE
		  LOCATE , 30: PRINT "   ³                                ³             ";
	   END IF
	   NEXT
	ELSE
	   WinMssg "No Product": GOTO 730
	END IF
732 EntryN 6, 20, 5, 0, e, b, Rcp.Yld: IF e THEN 2 ELSE IF b THEN 730
	IF Rcp.Yld < "    1" THEN WinMssg "Yield must not be zero": GOTO 732
	x = 1
733 EntryS x + 9, 2, 26, e, b, Rcp.Ins(x): IF e THEN 2
	IF b THEN x = x - 1: IF x < 1 THEN 732 ELSE 733
	x = x + 1: IF x < 41 THEN 733
	x = 1
734 EntryN x + 9, 30, 3, 0, e, b, Rcp.Itm(x): IF e THEN 2
	IF b THEN x = x - 1: IF x < 1 THEN x = 40: GOTO 733 ELSE 735
	IF Rcp.Itm(x) = "   " THEN
	   IF x < 40 THEN CALL scroll(30, x + 9, 79, 49, 1)
	   COLOR 14, 0: LOCATE 49, 30: PRINT "   ³                                ³             ";
	   FOR z = x TO 40
	   Rcp.Itm(z) = Rcp.Itm(z + 1)
	   Rcp.Qty(z) = Rcp.Qty(z + 1)
	   NEXT
	   IF SCREEN(x + 9, 30) = 32 THEN 736 ELSE 734
	END IF
	IF Rcp.Itm(x) < "  1" THEN
	   IF WinMatr THEN 734
	ELSE
	   GET #3, VAL(Rcp.Itm(x)), Mat
	   IF Mat.Nam < "!" THEN 734
	END IF
	Rcp.Itm(x) = Mat.Num
	COLOR 14, 0
	LOCATE x + 9, 30: PRINT Mat.Num;
	LOCATE x + 9, 34: PRINT Mat.Nam;
	LOCATE x + 9, 75: PRINT Mat.Mes;
735 EntryN x + 9, 67, 7, 2, e, b, Rcp.Qty(x): IF e THEN 2 ELSE IF b THEN 734
	IF Rcp.Qty(x) < "   0.01" THEN WinMssg "Quantity please": GOTO 735
	x = x + 1: IF x < 41 THEN 734
736 IF Confirm THEN
	   Rcp.Num = Pro.Num
	   PUT #5, VAL(Pro.Num), Rcp
	   GOTO Recipes
	END IF
	x = x - 1: IF x < 1 THEN x = 1
	GOTO 734
EntJob: '---------------------------------------------------------------------
	CALL MhDisplayByName(0, 0, "JobCost", e)
	JobNum$ = "     "
200 EntryN 2, 17, 5, 0, e, b, JobNum$: IF e THEN 10 ELSE IF b THEN 200
	ERASE oNm, oQu, oPr, Old
	Itm$ = "": T1 = 0
	Bat$ = "": T2 = 0
	Yld$ = ""
	Cog$ = ""
	Lab$ = ""
	Ovh$ = ""
	IF VAL(JobNum$) = 0 THEN
	   RSET JobNum$ = STR$(LOF(6) \ LEN(Job) + 1)
	   LOCATE 2, 24: PRINT "NEW Job";
	   ERASE Job.Itm, Job.Qty, Job.Prc
	ELSE
	   IF VAL(JobNum$) > LOF(6) \ LEN(Job) THEN WinMssg "No such Job": GOTO 200
	   LOCATE 2, 24: PRINT "OLD Job";
	   GET #6, VAL(JobNum$), Job
	   GET #1, VAL(Job.Pro), Pro
	   GET #5, VAL(Job.Pro), Rcp
	   LOCATE 3, 13: PRINT Pro.Num;
	   LOCATE 3, 17: PRINT Pro.Nam;
	   LOCATE 4, 17: PRINT Job.Bat;
	   LOCATE 5, 17: PRINT Job.Yld; " "; Pro.Mes;
	   LOCATE 6, 17: PRINT USING "##### &/&"; VAL(Job.Bat) * VAL(Rcp.Yld); Pro.Fra; Pro.Mes;
	   COLOR 10, 0
	   FOR x = 1 TO 40
	   IF Job.Itm(x) > "  0" THEN
		  oNm(x) = Job.Itm(x)
		  oQu(x) = Job.Qty(x)
		  oPr(x) = Job.Prc(x)
		  Old(VAL(oNm(x)), 1) = Old(VAL(oNm(x)), 1) + VAL(oQu(x)) * 100
		  Old(VAL(oNm(x)), 2) = Old(VAL(oNm(x)), 2) + VAL(oPr(x)) * 100
		  GET #3, VAL(oNm(x)), Mat
		  LOCATE x + 9, 7: PRINT oNm(x);
		  LOCATE , 11: PRINT Mat.Nam;
		  LOCATE , 45: PRINT oQu(x);
		  LOCATE , 53: PRINT Mat.Mes;
		  LOCATE , 67: PRINT oPr(x);
		  LOCATE , 59: IF VAL(oPr(x)) > 0 THEN PRINT USING "###.###"; VAL(oPr(x)) / VAL(oQu(x));  ELSE PRINT "  0.00";
		  T1 = T1 + VAL(oPr(x))
	   ELSE
		  EXIT FOR
	   END IF
	   NEXT
	   COLOR 15, 4
	   T2 = T1 + VAL(Job.Lab) + VAL(Job.Ovh)
	   LOCATE 2, 67: PRINT Job.Mat;
	   LOCATE 3, 67: PRINT Job.Lab;
	   LOCATE 4, 67: PRINT Job.Ovh;
	   LOCATE 6, 67: PRINT USING "#####.##"; T2;
	   Itm$ = Pro.Num
	   Bat$ = Job.Bat
	   Yld$ = Job.Yld
	   Cog$ = Job.Mat
	   Lab$ = Job.Lab
	   Ovh$ = Job.Ovh
	   GOSUB RcpSta
	END IF
	LOCATE 2, 17: PRINT JobNum$
202 EntryN 3, 13, 3, 0, e, b, Pro.Num: IF e THEN 10 ELSE IF b THEN 202
	IF Pro.Num < "  1" THEN IF WinProd THEN 202
	GET #1, VAL(Pro.Num), Pro
	GET #5, VAL(Pro.Num), Rcp
	IF Pro.Nam < "!" AND Rcp.Num <> Pro.Num THEN WinMssg "No recipe for this Product": GOTO 202
	Job.Pro = Pro.Num
	LOCATE 3, 13: PRINT Pro.Num;
	LOCATE 3, 17: PRINT Pro.Nam;
	GOSUB RcpSta
204 EntryN 4, 17, 5, 2, e, b, Job.Bat: IF e THEN 10 ELSE IF b THEN 202
	IF Job.Bat < " 0.01" THEN WinMssg "Batches must not be zero": GOTO 204
	IF VAL(Job.Bat) * VAL(Rcp.Yld) > 99999 THEN WinMssg "Max yield exceeded": GOTO 204
	LOCATE 6, 17: PRINT USING "##### &/&"; VAL(Job.Bat) * VAL(Rcp.Yld); Pro.Fra; Pro.Mes;
206 EntryN 5, 17, 5, 0, e, b, Job.Yld: IF e THEN 10 ELSE IF b THEN 204
	IF Job.Yld < "    1" THEN WinMssg "No job yield?": GOTO 206
	IF Bat$ <> Job.Bat AND Itm$ <> Job.Pro THEN
	   GOSUB AppRcp
	ELSE
	   IF Itm$ > "  0" THEN
		  COLOR 12, 0: LOCATE 8, 7: PRINT "Press [Y] to reapply recipe"; : SOUND 600, 2
		  KeyHit f$: IF f$ = "Y" THEN GOSUB AppRcp
		  COLOR 4, 0: LOCATE 8, 7: PRINT SPC(27);
	   END IF
	END IF
	x = 1
209 EntryN x + 9, 7, 3, 0, e, b, Job.Itm(x): IF e THEN 10
	IF b THEN x = x - 1: IF x < 1 THEN 206 ELSE 209
	IF Job.Itm(x) = "   " THEN
	   IF x < 40 THEN CALL scroll(7, x + 9, 74, 49, 1)
	   COLOR 14, 0: LOCATE 49, 7: PRINT "   ³                                ³              ³       ³        ";
	   T1 = T1 - VAL(Job.Prc(x))
	   FOR z = x TO 40
	   Job.Itm(z) = Job.Itm(z + 1)
	   Job.Qty(z) = Job.Qty(z + 1)
	   Job.Prc(z) = Job.Prc(z + 1)
	   NEXT
	   GOSUB JobSta
	   IF SCREEN(x + 9, 7) = 32 THEN 212 ELSE 209
	END IF
	IF Job.Itm(x) > "  0" THEN GET #3, VAL(Job.Itm(x)), Mat
	IF Mat.Nam < "!" THEN IF WinMatr THEN 209
	LOCATE x + 9, 7:  PRINT Mat.Num; : Job.Itm(x) = Mat.Num
	LOCATE x + 9, 11: PRINT Mat.Nam;
	LOCATE x + 9, 53: PRINT Mat.Mes;
210 EntryN x + 9, 45, 7, 2, e, b, Job.Qty(x): IF e THEN 10 ELSE IF b THEN 209
	GOSUB JMatOH
	IF VAL(Job.Qty(x)) * 100 > Lqt THEN WinMssg " Onhand:" + STR$(Lqt / 100) + " " + Mat.Mes
	IF VAL(Job.Qty(x)) * Tup > 99999.99 THEN WinMssg "Item's cost exceeds max.": GOTO 210
	LOCATE x + 9, 59: PRINT USING "###.###"; Tup;
	LOCATE x + 9, 67: PRINT USING "#####.##"; VAL(Job.Qty(x)) * Tup;
	IF Tup = 0 THEN WinMssg "Warning: no unit price"
	T1 = T1 - VAL(Job.Prc(x))
	Picture x + 9, 67, 8, Job.Prc(x)
	T1 = T1 + VAL(Job.Prc(x))
	IF T1 > 99999.99 THEN WinMssg "Total cost exceeds max.": GOTO 210
	GOSUB JobSta
	x = x + 1: IF x < 41 THEN 209
   
212 IF VAL(Job.Mat) < .01 THEN WinMssg "Warning: cost!!": GOTO 202
	IF Confirm THEN
	   PUT #6, VAL(JobNum$), Job
	   FOR x = 1 TO 40
	   IF Job.Itm(x) > "  0" THEN
		  GET #3, VAL(Job.Itm(x)), Mat
		  Mat.Mkq = Mat.Mkq + VAL(Job.Qty(x)) * 100
		  Mat.Ykq = Mat.Ykq + VAL(Job.Qty(x)) * 100
		  Mat.Mkp = Mat.Mkp + VAL(Job.Prc(x)) * 100
		  Mat.Ykp = Mat.Ykp + VAL(Job.Prc(x)) * 100
		  PUT #3, VAL(Job.Itm(x)), Mat '----------[Post Materials]
	   ELSE
		  EXIT FOR
	   END IF
	   NEXT
	   GET #1, VAL(Job.Pro), Pro
	   Pro.Mpq = Pro.Mpq + VAL(Job.Yld) * 100
	   Pro.Ypq = Pro.Ypq + VAL(Job.Yld) * 100
	   Pro.Mpp = Pro.Mpp + VAL(Job.Mat) * 100
	   Pro.Ypp = Pro.Ypp + VAL(Job.Mat) * 100
	   Pro.Mlc = Pro.Mlc + VAL(Job.Lab) * 100
	   Pro.Ylc = Pro.Ylc + VAL(Job.Lab) * 100
	   Pro.Moc = Pro.Moc + VAL(Job.Ovh) * 100
	   Pro.Yoc = Pro.Yoc + VAL(Job.Ovh) * 100
	   PUT #1, VAL(Job.Pro), Pro   '--------------[Post Products    ]
	   GET #8, 30, Acc
	   Acc.Mcr = Acc.Mcr + VAL(Job.Mat) * 100
	   Acc.Ycr = Acc.Ycr + VAL(Job.Mat) * 100
	   PUT #8, 30, Acc '--------------------------[Credit Account 30]
	   GET #8, 33, Acc
	   Acc.Mdb = Acc.Mdb + VAL(Job.Mat) * 100
	   Acc.Ydb = Acc.Ydb + VAL(Job.Mat) * 100
	   PUT #8, 33, Acc '--------------------------[Debit Account 33 ]

	   IF Itm$ > "  0" THEN
		  FOR x = 1 TO 40
		  IF oNm(x) > "  0" THEN
			 GET #3, VAL(oNm(x)), Mat
			 Mat.Mkq = Mat.Mkq - VAL(oQu(x)) * 100
			 Mat.Ykq = Mat.Ykq - VAL(oQu(x)) * 100
			 Mat.Mkp = Mat.Mkp - VAL(oPr(x)) * 100
			 Mat.Ykp = Mat.Ykp - VAL(oPr(x)) * 100
			 PUT #3, VAL(oNm(x)), Mat '-----------[Reverse Materials]
		  ELSE
			 EXIT FOR
		  END IF
		  NEXT
		  GET #1, VAL(Itm$), Pro
		  Pro.Mpq = Pro.Mpq - VAL(Yld$) * 100
		  Pro.Ypq = Pro.Ypq - VAL(Yld$) * 100
		  Pro.Mpp = Pro.Mpp - VAL(Cog$) * 100
		  Pro.Ypp = Pro.Ypp - VAL(Cog$) * 100
		  Pro.Mlc = Pro.Mlc - VAL(Lab$) * 100
		  Pro.Ylc = Pro.Ylc - VAL(Lab$) * 100
		  Pro.Moc = Pro.Moc - VAL(Ovh$) * 100
		  Pro.Yoc = Pro.Yoc - VAL(Ovh$) * 100
		  PUT #1, VAL(Itm$), Pro      '-----------[Reverse Product]
		  GET #8, 30, Acc
		  Acc.Mcr = Acc.Mcr - VAL(Cog$) * 100
		  Acc.Ycr = Acc.Ycr - VAL(Cog$) * 100
		  PUT #8, 30, Acc '-----------------------[Reverse Account 30]
		  GET #8, 33, Acc
		  Acc.Mdb = Acc.Mdb - VAL(Cog$) * 100
		  Acc.Ydb = Acc.Ydb - VAL(Cog$) * 100
		  PUT #8, 33, Acc '-----------------------[Reverse Account 33]
	   END IF
	   GOTO EntJob
	END IF
	GOTO 209
RcpSta:
	COLOR 15, 4
	IF Pro.Ypp > 0 AND Pro.Ypq > 0 THEN Tup = Pro.Ypp / Pro.Ypq ELSE GOSUB ProOH
	LOCATE 8, 10: PRINT USING "##.###"; Tup * VAL(Pro.Fra);
	LOCATE 8, 20: PRINT Pro.Prc;
	RETURN
AppRcp: '---------------------------------------------------------------------
	T1 = 0
	FOR x = 1 TO 40
	Job.Itm(x) = Rcp.Itm(x)
	IF Job.Itm(x) > "  0" THEN
	   GET #3, VAL(Job.Itm(x)), Mat: GOSUB JMatOH
	   COLOR 14, 0: LOCATE x + 9
	   LOCATE , 7:  PRINT Mat.Num;
	   LOCATE , 11: PRINT Mat.Nam;
	   LOCATE , 45: PRINT USING "####.##"; VAL(Rcp.Qty(x)) * VAL(Job.Bat);
	   LOCATE , 53: PRINT Mat.Mes;
	   Picture x + 9, 45, 7, Job.Qty(x)
	   IF VAL(Job.Qty(x)) * Tup > 99999.99 THEN WinMssg "Max. cost exceeded - Terminated!": GOTO EntJob
	   LOCATE , 59: PRINT USING "###.###"; Tup;
	   LOCATE , 67: PRINT USING "#####.##"; VAL(Job.Qty(x)) * Tup;
	   Picture x + 9, 67, 8, Job.Prc(x)
	   T1 = T1 + VAL(Job.Prc(x))
	ELSE
	   LOCATE x + 9, 7: PRINT "   ³                                ³              ³       ³        ";
	END IF
	NEXT
	COLOR 11, 0
	IF T1 > 99999.99 THEN WinMssg "Job cost exceeds maximum. Terminated!": GOTO EntJob
JobSta:
	COLOR 15, 4
	LOCATE 2, 67: PRINT USING "#####.##"; T1;
	LOCATE 3, 67: PRINT USING "#####.##"; T1 * ProLab / 100;
	LOCATE 4, 67: PRINT USING "#####.##"; T1 * ProOvh / 100;
	Picture 2, 67, 8, Job.Mat
	Picture 3, 67, 8, Job.Lab
	Picture 4, 67, 8, Job.Ovh
	T2 = T1 + VAL(Job.Lab) + VAL(Job.Ovh)
	LOCATE 6, 67: PRINT USING "#####.##"; T2;
	RETURN
JMatOH: '---------------------------------------------------------------------
	Lqt = Mat.Ybq + Mat.Ypq - Mat.Ykq - Mat.Ywq - Mat.Ygq + Old(VAL(Job.Itm(x)), 1)
	Lpr = Mat.Ybp + Mat.Ypp - Mat.Ykp - Mat.Ywp - Mat.Ygp + Old(VAL(Job.Itm(x)), 2)
	IF Lqt = 0 OR Lpr = 0 THEN Tup = VAL(Mat.Ref) ELSE Tup = Lpr / Lqt
	RETURN

MatOH:
	Lqt = Mat.Ybq + Mat.Ypq - Mat.Ykq - Mat.Ywq - Mat.Ygq
	Lpr = Mat.Ybp + Mat.Ypp - Mat.Ykp - Mat.Ywp - Mat.Ygp
	IF Lqt = 0 OR Lpr = 0 THEN Tup = VAL(Mat.Ref) ELSE Tup = Lpr / Lqt
	RETURN

ProOH:
	Lqt = Pro.Ybq + Pro.Ypq - Pro.Ysq - Pro.Ywq - Pro.Ygq
	Lpr = Pro.Ybp + Pro.Ypp - Pro.Ysc - Pro.Ywp - Pro.Ygp
	IF Lqt = 0 OR Lpr = 0 THEN Tup = VAL(Pro.Ref) ELSE Tup = Lpr / Lqt
	RETURN
LstJob: '---------------------------------------------------------------------
	T1 = 0: T2 = 0: T3 = 0: T4 = 0: T5 = 0
	IF LastJob >= LOF(6) \ LEN(Job) THEN WinMssg "no New jobs to print": GOTO 10
	LOCATE 27, 34: PRINT "Print New Job Entries";
	PageNum = 0: HJobCos
	FOR x = LastJob + 1 TO LOF(6) \ LEN(Job)
	IF INKEY$ = CHR$(27) THEN EXIT FOR
	GET #6, x, Job
	GET #1, VAL(Job.Pro), Pro
	LPRINT USING "##### & & "; x; Pro.Num; Pro.Nam;
	T1 = 0
	FOR y = 1 TO 40
	IF Job.Itm(y) > "  0" THEN
	   GET #3, VAL(Job.Itm(y)), Mat
	   LPRINT TAB(44);
	   LPRINT USING "& "; Mat.Num; Mat.Nam; Job.Qty(y); Mat.Mes;
	   IF Job.Qty(y) > "   0.00" THEN LPRINT USING " ###.###"; VAL(Job.Prc(y)) / VAL(Job.Qty(y));  ELSE LPRINT "   0.000"
	   LPRINT USING " &"; Job.Prc(y);
	   T1 = T1 + VAL(Job.Prc(y))
	   LineNum = LineNum + 1: IF LineNum > 59 THEN HJobCos
	ELSE
	   EXIT FOR
	END IF
	NEXT
	LPRINT TAB(115);
	LPRINT USING "  #######.##"; T1; VAL(Job.Lab); VAL(Job.Ovh); T1 + VAL(Job.Lab) + VAL(Job.Ovh);
	LPRINT USING "     &  ####.###   ####.###"; Job.Yld; (T1 + VAL(Job.Lab) + VAL(Job.Ovh)) / VAL(Job.Yld); T1 / VAL(Job.Yld)
	LPRINT : LineNum = LineNum + 1
	T2 = T2 + T1
	T3 = T3 + VAL(Job.Lab)
	T4 = T4 + VAL(Job.Ovh)
	T5 = T5 + VAL(Job.Yld)
	NEXT
	LPRINT : LPRINT TAB(115);
	LPRINT USING " ########.##"; T2; T3; T4; T2 + T3 + T4;
	LPRINT USING "   #######  ####.###   ####.###"; T5; (T2 + T3 + T4) / T5; T2 / T5
	LastJob = x - 1
	GOTO 10
MProdt: '--------------------------------------------------------------------
	FromJob = EOMjob + 1: GOSUB ProRpt: RETURN
YProdt: '--------------------------------------------------------------------
	FromJob = EOYjob + 1: GOSUB ProRpt: RETURN
ProRpt: '---------------------------------------------------------------------
	T0 = 0: T1 = 0: T2 = 0: T3 = 0: T4 = 0: T5 = 0: T6 = 0
	T7 = 0: T8 = 0: T9 = 0: T0 = 0: Ta = 0: Tb = 0: Tc = 0
	COLOR 17, 7: LOCATE 49, 29: PRINT "  PRODUCTION REPORT [     ]  ";
	PageNum = 0: HProRpt
	FOR x = 1 TO LOF(2) \ LEN(Pnx)
	GET #2, x, Pnx
	GET #1, Pnx.Num, Pro
	IF Pro.Nam > "!" THEN
	   T0 = 0
	   GET #5, Pnx.Num, Rcp
	   LOCATE 49, 50: PRINT Pro.Typ + Pro.Num;
	   FOR y = FromJob TO LOF(6) \ LEN(Job)
	   GET #6, y, Job
	   IF Job.Pro = Pro.Num THEN
		  LineNum = LineNum + 1: IF LineNum > 59 THEN HProRpt
		  IF Pro.Ypp > 0 AND Pro.Ypq > 0 THEN Tup = Pro.Ypp / Pro.Ypq ELSE GOSUB ProOH

		  T0 = VAL(Job.Mat) + VAL(Job.Lab) + VAL(Job.Ovh)
		  T1 = T1 + VAL(Job.Mat)
		  T2 = T2 + VAL(Job.Lab)
		  T3 = T3 + VAL(Job.Ovh)
		  T4 = T4 + VAL(Job.Yld)
		  T5 = T5 + VAL(Rcp.Yld) * VAL(Job.Bat)
		  T6 = T6 + VAL(Pro.Prc) * VAL(Job.Yld) / VAL(Pro.Fra)

		  LPRINT USING "&  &  #####    &    ######     & "; Pro.Typ + Pro.Num; Pro.Nam; y; Job.Bat; VAL(Rcp.Yld) * VAL(Job.Bat); Job.Yld;
		  LPRINT USING "#######.## ####.## "; VAL(Job.Mat); VAL(Job.Mat) / VAL(Job.Yld); VAL(Job.Lab); VAL(Job.Lab) / VAL(Job.Yld); VAL(Job.Ovh); VAL(Job.Ovh) / VAL(Job.Yld);
		  LPRINT USING "#######.##- "; T0; VAL(Pro.Prc) * VAL(Job.Yld) / VAL(Pro.Fra); VAL(Pro.Prc) * VAL(Job.Yld) / VAL(Pro.Fra) - T0;
		  LPRINT USING " #####.## "; VAL(Job.Mat) / VAL(Job.Yld); Tup;
		  LPRINT USING "  ####.##+"; VAL(Job.Mat) / VAL(Job.Yld) - Tup
	   END IF
	   NEXT
	END IF
	IF T5 > 0 THEN
	   LPRINT
	   LPRINT USING "& #######   #######"; SPACE$(57); T5; T4;
	   LPRINT USING "########.##        "; T1; T2; T3;
	   LPRINT USING "########.##-"; T0; T6; T6 - T0;
	   LPRINT USING "  #####.##-"; T1 / T4
	   LPRINT
	   LineNum = LineNum + 3
	   T7 = T7 + T1: T1 = 0
	   T8 = T8 + T2: T2 = 0
	   T9 = T9 + T3: T3 = 0
	   Ta = Ta + T4: T4 = 0
	   Tb = Tb + T5: T5 = 0
	   Tc = Tc + T6: T6 = 0
	END IF
	NEXT
	LPRINT
	LPRINT USING "& #######   #######"; SPACE$(57); Tb; Ta;
	LPRINT USING "########.##        "; T7; T8; T9;
	LPRINT USING "########.##-"; T7 + T8 + T9; Tc; Tc - T7 - T8 - T9;
	LPRINT USING "  #####.##-"; T7 / Ta
	RETURN
MatSht: '---------------------------------------------------------------------
	L1 = 0: L2 = 0: L3 = 0: L4 = 0: ERASE Old
	COLOR 17, 7: LOCATE 49, 29: PRINT "   MATERIALS COUNT [     ]   ";
	PageNum = 0: HSheet "MATERIALS SHEET"
	FOR x = 1 TO LOF(4) \ LEN(Mnx)
	GET #4, x, Mnx
	GET #3, Mnx.Num, Mat
	IF Mat.Nam > "!" THEN
	   GOSUB MatOH
	   LOCATE 49, 49: PRINT Mat.Typ + Mat.Num;
	   Lq = VAL(Mat.Cnt) * VAL(Mat.Fra) * 100: Lp = Lq * Tup
	   LPRINT USING "&  "; Mat.Typ + Mat.Num; Mat.Nam;
	   LPRINT USING " #######.##- & #####.###- ##########,.##-"; Lqt / VAL(Mat.Fra) / 100; Mat.Con; Tup * VAL(Mat.Fra); Lpr / 100;
	   LPRINT USING "     &  & #####.###- ##########,.##-"; Mat.Cnt; Mat.Con; Tup * VAL(Mat.Fra); Lp / 100;
	   LPRINT USING "  #######.##- #######,.##-"; (Lq - Lqt) / VAL(Mat.Fra) / 100; (Lp - Lpr) / 100
	   LineNum = LineNum + 1: IF LineNum > 59 THEN HSheet "MATERIALS SHEET"
	   L1 = L1 + Lpr
	   L2 = L2 + Lp
	   IF Lp - Lpr > 0 THEN L3 = L3 + Lp - Lpr
	   IF Lp - Lpr < 0 THEN L4 = L4 + Lp - Lpr
	   IF Post$ = "YES" THEN '-----------------[Post losses]
		  Mat.Ygq = Mat.Ygq + Lqt - Lq: Old(Mnx.Num, 1) = Lqt - Lq
		  Mat.Ygp = Mat.Ygp + Lpr - Lp: Old(Mnx.Num, 2) = Lpr - Lp
		  PUT #3, Mnx.Num, Mat
	   END IF
	END IF
	NEXT
	LPRINT : LPRINT USING "&#########,.##-"; SPACE$(71); L1 / 100; SPACE$(32); L2 / 100; SPACE$(12); (L2 - L1) / 100
	LPRINT : LPRINT USING "  Over = ########,.##    Short = ########,.##"; L3 / 100; ABS(L4) / 100
	IF Post$ = "YES" THEN
		GET #8, 30, Acc
		Acc.Mcr = Acc.Mcr + (L1 - L2)
		Acc.Ycr = Acc.Ycr + (L1 - L2)
		PUT #8, 30, Acc '----------------------[Credit Materials]
		GET #8, 31, Acc
		Acc.Mdb = Acc.Mdb + (L1 - L2)
		Acc.Ydb = Acc.Ydb + (L1 - L2)
		PUT #8, 31, Acc '----------------------[Debit Cost of Goods]
	END IF
	RETURN
MatSum: '---------------------------------------------------------------------
	L0 = 0: L1 = 0: L2 = 0: L3 = 0: L4 = 0: L5 = 0
	L6 = 0: L7 = 0: L8 = 0: L9 = 0: Lm = 0: Ly = 0
	COLOR 17, 7: LOCATE 49, 29: PRINT "  MATERIALS SUMMARY [     ]  ";
	PageNum = 0: HMatSum
	FOR x = 1 TO LOF(4) \ LEN(Mnx)
	GET #4, x, Mnx
	GET #3, Mnx.Num, Mat
	IF Mat.Nam > "!" THEN
	   GOSUB MatOH
	   LOCATE 49, 50: PRINT Mat.Typ + Mat.Num;
	   LineNum = LineNum + 3: IF LineNum > 62 THEN HMatSum
	   Lq = Mat.Mbq + Mat.Mpq - Mat.Mkq - Mat.Mwq - Old(Mnx.Num, 1)
	   Lp = Mat.Mbp + Mat.Mpp - Mat.Mkp - Mat.Mwp - Old(Mnx.Num, 2)
	   LPRINT USING "& "; Mat.Num; LEFT$(Mat.Nam, 26);
	   LPRINT USING "########.##"; Mat.Mbq / 100; Mat.Mbp / 100;
	   LPRINT USING "########.##"; Mat.Mpq / 100; Mat.Mpp / 100;
	   LPRINT USING "########.##"; Mat.Mkq / 100; Mat.Mkp / 100;
	   LPRINT USING "########.##"; Mat.Mwq / 100; Mat.Mwp / 100;
	   LPRINT USING "########.##"; Old(Mnx.Num, 1) / 100; Old(Mnx.Num, 2) / 100;
	   LPRINT USING "########.##"; Lq / 100; Lp / 100
	   LPRINT "    "; Mat.Fra; " "; RTRIM$(Mat.Mes) + "/" + Mat.Con; TAB(32);
	   LPRINT USING "########.##"; Mat.Ybq / 100; Mat.Ybp / 100;
	   LPRINT USING "########.##"; Mat.Ypq / 100; Mat.Ypp / 100;
	   LPRINT USING "########.##"; Mat.Ykq / 100; Mat.Ykp / 100;
	   LPRINT USING "########.##"; Mat.Ywq / 100; Mat.Ywp / 100;
	   LPRINT USING "########.##"; Mat.Ygq / 100; Mat.Ygp / 100;
	   LPRINT USING "########.##"; Lqt / 100; Lpr / 100
	   LPRINT
	   L0 = L0 + Mat.Mbp:         L5 = L5 + Mat.Ybp
	   L1 = L1 + Mat.Mpp:         L6 = L6 + Mat.Ypp
	   L2 = L2 + Mat.Mkp:         L7 = L7 + Mat.Ykp
	   L3 = L3 + Mat.Mwp:         L8 = L8 + Mat.Ywp
	   L4 = L4 + Old(Mnx.Num, 2): L9 = L9 + Mat.Ygp
	   Lm = Lm + Lp:              Ly = Ly + Lpr
	   IF Post$ = "YES" THEN
		  Mat.Mbq = VAL(Mat.Cnt) * VAL(Mat.Fra) * 100
		  Mat.Mbp = Mat.Mbq * Tup
		  Mat.Mpq = 0: Mat.Mpp = 0
		  Mat.Mkq = 0: Mat.Mkp = 0
		  Mat.Mwq = 0: Mat.Mwp = 0
		  Mat.Cnt = "        "
		  PUT #3, Mnx.Num, Mat
	   END IF
	END IF
	NEXT
	LPRINT TAB(32); : LPRINT USING "           ########.##"; L0 / 100; L1 / 100; L2 / 100; L3 / 100; L4 / 100; Lm / 100
	LPRINT TAB(32); : LPRINT USING "           ########.##"; L5 / 100; L6 / 100; L7 / 100; L8 / 100; L9 / 100; Ly / 100
	RETURN
ProSht: '---------------------------------------------------------------------
	L1 = 0: L2 = 0: L3 = 0: L4 = 0: ERASE Old
	COLOR 17, 7: LOCATE 49, 29: PRINT "    PRODUCTS COUNT [     ]   ";
	PageNum = 0: HSheet "PRODUCTS  SHEET"
	FOR x = 1 TO LOF(2) \ LEN(Pnx)
	GET #2, x, Pnx
	GET #1, Pnx.Num, Pro
	IF Pro.Nam > "!" THEN
	   GOSUB ProOH
	   LOCATE 49, 49: PRINT Pro.Typ + Pro.Num;
	   Lq = VAL(Pro.Cnt) * VAL(Pro.Fra) * 100: Lp = Lq * Tup
	   LPRINT USING "&  "; Pro.Typ + Pro.Num; Pro.Nam;
	   LPRINT USING " #######.##- & #####.###- ##########,.##-"; Lqt / VAL(Pro.Fra) / 100; Pro.Con; Tup * VAL(Pro.Fra); Lpr / 100;
	   LPRINT USING "     &  & #####.###- ##########,.##-"; Pro.Cnt; Pro.Con; Tup * VAL(Pro.Fra); Lp / 100;
	   LPRINT USING "  #######.##- #######,.##-"; (Lq - Lqt) / VAL(Pro.Fra) / 100; (Lp - Lpr) / 100
	   LineNum = LineNum + 1: IF LineNum > 59 THEN HSheet "PRODUCTS  SHEET"
	   L1 = L1 + Lpr
	   L2 = L2 + Lp
	   IF Lp - Lpr > 0 THEN L3 = L3 + Lp - Lpr: Old(Pnx.Num, 1) = Lqt - Lq
	   IF Lp - Lpr < 0 THEN L4 = L4 + Lp - Lpr: Old(Pnx.Num, 2) = Lpr - Lp
	   IF Post$ = "YES" THEN '---------------post losses
		  Pro.Ygq = Pro.Ygq + Lqt - Lq: Old(Pnx.Num, 1) = Lqt - Lq
		  Pro.Ygp = Pro.Ygp + Lpr - Lp: Old(Pnx.Num, 2) = Lpr - Lp
		  PUT #1, Pnx.Num, Pro
	   END IF
	END IF
	NEXT
	LPRINT : LPRINT USING "&#########,.##-"; SPACE$(71); L1 / 100; SPACE$(32); L2 / 100; SPACE$(12); (L2 - L1) / 100
	LPRINT : LPRINT USING "  Over = ########,.##    Short = ########,.##"; L3 / 100; ABS(L4) / 100
	IF Post$ = "YES" THEN
	   GET #8, 33, Acc
	   Acc.Mcr = Acc.Mcr + (L1 - L2)
	   Acc.Ycr = Acc.Ycr + (L1 - L2)
	   PUT #8, 33, Acc '----------------------[Credit Products]
	   GET #8, 31, Acc
	   Acc.Mdb = Acc.Mdb + (L1 - L2)
	   Acc.Ydb = Acc.Ydb + (L1 - L2)
	   PUT #8, 31, Acc '----------------------[Debit Cost of Goods]
	END IF
	RETURN
ProSum: '---------------------------------------------------------------------
	L0 = 0: L1 = 0: L2 = 0: L3 = 0: L4 = 0: L5 = 0
	L6 = 0: L7 = 0: L8 = 0: L9 = 0: Lm = 0: Ly = 0
	COLOR 17, 7: LOCATE 49, 29: PRINT "   PRODUCTS SUMMARY [     ]  ";
	PageNum = 0: HProSum
	FOR x = 1 TO LOF(2) \ LEN(Pnx)
	GET #2, x, Pnx
	GET #1, Pnx.Num, Pro
	IF Pro.Nam > "!" THEN
	   GOSUB ProOH
	   LOCATE 49, 50: PRINT Pro.Typ + Pro.Num;
	   LineNum = LineNum + 3: IF LineNum > 62 THEN HProSum
	   Lq = Pro.Mbq + Pro.Mpq - Pro.Msq - Pro.Mwq - Old(Pnx.Num, 1)
	   Lp = Pro.Mbp + Pro.Mpp - Pro.Msc - Pro.Mwp - Old(Pnx.Num, 2)
	   LPRINT USING "& "; Pro.Num; LEFT$(Pro.Nam, 26);
	   LPRINT USING "########.##"; Pro.Mbq / 100; Pro.Mbp / 100;
	   LPRINT USING "########.##"; Pro.Mpq / 100; Pro.Mpp / 100;
	   LPRINT USING "########.##"; Pro.Msq / 100; Pro.Msc / 100;
	   LPRINT USING "########.##"; Pro.Mwq / 100; Pro.Mwp / 100;
	   LPRINT USING "########.##"; Old(Pnx.Num, 1) / 100; Old(Pnx.Num, 2) / 100;
	   LPRINT USING "########.##"; Lq / 100; Lp / 100
	   LPRINT "    "; Pro.Fra; " "; RTRIM$(Pro.Mes) + "/" + Pro.Con; TAB(32);
	   LPRINT USING "########.##"; Pro.Ybq / 100; Pro.Ybp / 100;
	   LPRINT USING "########.##"; Pro.Ypq / 100; Pro.Ypp / 100;
	   LPRINT USING "########.##"; Pro.Ysq / 100; Pro.Ysc / 100;
	   LPRINT USING "########.##"; Pro.Ywq / 100; Pro.Ywp / 100;
	   LPRINT USING "########.##"; Pro.Ygq / 100; Pro.Ygp / 100;
	   LPRINT USING "########.##"; Lqt / 100; Lpr / 100
	   LPRINT
	   L0 = L0 + Pro.Mbp:         L5 = L5 + Pro.Ybp
	   L1 = L1 + Pro.Mpp:         L6 = L6 + Pro.Ypp
	   L2 = L2 + Pro.Msc:         L7 = L7 + Pro.Ysc
	   L3 = L3 + Pro.Mwp:         L8 = L8 + Pro.Ywp
	   L4 = L4 + Old(Pnx.Num, 2): L9 = L9 + Pro.Ygp
	   Lm = Lm + Lp:              Ly = Ly + Lpr
	   IF Post$ = "YES" THEN
		  Pro.Mbq = VAL(Pro.Cnt) * VAL(Pro.Fra) * 100
		  Pro.Mbp = Pro.Mbq * Tup
		  Pro.Mpq = 0: Pro.Mpp = 0
		  Pro.Msq = 0: Pro.Msc = 0: Pro.Msp = 0
		  Pro.Mwq = 0: Pro.Mwp = 0: Pro.Cnt = "        "
		  PUT #1, Pnx.Num, Pro
	   END IF
	END IF
	NEXT
	LPRINT TAB(32); : LPRINT USING "           ########.##"; L0 / 100; L1 / 100; L2 / 100; L3 / 100; L4 / 100; Lm / 100
	LPRINT TAB(32); : LPRINT USING "           ########.##"; L5 / 100; L6 / 100; L7 / 100; L8 / 100; L9 / 100; Ly / 100
	RETURN
Reorder: '--------------------------------------------------------------------
	L1 = 0: ERASE Old
	COLOR 17, 7: LOCATE 49, 29: PRINT "  MATERIALS REORDER [     ]  ";
	PageNum = 0: HReorder
	FOR x = 1 TO LOF(4) \ LEN(Mnx)
	GET #4, x, Mnx
	GET #3, Mnx.Num, Mat
	IF INKEY$ = CHR$(27) THEN EXIT FOR
	IF Mat.Nam > "!" THEN
	   GOSUB MatOH
	   IF Lqt <= VAL(Mat.Rpt) * 100 THEN
		  LOCATE 49, 50: PRINT Mat.Typ + Mat.Num;
		  Lq = Mat.Mbq + Mat.Mpq - Mat.Mkq - Mat.Mwq
		  Lp = Tup * VAL(Mat.Rpt)
		  Tm = VAL(Mat.Fra) * 100
		  LPRINT USING "& "; Mat.Typ + Mat.Num; Mat.Nam; Mat.Fra + " " + RTRIM$(Mat.Mes) + "/" + Mat.Con;
		  LPRINT TAB(56);
		  LPRINT USING " #######.##-"; Mat.Mbq / Tm; Mat.Mpq / Tm; Mat.Mkq / Tm; Mat.Mwq / Tm; Lq / Tm;
		  LPRINT USING " #######.##-"; 100 * VAL(Mat.Rpt) / Tm; 100 * VAL(Mat.Rqt) / Tm; Tup * VAL(Mat.Fra); Lp
		  LineNum = LineNum + 1: IF LineNum > 59 THEN HReorder
		  L1 = L1 + Lp
	   END IF
	END IF
	NEXT
	LPRINT
	LPRINT USING "& ########.##-"; SPACE$(150); L1
	RETURN
eMonth: '----------------------------------------------------------------------
	Post$ = ""
	LOCATE 43, 21: PRINT "Type yes if you wish to close the month";
800 EntryU 43, 26, 3, e, b, Post$: IF e THEN 2 ELSE IF b THEN 800
	IF Post$ = "YES" THEN
	   COLOR 17, 7: LOCATE 49, 23: PRINT "  Post";
	   FromJob = EOMjob + 1
	   GOSUB ProRpt
	   GOSUB MatSht
	   GOSUB MatSum
	   GOSUB ProSht
	   GOSUB ProSum
	   LastJob = LOF(6) \ LEN(Job)
	   EOMjob = LOF(6) \ LEN(Job)
	END IF
	Post$ = ""
	GOTO 2
eYear: '-----------------------------------------------------------------------
	Post$ = ""
	LOCATE 43, 21: PRINT "   Remember to close the month first.  ";
	LOCATE 44, 21: PRINT "Type yes if you wish to close the year.";
900 EntryU 44, 26, 3, e, b, Post$: IF e THEN 2 ELSE IF b THEN 900
	IF Post$ = "YES" THEN
	   COLOR 17, 7: LOCATE 49, 23: PRINT "          Closing Year End          ";
	   FromJob = EOYjob + 1
	   GOSUB ProRpt
	   
	   FOR x = 1 TO LOF(3) \ LEN(Mat)
	   GET #3, x, Mat
	   Mat.Ybq = Mat.Mbq: Mat.Ybp = Mat.Mbp
	   Mat.Ypq = 0: Mat.Ypp = 0
	   Mat.Ykq = 0: Mat.Ykp = 0
	   Mat.Ywq = 0: Mat.Ywp = 0
	   Mat.Ygq = 0: Mat.Ygp = 0
	   PUT #3, x, Mat
	   NEXT

	   FOR x = 1 TO LOF(1) \ LEN(Pro)
	   GET #1, x, Pro
	   Pro.Ybq = Pro.Mbq: Pro.Ybp = Pro.Mbp
	   Pro.Ypq = 0: Pro.Ypp = 0
	   Pro.Ysq = 0: Pro.Ysc = 0: Pro.Ysp = 0
	   Pro.Ywq = 0: Pro.Ywp = 0
	   Pro.Ygq = 0: Pro.Ygp = 0
	   PUT #1, x, Pro
	   NEXT

	   EOYjob = LOF(6) \ LEN(Job)
	END IF
	Post$ = ""
	GOTO 2
Errors: '---------------------------------------------------------------------
	WinMssg "Error:" + STR$(ERR) + " Line:" + STR$(ERL)
Terminate: '------------------------------------------------------------------
	CLOSE : OPEN "INVENTOR.NUM" FOR OUTPUT AS #1
	WRITE #1, LastPur, EOMpur, EOYpur, LastJob, EOMjob, EOYjob
	END
	

DEFSNG A-B, D-Z
FUNCTION Confirm ()
	PCOPY 0, 1
	COLOR 1, 3: LOCATE 33
	LOCATE , 36: PRINT "                      "
	LOCATE , 36: PRINT " Press [*] to CONFIRM "
	LOCATE , 36: PRINT "                      "
	COLOR 11, 0: LOCATE 34
	LOCATE , 35: PRINT "Û"
	LOCATE , 35: PRINT "Û"
	LOCATE , 35: PRINT "ßßßßßßßßßßßßßßßßßßßßßß"
	SOUND 1000, .1: SOUND 800, .3: KeyHit f$
	IF f$ = "*" THEN Confirm = 1 ELSE Confirm = 0
	PCOPY 1, 0
END FUNCTION

DEFSNG C
SUB HCount (T$)
	LPRINT CHR$(12); CHR$(27); "@"; CHR$(27); "M"; CHR$(27); "E";
	WIDTH "LPT1:", 255
	PageNum = PageNum + 1: LineNum = 13
	LPRINT DATE$; TAB(40); T$; TAB(86); "Page:"; PageNum
	LPRINT TAB(41); "COUNT SHEET"
	LPRINT
	LPRINT CHR$(27); "-"; "1"; SPACE$(96)
	LPRINT " Item  Description                        Measure    Physical Count     OnHand     Cost     Avg."
	LPRINT CHR$(27); "-"; "0"
END SUB

DEFINT A-Z
SUB Heading ()
	 LPRINT CHR$(12); CHR$(27); "@";
	 WIDTH "LPT1:", 255: LPRINT CHR$(27); "M";
	 PageNum = PageNum + 1: LineNum = 13
	 LPRINT "Date: "; DATE$; TAB(61); "      PROCESSED FOODS CORPORATION     "; TAB(153); "Page: "; PageNum
	 LPRINT "Time: "; TIME$; TAB(61); "707 Willow Avenue, Knoxville, TN 37915"
	 LPRINT :         LPRINT TAB(61); "           INVENTORY CONTROL          ": LPRINT
END SUB

DEFSNG A-Z
SUB HitKey (f$)
	DO: f$ = INKEY$: LOOP WHILE f$ <> ""
	DO: f$ = INKEY$: TimeDate: LOOP WHILE f$ = ""
END SUB

SUB HJobCos ()
	Heading
	LPRINT TAB(71); "PRODUCT JOB COSTING"
	LPRINT CHR$(27); "P"; CHR$(27); "g";
	LPRINT
	LPRINT " Job  Pro                                  ======================== MATERIALS REQUSITION ======================       TOTAL      APPLIED      APPLIED     BATCH      BATCH      UNIT     COST OF "
	LPRINT " Num  Num    Product Description           Num    Materials Description            Quantity    $/unit    COST       MATERIALS     LABOR      OVERHEAD      COST      YIELD      COST      GOODS  "
	LPRINT "===== === ================================ === ================================ ============== ======= ========    ===========  ==========  ==========  ==========  ========  =========  ========"
END SUB

SUB HMatSrt ()
	Heading
	LPRINT : LPRINT TAB(70); "MATERIALS INVENTORY": LPRINT : LPRINT
	LPRINT "SORT  ITM                                   REFERENCE "
	LPRINT "CODE  NUM     DISCRIPTION       MEASURE       PRICE   "
	LPRINT "====  ===  =================  ===========  ==========="
END SUB

SUB HMatSum ()
	Heading
	LPRINT TAB(72); "MATERIALS SUMMARY": LPRINT : LPRINT
	LPRINT "ITM                                BEGINING BALANCE         PURCHASES            KITCHEN USAGE           SPOILAGE             OTHER LOSES         ENDING BALANCE   "
	LPRINT "NUM   DESCRIPTION                  Quantity    Cost      Quantity    Cost      Quantity    Cost      Quantity    Cost      Quantity    Cost      Quantity    Cost  "
	LPRINT "=== ============================ ====================  ====================  ====================  ====================  ====================  ===================="
END SUB

SUB HProRpt ()
	Heading
	LPRINT TAB(70); "  PRODUCTION REPORT  "
	LPRINT CHR$(27); "P"; CHR$(27); "g";
	LPRINT
	LPRINT " Itm                                      Job             Stand      Job     ====MATERIALS====  ======LABOR======  ====OVERHEAD=====    Total     Selling                   Unit     Average   Percent  "
	LPRINT " Num     Product Description              Num   Batches   Yield     Yield      Total     Unit     Total     Unit     Total     Unit    Job Cost    Price       Profit       Cost      Cost     Changes  "
	LPRINT "=====  ================================  =====  =======  ========  ========  =================  =================  =================  =========  ==========  ==========  =========  ========  =========="
END SUB

SUB HProSum ()
	Heading
	LPRINT TAB(72); "PRODUCTS  SUMMARY": LPRINT : LPRINT
	LPRINT "ITM                                BEGINING BALANCE         PRODUCTION            TOTAL SALES            SPOILAGE             OTHER LOSES         ENDING BALANCE   "
	LPRINT "NUM    DESCRIPTION                 Quantity    Cost      Quantity    Cost      Quantity    Cost      Quantity    Cost      Quantity    Cost      Quantity    Cost  "
	LPRINT "=== ============================ ====================  ====================  ====================  ====================  ====================  ===================="
END SUB

SUB HReorder ()
	Heading
	LPRINT TAB(72); "MATERIALS REORDER": LPRINT
	LPRINT
	LPRINT " Itm                                                        Beg.                  Product                Quantity     Reorder     Reorder      Unit       Reorder "
	LPRINT " Num   Description                         Measure        Balance    Purchases     Usage     Spoilage     OnHand       Point      Quantity     Cost         Cost  "
	LPRINT "===== ================================ ===============   =========   =========   =========   =========   =========   =========   =========   =========   ========="
END SUB

SUB HSheet (f$)
	Heading
	LPRINT TAB(73); f$
	LPRINT
	LPRINT " Itm                                        ================BOOK VALUE===============     =============PHYSICAL COUNT==============     ========LOSSES======="
	LPRINT " Num      Description                          Quantity      Unit Cost    Total Cost         Quantity      Unit Cost    Total Cost       Quantity     Total  "
	LPRINT "=====  ================================     =========================================     =========================================     ====================="
END SUB

SUB KeyHit (f$)
	DO: f$ = INKEY$: LOOP WHILE f$ > ""
	DO: f$ = INKEY$: LOOP WHILE f$ = ""
	f$ = UCASE$(f$)
END SUB

SUB OpenFiles ()
	OPEN "..\IN\Products.MAS" FOR RANDOM AS #1 LEN = LEN(Pro)
	OPEN "..\IN\Products.INX" FOR RANDOM AS #2 LEN = LEN(Pnx)
	OPEN "..\IN\Material.MAS" FOR RANDOM AS #3 LEN = LEN(Mat)
	OPEN "..\IN\Material.INX" FOR RANDOM AS #4 LEN = LEN(Mnx)
	OPEN "..\IN\Recipes .MAS" FOR RANDOM AS #5 LEN = LEN(Rcp)
	OPEN "..\IN\Inventor.JOB" FOR RANDOM AS #6 LEN = LEN(Job)
	OPEN "..\AP\Accounts.DTA" FOR RANDOM AS #8 LEN = LEN(Acc)
END SUB

DEFINT A-Z
SUB ProChkm (e)
	'this procedure will recalculate productions quantity and cost
	'for both products and materials and place the month or year
	'results in the product and material records. 
	'you can then compare the results and print discrepancies.
	'to make corrections first do it for the whole year and
	'post it to the year total then do it for the months jobs
	'and post.  then adjust the chart of accounts production
	'and materials.
	CLS : COLOR 14, 5
	LOCATE 50, 1: PRINT "One moment please, clearing variables............                               ";
	FOR x = 1 TO LOF(1) \ LEN(Pro) '
		GET #1, x, Pro             '
		Pro.Vyq = 0                '
		Pro.Vyc = 0                '
		PUT #1, x, Pro             '
	NEXT                           '
	FOR x = 1 TO LOF(3) \ LEN(Mat) 'clear material
		GET #3, x, Mat             'and products
		Mat.Vyq = 0                'check fields
		Mat.Vyc = 0                '
		PUT #3, x, Mat             '
	NEXT                           '
	LOCATE 50, 1: PRINT "One moment please, accumulating totals...........                               ";
	FOR x = e + 1 TO LOF(6) \ LEN(Job)
		IF INKEY$ = CHR$(27) THEN EXIT SUB
		GET #6, x, Job
		GET #1, VAL(Job.Pro), Pro
		Pro.Vyq = Pro.Vyq + 100 * VAL(Job.Yld)
		Pro.Vyc = Pro.Vyc + 100 * VAL(Job.Mat)
		PUT #1, VAL(Job.Pro), Pro
		FOR y = 1 TO 40
			IF Job.Itm(y) > "  0" THEN
			   GET #3, VAL(Job.Itm(y)), Mat
			   Mat.Vyq = Mat.Vyq + 100 * VAL(Job.Qty(y))
			   Mat.Vyc = Mat.Vyc + 100 * VAL(Job.Prc(y))
			   PUT #3, VAL(Job.Itm(y)), Mat
			ELSE
			   EXIT FOR
			END IF
		NEXT
	NEXT
	LOCATE 50, 1: PRINT "Num Product Description                 Quantity     ññññññ       Cost    ññññññ";
	COLOR 11, 0
	FOR x = 1 TO LOF(1) \ LEN(Pro)
		IF INKEY$ = CHR$(27) THEN EXIT SUB
		GET #1, x, Pro
'-------Pro.Mpq = Pro.Vyq
'-------Pro.Mpp = Pro.Vyc
'-------PUT #1, x, Pro
		PRINT USING "& "; Pro.Num; Pro.Nam;
		PRINT USING "########.## #######.##"; Pro.Vyq / 100; (Pro.Mpq - Pro.Vyq) / 100;
		PRINT USING "########.## ######.##"; Pro.Vyc / 100; (Pro.Mpp - Pro.Vyc) / 100;
		IF Pro.Vyq <> Pro.Mpq OR Pro.Vyc <> Pro.Mpp THEN BEEP: f$ = INPUT$(1)
	NEXT
	COLOR 14, 5
	LOCATE 50, 1: PRINT "Num Material Description                Quantity     ññññññ       Cost    ññññññ";
	COLOR 11, 0
	FOR x = 1 TO LOF(3) \ LEN(Mat)
		IF INKEY$ = CHR$(27) THEN EXIT SUB
		GET #3, x, Mat
'-------Mat.Mkq = Mat.Vyq
'-------Mat.Mkp = Mat.Vyc
'-------PUT #3, x, Mat
		PRINT USING "& "; Mat.Num; Mat.Nam;
		PRINT USING "########.## #######.##"; Mat.Vyq / 100; (Mat.Mkq - Mat.Vyq) / 100;
		PRINT USING "########.## ######.##"; Mat.Vyc / 100; (Mat.Mkp - Mat.Vyc) / 100;
		IF Mat.Vyq <> Mat.Mkq OR Mat.Vyc <> Mat.Mkp THEN BEEP:  f$ = INPUT$(1)
	NEXT
END SUB

SUB ProChky (e)
	CLS : COLOR 14, 5
	LOCATE 50, 1: PRINT "One moment please, clearing variables............                               ";
	FOR x = 1 TO LOF(1) \ LEN(Pro) '
		GET #1, x, Pro             '
		Pro.Vyq = 0                '
		Pro.Vyc = 0                '
		PUT #1, x, Pro             '
	NEXT                           '
	FOR x = 1 TO LOF(3) \ LEN(Mat) 'clear material
		GET #3, x, Mat             'and products
		Mat.Vyq = 0                'check fields
		Mat.Vyc = 0                '
		PUT #3, x, Mat             '
	NEXT                           '
	LOCATE 50, 1: PRINT "One moment please, accumulating totals...........                               ";
	FOR x = e + 1 TO LOF(6) \ LEN(Job)
		IF INKEY$ = CHR$(27) THEN EXIT SUB
		GET #6, x, Job
		GET #1, VAL(Job.Pro), Pro
		Pro.Vyq = Pro.Vyq + 100 * VAL(Job.Yld)
		Pro.Vyc = Pro.Vyc + 100 * VAL(Job.Mat)
		PUT #1, VAL(Job.Pro), Pro
		FOR y = 1 TO 40
			IF Job.Itm(y) > "  0" THEN
			   GET #3, VAL(Job.Itm(y)), Mat
			   Mat.Vyq = Mat.Vyq + 100 * VAL(Job.Qty(y))
			   Mat.Vyc = Mat.Vyc + 100 * VAL(Job.Prc(y))
			   PUT #3, VAL(Job.Itm(y)), Mat
			ELSE
			   EXIT FOR
			END IF
		NEXT
	NEXT
	LOCATE 50, 1: PRINT "Num Product Description                 Quantity     ññññññ       Cost    ññññññ";
	COLOR 11, 0
	FOR x = 1 TO LOF(1) \ LEN(Pro)
		IF INKEY$ = CHR$(27) THEN EXIT SUB
		GET #1, x, Pro
'-------Pro.Ypq = Pro.Vyq
'-------Pro.Ypp = Pro.Vyc
'-------PUT #1, x, Pro
		PRINT USING "& "; Pro.Num; Pro.Nam;
		PRINT USING "########.## #######.##"; Pro.Vyq / 100; (Pro.Ypq - Pro.Vyq) / 100;
		PRINT USING "########.## ######.##"; Pro.Vyc / 100; (Pro.Ypp - Pro.Vyc) / 100;
		IF Pro.Vyq <> Pro.Ypq OR Pro.Vyc <> Pro.Ypp THEN BEEP: KeyHit f$
	NEXT
	COLOR 14, 5
	LOCATE 50, 1: PRINT "Num Material Description                Quantity     ññññññ       Cost    ññññññ";
	COLOR 11, 0
	FOR x = 1 TO LOF(3) \ LEN(Mat)
		IF INKEY$ = CHR$(27) THEN EXIT SUB
		GET #3, x, Mat
'-------Mat.Ykq = Mat.Vyq
'-------Mat.Ykp = Mat.Vyc
'-------PUT #3, x, Mat
		PRINT USING "& "; Mat.Num; Mat.Nam;
		PRINT USING "########.## #######.##"; Mat.Vyq / 100; (Mat.Ykq - Mat.Vyq) / 100;
		PRINT USING "########.## ######.##"; Mat.Vyc / 100; (Mat.Ykp - Mat.Vyc) / 100;
		IF Mat.Vyq <> Mat.Ykq OR Mat.Vyc <> Mat.Ykp THEN BEEP: KeyHit f$
	NEXT
END SUB

DEFSNG A-Z
SUB TimeDate ()
 COLOR 13, 0
 LOCATE 19, 22, 0: PRINT " "; DATE$; " "
 T$ = " " + LEFT$(TIME$, 2)
 IF TIME$ > "11:59:59" THEN f$ = "pm " ELSE f$ = "am "
 IF TIME$ > "12:59:59" THEN T$ = " " + STR$(VAL(T$) - 12)
 LOCATE 19, 47: PRINT T$; MID$(TIME$, 3, 6) + f$
END SUB

DEFINT A-Z
FUNCTION WinMatr ()
	PCOPY 0, 1: CALL MhDisplayByName(0, 0, "ProWin", e)
	Bot = 1: Top = LOF(4) \ LEN(Mnx)
	n = 1: r = 17
	GOSUB M2
M1: GET #4, n, Mnx
	COLOR 15, 4: LOCATE r, 16: PRINT USING "&³###³&"; Mnx.Typ; Mnx.Num; Mnx.Nam
	KeyHit n$
	COLOR 17, 7: LOCATE r, 16: PRINT USING "&³###³&"; Mnx.Typ; Mnx.Num; Mnx.Nam
	SELECT CASE n$
	CASE CHR$(13)
		 GET #3, Mnx.Num, Mat
		 IF Mat.Nam < "!" GOTO M1
		 PCOPY 1, 0
		 EXIT FUNCTION
	CASE CHR$(0) + "P" 'Dn
		 IF n + 1 > Top GOTO M1 ELSE n = n + 1
		 IF r + 1 > 30 THEN CALL scroll(16, 17, 54, 30, 1) ELSE r = r + 1
	CASE CHR$(0) + "H" 'Up
		 IF n - 1 < 1 GOTO M1 ELSE n = n - 1
		 IF r - 1 < 17 THEN CALL BkScroll(16, 17, 54, 30, 1) ELSE r = r - 1
	CASE CHR$(0) + "I" 'PgUp
		 Bot = n - r - 17: IF Bot < 1 THEN Bot = 1
		 GOSUB M2: n = Bot + r - 17
	CASE CHR$(0) + "Q" 'PgDn
		 Bot = 31 - r + n
		 IF Bot > Top - 13 THEN Bot = Top - 13: n = Top - 30 + r ELSE n = n + 14
		 GOSUB M2
	CASE CHR$(0) + "G" 'Home
		 Bot = 1: GOSUB M2
		 n = r - 16
	CASE CHR$(0) + "O" 'End
		 Bot = Top - 13: GOSUB M2
		 n = Top - 30 + r
	CASE ELSE
		 PCOPY 1, 0
		 WinMatr = 1
		 EXIT FUNCTION
	END SELECT
	GOTO M1

M2: COLOR 17, 7: LOCATE 17
	FOR x = Bot TO Top: GET #4, x, Mnx
	LOCATE , 16: PRINT USING "&³###³&"; Mnx.Typ; Mnx.Num; Mnx.Nam
	IF CSRLIN > 30 THEN EXIT FOR
	NEXT
	RETURN
END FUNCTION

SUB WinMssg (f$)
	PCOPY 0, 2
	COLOR 17, 14: LOCATE 20
	f = LEN(f$)
	LOCATE , 26: PRINT " "; STRING$(f, " "); " "
	LOCATE , 26: PRINT " "; f$; " "
	LOCATE , 26: PRINT " "; STRING$(f, " "); " "
	
	COLOR 23, 0: LOCATE 21
	Picture 21, 25, 1, c$: LOCATE , 25: PRINT c$
	Picture 22, 25, 1, c$: LOCATE , 25: PRINT c$
	Picture 23, 25, f + 2, c$: LOCATE , 25: PRINT c$
	SOUND 770, .1: SOUND 970, .2: KeyHit f$
	PCOPY 2, 0
END SUB

FUNCTION WinProd ()
	PCOPY 0, 1: CALL MhDisplayByName(0, 0, "ProWin", e)
	Bot = 1: Top = LOF(2) \ LEN(Pnx)
	n = 1: r = 17
	GOSUB T2
T1: GET #2, n, Pnx
	COLOR 15, 4: LOCATE r, 16: PRINT USING "&³###³&"; Pnx.Typ; Pnx.Num; Pnx.Nam
	KeyHit n$
	COLOR 17, 7: LOCATE r, 16: PRINT USING "&³###³&"; Pnx.Typ; Pnx.Num; Pnx.Nam
	SELECT CASE n$
	CASE CHR$(13)
		 GET #1, Pnx.Num, Pro
		 IF Pro.Nam < "!" GOTO T1
		 PCOPY 1, 0
		 EXIT FUNCTION
	CASE CHR$(0) + "P" 'Dn
		 IF n + 1 > Top GOTO T1 ELSE n = n + 1
		 IF r + 1 > 30 THEN CALL scroll(16, 17, 54, 30, 1) ELSE r = r + 1
	CASE CHR$(0) + "H" 'Up
		 IF n - 1 < 1 GOTO T1 ELSE n = n - 1
		 IF r - 1 < 17 THEN CALL BkScroll(16, 17, 54, 30, 1) ELSE r = r - 1
	CASE CHR$(0) + "I" 'PgUp
		 Bot = n - r - 17: IF Bot < 1 THEN Bot = 1
		 GOSUB T2: n = Bot + r - 17
	CASE CHR$(0) + "Q" 'PgDn
		 Bot = 31 - r + n
		 IF Bot > Top - 13 THEN Bot = Top - 13: n = Top - 30 + r ELSE n = n + 14
		 GOSUB T2
	CASE CHR$(0) + "G" 'Home
		 Bot = 1: GOSUB T2
		 n = r - 16
	CASE CHR$(0) + "O" 'End
		 Bot = Top - 13: GOSUB T2
		 n = Top - 30 + r
	CASE ELSE
		 PCOPY 1, 0
		 WinProd = 1
		 EXIT FUNCTION
	END SELECT
	GOTO T1

T2: COLOR 17, 7: LOCATE 17
	FOR x = Bot TO Top: GET #2, x, Pnx
	LOCATE , 16: PRINT USING "&³###³&"; Pnx.Typ; Pnx.Num; Pnx.Nam
	IF CSRLIN > 30 THEN EXIT FOR
	NEXT
	RETURN
END FUNCTION

