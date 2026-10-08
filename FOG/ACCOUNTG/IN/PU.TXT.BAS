DEFINT A-Z: DEFDBL T: DEFLNG L
DECLARE FUNCTION confirm ()
DECLARE SUB HiLite (M, p)
DECLARE SUB KeyPres (f$)
DECLARE SUB MatShow ()
DECLARE SUB MatSort ()
DECLARE SUB MatEdit (r, n)
DECLARE SUB MatDisp (x)
DECLARE SUB MatLine (r, L1, L2, L3, L4)
DECLARE SUB Reference ()
DECLARE SUB ReIndex ()
DECLARE SUB DispPur ()
DECLARE SUB OpenFiles ()
DECLARE SUB WinMssg (f$)
DECLARE SUB WinMat (f$)

DECLARE SUB HPurAna ()
DECLARE SUB HNewPur ()
DECLARE SUB Heading ()
DECLARE SUB HMaterial ()
DECLARE SUB HInvMonth ()
DECLARE SUB HInvYear ()

'$INCLUDE: '..\BI\Library.DEC'
'$INCLUDE: '..\BI\Material.REC'
'$INCLUDE: '..\BI\Vendors.REC'
'$INCLUDE: '..\BI\PInvoice.REC'
'$INCLUDE: '..\BI\Purchase.REC'
  
   'record variables
	DIM SHARED Mat AS Material
	DIM SHARED Mnx AS MatIndex
	DIM SHARED Pur AS Purchase
	DIM SHARED Ven AS Vendors
	DIM SHARED Inv AS Invoices
   'common variables
	DIM SHARED LineNum AS INTEGER
	DIM SHARED PageNum AS INTEGER
	DIM SHARED Segment AS INTEGER
	DIM SHARED Sort    AS INTEGER
	DIM SHARED Top     AS INTEGER
	DIM SHARED Bot     AS INTEGER
	DIM SHARED Menu(6, 6) AS INTEGER
	DIM SHARED Itm(25) AS STRING * 3
	DIM SHARED Qty(25) AS STRING * 5
	DIM SHARED Dis(25) AS STRING * 18
	DIM SHARED Amt(25) AS STRING * 8
 
	ON ERROR GOTO Errors
	WIDTH 80, 50
	CALL MhShadowOn(0, 8)
	CALL MhBlinkOff
	CALL MhOpenScreenLib("PU.SLB" + CHR$(0), e)
	
	KEY 1, "1": KEY 2, "2": KEY 3, "3": KEY 4, "4": KEY 5, "5"
	KEY 6, "6": KEY 7, "7": KEY 8, "8": KEY 9, "9": KEY 10, "0"

	FOR y = 1 TO 6
	FOR x = 1 TO 2
	READ Menu(y, x)
	NEXT x, y

	OPEN "INVENTOR.NUM" FOR INPUT AS #1
	INPUT #1, LastPur, MonthPur, YearPur
	CLOSE
CLS
Menu: '=======================================================================
10  CLOSE : CALL MhDisplayByName(0, 0, "Menu", e)
	KeyPres f$: f = VAL(f$)
	IF f$ = "0" THEN f = 10
	IF f$ = CHR$(27) GOTO Terminate
	ON f GOTO EntPur, NewPur, MonPur, InvMon, InvYear, PurPrc, Materials, Verify, Monthend, Yearend
	GOTO 10
EntPur: '====================================================================
	CALL MhDisplayByName(0, 0, "Purchase", e)
	OpenFiles
	ERASE Itm, Qty, Dis, Amt
	ERASE Pur.Itm, Pur.Qty, Pur.Cst, Pur.Dis, Pur.Amt
	Pur.Inv = "": L1 = 0
110 EntryN 4, 18, 5, 0, e, b, Pur.Inv: IF e THEN 10 ELSE IF b THEN 110
	IF VAL(Pur.Inv) > LOF(5) \ LEN(Inv) THEN WinMssg "Invoice not found": GOTO 110
	IF VAL(Pur.Inv) < 1 THEN 110
	GET #5, VAL(Pur.Inv), Inv
	GET #4, VAL(Inv.Ven), Ven
	L0 = 0
	FOR x = 0 TO 9
	IF MID$(Inv.Dst, 1 + 2 * x, 2) = "09" THEN L0 = L0 + 100 * VAL(MID$(Inv.Dst, 21 + 8 * x, 8))
	NEXT
	COLOR 11, 1
	LOCATE 8, 2:   PRINT Ven.Num;
	LOCATE 10, 2:  PRINT Ven.Nam;
	LOCATE 11, 2:  PRINT "Telephone: "; Ven.Tel;
	LOCATE 12, 2:  PRINT Ven.Add;
	LOCATE 13, 2:  PRINT Ven.Str;
	LOCATE 14, 2:  PRINT Ven.Cty;
	LOCATE 14, 17: PRINT Ven.Sta;
	LOCATE 14, 20: PRINT Ven.Zip;
	
	COLOR 3, 1
	LOCATE 9, 46:  PRINT Inv.Ref;
	LOCATE 10, 46: PRINT Inv.Bdt;
	LOCATE 11, 46: PRINT Inv.Ddt;
	LOCATE 12, 46: PRINT Inv.Pdt;
	LOCATE 13, 46: PRINT Inv.Chk;
	LOCATE 9, 72:  PRINT Inv.Grs;
	LOCATE 10, 72: PRINT Inv.Dis;
	LOCATE 11, 72: PRINT Inv.Crd;
	LOCATE 13, 72: PRINT Inv.Net;

	LOCATE 4, 72: PRINT USING "#####.##"; L0 / 100
	IF L0 = 0 THEN WinMssg "No inventory on this invoice": GOTO 110
	IF Inv.Pur > 0 THEN
	   DispPur
	   Picture 48, 72, 8, f$: L1 = VAL(f$) * 100
	ELSE
	   Inv.Pur = 1 + LOF(3) \ LEN(Pur)
	END IF
112 x = 1
114 EntryN x + 21, 3, 3, 0, e, b, Pur.Itm(x): IF e THEN 10
	IF b THEN x = x - 1: IF x < 1 THEN 112 ELSE 114
	IF Pur.Itm(x) = "   " THEN
	   L1 = L1 - VAL(Pur.Amt(x)) * 100
	   FOR z = x TO 24
		   Pur.Itm(z) = Pur.Itm(z + 1)
		   Pur.Qty(z) = Pur.Qty(z + 1)
		   Pur.Cst(z) = Pur.Cst(z + 1)
		   Pur.Dis(z) = Pur.Dis(z + 1)
		   Pur.Amt(z) = Pur.Amt(z + 1)
	   NEXT
		   Pur.Itm(25) = SPACE$(3)
		   Pur.Qty(25) = SPACE$(5)
		   Pur.Cst(25) = SPACE$(8)
		   Pur.Dis(25) = SPACE$(5)
		   Pur.Amt(25) = SPACE$(8)

	   IF x < 26 THEN CALL scroll(2, x + 21, 79, 46, 1)
	   COLOR 6, 0: LOCATE 46, 2: PRINT "     ณ                          ณ     ณ        ณ     ณ       ณ       ณ        ";
	   COLOR 10:   LOCATE 48, 72: PRINT USING "#####.##"; L1 / 100;
	   IF VAL(Pur.Itm(x)) = 0 THEN 120 ELSE 114
	ELSE
	   IF Pur.Itm(x) < "  1" THEN WinMat Pur.Itm(x): IF Pur.Itm(x) < "  1" THEN 114
	END IF
	GET #1, VAL(Pur.Itm(x)), Mat
	IF Mat.Nam < "!" THEN WinMat Pur.Itm(x): IF Pur.Itm(x) < "  1" THEN 114
	Pur.Itm(x) = Mat.Num
	COLOR 14, 0
	LOCATE x + 21, 3:  PRINT Pur.Itm(x);
	LOCATE x + 21, 8:  PRINT Mat.Nam;
116 EntryN x + 21, 35, 5, 0, e, b, Pur.Qty(x): IF e THEN 10 ELSE IF b THEN 114
	IF Pur.Qty(x) < "    1" THEN WinMssg "Quantity please!": GOTO 116
	LOCATE x + 21, 56: PRINT Mat.Ref;
117 EntryN x + 21, 41, 8, 2, e, b, Pur.Cst(x): IF e THEN 10 ELSE IF b THEN 116
	IF Pur.Cst(x) < "    0.01" THEN WinMssg "Cost please!": GOTO 117
118 EntryN x + 21, 50, 5, 2, e, b, Pur.Dis(x): IF e THEN 10 ELSE IF b THEN 117
	IF Dis(x) <> Pur.Qty(x) + Pur.Cst(x) + Pur.Dis(x) THEN
	   LOCATE x + 21, 72
	   PRINT USING "#####.##"; VAL(Pur.Cst(x)) * (100 - VAL(Pur.Dis(x))) / 100;
	   Picture x + 21, 72, 8, Pur.Amt(x)
	END IF
	
119 EntryN x + 21, 72, 8, 2, e, b, Pur.Amt(x): IF e THEN 10 ELSE IF b THEN 118
	IF Pur.Amt(x) < "    0.01" THEN WinMssg "Amount please!": GOTO 119
	L1 = 0: FOR y = 1 TO 25: L1 = L1 + VAL(Pur.Amt(y)) * 100: NEXT
	LOCATE 48, 72: PRINT USING "#####.##"; L1 / 100;
	LOCATE x + 21, 50: PRINT USING "##.##"; 100 - 100 * (VAL(Pur.Amt(x)) / VAL(Pur.Cst(x)));
	Picture x + 21, 50, 5, Pur.Dis(x)
	Dis(x) = Pur.Qty(x) + Pur.Cst(x) + Pur.Dis(x)
	LOCATE x + 21, 64: PRINT USING "####.##"; VAL(Pur.Amt(x)) / VAL(Pur.Qty(x));
	IF ABS(VAL(Pur.Amt(x)) / VAL(Pur.Qty(x)) - VAL(Mat.Ref)) > .1 * VAL(Mat.Ref) THEN WinMssg "Validate your price??"
	
	x = x + 1: IF x < 26 THEN 114 ELSE x = 25
			 
120 Picture 4, 72, 8, f$
	Picture 48, 72, 8, t$
	IF f$ <> t$ THEN 114
	IF confirm THEN
	   PUT #5, VAL(Pur.Inv), Inv
	   PUT #3, Inv.Pur, Pur
	   FOR x = 1 TO 25
	   IF VAL(Itm(x)) > 0 THEN  '---------------------Void old materials
		  GET #1, VAL(Itm(x)), Mat
		  Mat.Mpq = Mat.Mpq - VAL(Qty(x)): Mat.Mpp = Mat.Mpp - VAL(Amt(x)) * 100
		  Mat.Ypq = Mat.Ypq - VAL(Qty(x)): Mat.Ypp = Mat.Ypp - VAL(Amt(x)) * 100
		  PUT #1, VAL(Itm(x)), Mat
	   ELSE
		  EXIT FOR
	   END IF
	   NEXT
	   FOR x = 1 TO 25
	   IF VAL(Pur.Itm(x)) > 0 THEN  '---------------------Post new materials
		  GET #1, VAL(Pur.Itm(x)), Mat
		  Mat.Mpq = Mat.Mpq + VAL(Pur.Qty(x)): Mat.Mpp = Mat.Mpp + VAL(Pur.Amt(x)) * 100
		  Mat.Ypq = Mat.Ypq + VAL(Pur.Qty(x)): Mat.Ypp = Mat.Ypp + VAL(Pur.Amt(x)) * 100
		  PUT #1, VAL(Pur.Itm(x)), Mat
	   ELSE
		  EXIT FOR
	   END IF
	   NEXT
	   GOTO EntPur
	END IF
	GOTO 114

NewPur: '====================================================================
	OpenFiles
	COLOR 15, 1: LOCATE 13, 30: PRINT "Print New Purchase Entries."
	IF LastPur >= LOF(3) \ LEN(Pur) THEN WinMssg "No new PURCHASES to print": GOTO 10
	FromPur = LastPur + 1: GOSUB PrtPur: GOTO 10

MonPur: '====================================================================
	OpenFiles
	COLOR 15, 1: LOCATE 14, 30: PRINT "Print the Month's Purcahses."
	IF MonthPur >= LOF(3) \ LEN(Pur) THEN WinMssg "No PURCHASES this month": GOTO 10
	FromPur = MonthPur + 1: GOSUB PrtPur: GOTO 10

PrtPur: '====================================================================
	LOCATE 23, 20: PRINT "      Printing inventory purchases       "
	T1 = 0: T2 = 0: T3 = 0: PageNum = 0: HNewPur
	FOR x = FromPur TO LOF(3) \ LEN(Pur)
	GET #3, x, Pur
	GET #5, VAL(Pur.Inv), Inv
	GET #4, VAL(Inv.Ven), Ven
	FOR z = 0 TO 9
	IF MID$(Inv.Dst, 1 + 2 * z, 2) = "09" THEN T1 = T1 + VAL(MID$(Inv.Dst, 21 + 8 * z, 8))
	NEXT
	LPRINT USING "& "; Ven.Nam; Pur.Inv; Inv.Bdt; Inv.Ddt; Inv.Pdt; Inv.Chk; " " + Inv.Net;
	LPRINT USING " ######.## &"; T1; Pur.Inv;
	FOR y = 1 TO 25
	IF VAL(Pur.Itm(y)) > 0 THEN
	   GET #1, VAL(Pur.Itm(y)), Mat
	   LPRINT TAB(111); : LPRINT USING " &"; Mat.Num; Mat.Nam; "   "; Pur.Qty(y); "  "; Pur.Amt(y)
	   T2 = T2 + VAL(Pur.Amt(y))
	   LineNum = LineNum + 1: IF LineNum > 59 THEN LPRINT CHR$(12); : HNewPur
	END IF
	NEXT
	LPRINT : LPRINT TAB(156); : LPRINT USING "#####.##"; T2: LPRINT
	T3 = T3 + T2: T2 = 0: T1 = 0: LineNum = LineNum + 3
	NEXT
	LPRINT TAB(154); : LPRINT USING "#######.##"; T3
	LastPur = LOF(3) \ LEN(Pur)
	RETURN
InvMon: '====================================================================
   GOSUB MatMon: GOTO 10
InvYear: '===================================================================
   GOSUB MatYear: GOTO 10
MatMon: '====================================================================
	OpenFiles
	LOCATE 23, 20: PRINT "        Printing Inventory Master        "
	PageNum = 0: HInvMonth
	L0 = 0
	L1 = 0
	L2 = 0
	L3 = 0
	L4 = 0
	L5 = 0
	L6 = 0
	L7 = 0
	L8 = 0
	L9 = 0
	La = 0
	Lb = 0
	FOR y = 1 TO LOF(1) \ LEN(Mat)
	IF INKEY$ = CHR$(27) THEN EXIT FOR
	GET #2, y, Mnx
	GET #1, Mnx.Num, Mat
	IF Mat.Nam > "!" THEN
	   LineNum = LineNum + 1: IF LineNum > 60 THEN LPRINT CHR$(12); : HInvMonth
	   LPRINT USING "& "; Mat.Typ + Mat.Num; Mat.Nam;
	   LPRINT USING " ########.##"; Mat.Mbq; Mat.Mbp / 100; Mat.Mpq; Mat.Mpp / 100; Mat.Msq; Mat.Msc / 100; Mat.Mrq; Mat.Mrp / 100;
	   LPRINT USING " ########.##"; Mat.Meq; Mat.Mep / 100; Mat.Muq; Mat.Mup / 100; 0; 0;
	   LPRINT USING " ########.##"; (Mat.Mbq + Mat.Mpq - Mat.Msq - Mat.Mrq - Mat.Meq - Mat.Muq);
	   LPRINT USING " ########.##"; (Mat.Mbp + Mat.Mpp - Mat.Msc - Mat.Mrp - Mat.Mep - Mat.Mup) / 100
	   L0 = L0 + Mat.Mbq: L1 = L1 + Mat.Mbp
	   L2 = L2 + Mat.Mpq: L3 = L3 + Mat.Mpp
	   L4 = L4 + Mat.Msq: L5 = L5 + Mat.Msc
	   L6 = L6 + Mat.Mrq: L7 = L7 + Mat.Mrp
	   L8 = L8 + Mat.Meq: L9 = L9 + Mat.Mep
	   La = La + Mat.Muq: Lb = Lb + Mat.Mup
	END IF
	NEXT
	LPRINT : LPRINT TAB(36);
	LPRINT USING " ########.##"; L0; L1 / 100; L2; L3 / 100; L4; L5 / 100; L6; L7 / 100; L8; L9 / 100; La; Lb / 100; 0; 0;
	LPRINT USING " ########.##"; (L0 + L2 + L4 - L6 - L8 - La); (L1 + L3 + L5 - L7 - L9 - Lb) / 100
	RETURN
MatYear: '===================================================================
	OpenFiles
	LOCATE 23, 20: PRINT "        Printing Inventory Master        "
	PageNum = 0: HInvYear
	L0 = 0
	L1 = 0
	L2 = 0
	L3 = 0
	L4 = 0
	L5 = 0
	L6 = 0
	L7 = 0
	L8 = 0
	L9 = 0
	La = 0
	Lb = 0
	Lc = 0
	Ld = 0
	FOR y = 1 TO LOF(1) \ LEN(Mat)
	IF INKEY$ = CHR$(27) THEN EXIT FOR
	GET #2, y, Mnx
	GET #1, Mnx.Num, Mat
	IF Mat.Nam > "!" THEN
	   LineNum = LineNum + 1: IF LineNum > 60 THEN LPRINT CHR$(12); : HInvYear
	   LPRINT USING "& "; Mat.Typ + Mat.Num; Mat.Nam;
	   LPRINT USING " ########.##"; Mat.Ybq; Mat.Ybp / 100; Mat.Ypq; Mat.Ypp / 100; Mat.Ysq; Mat.Ysc / 100; Mat.Yrq; Mat.Yrp / 100;
	   LPRINT USING " ########.##"; Mat.Yeq; Mat.Yep / 100; Mat.Yuq; Mat.Yup / 100; Mat.Ygq; Mat.Ygp / 100;
	   LPRINT USING " ########.##"; (Mat.Ybq + Mat.Ypq - Mat.Ysq - Mat.Yrq - Mat.Yeq - Mat.Yuq - Mat.Ygq);
	   LPRINT USING " ########.##"; (Mat.Ybp + Mat.Ypp - Mat.Ysc - Mat.Yrp - Mat.Yep - Mat.Yup - Mat.Ygp) / 100
	   L0 = L0 + Mat.Ybq: L1 = L1 + Mat.Ybp
	   L2 = L2 + Mat.Ypq: L3 = L3 + Mat.Ypp
	   L4 = L4 + Mat.Ysq: L5 = L5 + Mat.Ysc
	   L6 = L6 + Mat.Yrq: L7 = L7 + Mat.Yrp
	   L8 = L8 + Mat.Yeq: L9 = L9 + Mat.Yep
	   La = La + Mat.Yuq: Lb = Lb + Mat.Yup
	   Lc = Lc + Mat.Ygq: Ld = Ld + Mat.Ygp
	END IF
	NEXT
	LPRINT : LPRINT TAB(36);
	LPRINT USING " ########.##"; L0; L1 / 100; L2; L3 / 100; L4; L5 / 100; L6; L7 / 100; L8; L9 / 100; La; Lb / 100; Lc; Ld / 100;
	LPRINT USING " ########.##"; (L0 + L2 + L4 - L6 - L8 - La - Lc); (L1 + L3 + L5 - L7 - L9 - Lb - Ld) / 100
	RETURN
Materials: '=================================================================
	OpenFiles
	WIDTH 80, 50:
	CALL MhBlinkOff
	CALL MhDisplayByName(0, 0, "Inv-List", e)
	Bot = 1: Top = LOF(2) \ LEN(Mnx): MatDisp x
	r = 3: n = 1: M = 4: HiLite M, 1
600 IF n > 0 THEN GET #2, n, Mnx: GET #1, Mnx.Num, Mat
	COLOR 0, 7: LOCATE r, 2: PRINT USING "&ณ&ณ & ณ  & ณ  & ณ  &  ณ  & "; Mat.Num; Mnx.Typ; Mnx.Nam; Mat.Ref; Mat.Prc; Mat.Rpt; Mat.Rqt
	KeyPres n$
	COLOR 2, 0: LOCATE r, 2: PRINT USING "&ณ&ณ & ณ  & ณ  & ณ  &  ณ  & "; Mat.Num; Mnx.Typ; Mnx.Nam; Mat.Ref; Mat.Prc; Mat.Rpt; Mat.Rqt
	IF n$ = CHR$(13) THEN n$ = MID$(" Add  Modify  Erase  Display  List  Price ", 1 + Menu(M, 1), 1)
	SELECT CASE n$
	CASE CHR$(27) 'Esc
		GOTO 10
	CASE CHR$(0) + "M" 'right
		HiLite M, 0
		M = M + 1: IF M > 6 THEN M = 1
		HiLite M, 1
	CASE CHR$(0) + "K" 'left
		HiLite M, 0
		M = M - 1: IF M < 1 THEN M = 6
		HiLite M, 1
	CASE CHR$(0) + "P" 'Dn
		IF n + 1 > Top THEN 600 ELSE n = n + 1
		IF r + 1 > 48 THEN CALL scroll(2, 3, 79, 48, 1) ELSE r = r + 1
	CASE CHR$(0) + "H" 'Up
		IF n - 1 < 1 THEN 600 ELSE n = n - 1
		IF r - 1 < 3 THEN CALL BkScroll(2, 3, 79, 48, 1) ELSE r = r - 1
	CASE CHR$(0) + "I" 'PgUp
		Bot = n - r - 43
		IF Bot < 1 THEN Bot = 1
		MatDisp x: n = x + r - 48
	CASE CHR$(0) + "Q" 'PgDn
		Bot = n - r + 49
		IF Bot + 46 > Top THEN Bot = Top - 45
		IF Bot < 1 THEN Bot = 1
		MatDisp x: n = x + r - 48
	CASE CHR$(0) + "G" 'Home
		Bot = 1: MatDisp x: n = r - 2
	CASE CHR$(0) + "O" 'End
		Bot = Top - 45: IF Bot < 1 THEN Bot = 1
		MatDisp x: n = Bot + r - 3
	CASE "L", "l"
		HiLite M, 0
		M = 5: HiLite M, 1
		IF confirm THEN
		   PageNum = 0: HMaterial
		   FOR y = 1 TO LOF(1) \ LEN(Mat)
		   IF INKEY$ = CHR$(27) THEN EXIT FOR
		   GET #2, y, Mnx
		   GET #1, Mnx.Num, Mat
		   IF Mat.Nam > "!" THEN
			  LineNum = LineNum + 1: IF LineNum > 60 THEN LPRINT CHR$(12); : HMaterial
			  LPRINT USING "   &"; Mat.Typ; Mat.Num; Mat.Nam;
			  LPRINT USING "       &     "; Mat.Ref; Mat.Prc; Mat.Rpt; Mat.Rqt
		   END IF
		   NEXT
		END IF
	CASE "E", "e"
		HiLite M, 0: M = 3: HiLite M, 1
		L1 = Mat.Ybp + Mat.Ypp + Mat.Ysc + Mat.Yep + Mat.Yup
'       IF L1 <> 0 THEN
'          WinMssg "Active item, no erase"
'       ELSE
		   IF confirm THEN
			  Mnx.Typ = "þþþ"
			  Mnx.Nam = "þþþþþþþþþþþþþþþþþþþþþþþþþþ"
			  PUT #1, Mnx.Num
			  PUT #1, Mnx.Num, Mat.Num
			  PUT #2, n, Mnx
			  MatSort
			  MatDisp x
		   END IF
'       END IF
	CASE "D", "d"
		HiLite M, 0
		M = 4: HiLite M, 1
		MatShow
	CASE "A", "a"
		HiLite M, 0: M = 1: HiLite M, 1: y = 0
		FOR z = 1 TO Top: GET #2, z, Mnx                 'see if a deleted
		IF LEFT$(Mnx.Nam, 1) = "þ" THEN y = z: EXIT FOR  'record is found
		NEXT                                             'in master file
		IF y = 0 THEN Mnx.Num = 1 + LOF(1) \ LEN(Mat): y = Mnx.Num 'append if not found
		IF Mnx.Num > 999 THEN
		   WinMssg "Inventory Master is full"
		ELSE
		   GET #1, Mnx.Num, Mat
		   COLOR 2, 0: LOCATE r, 2: PRINT USING "###ณ    ณ                            ณ          ณ          ณ         ณ       "; Mnx.Num
		   MatEdit r, y
		END IF
	CASE "M", "m"
		HiLite M, 0: M = 2: HiLite M, 1
		MatEdit r, n
	CASE "P", "p"
		HiLite M, 0: M = 6: HiLite M, 1
		Reference
		Bot = 1: MatDisp x: n = r - 2
	CASE ELSE
		WinMssg "Select from highlited keys"
	END SELECT
	GOTO 600
Verify: '====================================================================
	CLS
	OpenFiles
	FOR x = 1 TO LOF(5) \ LEN(Inv)
	GET #5, x, Inv
	L1 = 0: L2 = 0: f = 0
	FOR z = 0 TO 9
	IF MID$(Inv.Dst, 1 + 2 * z, 2) = "09" THEN L1 = L1 + 100 * VAL(MID$(Inv.Dst, 21 + 8 * z, 8)): f = 1
	NEXT
	IF f THEN
	   IF Inv.Pur > 0 THEN
		  GET #3, Inv.Pur, Pur
		  FOR y = 1 TO 25
		  IF VAL(Pur.Itm(y)) > 0 THEN
			 L2 = L2 + 100 * VAL(Pur.Amt(y))
		  ELSE
			EXIT FOR
		  END IF
		  NEXT
		  IF L1 <> L2 THEN BEEP: PRINT USING "Invoice No: & total: #####.##  purchase:#####.##"; Pur.Inv; L1 / 100; L2 / 100
	   ELSE
		  BEEP: PRINT USING "Invoice No:##### does not have a purchase."; x: KeyPres f$
	   END IF
	END IF
	NEXT
	PRINT "Press any key to continue": KeyPres f$
	GOTO 10
PurPrc: '====================================================================
	OpenFiles
	COLOR 15, 1: LOCATE 17, 30: PRINT "Purchase Price Analysis"
	GOSUB PurInx
	T1 = 0: T2 = 0: T3 = 0: T4 = 0
	LOCATE 23, 20: PRINT " Printing purchase price analysis report ";
	OPEN "Purchase.INX" FOR RANDOM AS #9 LEN = 28
	FIELD #9, 3 AS A1$, 5 AS B1$, 5 AS C1$, 5 AS D1$, 8 AS E1$, 2 AS f$
	PageNum = 0: HPurAna: GET #9, 1: p$ = A1$
	FOR x = 1 TO LOF(9) \ 31
	GET #9, x
	IF p$ <> A1$ THEN GOSUB TotItem
	GET #5, VAL(B1$), Inv
	GET #4, VAL(Inv.Ven), Ven
	GET #1, VAL(A1$), Mat
	LineNum = LineNum + 1: IF LineNum > 59 THEN LPRINT CHR$(12); : HPurAna
	LPRINT USING "& "; Ven.Nam; B1$; Inv.Bdt; Inv.Ddt; Inv.Pdt; Inv.Chk; C1$; A1$; Mat.Nam;
	LPRINT USING "    &    & ####.## &  +###.##%"; D1$; E1$; VAL(E1$) / VAL(D1$); Mat.Ref; 100 * ((VAL(E1$) / VAL(D1$)) - VAL(Mat.Ref)) / VAL(Mat.Ref)
	T1 = T1 + VAL(D1$): T2 = T2 + VAL(E1$)
	NEXT
	GOSUB TotItem
	LPRINT TAB(115);
	LPRINT USING " ##########  #######.## ####.##"; T3 + T1; T4 + T2; (T4 + T2) / (T3 + T1)
	GOTO 10
TotItem:
	LPRINT : LPRINT TAB(115);
	LPRINT USING " ##########  #######.## ####.##"; T1; T2; T2 / T1
	LPRINT : LineNum = LineNum + 3
	p$ = A1$: T3 = T3 + T1: T4 = T4 + T2: T1 = 0: T2 = 0
	RETURN
count: '=====================================================================
	OpenFiles
	CLS : COLOR 15, 6
	LOCATE 11, 10: PRINT " Code       Description                  Quantity         Cost   "
	COLOR 10, 0
	FOR x = 1 TO LOF(2) \ LEN(Mnx)
	GET #2, x, Mnx
	GET #1, Mnx.Num, Mat
	LOCATE 12, 50: PRINT USING "##########"; Mat.Ybq;
	LOCATE 12, 65: PRINT USING "#######.##"; Mat.Ybp / 100;
	Picture 12, 50, 10, q$
	Picture 12, 65, 10, p$
	LOCATE 12, 10: PRINT Mat.Typ + Mat.Num; " "; Mat.Nam; TAB(61);
700 EntryN 12, 50, 10, 0, e, b, q$: IF b THEN x = x - 1 ELSE IF e THEN 10
710 EntryN 12, 65, 10, 2, e, b, p$: IF b THEN 700 ELSE IF e THEN 10
	Mat.Mbq = VAL(q$)
	Mat.Mbp = 100 * VAL(p$)
	Mat.Ybq = VAL(q$)
	Mat.Ybp = 100 * VAL(p$)
	PUT #1, Mnx.Num, Mat
	NEXT
	GOTO 10
PurInx: '====================================================================
	LOCATE 23, 20: PRINT "Sorting Purchases file, one moment please";
	CLOSE #9: OPEN "Purchase" FOR OUTPUT AS #9
	FOR x = MonthPur + 1 TO LOF(3) \ LEN(Pur)
	GET #3, x, Pur
	GET #5, VAL(Pur.Inv), Inv
	FOR y = 1 TO 25
	IF VAL(Pur.Itm(y)) > 0 THEN
	   PRINT #9, USING "&&#####&&"; Pur.Itm(y); Pur.Inv; Inv.Pur; Pur.Qty(y); Pur.Amt(y)
	ELSE
	   EXIT FOR
	END IF
	NEXT
	NEXT
	CLOSE #9
	SHELL "SORTF Purchase Purchase.INX /L28 /+1,8 /Q"
	KILL "Purchase"
	RETURN
Monthend: '======================================================================
	OpenFiles
	f$ = ""
	LOCATE 23, 20: PRINT " Type YES if you wish to close the month "
800 EntryU 23, 26, 3, e, b, f$: IF b THEN 800 ELSE IF e THEN 10
	IF f$ = "YES" THEN
	   GOSUB MatMon
	   GOSUB MatYear
	   FOR x = 1 TO LOF(1) \ LEN(Mat)
	   GET #1, x, Mat
	   Mat.Mbq = Mat.Mbq + Mat.Mpq - Mat.Msq - Mat.Meq - Mat.Muq
	   Mat.Mbp = Mat.Mbp + Mat.Mpp - Mat.Msc - Mat.Mep - Mat.Mup
	   Mat.Mpq = 0: Mat.Mpp = 0 'purchases
	   Mat.Msq = 0: Mat.Msc = 0 'sales      
	   Mat.Meq = 0: Mat.Mep = 0 'extingueshed
	   Mat.Muq = 0: Mat.Mup = 0 'unrecoverable
	   Mat.Mrq = 0: Mat.Mrp = 0 'rentals 
	   Mat.Mdq = 0: Mat.Mdp = 0 'depreciation
	   Mat.Msp = 0              'sales
	   PUT #1, x, Mat
	   NEXT
	   MonthPur = LOF(3) \ LEN(Pur)
	END IF
	GOTO 10
Yearend: '=======================================================================
	OpenFiles
	f$ = ""
	LOCATE 23, 20: PRINT " Type YES if you wish to close the year  "
900 EntryU 23, 26, 3, e, b, f$: IF b THEN 900 ELSE IF e THEN 10
	IF f$ = "YES" THEN
	   GOSUB MatMon
	   GOSUB MatYear
	   FOR x = 1 TO LOF(1) \ LEN(Mat)
	   GET #1, x, Mat

	  'MAKE SURE MONTH IS CLOSED BY CLOSING AGIAN
	  '------------------------------------------
	   Mat.Mbq = Mat.Mbq + Mat.Mpq - Mat.Msq - Mat.Meq - Mat.Muq
	   Mat.Mbp = Mat.Mbp + Mat.Mpp - Mat.Msc - Mat.Mep - Mat.Mup
	   Mat.Mpq = 0: Mat.Mpp = 0 'purchases
	   Mat.Msq = 0: Mat.Msc = 0 'sales
	   Mat.Meq = 0: Mat.Mep = 0 'extingueshed
	   Mat.Muq = 0: Mat.Mup = 0 'unrecoverable
	   Mat.Mrq = 0: Mat.Mrp = 0 'rentals
	   Mat.Mdq = 0: Mat.Mdp = 0 'depreciation
	   Mat.Msp = 0              'sales
	  
	  'AND CLOSE THE YEAR
	  '------------------------------------------
	   Mat.Ybq = Mat.Ypq - Mat.Ysq - Mat.Yeq - Mat.Yuq
	   Mat.Ybp = Mat.Ypp - Mat.Ysc - Mat.Yep - Mat.Yup
	   Mat.Ypq = 0: Mat.Ypp = 0 'purchases
	   Mat.Ysq = 0: Mat.Ysc = 0 'sales    
	   Mat.Yeq = 0: Mat.Yep = 0 'extingueshed
	   Mat.Yuq = 0: Mat.Yup = 0 'unrecoverable
	   Mat.Yrq = 0: Mat.Yrp = 0 'rentals
	   Mat.Ydq = 0: Mat.Ydp = 0 'depreciation
	   Mat.Ysp = 0              'sales
	  
	   PUT #1, x, Mat
	   NEXT
	   YearPur = LOF(3) \ LEN(Pur)
	END IF
	GOTO 10
ReIndex: '====================================================================
	COLOR 15, 1: LOCATE 19, 30: PRINT "Rebuild Inventroy Index"
	LOCATE 23, 20: PRINT "Reindexing inventory file record Nง [   ]";
	ReIndex
	GOTO 10
Errors: '====================================================================
	WinMssg "Error:" + STR$(ERR) + "  Line:" + STR$(ERL)
	f$ = INPUT$(1)
Terminate: '=================================================================
	CLOSE : OPEN "INVENTOR.NUM" FOR OUTPUT AS #1
	WRITE #1, LastPur, MonthPur, YearPur: CLOSE
	CLS : SYSTEM

DATA 1,5, 6,8, 14,7, 21,9, 30,6, 36,7


DEFSNG A-B, D-Z
FUNCTION confirm ()
	PCOPY 0, 1
	COLOR 24, 7: LOCATE 22
	LOCATE , 36: PRINT " ษออออออออออออออออออออป "
	LOCATE , 36: PRINT " บ Press * to confirm บ "
	LOCATE , 36: PRINT " ศออออออออออออออออออออผ "
	COLOR 8, 0: LOCATE 23
	LOCATE , 35: PRINT "Û"
	LOCATE , 35: PRINT "Û"
	LOCATE , 35: PRINT "ÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛ"
	SOUND 880, .5: SOUND 750, .8
	KeyPres f$
	IF f$ = "*" THEN confirm = 1
	PCOPY 1, 0
END FUNCTION

DEFINT A-B, D-K, M-Z
DEFLNG L
SUB DispPur ()
	COLOR 10, 0
	GET #3, Inv.Pur, Pur
	FOR x = 1 TO 25
	Itm(x) = Pur.Itm(x)
	IF VAL(Itm(x)) > 0 THEN
	   GET #1, VAL(Itm(x)), Mat
	   Itm(x) = Pur.Itm(x)
	   Qty(x) = Pur.Qty(x)
	   Dis(x) = Pur.Qty(x) + Pur.Cst(x) + Pur.Dis(x)
	   Amt(x) = Pur.Amt(x)
	   LOCATE x + 21, 3: PRINT Pur.Itm(x);
	   LOCATE , 8:  PRINT Mat.Nam;
	   LOCATE , 35: PRINT Pur.Qty(x);
	   LOCATE , 41: PRINT Pur.Cst(x);
	   LOCATE , 50: PRINT Pur.Dis(x);
	   LOCATE , 56: PRINT Mat.Ref;
	   LOCATE , 64: PRINT USING "####.##"; VAL(Amt(x)) / VAL(Qty(x));
	   LOCATE , 72: PRINT Pur.Amt(x);
	   L1 = L1 + 100 * VAL(Amt(x))
	END IF
	NEXT
	LOCATE 48, 72: PRINT USING "#####.##"; L1 / 100;
END SUB

DEFSNG A-Z
SUB Heading ()
	 WIDTH "LPT1:", 255
	 LPRINT CHR$(27); "E";       'Reset Printer
	 LPRINT CHR$(27); "(10U";    'PC-8 character set
	 LPRINT CHR$(27); "(s0P";    'Fixed font
	 LPRINT CHR$(27); "(s4102T"; 'Letter Gothic
	 LPRINT CHR$(27); "(s2B";    'Demi bold
	 LPRINT CHR$(27); "(s20H";   'Pitch 20 cpi
	 LPRINT CHR$(27); "&l2A";    '8.5" x 11"
	 LPRINT CHR$(27); "&l0E";    'Top margin 0 lines
	 LPRINT CHR$(27); "&a0L";    'Left margin 0
	 LPRINT CHR$(27); "&a164M";  'Right margin
	 LPRINT CHR$(27); "&l66F";   'Text length 66 lines
	 LPRINT CHR$(27); "&s0C"     'Line wrap

	 PageNum = PageNum + 1: LineNum = 13
	 LPRINT "Date: "; DATE$; TAB(61); "        A - Plus Rent to Own          "; TAB(153); "Page: "; PageNum
	 LPRINT "Time: "; TIME$; TAB(61); "308 Cedar Springs Rd. Athens, TN 37303"
	 LPRINT :         LPRINT TAB(69); "INVENTORY  PURCHASING": LPRINT
END SUB

DEFINT A-Z
SUB HiLite (M, p)
	IF p THEN f = 4: b = 7 ELSE f = 14: b = 1
	LOCATE 50, Menu(M, 1) + 38
	f$ = MID$(" Add  Modify  Erase  Display  List  Price ", Menu(M, 1), Menu(M, 2))
	COLOR f, b: PRINT MID$(f$, 1, 2);
	COLOR f - 3, b: PRINT MID$(f$, 3);
END SUB

DEFSNG A-Z
SUB HInvMonth ()
	Heading
	LPRINT TAB(67); " INVENTORY LISTING MONTH ": LPRINT : LPRINT CHR$(27); "P"; CHR$(15);
	LPRINT "                                    ===BEGINNING BALANCE=== =======PURCHACES======= =========SALES========= ========RENTALS======== ======EXTINGUESHED===== =====UNRECOVERABLE===== =========LOSSES======== ====ENDING INVENTORY==="
	LPRINT " Code         Description            Quantity       Cost     Quantity       Cost     Quantity       Cost     Quantity       Cost     Quantity       Cost     Quantity       Cost     Quantity       Cost      Quantity      Cost   "
	LPRINT "======= ==========================  ======================= ======================= ======================= ======================= ======================= ======================= ======================= ======================="
END SUB

SUB HInvYear ()
	Heading
	LPRINT TAB(68); " INVENTORY LISTING YEAR ": LPRINT : LPRINT CHR$(27); "P"; CHR$(15);
	LPRINT "                                    ===BEGINNING BALANCE=== =======PURCHACES======= =========SALES========= ========RENTALS======== ======EXTINGUESHED===== =====UNRECOVERABLE===== =========LOSSES======== ====ENDING INVENTORY==="
	LPRINT " Code         Description            Quantity       Cost     Quantity       Cost     Quantity       Cost     Quantity       Cost     Quantity       Cost     Quantity       Cost     Quantity       Cost      Quantity      Cost   "
	LPRINT "======= ==========================  ======================= ======================= ======================= ======================= ======================= ======================= ======================= ======================="
END SUB

SUB HMaterial ()
	Heading
	LPRINT TAB(70); " INVENTORY LISTING ": LPRINT : LPRINT
	LPRINT "   Type   Num          Description            Reference Cost    Reference Price    Reorder Point    Reorder Quantity"
	LPRINT "   ====   ===   ==========================    ==============    ===============    =============    ================"
END SUB

SUB HNewPur ()
	Heading
	LPRINT TAB(70); "INVENTORY PURCHASES": LPRINT : LPRINT
	LPRINT "                              INV   INVOICE      DUE        DATE      CHECK     INVOICE   MATERIALS  PURCH     ITM"
	LPRINT "        VENDOR NAME           NUM     DATE       DATE       PAID      NUMBER     TOTAL      TOTAL     NUM      NUM      ITEM DISCRIPTION        QUANTITY    PRICE  "
	LPRINT "============================ ===== ========== ========== ========== ========== ========== =========  =====     === =========================== ========== ========="
END SUB

SUB HPurAna ()
	Heading
	LPRINT TAB(68); "PURCHASE PRICE ANALYSIS": LPRINT : LPRINT
	LPRINT "                              INV    INVOICE     DUE        DATE      CHECK    PURCH ITM        ITEM                               TOTAL    UNIT   REFE      %    "
	LPRINT "        VENDOR NAME           NUM     DATE       DATE       PAID      NUMBER    NUM  NUM     DISCRIPTION              QUANTITY     PRICE    COST   COST   Variance"
	LPRINT "============================ ===== ========== ========== ========== ========== ===== === ========================== ============ ======== ======= ======= ========"
END SUB

SUB KeyPres (f$)
	DO: f$ = INKEY$: LOOP WHILE f$ = ""
END SUB

DEFINT A-Z
SUB MatDisp (x)
	IF Bot > 0 AND Top > 0 THEN
	   LOCATE 3: COLOR 2, 0
	   FOR x = Bot TO Top
	   GET #2, x, Mnx: GET #1, Mnx.Num, Mat
	   LOCATE , 2: PRINT USING "&ณ&ณ & ณ  & ณ  & ณ  &  ณ  & "; Mat.Num; Mnx.Typ; Mnx.Nam; Mat.Ref; Mat.Prc; Mat.Rpt; Mat.Rqt
	   IF CSRLIN = 49 THEN EXIT FOR
	   NEXT
	ELSE Bot = 1
	END IF
END SUB

SUB MatEdit (r, n)
	p$ = Mnx.Typ + Mnx.Nam
611 EntryU r, 6, 4, e, b, Mat.Typ:     IF e THEN 620 ELSE IF b THEN 611
	IF Mat.Typ < "!" THEN WinMssg "Type please": GOTO 611
612 EntryS r, 12, 26, e, b, Mat.Nam:   IF e THEN 620 ELSE IF b THEN 611
	IF Mat.Nam < "!" THEN WinMssg "Name must not be blank": GOTO 612
613 EntryN r, 42, 7, 2, e, b, Mat.Ref: IF e THEN 620 ELSE IF b THEN 612
	IF Mat.Ref < "    .01" THEN WinMssg "I must have a price": GOTO 613
614 EntryN r, 53, 7, 2, e, b, Mat.Prc: IF e THEN 620 ELSE IF b THEN 613
	IF Mat.Prc < "    .01" THEN WinMssg "I must have a price": GOTO 614
615 EntryN r, 64, 5, 0, e, b, Mat.Rpt: IF e THEN 620 ELSE IF b THEN 614
616 EntryN r, 74, 5, 0, e, b, Mat.Rqt: IF e THEN 620 ELSE IF b THEN 615
	IF confirm THEN
	   Mat.Num = RIGHT$(STR$(1000 + Mnx.Num), 3)
	   Mnx.Typ = Mat.Typ
	   Mnx.Nam = Mat.Nam
	   PUT #2, n, Mnx
	   PUT #1, Mnx.Num, Mat
	   IF p$ <> Mnx.Typ + Mnx.Nam THEN
		  MatSort
		  MatDisp x
		  n = r - 2
		  Top = LOF(1) \ LEN(Mat)
	   END IF
	ELSE
	   GOTO 611
	END IF
620
END SUB

DEFLNG L
DEFSNG A-K, M-Q, S-Z
SUB MatLine (r, L1, L2, L3, L4)
	LOCATE r, 21: PRINT USING "  ########"; L1;
	LOCATE r, 32: PRINT USING "#######.##"; L2 / 100;
	LOCATE r, 43: IF L1 <> 0 THEN PRINT USING "###.##"; L2 / L1 / 100;  ELSE PRINT "      ";
	LOCATE r, 52: PRINT USING "  ########"; L3;
	LOCATE r, 63: PRINT USING "#######.##"; L4 / 100;
	LOCATE r, 74: IF L3 <> 0 THEN PRINT USING "###.##"; L4 / L3 / 100;  ELSE PRINT "      ";
END SUB

DEFSNG L, R
SUB MatShow ()
	PCOPY 0, 1
	COLOR 31, 0
	CALL MhDisplayByName(0, 0, "Inv-Mast", e)
	LOCATE 10, 14: PRINT Mat.Typ; "-"; Mat.Num;
	LOCATE 12, 14: PRINT Mat.Nam;
	LOCATE 10, 70: PRINT "$"; Mat.Ref;
	LOCATE 11, 70: PRINT "$"; Mat.Prc;
	LOCATE 13, 69: PRINT Mat.Rpt; " units";
	LOCATE 14, 69: PRINT Mat.Rqt; " units";
   
	COLOR , 0: MatLine 21, Mat.Msq, Mat.Msp, Mat.Ysq, Mat.Ysp
	COLOR , 0: MatLine 22, Mat.Mrq, Mat.Mrp, Mat.Yrq, Mat.Yrp
	COLOR , 0: MatLine 23, Mat.Mdq, Mat.Mdp, Mat.Ydq, Mat.Ydp
   
	COLOR , 0: MatLine 30, Mat.Mbq, Mat.Mbp, Mat.Ybq, Mat.Ybp
	COLOR , 0: MatLine 31, Mat.Mpq, Mat.Mpp, Mat.Ypq, Mat.Ypp
	COLOR , 4: MatLine 33, Mat.Mbq + Mat.Mpq, Mat.Mbp + Mat.Mpp, Mat.Ybq + Mat.Ypq, Mat.Ybp + Mat.Ypp

	COLOR , 0: MatLine 35, Mat.Msq, Mat.Msc, Mat.Ysq, Mat.Ysc
	COLOR , 0: MatLine 36, Mat.Meq, Mat.Mep, Mat.Yeq, Mat.Yep
	COLOR , 0: MatLine 37, Mat.Muq, Mat.Mup, Mat.Yuq, Mat.Yup
	COLOR , 0: MatLine 38, 0, 0, Mat.Ygq, Mat.Ygp
	COLOR , 4: MatLine 40, Mat.Msq + Mat.Meq + Mat.Muq, Mat.Msc + Mat.Mep + Mat.Mup, Mat.Ysq + Mat.Yeq + Mat.Yuq + Mat.Ygq, Mat.Ysc + Mat.Yep + Mat.Yup + Mat.Ygp
	COLOR , 0: MatLine 42, Mat.Mbq + Mat.Mpq - Mat.Msq - Mat.Meq - Mat.Muq, Mat.Mbp + Mat.Mpp - Mat.Msc - Mat.Mep - Mat.Mup, Mat.Ybq + Mat.Ypq - Mat.Ysq - Mat.Yeq - Mat.Yuq - Mat.Ygq, Mat.Ybp + Mat.Ypp - Mat.Ysc - Mat.Yep - Mat.Yup - Mat.Ygp
	KeyPres f$: PCOPY 1, 0
END SUB

SUB MatSort ()
	CLOSE : LOCATE 1, 1
	SHELL "SortF Material.Inx Material /L32 /+1,30 /Q"
	KILL "Material.Inx": NAME "Material" AS "Material.INX"
	OpenFiles
END SUB

SUB OpenFiles ()
	CLOSE
	OPEN "Material.MAS" FOR RANDOM AS #1 LEN = LEN(Mat)
	OPEN "Material.INX" FOR RANDOM AS #2 LEN = LEN(Mnx)
	OPEN "Inventor.PUR" FOR RANDOM AS #3 LEN = LEN(Pur)
	OPEN "..\AP\Vendors .MAS" FOR RANDOM AS #4 LEN = LEN(Ven)
	OPEN "..\AP\Invoices.MAS" FOR RANDOM AS #5 LEN = LEN(Inv)
END SUB

DEFINT A-S, U-Z
DEFDBL T
SUB Reference ()
	IF confirm THEN
	   PCOPY 0, 1: CALL MhDisplayByName(0, 0, "RefPrice", e)
	   COLOR 16, 2
	   FOR x = 1 TO LOF(2) \ LEN(Mnx)
	   GET #2, x, Mnx
	   GET #1, Mnx.Num, Mat
	   IF Mat.Nam > "!" THEN
		  IF Mat.Ypp > 0 AND Mat.Ypq > 0 THEN
			 Tup = Mat.Ypp / Mat.Ypq / 100
		  ELSE
			 Tup = VAL(Mat.Ref)
		  END IF
		  CALL scroll(2, 3, 52, 30, 1)
		  LOCATE 30, 2: PRINT USING "&ณ&ณ &ณ####.##"; Mat.Typ + Mat.Num; Mat.Nam; Mat.Ref; Tup;
		  Picture 30, 46, 7, Mat.Ref
		  PUT #1, Mnx.Num, Mat
	   END IF
	   NEXT
	   PCOPY 1, 0
	END IF
END SUB

DEFINT T
SUB ReIndex ()
	OpenFiles
	FOR x = 1 TO LOF(1) / LEN(Mat)
	GET #1, x, Mat
	IF Mat.Nam > "!" THEN
	   Mnx.Typ = Mat.Typ
	   Mnx.Nam = Mat.Nam
	ELSE
	   Mnx.Typ = "þþþ"
	   Mnx.Nam = "þþþþþþþþþþþþþþþþþþþþþþþþþþ"
	END IF
	Mnx.Num = x
	PUT #2, x, Mnx
	LOCATE 23, 57: PRINT Mat.Num;
	NEXT
	MatSort
END SUB

SUB WinMat (f$)
	PCOPY 0, 1
	n = 1
	Top = LOF(2) \ LEN(Mnx)
	Bot = 1
	r = 17
	GOSUB T2
T1: GET #2, n, Mnx
	COLOR 16, 5: LOCATE r, 22: PRINT USING "&###ณ&"; Mnx.Typ; Mnx.Num; Mnx.Nam
	KeyPres n$
	COLOR 31, 0: LOCATE r, 22: PRINT USING "&###ณ&"; Mnx.Typ; Mnx.Num; Mnx.Nam
	SELECT CASE n$
	CASE CHR$(13)
		 GET #1, Mnx.Num, Mat
		 IF Mat.Nam < "!" GOTO T1
		 f$ = Mat.Num
		 PCOPY 1, 0
		 EXIT SUB
	CASE CHR$(0) + "P", CHR$(0) + "M" 'Dn
		 IF n + 1 > Top GOTO T1 ELSE n = n + 1
		 IF r + 1 > 30 THEN CALL scroll(22, 17, 55, 30, 1) ELSE r = r + 1
	CASE CHR$(0) + "H", CHR$(0) + "K" 'Up
		 IF n - 1 < 1 GOTO T1 ELSE n = n - 1
		 IF r - 1 < 17 THEN CALL BkScroll(22, 17, 55, 30, 1) ELSE r = r - 1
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
		 f$ = ""
		 PCOPY 1, 0
		 EXIT SUB
	END SELECT
	GOTO T1

T2: COLOR 31, 0: LOCATE 16, 20: PRINT " ษอออออออัออออออออออออออออออออออออออป "
	FOR x = Bot TO Top: GET #2, x, Mnx
	LOCATE , 20: PRINT USING " บ&###ณ&บ "; Mnx.Typ; Mnx.Num; Mnx.Nam
	IF CSRLIN > 30 THEN EXIT FOR
	NEXT
	LOCATE , 20: PRINT " ศอออออออฯออออออออออออออออออออออออออผ "
	LOCATE , 20: PRINT "  "; CHR$(17); "ู "; CHR$(24); " "; CHR$(25); "  PgUp  PgDn  Home  End  Esc  "
	RETURN
END SUB

DEFSNG A-Z
SUB WinMssg (f$)
	PCOPY 0, 1
	COLOR 14, 4: LOCATE 12
	LOCATE , 36: PRINT " ษอ"; STRING$(LEN(f$), "อ"); "อป "
	LOCATE , 36: PRINT " บ "; f$; " บ "
	LOCATE , 36: PRINT " ศอ"; STRING$(LEN(f$), "อ"); "อผ "
	COLOR 12, 0: LOCATE 13
	LOCATE , 35: PRINT "Û"
	LOCATE , 35: PRINT "Û"
	LOCATE , 35: PRINT "฿฿฿"; STRING$(LEN(f$) + 2, "฿")
	SOUND 770, .1: SOUND 970, .2: KeyPres f$
	PCOPY 1, 0
END SUB

