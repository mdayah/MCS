DEFINT A-Z: DEFDBL T: DEFLNG L
DECLARE FUNCTION WinProd ()
DECLARE FUNCTION WinCust ()
DECLARE FUNCTION Confirm ()
DECLARE FUNCTION OrdFind (f$)

DECLARE SUB Products ()
DECLARE SUB Customer ()
DECLARE SUB ProInit ()
DECLARE SUB CusInit ()

DECLARE SUB OrdSort ()
DECLARE SUB OrdCust ()
DECLARE SUB OrdDisp ()
DECLARE SUB OrdForm ()
DECLARE SUB OrdDate ()
DECLARE SUB OrdOpen (w, h$)

DECLARE SUB OpenFiles ()
DECLARE SUB TimeDate ()
DECLARE SUB WinMssg (f$)
DECLARE SUB KeyHit (f$)
DECLARE SUB HitKey (f$)

DECLARE SUB HOrdOpn (h$)
DECLARE SUB HOrdReg (h$)
DECLARE SUB HOrders ()
DECLARE SUB Heading ()

'$INCLUDE: '..\BI\Library.DEC'
'$INCLUDE: '..\BI\Products.REC'
'$INCLUDE: '..\BI\ProIndex.REC'
'$INCLUDE: '..\BI\Material.REC'
'$INCLUDE: '..\BI\MatIndex.REC'
'$INCLUDE: '..\BI\Customer.REC'
'$INCLUDE: '..\BI\CusIndex.REC'
'$INCLUDE: '..\BI\Recipes.REC'
'$INCLUDE: '..\BI\Orders.REC'
'$INCLUDE: '..\BI\OrdIndex.REC'
'$INCLUDE: '..\BI\OpnIndex.REC'

   'record variables
	COMMON SHARED Pro AS Products
	COMMON SHARED Pnx AS ProIndex
	COMMON SHARED Mat AS Material
	COMMON SHARED Mnx AS MatIndex
	COMMON SHARED Rcp AS Recipes
	COMMON SHARED Cus AS Customer
	COMMON SHARED Cnx AS CusIndex
	COMMON SHARED Ord AS Orders
	COMMON SHARED Onx AS OrdIndex
	COMMON SHARED Opn AS OpnIndex

   'common variables
	DIM SHARED Sort       AS INTEGER
	DIM SHARED Top        AS INTEGER
	DIM SHARED Bot        AS INTEGER

   'array variables
	DIM SHARED oNm(26) AS STRING * 3
	DIM SHARED oQu(26) AS LONG
	DIM SHARED Qua(26) AS LONG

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

	ON ERROR GOTO Errors

   'screen initialize
	WIDTH 80, 50: SCREEN 0, 0, 1, 1
	PCOPY 0, 1:   SCREEN 0, 0, 0, 0
	CALL MhShadowOn(0, 8)
	CALL MhBlinkOff

   'load orders numbers
	OPEN "Orders.NUM" FOR INPUT AS #1
	INPUT #1, OrdNum, LastOrd, EOMord, EOYord
	CLOSE

   'initialize products & customer modules
	CALL ProInit
	CALL CusInit

Menu: '=======================================================================
10  CALL MhOpenScreenLib("..\OE\OES.SLB" + CHR$(0), e)
	CALL MhDisplayByName(0, 0, "OE-Menu", e)
	CLOSE : HitKey f$: OpenFiles
	f = VAL(f$)
	IF f$ = "0" THEN f = 10
	IF f$ = CHR$(27) GOTO Terminate
	ON f GOTO EntOrd, EdtOrd, NewReg, 20, NewOrd, OneOrd, Products, Customer, eMonth, eYear
	GOTO 10

20  CALL MhDisplayByName(0, 0, "Rpt-Menu", e)
	HitKey f$
	IF f$ = CHR$(27) GOTO 10
	IF f$ = "0" THEN f$ = "10"
	ON VAL(f$) GOTO OrdSum, OrdDet, OpnOrd, OrdDat, MonReg
	GOTO 20

EntOrd: '=====================================================================
	CALL MhDisplayByName(0, 0, "SalesOrder", e)
	ERASE oNm, Qua, oQu
	edit = 0
	Onx.Num = 1 + LOF(5) \ LEN(Ord)
	GET #5, Onx.Num, Ord
	Ord.Num = RIGHT$(STR$(1000001 + OrdNum), 6)
	COLOR 15, 0: LOCATE 2, 75: PRINT Ord.Num
  
101 EntryN 7, 5, 3, 0, e, b, Ord.Cus: IF e THEN 10
	IF b THEN IF edit THEN 100 ELSE 101
	IF VAL(Ord.Cus) > LOF(3) \ LEN(Cus) THEN IF WinCust THEN 101
	IF VAL(Ord.Cus) < 1 THEN IF WinCust THEN 101
	GET #3, VAL(Ord.Cus), Cus
	Ord.Cus = Cus.Num
	OrdCust
102 EntryS 6, 14, 12, e, b, Ord.Po1:  IF e THEN 10 ELSE IF b THEN 101
104 EntryS 7, 14, 12, e, b, Ord.Po2:  IF e THEN 10 ELSE IF b THEN 102
106 EntryD 7, 31, e, b, Ord.Dat:      IF e THEN 10 ELSE IF b THEN 104
	IF Ord.Dat < "0" THEN WinMssg "Must have order date": GOTO 106
108 EntryD 7, 49, e, b, Ord.Dsh:      IF e THEN 10 ELSE IF b THEN 106
110 EntryD 7, 66, e, b, Ord.Ddl:      IF e THEN 10 ELSE IF b THEN 108
111 EntryS 16, 16, 63, e, b, Ord.In1: IF e THEN 10 ELSE IF b THEN 110
112 EntryS 17, 16, 63, e, b, Ord.In2: IF e THEN 10 ELSE IF b THEN 111
113 EntryS 18, 16, 63, e, b, Ord.In3: IF e THEN 10 ELSE IF b THEN 112
	x = 1
114 EntryN x + 23, 7, 3, 0, e, b, Ord.Itm(x): IF e THEN 10
	IF b THEN x = x - 1: IF x < 1 THEN 113 ELSE 114
	IF Ord.Itm(x) = "   " THEN
	   FOR z = x TO 24
		  Qua(z) = Qua(z + 1)
		  Ord.Itm(z) = Ord.Itm(z + 1)
		  Ord.Qty(z) = Ord.Qty(z + 1)
	   NEXT
	   Qua(z) = 0
	   Ord.Itm(z) = ""
	   Ord.Qty(z) = ""
	   IF x < 25 THEN CALL scroll(2, x + 23, 79, 48, 1)
	   COLOR 13, 0: LOCATE 48, 6: PRINT "       ³                                   ³                 ³           "
	   IF Ord.Itm(x) > "  0" THEN 114
	   IF Confirm THEN 120 ELSE 114
	ELSE
	   IF Ord.Itm(x) < "  1" THEN IF WinProd THEN 114 ELSE Ord.Itm(x) = Pro.Num
	END IF
	GET #1, VAL(Ord.Itm(x)), Pro
	IF Pro.Nam < "!" THEN IF WinProd THEN 114
	Ord.Itm(x) = Pro.Num

	COLOR 14, 0: LOCATE x + 23
	LOCATE , 5:  PRINT Pro.Typ;
	LOCATE , 7:  PRINT Pro.Num;
	LOCATE , 15: PRINT Pro.Nam;
	LOCATE , 51: PRINT Pro.Fra; " "; Pro.Mes; "/"; Pro.Con

116 EntryN x + 23, 70, 7, 2, e, b, Ord.Qty(x): IF e THEN 10 ELSE IF b THEN 114
	IF Ord.Qty(x) < "   0.01" THEN WinMssg "Quantity Please": GOTO 116
	Qua(x) = VAL(Ord.Qty(x)) * VAL(Pro.Fra) * 100
	x = x + 1: IF x < 26 THEN 114
	IF Confirm = 0 THEN x = 25: GOTO 114

120 IF edit = 0 THEN OrdNum = OrdNum + 1
	PUT #5, Onx.Num, Ord
	Onx.Seq = Ord.Num
	Onx.Cus = Ord.Cus
	Onx.Dat = RIGHT$(Ord.Dat, 2) + LEFT$(Ord.Dat, 2) + MID$(Ord.Dat, 4, 2)
	PUT #6, Onx.Num, Onx         '---------------------Save order
	FOR x = 1 TO 25
	IF VAL(oNm(x)) > 0 THEN      '---------------------Void old products
	   GET #1, VAL(oNm(x)), Pro
	   Pro.Moq = Pro.Moq - oQu(x)
	   Pro.Yoq = Pro.Yoq - oQu(x)
	   PUT #1, VAL(oNm(x)), Pro
	ELSE
	   EXIT FOR
	END IF
	NEXT

	FOR x = 1 TO 25
	IF VAL(Ord.Itm(x)) > 0 THEN  '---------------------Post new products
	   GET #1, VAL(Ord.Itm(x)), Pro
	   Pro.Moq = Pro.Moq + Qua(x)
	   Pro.Yoq = Pro.Yoq + Qua(x)
	   PUT #1, VAL(Ord.Itm(x)), Pro
	ELSE
	   EXIT FOR
	END IF
	NEXT
	Sort = 1
	IF edit = 0 GOTO EntOrd
EdtOrd: '====================================================================
	CALL MhDisplayByName(0, 0, "SalesOrder", e)
100 EntryS 2, 75, 6, e, b, Ord.Num: IF e THEN 10 ELSE IF b THEN 100
	IF OrdFind(Ord.Num) = 0 THEN WinMssg "Sales Order not found": GOTO 100
	edit = 1
	OrdDisp
	IF Ord.Inv > "     0" THEN WinMssg "Sorry filled order": GOTO 100
	GOTO 101
NewReg: '====================================================================
	COLOR 15, 4: LOCATE 26, 30: PRINT "New Order Entries Register"
	IF LastOrd = LOF(5) \ LEN(Ord) THEN WinMssg "No new ORDERS to print": GOTO 10
	FromOrd = LastOrd + 1
	GOSUB OrdReg
	LastOrd = x - 1
	GOTO 10
MonReg: '====================================================================
	COLOR 16, 6: LOCATE 39, 33: PRINT " Orders Register - Month ";
	IF EOMord >= LOF(5) \ LEN(Ord) THEN WinMssg "No ORDER this month": GOTO 20
	FromOrd = EOMord + 1
	GOSUB OrdReg
	GOTO 20
OrdReg: '====================================================================
	PageNum = 0: HOrdReg "SALES ORDER REGISTER"
	FOR x = FromOrd TO LOF(5) \ LEN(Ord)
	IF INKEY$ = CHR$(27) THEN EXIT FOR
	GET #5, x, Ord
	GET #3, VAL(Ord.Cus), Cus
	IF LineNum > 59 THEN HOrdReg "SALES ORDER REGISTER"
	LPRINT USING "&  "; Ord.Num; Cus.Typ + Cus.Num; Cus.Nam; Ord.Dat; Ord.Dsh; Ord.Ddl; Ord.Po1; Ord.Po2;
	FOR y = 1 TO 25
	IF Ord.Itm(y) > "  0" THEN
	   GET #1, VAL(Ord.Itm(y)), Pro
	   LPRINT TAB(109);
	   LPRINT USING "  &"; Pro.Typ + Pro.Num; Pro.Nam; Ord.Qty(y)
	   LineNum = LineNum + 1: IF LineNum > 60 THEN HOrdReg "SALES ORDER REGISTER"
	ELSE
	   EXIT FOR
	END IF
	NEXT
	LPRINT : LineNum = LineNum + 1
	NEXT
	RETURN
NewOrd: '====================================================================
	COLOR 15, 4: LOCATE 30, 30: PRINT "Print All New Sales Orders"
	IF LastOrd = LOF(5) \ LEN(Ord) THEN WinMssg "No new ORDERS to print": GOTO 10
	FOR x = LastOrd + 1 TO LOF(5) \ LEN(Ord)
		GET #5, x, Ord
		OrdForm
	NEXT
	LastOrd = LOF(5) \ LEN(Ord)
	GOTO 10
OneOrd: '====================================================================
	CALL MhDisplayByName(0, 0, "SalesOrder", e)
	COLOR 13, 0: LOCATE 2, 50: PRINT "Print"
300 EntryS 2, 75, 6, e, b, Ord.Num: IF e THEN 10 ELSE IF b THEN 300
	IF OrdFind(Ord.Num) = 0 THEN WinMssg "Sales Order not found": GOTO 300
	OrdDisp
	IF Confirm THEN OrdForm
	GOTO 10
OrdSum: '====================================================================
	COLOR 16, 6: LOCATE 31, 33: PRINT " Open Orders - Summary  ";
	CALL OrdOpen(0, "Summary "): GOTO 20
OrdDet: '===================================================================
	COLOR 16, 6: LOCATE 33, 33: PRINT " Open Orders - Detailed ";
	CALL OrdOpen(1, "Detailed"): GOTO 20
OpnOrd: '====================================================================
	COLOR 16, 6: LOCATE 35, 33: PRINT " Open Orders - Register ";
	PageNum = 0: HOrdReg "OPEN ORDERS REGISTER"
	FOR x = 1 TO LOF(5) \ LEN(Ord)
	GET #5, x, Ord
	IF Ord.Inv < "0     " THEN
	   IF INKEY$ = CHR$(27) THEN EXIT FOR
	   GET #5, x, Ord
	   GET #3, VAL(Ord.Cus), Cus
	   IF LineNum > 59 THEN HOrdReg "OPEN ORDERS REGISTER"
	   LPRINT USING "&  "; Ord.Num; Cus.Typ + Cus.Num; Cus.Nam; Ord.Dat; Ord.Dsh; Ord.Ddl; Ord.Po1; Ord.Po2;
	   FOR y = 1 TO 25
	   IF Ord.Itm(y) > "  0" THEN
		  GET #1, VAL(Ord.Itm(y)), Pro
		  LPRINT TAB(109);
		  LPRINT USING "  &"; Pro.Typ + Pro.Num; Pro.Nam; Ord.Qty(y)
		  LineNum = LineNum + 1: IF LineNum > 60 THEN HOrdReg "OPEN ORDERS REGISTER"
	   ELSE
		  EXIT FOR
	   END IF
	   NEXT
	   LPRINT : LineNum = LineNum + 1
	END IF
	NEXT
	GOTO 20
OrdDat: '====================================================================
	COLOR 16, 6: LOCATE 37, 33: PRINT " Open Orders - by Date  ";
	CALL OrdDate: GOTO 20
Products: '==================================================================
	CALL Products
	GOTO 10
Customer: '==================================================================
	CALL Customer
	GOTO 10
eMonth: '======================================================================
	f$ = ""
	LOCATE 43, 20: PRINT " Type yes if you wish to close the month "
800 EntryU 43, 26, 3, e, b, f$: IF b THEN 800 ELSE IF e THEN 10
	IF f$ = "YES" THEN
	   IF EOMord >= LOF(5) \ LEN(Ord) THEN
		  WinMssg "No ORDERS this month"
	   ELSE
		  FromOrd = EOMord + 1
		  GOSUB OrdReg
		  EOMord = LOF(5) \ LEN(Ord)
		  FOR x = 1 TO LOF(1) \ LEN(Pro) 'clear months orders
			  GET #1, x, Pro
			  Pro.Moq = 0
			  PUT #1, x, Pro
		  NEXT
	   END IF
	END IF
	GOTO 10
eYear: '=======================================================================
	f$ = ""
	LOCATE 43, 20: PRINT " Type yes if you wish to close the year  "
900 EntryU 43, 26, 3, e, b, f$: IF b THEN 900 ELSE IF e THEN 10
	IF f$ = "YES" THEN
	   IF EOYord >= LOF(5) \ LEN(Ord) THEN
		  WinMssg "No ORDERS this year"
	   ELSE
		  FromOrd = EOYord + 1
		  GOSUB OrdReg
		  EOYord = LOF(5) \ LEN(Ord)
		  FOR x = 1 TO LOF(1) \ LEN(Pro) 'clear months orders
			  GET #1, x, Pro
			  Pro.Moq = 0
			  Pro.Yoq = 0
			  PUT #1, x, Pro
		  NEXT
	   END IF
	END IF
	GOTO 10
Errors: '====================================================================
	WinMssg "Error:" + STR$(ERR) + "  Line:" + STR$(ERL)
Terminate: '=================================================================
	CLOSE : OPEN "Orders.NUM" FOR OUTPUT AS #1
	WRITE #1, OrdNum, LastOrd, EOMord, EOYord
	CLOSE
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

DEFINT A-B, D-Z
SUB CusOrdr (n$, f, e)
   f = 0: e = 0
   b = 1: T = LOF(7) \ LEN(Onx)
   DO UNTIL (T < b)
	  m = (T + b) \ 2: GET #7, m, Onx
	  IF n$ > Onx.Cus THEN b = m + 1 ELSE T = m - 1
   LOOP
   DO WHILE n$ > Onx.Cus AND NOT EOF(7)
	  GET #7, , Onx
   LOOP
   IF n$ = Onx.Cus THEN
	  f = LOC(7): e = f
	  DO WHILE NOT EOF(7)
		 GET #7, , Onx
		 IF n$ = Onx.Cus THEN e = LOC(7) ELSE EXIT DO
	  LOOP
   END IF
END SUB

DEFSNG A-Z
SUB Heading ()
	 LPRINT CHR$(12); CHR$(27); "@";
	 WIDTH "LPT1:", 255: LPRINT CHR$(27); "M"
	 PageNum = PageNum + 1: LineNum = 13
	 LPRINT "Date: "; DATE$; TAB(61); "      PROCESSED FOODS CORPORATION     "; TAB(153); "Page: "; PageNum
	 LPRINT "Time: "; TIME$; TAB(61); "707 Willow Avenue, Knoxville, TN 37915"
	 LPRINT :         LPRINT TAB(61); "             SALES ORDERS             "
END SUB

SUB HitKey (f$)
	DO: f$ = INKEY$: TimeDate: LOOP WHILE f$ = ""
END SUB

SUB HOrdOpn (h$)
	Heading
	LPRINT TAB(70); "OPEN ORDERS - "; h$
	LPRINT
	LPRINT "                                            Qty      Order                Required    Required     Purchase      Purchase    Cus  "
	LPRINT "Code    Product                           Ordered    Number  Order Date  Ship  Date  Dlvr. Date  Order Number  Order Number  Num  Customer "
	LPRINT "=====   ==============================   =========   ======  ==========  ==========  ==========  ============  ============  ===  ================================="
END SUB

SUB HOrdReg (T$)
	Heading
	LPRINT TAB(70); T$
	LPRINT
	LPRINT
	LPRINT "Order   Cus                                              Required    Required     Purchase      Purchase                                                       "
	LPRINT "Number  Num   Customer                      Order Date  Ship. Date  Dlvr. Date  Order Number  Order Number    Code   Product                          Quantity "
	LPRINT "======  ====  ============================  ==========  ==========  ==========  ============  ============    =====  ==============================  =========="
END SUB

SUB KeyHit (f$)
	DO: f$ = INKEY$: LOOP WHILE f$ = ""
	f$ = UCASE$(f$)
END SUB

SUB OpenFiles ()
	CLOSE
	IF Sort THEN Sort = 0: OrdSort
	OPEN "..\IN\Products.MAS" FOR RANDOM AS #1 LEN = LEN(Pro)
	OPEN "..\IN\Products.INX" FOR RANDOM AS #2 LEN = LEN(Pnx)
	OPEN "..\AR\Customer.MAS" FOR RANDOM AS #3 LEN = LEN(Cus)
	OPEN "..\AR\Customer.INX" FOR RANDOM AS #4 LEN = LEN(Cnx)
	OPEN "..\OE\Orders  .MAS" FOR RANDOM AS #5 LEN = LEN(Ord)
	OPEN "..\OE\Orders  .INX" FOR RANDOM AS #6 LEN = LEN(Onx)
	OPEN "..\OE\Orders  .CUS" FOR RANDOM AS #7 LEN = LEN(Onx)
	OPEN "..\OE\Orders  .OPN" FOR RANDOM AS #10 LEN = LEN(Opn)
END SUB

SUB OrdCust ()
	COLOR 11, 1
	LOCATE 7, 5: PRINT Cus.Num
	LOCATE 11
	LOCATE , 3:  PRINT Cus.Nam
	LOCATE , 3:  PRINT Cus.Add
	LOCATE , 3:  PRINT Cus.Str
	LOCATE , 3:  PRINT Cus.Cty; " "; Cus.Sta; " "; Cus.Zip
	LOCATE 11
	LOCATE , 42: PRINT Cus.Sco
	LOCATE , 42: PRINT Cus.Sad
	LOCATE , 42: PRINT Cus.SSr
	LOCATE , 42: PRINT Cus.SCt; " "; Cus.SSt; " "; Cus.SZi
END SUB

DEFINT A-C, E-Z
DEFDBL D
SUB OrdDate ()
	CLOSE : OPEN "Orders.OPN" FOR OUTPUT AS #1
	OpenFiles
	FOR x = 1 TO LOF(5) \ LEN(Ord)
	GET #5, x, Ord
	IF Ord.Inv < "0     " THEN
	   IF INKEY$ = CHR$(27) THEN EXIT SUB
	   FOR y = 1 TO 24
	   IF Ord.Itm(y) > "  0" THEN
		  GET #1, VAL(Ord.Itm(y)), Pro
		  Opn.Typ = Pro.Typ
		  Opn.Cus = Ord.Cus
		  Opn.Dat = RIGHT$(Ord.Dsh, 4) + LEFT$(Ord.Dsh, 2) + MID$(Ord.Dsh, 4, 2)
		  Opn.Itm = Ord.Itm(y)
		  Opn.Qty = Ord.Qty(y)
		  Opn.Num = x
		  PUT #10, , Opn
	   ELSE EXIT FOR
	   END IF
	   NEXT
	END IF
	NEXT
	IF LOC(10) = 0 THEN WinMssg "No open orders": EXIT SUB
	CLOSE
	SHELL "SortF Orders.OPN Orders /L27 /+9,10 /+1,8 /Q"
	KILL "Orders.OPN"
	NAME "Orders" AS "Orders.OPN"
	OpenFiles

	PageNum = 0: HOrdOpn "by Shipping Date"
	GET #10, 1, Opn: p$ = Opn.Dat
	GET #1, VAL(Opn.Itm), Pro

	FOR x = 1 TO LOF(10) \ LEN(Opn)
	IF INKEY$ = CHR$(27) THEN EXIT FOR
	GET #10, x, Opn
	IF p$ <> Opn.Dat THEN GOSUB 420
	IF v$ <> Opn.Itm THEN GOSUB 420
	GET #1, VAL(Opn.Itm), Pro
	GET #5, Opn.Num, Ord
	GET #3, VAL(Ord.Cus), Cus
	LineNum = LineNum + 1: IF LineNum > 60 THEN HOrdOpn "by Shipping Date"
	LPRINT USING "&   "; Pro.Typ + Pro.Num; Pro.Nam; Opn.Qty;
	LPRINT USING "&  "; Ord.Num; Ord.Dat; Ord.Dsh; Ord.Ddl; Ord.Po1; Ord.Po2; Ord.Cus; Cus.Nam
	D1 = D1 + VAL(Opn.Qty)
	NEXT

	GOSUB 420
	LPRINT
	LPRINT TAB(42);
	LPRINT USING "######.## "; D2
	EXIT SUB

420 LPRINT : LPRINT TAB(42);
	LPRINT USING "######.## "; D1
	LPRINT : LineNum = LineNum + 3
	D2 = D2 + D1: D1 = 0
	p$ = Opn.Dat
	v$ = Opn.Itm
	RETURN
END SUB

DEFINT D
SUB OrdDisp ()
	ERASE oNm, Qua, oQu
	GET #5, Onx.Num, Ord
	GET #3, VAL(Ord.Cus), Cus
	OrdCust
	COLOR 14, 0
	LOCATE 6, 14:  PRINT Ord.Po1
	LOCATE 7, 14:  PRINT Ord.Po2
	LOCATE 7, 31:  PRINT Ord.Dat
	LOCATE 7, 49:  PRINT Ord.Dsh
	LOCATE 7, 66:  PRINT Ord.Ddl
	LOCATE 16, 16: PRINT Ord.In1
	LOCATE 17, 16: PRINT Ord.In2
	LOCATE 18, 16: PRINT Ord.In3
	FOR x = 1 TO 25
	oNm(x) = Ord.Itm(x)
	LOCATE x + 23
	IF oNm(x) > "  0" THEN
	   GET #1, VAL(oNm(x)), Pro
	   oQu(x) = VAL(Ord.Qty(x)) * VAL(Pro.Fra) * 100
	   LOCATE , 5:  PRINT Pro.Typ;
	   LOCATE , 7:  PRINT Pro.Num;
	   LOCATE , 15: PRINT Pro.Nam;
	   LOCATE , 51: PRINT Pro.Fra; " "; Pro.Mes; "/"; Pro.Con;
	   LOCATE , 70: PRINT Ord.Qty(x)
	ELSE
	   COLOR 13, 0: LOCATE , 5
	   PRINT "        ³                                   ³                 ³           "
	END IF
	NEXT
END SUB

FUNCTION OrdFind (f$)
   b = 1: T = LOF(6) \ LEN(Onx)
   DO UNTIL (T < b)
	  m = (T + b) \ 2: GET #6, m, Onx
	  IF f$ = Onx.Seq THEN OrdFind = 1: EXIT DO
	  IF f$ > Onx.Seq THEN b = m + 1 ELSE T = m - 1
   LOOP
END FUNCTION

SUB OrdForm ()
	LPRINT CHR$(27); "@";
	WIDTH "LPT1:", 255
	GET #3, VAL(Ord.Cus), Cus
	LPRINT TAB(95); CHR$(27); "W"; "1"; CHR$(27); "w"; "1"; Ord.Num
	LPRINT CHR$(27); "W"; "0"; CHR$(27); "w"; "0";
	LPRINT
	LPRINT
	LPRINT
	LPRINT
	LPRINT
	LPRINT TAB(4); Cus.Nam; TAB(43); Cus.Sco
	LPRINT TAB(4); Cus.Add; TAB(43); Cus.Sad
	LPRINT TAB(4); Cus.Str; TAB(43); Cus.SSr
	LPRINT TAB(4); Cus.Cty; " "; Cus.Sta; " "; Cus.Zip; TAB(43); Cus.SCt; " "; Cus.SSt; " "; Cus.SZi
	LPRINT
	LPRINT
	LPRINT TAB(6); LEFT$(Cus.Nam, 1); Cus.Typ; Cus.Num; TAB(22); Ord.Po1; TAB(47); Ord.Dat; TAB(69); Ord.Dsh; ; TAB(91); Ord.Ddl
	LPRINT TAB(22); Ord.Po2
	LPRINT
	LPRINT TAB(22); Ord.In1
	LPRINT TAB(22); Ord.In2
	LPRINT TAB(22); Ord.In3
	LPRINT
	LPRINT

	FOR x = 1 TO 25
	IF Ord.Itm(x) > "  0" THEN
	   GET #1, VAL(Ord.Itm(x)), Pro
	   LPRINT CHR$(15); Ord.Qty(x); CHR$(18); TAB(20); Pro.Typ; Pro.Num; TAB(30); Pro.Nam
	ELSE
	   LPRINT
	END IF
	NEXT
	LPRINT
	LPRINT
	LPRINT
	LPRINT
	LPRINT
	LPRINT
END SUB

DEFDBL D
SUB OrdOpen (w, h$)
	CLOSE : OPEN "Orders.OPN" FOR OUTPUT AS #1
	OpenFiles
	FOR x = 1 TO LOF(5) \ LEN(Ord)
	GET #5, x, Ord
	IF Ord.Inv < "0     " THEN
	   IF INKEY$ = CHR$(27) THEN EXIT SUB
	   FOR y = 1 TO 24
	   IF Ord.Itm(y) > "  0" THEN
		  GET #1, VAL(Ord.Itm(y)), Pro
		  Opn.Typ = Pro.Typ
		  Opn.Cus = Ord.Cus
		  Opn.Dat = Ord.Dat
		  Opn.Itm = Ord.Itm(y)
		  Opn.Qty = Ord.Qty(y)
		  Opn.Num = x
		  PUT #10, , Opn
	   ELSE EXIT FOR
	   END IF
	   NEXT
	END IF
	NEXT
	IF LOC(10) = 0 THEN WinMssg "No open orders": EXIT SUB
	CLOSE
	SHELL "SortF Orders.OPN Orders /L27 /+1,18 /Q"
	KILL "Orders.OPN"
	NAME "Orders" AS "Orders.OPN"
	OpenFiles

	PageNum = 0: HOrdOpn h$
	GET #10, 1, Opn: p$ = Opn.Itm
	GET #1, VAL(Opn.Itm), Pro

	FOR x = 1 TO LOF(10) \ LEN(Opn)
	IF INKEY$ = CHR$(27) THEN EXIT FOR
	GET #10, x, Opn
	IF p$ <> Opn.Itm THEN GOSUB 410
	GET #1, VAL(Opn.Itm), Pro
	IF w THEN
	   GET #5, Opn.Num, Ord
	   GET #3, VAL(Ord.Cus), Cus
	   LineNum = LineNum + 1: IF LineNum > 60 THEN HOrdOpn h$
	   LPRINT USING "&   "; Pro.Typ + Pro.Num; Pro.Nam; Opn.Qty;
	   LPRINT USING "&  "; Ord.Num; Ord.Dat; Ord.Dsh; Ord.Ddl; Ord.Po1; Ord.Po2; Ord.Cus; Cus.Nam
	END IF
	D1 = D1 + VAL(Opn.Qty)
	NEXT

	GOSUB 410
	IF w = 0 THEN LPRINT
	LPRINT TAB(42);
	LPRINT USING "######.## "; D2
	EXIT SUB

410 IF w THEN
	   LPRINT : LineNum = LineNum + 3
	ELSE
	   LPRINT Pro.Typ + Pro.Num; "   "; Pro.Nam;
	   LineNum = LineNum + 1
	END IF
	LPRINT TAB(42);
	LPRINT USING "######.## "; D1
	IF w THEN LPRINT
	D2 = D2 + D1: D1 = 0
	p$ = Opn.Itm
	RETURN
END SUB

DEFSNG A-Z
SUB OrdSort ()
	SHELL "SortF ..\OE\Orders.INX ..\OE\Orders.CUS /L17 /+7,3 /+10,6 /Q"
END SUB

SUB TimeDate ()
 COLOR 13, 0
 LOCATE 19, 22, 0: PRINT " "; DATE$; " "
 T$ = " " + LEFT$(TIME$, 2)
 IF TIME$ > "11:59:59" THEN f$ = "pm " ELSE f$ = "am "
 IF TIME$ > "12:59:59" THEN T$ = " " + STR$(VAL(T$) - 12)
 LOCATE 19, 47: PRINT T$; MID$(TIME$, 3, 6) + f$
END SUB

DEFINT A-Z
FUNCTION WinCust ()
	PCOPY 0, 1: CALL MhDisplayByName(0, 0, "CusWindow", e)
	n = 1: r = 7: Bot = 1: Top = LOF(4) \ LEN(Cnx)
	GOSUB C2
C1: GET #4, n, Cnx
	COLOR 7, 0: LOCATE r, 16: PRINT USING "&³&"; Cnx.Cod; Cnx.Nam
	KeyHit n$
	COLOR 4, 7: LOCATE r, 16: PRINT USING "&³&"; Cnx.Cod; Cnx.Nam
	SELECT CASE n$
	CASE CHR$(13)
		 Ord.Cus = Cnx.Cod
		 PCOPY 1, 0
		 EXIT FUNCTION
	CASE CHR$(0) + "P", CHR$(0) + "M" 'Dn
		 IF n + 1 > Top GOTO C1 ELSE n = n + 1
		 IF r + 1 > 20 THEN CALL scroll(16, 7, 47, 20, 1) ELSE r = r + 1
	CASE CHR$(0) + "H", CHR$(0) + "K" 'Up
		 IF n - 1 < 1 GOTO C1 ELSE n = n - 1
		 IF r - 1 < 7 THEN CALL BkScroll(16, 7, 47, 20, 1) ELSE r = r - 1
	CASE CHR$(0) + "I" 'PgUp
		 Bot = n - r - 7: IF Bot < 1 THEN Bot = 1
		 GOSUB C2: n = Bot + r - 7
	CASE CHR$(0) + "Q" 'PgDn
		 Bot = 21 - r + n
		 IF Bot > Top - 13 THEN Bot = Top - 13: n = Top - 20 + r ELSE n = n + 14
		 GOSUB C2
	CASE CHR$(0) + "G" 'Home
		 Bot = 1: GOSUB C2
		 n = r - 6
	CASE CHR$(0) + "O" 'End
		 Bot = Top - 13: GOSUB C2
		 n = Top - 20 + r
	CASE ELSE
		 PCOPY 1, 0
		 WinCust = 1
		 EXIT FUNCTION
	END SELECT
	GOTO C1
 
C2: COLOR 4, 7: LOCATE 7
	FOR x = Bot TO Top: GET #4, x, Cnx
	LOCATE , 16: PRINT USING "&³&"; Cnx.Cod; Cnx.Nam
	IF CSRLIN > 20 THEN EXIT FOR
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
	PCOPY 0, 1: CALL MhDisplayByName(0, 0, "ProWindow", e)
	Bot = 1: Top = LOF(2) \ LEN(Pnx)
	n = 1: r = 17
	GOSUB T2
T1: GET #2, n, Pnx
	COLOR 15, 4: LOCATE r, 21: PRINT USING "&³###³&"; Pnx.Typ; Pnx.Num; Pnx.Nam
	KeyHit n$
	COLOR 0, 7: LOCATE r, 21: PRINT USING "&³###³&"; Pnx.Typ; Pnx.Num; Pnx.Nam
	SELECT CASE n$
	CASE CHR$(13)
		 GET #1, Pnx.Num, Pro
		 IF Pro.Nam < "!" GOTO T1
		 PCOPY 1, 0
		 EXIT FUNCTION
	CASE CHR$(0) + "P" 'Dn
		 IF n + 1 > Top GOTO T1 ELSE n = n + 1
		 IF r + 1 > 30 THEN CALL scroll(21, 17, 59, 30, 1) ELSE r = r + 1
	CASE CHR$(0) + "H" 'Up
		 IF n - 1 < 1 GOTO T1 ELSE n = n - 1
		 IF r - 1 < 17 THEN CALL BkScroll(21, 17, 59, 30, 1) ELSE r = r - 1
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

T2: COLOR 0, 7: LOCATE 17
	FOR x = Bot TO Top: GET #2, x, Pnx
	LOCATE , 21: PRINT USING "&³###³&"; Pnx.Typ; Pnx.Num; Pnx.Nam
	IF CSRLIN > 30 THEN EXIT FOR
	NEXT
	RETURN
END FUNCTION

