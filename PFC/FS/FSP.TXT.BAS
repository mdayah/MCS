DEFINT A-Z
DEFDBL T
DEFLNG L
DEFCUR C
DECLARE SUB HitKey (f$)
DECLARE SUB Heading ()
DECLARE SUB HIncome ()
DECLARE SUB HSheet ()
DECLARE SUB HTrial ()
DECLARE SUB TimeDate ()
DECLARE SUB KeyHit (f$)
DECLARE SUB WinMssg (f$)
DECLARE SUB BalLine (L1, L2)
DECLARE SUB IncLine (L1, L2, L3, L4)
DECLARE SUB Picture (x, y, s, f$)
DECLARE SUB EntryU (r, m, s, e, b, f$)

TYPE Accounts
    Num AS STRING * 2
    Nam AS STRING * 27
    Typ AS STRING * 1: Crd AS STRING * 2
    Mbb AS LONG: Mdb AS LONG: Mcr AS LONG
    Ybb AS LONG: Ydb AS LONG: Ycr AS LONG
    Fil AS STRING * 1
END TYPE

    DIM Acc AS Accounts
   
    DIM SHARED LineNum AS INTEGER
    DIM SHARED PageNum AS INTEGER
    DIM SHARED Segment AS INTEGER


'    GOSUB OpenFiles
'    GET #1, 38, Acc
'    Acc.Mbb = -32375904
'    PUT #1, 38, Acc
'    CLOSE
'    STOP



    ON ERROR GOTO Errors
    DEF SEG = 0
    IF (PEEK(&H410) AND &H30) <> &H30 THEN Segment = &HB800 ELSE Segment = &HB000
    DEF SEG
    KEY 1, "1": KEY 2, "2": KEY 3, "3": KEY 4, "4": KEY 5, "5"
    KEY 6, "6": KEY 7, "7": KEY 8, "8": KEY 9, "9": KEY 10, "0"
    CLS
Menu: 'ออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออÛ
10  CLOSE : DEF SEG = Segment: BLOAD "Screen.MNU", 0: DEF SEG
    HitKey f$: GOSUB OpenFiles
    IF f$ = CHR$(27) OR f$ = "0" GOTO Terminate
    Choice = VAL(f$)
    ON Choice GOSUB Trial, Income, Sheet, 10, EdIncome, EdSheet, 10, eMonth, eYear
    GOTO 10

Totals: 'ออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออÛ
    LM01 = 0: LM02 = 0: LM03 = 0: LM04 = 0: LM05 = 0
    LY01 = 0: LY02 = 0: LY03 = 0: LY04 = 0: LY05 = 0
    FOR x = 1 TO 99
    GET #1, x, Acc
    SELECT CASE Acc.Typ
    CASE "1" '--------------------------------total assets
       LM01 = LM01 + Acc.Mbb + Acc.Mdb - Acc.Mcr
       LY01 = LY01 + Acc.Ybb + Acc.Ydb - Acc.Ycr
    CASE "2" '--------------------------------total liability
       LM02 = LM02 + Acc.Mcr - Acc.Mdb - Acc.Mbb
       LY02 = LY02 + Acc.Ycr - Acc.Ydb - Acc.Ybb
    CASE "3" '--------------------------------total equity
       LM03 = LM03 + Acc.Mcr - Acc.Mdb - Acc.Mbb
       LY03 = LY03 + Acc.Ycr - Acc.Ydb - Acc.Ybb
    CASE "4" '--------------------------------total revenues
       LM04 = LM04 - Acc.Mbb - Acc.Mdb + Acc.Mcr
       LY04 = LY04 - Acc.Ybb - Acc.Ydb + Acc.Ycr
    CASE "5" '--------------------------------total expenses
       LM05 = LM05 + Acc.Mbb + Acc.Mdb - Acc.Mcr
       LY05 = LY05 + Acc.Ybb + Acc.Ydb - Acc.Ycr
    CASE ELSE
    END SELECT
    NEXT
    RETURN
Trial: 'อออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออÛ
    C1 = 0: C2 = 0: C3 = 0: C4 = 0: C5 = 0: C6 = 0
    LOCATE 12, 31: PRINT "Print Trial Balance."
    PageNum = 0: HTrial
    FOR y = 1 TO 5
    FOR x = 1 TO 99
    GET #1, x, Acc
    IF VAL(Acc.Typ) = y THEN
       LPRINT USING "&  "; Acc.Typ + Acc.Num; Acc.Nam; ""; Acc.Crd; "";
       LPRINT USING "#########,.##-"; Acc.Mbb / 100; Acc.Mdb / 100; Acc.Mcr / 100; (Acc.Mbb + Acc.Mdb - Acc.Mcr) / 100;
       LPRINT "    ";
       LPRINT USING "#########,.##-"; Acc.Ybb / 100; Acc.Ydb / 100; Acc.Ycr / 100; (Acc.Ybb + Acc.Ydb - Acc.Ycr) / 100
       C1 = C1 + Acc.Mbb: C2 = C2 + Acc.Mdb: C3 = C3 + Acc.Mcr
       C4 = C4 + Acc.Ybb: C5 = C5 + Acc.Ydb: C6 = C6 + Acc.Ycr
       LineNum = LineNum + 1: IF LineNum > 60 THEN HTrial
    END IF
    NEXT
    LPRINT : LineNum = LineNum + 1
    NEXT
    LPRINT TAB(43);
    LPRINT USING "#########,.##-"; C1 / 100; C2 / 100; C3 / 100; (C1 + C2 - C3) / 100;
    LPRINT "    ";
    LPRINT USING "#########,.##-"; C4 / 100; C5 / 100; C6 / 100; (C4 + C5 - C6) / 100;
    RETURN
Income: 'ออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออÛ
    '  LM is sales revenue for the month
    '  LY is sales revenue for the year
    '  L3 is net profit for the month
    '  L4 is net profit for the year
    '
    LOCATE 13, 31: PRINT "Print Income Statement."
    L1 = 0: L2 = 0: L3 = 0: L4 = 0
    GET #1, 60, Acc '----------sales revenue
    LM = Acc.Mcr - Acc.Mdb
    LY = Acc.Ycr - Acc.Ydb
    PageNum = 0: HIncome
    CLOSE #2: OPEN "Income.PIC" FOR INPUT AS #2
    WHILE NOT EOF(2)
       INPUT #2, f$, K$
       SELECT CASE f$
       CASE "^" '--------------page break
          HIncome
       CASE "$" '--------------title line
          LPRINT K$
       CASE "_" '--------------title line
          LPRINT CHR$(27); "E"; CHR$(27); "-"; "1";
          LPRINT K$;
          LPRINT CHR$(27); "F"; CHR$(27); "-"; "0"
       CASE "+" '--------------increment
          GET #1, VAL(K$), Acc
          LPRINT Acc.Nam;
          IF Acc.Typ = "4" THEN
             L1 = L1 + (Acc.Mcr - Acc.Mdb)
             L2 = L2 + (Acc.Ycr - Acc.Ydb)
             IncLine LM, LY, Acc.Mcr - Acc.Mdb, Acc.Ycr - Acc.Ydb
          ELSEIF Acc.Typ = "5" THEN
             L1 = L1 + (Acc.Mdb - Acc.Mcr)
             L2 = L2 + (Acc.Ydb - Acc.Ycr)
             IncLine LM, LY, Acc.Mdb - Acc.Mcr, Acc.Ydb - Acc.Ycr
          ELSE
             LOCATE 24, 1: PRINT Acc.Nam; " account Type Error";
          END IF
       CASE "-" '--------------decrement
          GET #1, VAL(K$), Acc
          LPRINT Acc.Nam;
          IF Acc.Typ = "4" THEN
             L1 = L1 - (Acc.Mcr - Acc.Mdb)
             L2 = L2 - (Acc.Ycr - Acc.Ydb)
             IncLine LM, LY, Acc.Mcr - Acc.Mdb, Acc.Ycr - Acc.Ydb
          ELSEIF Acc.Typ = "5" THEN
             L1 = L1 - (Acc.Mdb - Acc.Mcr)
             L2 = L2 - (Acc.Ydb - Acc.Ycr)
             IncLine LM, LY, Acc.Mdb - Acc.Mcr, Acc.Ydb - Acc.Ycr
          ELSE
             LOCATE 24, 1: PRINT Acc.Nam; " Account Type Error";
          END IF
       CASE "/" '--------------sub total+
          LPRINT K$;
          IncLine LM, LY, L1, L2
          L3 = L3 + L1: L4 = L4 + L2: L1 = 0: L2 = 0
       CASE "\" '--------------sub total-
          LPRINT K$;
          IncLine LM, LY, L1, L2
          L3 = L3 - L1: L4 = L4 - L2: L1 = 0: L2 = 0
       CASE "*" '--------------grand total
          LPRINT K$;
          IncLine LM, LY, L3, L4
       CASE ELSE '-------------code error
          LOCATE 24, 1: PRINT "Error Income Statement Picture";
       END SELECT
    WEND
    RETURN
Sheet: 'อออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออÛ
    LOCATE 14, 31: PRINT "Print Balance Sheet."
    GOSUB Totals
    L1 = 0: L2 = 0: L3 = 0: L4 = 0
    PageNum = 0: HSheet
    CLOSE #2: OPEN "Sheet.PIC" FOR INPUT AS #2
    WHILE NOT EOF(2)
       INPUT #2, f$, K$
       SELECT CASE f$
       CASE "^" '--------------page break
          HSheet
       CASE "$" '--------------title line
          LPRINT K$
       CASE "_" '--------------title line
          LPRINT CHR$(27); "E"; CHR$(27); "-"; "1";
          LPRINT K$;
          LPRINT CHR$(27); "F"; CHR$(27); "-"; "0"
       CASE "+" '--------------increment
          GET #1, VAL(K$), Acc
          LPRINT Acc.Nam;
          SELECT CASE Acc.Typ
          CASE "1"
             L1 = L1 + (Acc.Ybb + Acc.Ydb - Acc.Ycr)
             BalLine LY01, Acc.Ybb + Acc.Ydb - Acc.Ycr
          CASE "2"
             L1 = L1 + (Acc.Ycr - Acc.Ydb - Acc.Ybb)
             BalLine LY02 + LY03, Acc.Ycr - Acc.Ydb - Acc.Ybb
          CASE "3"
             SELECT CASE Acc.Num
             CASE "38" '----------AAA account
                L1 = L1 + (Acc.Mcr - Acc.Mdb - Acc.Mbb)
                BalLine LY02 + LY03, (Acc.Mcr - Acc.Mdb - Acc.Mbb)
             CASE "39" '----------P/L account
                L1 = L1 + LM04 - LM05
                BalLine LY02 + LY03, LM04 - LM05
             CASE ELSE
                L1 = L1 + (Acc.Ycr - Acc.Ydb - Acc.Ybb)
                BalLine LY02 + LY03, Acc.Ycr - Acc.Ydb - Acc.Ybb
             END SELECT
          CASE ELSE
             LOCATE 24, 1: PRINT Acc.Nam; " - Account Type Error ";
          END SELECT
       CASE "-"
          GET #1, VAL(K$), Acc
          LPRINT Acc.Nam;
          SELECT CASE Acc.Typ
          CASE "1"
             L1 = L1 - (Acc.Ybb + Acc.Ydb - Acc.Ycr)
             BalLine LY01, Acc.Ybb + Acc.Ydb - Acc.Ycr
          CASE "2"
             L1 = L1 - (Acc.Ycr - Acc.Ydb - Acc.Ybb)
             BalLine LY02 + LY03, Acc.Ycr - Acc.Ydb - Acc.Ybb
          CASE "3"
             L1 = L1 - (Acc.Ycr - Acc.Ydb - Acc.Ybb)
             BalLine LY02 + LY03, Acc.Ycr - Acc.Ydb - Acc.Ybb
          CASE ELSE
             LOCATE 24, 1: PRINT Acc.Nam; " - Account Type Error";
          END SELECT
       CASE "/"
          LPRINT K$;
          SELECT CASE Acc.Typ
          CASE "1"
             BalLine LY01, L1
             L2 = L2 + L1: L1 = 0
          CASE "2", "3"
             BalLine LY02 + LY03, L1
             L2 = L2 + L1: L1 = 0
          CASE ELSE
          END SELECT
       CASE "*"
          LPRINT K$;
          SELECT CASE Acc.Typ
          CASE "1"
             BalLine LY01, L2
             L1 = 0: L2 = 0
          CASE "2", "3"
             BalLine LY02 + LY03 + LY04 - LY05, L2
             L1 = 0: L2 = 0
          CASE ELSE
          END SELECT
       CASE ELSE
          LOCATE 24, 1: PRINT "Error Balance Sheet Picture";
       END SELECT
    WEND
    RETURN
EdSheet: 'อออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออÛ
    CLS
    SHELL "EDIT Sheet.PIC"
    RETURN
EdIncome: 'ออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออÛ
    CLS
    SHELL "EDIT Income.PIC"
    RETURN
eMonth: 'อออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออÛ
    Post$ = ""
    LOCATE 23, 21: PRINT "Type yes if you want to close the MONTH."
    EntryU 23, 26, 3, e, b, Post$: IF e OR b THEN RETURN
    IF Post$ = "YES" THEN
       GOSUB Trial
       GOSUB Income
       GOSUB Sheet

       GET #1, 38, Acc '----------------post AAA ACCOUNT
       Acc.Mcr = Acc.Mcr + LM04 - LM05
       PUT #1, 38, Acc
      
       FOR x = 1 TO 99
       GET #1, x, Acc
       SELECT CASE Acc.Typ
       CASE "1", "2", "3"
            Acc.Mbb = Acc.Mbb + Acc.Mdb - Acc.Mcr
            Acc.Mdb = 0: Acc.Mcr = 0
            PUT #1, x, Acc
       CASE "4", "5"
            Acc.Mdb = 0: Acc.Mcr = 0
            PUT #1, x, Acc
       CASE ELSE
       END SELECT
       NEXT
    END IF
    RETURN
eYear: 'ออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออÛ
    Post$ = ""
    LOCATE 23, 21: PRINT " Type yes if you want to close the YEAR "
    LOCATE 24, 21: PRINT "   Remember to close the MONTH first    ";
    EntryU 23, 27, 3, e, b, Post$: IF e OR b THEN RETURN
    IF Post$ = "YES" THEN
       GOSUB Trial
       GOSUB Income
       GOSUB Sheet
     
       FOR x = 1 TO 99
       GET #1, x, Acc
       SELECT CASE Acc.Typ
       CASE "1", "2", "3"
            Acc.Ybb = Acc.Ybb + Acc.Ydb - Acc.Ycr
            Acc.Ydb = 0: Acc.Ycr = 0
            PUT #1, x, Acc
       CASE "4", "5"
            Acc.Ydb = 0: Acc.Ycr = 0
            PUT #1, x, Acc
       CASE ELSE
       END SELECT
       NEXT
    END IF
    RETURN
    
OpenFiles: 'อออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออÛ
    OPEN "..\AP\Accounts.DTA" FOR RANDOM AS #1 LEN = LEN(Acc)
    RETURN
Errors: 'ออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออÛ
    WinMssg "Error:" + STR$(ERR) + " Line:" + STR$(ERL)
    f$ = INPUT$(1)
Terminate: 'อออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออÛ
    CLOSE
    END

DEFLNG M, Y
DEFSNG A-L, N-X, Z
SUB BalLine (m, y)
    LPRINT USING "   ##########,.##"; y / 100; : LPRINT TAB(73);
    IF m = 0 THEN LPRINT "        0" ELSE LPRINT USING "   ###.##"; y / m * 100
END SUB

DEFINT A-Z
SUB Heading ()
     LPRINT CHR$(12); CHR$(27); "@"; : WIDTH "LPT1:", 255
     LPRINT CHR$(27); "M";
     PageNum = PageNum + 1: LineNum = 13
     LPRINT "Date: "; DATE$; TAB(61); "     PROCESSED FOODS CORPORATION      "; TAB(153); "Page:"; PageNum
     LPRINT "Time: "; TIME$; TAB(61); "707 Willow Avenue, Knoxville, TN 37915"
     LPRINT :         LPRINT TAB(61); "         FINANCIAL STATEMENTS         "
     LPRINT
END SUB

DEFSNG A-Z
SUB HIncome ()
    LPRINT CHR$(12); CHR$(27); "@";
    WIDTH "LPT1:", 255
    LPRINT CHR$(27); "x"; "1";       'letter quality
    LPRINT CHR$(27); "k"; "3";
    PageNum = PageNum + 1: LineNum = 13
    LPRINT "Date: "; DATE$; TAB(22); "     PROCESSED FOODS CORPORATION      "; TAB(74); "Page:"; PageNum
    LPRINT "Time: "; TIME$; TAB(22); "707 Willow Avenue, Knoxville, TN 37915"
    LPRINT :         LPRINT TAB(22); "           INCOME STATEMENT           "
    LPRINT TAB(36); DATE$: LPRINT : LPRINT
    LPRINT "                              MONTH-TO-DATE   PERCENT     YEAR-TO-DATE   PERCENT"
    LPRINT "                             ===============  =======    ==============  ======="
END SUB

SUB HitKey (f$)
    DO: f$ = INKEY$: LOOP WHILE f$ <> ""
    DO: f$ = INKEY$: TimeDate: LOOP WHILE f$ = ""
END SUB

SUB HSheet ()
    LPRINT CHR$(12); CHR$(27); "@";  'reset printer
    WIDTH "LPT1:", 255
    LPRINT CHR$(27); "x"; "1";       'letter quality
    LPRINT CHR$(27); "k"; "3";
    PageNum = PageNum + 1: LineNum = 13
    LPRINT "Date: "; DATE$; TAB(22); "     PROCESSED FOODS CORPORATION      "; TAB(74); "Page:"; PageNum
    LPRINT "Time: "; TIME$; TAB(22); "707 Willow Avenue, Knoxville, TN 37915"
    LPRINT :         LPRINT TAB(22); "            BALANCE SHEET             "
    LPRINT TAB(36); DATE$:
    LPRINT
END SUB

SUB HTrial ()
    Heading
    LPRINT : LPRINT TAB(72); "TRIAL  BALANCE"
    LPRINT TAB(74); DATE$
    LPRINT : LPRINT
    LPRINT "                                            ===================== M O N T H ======================      ====================== Y E A R ======================="
    LPRINT "NUM         DESCRIPTION           TYPE      BEG. BALANCE     DEBITS        CREDITS    END. BALANCE      BEG. BALANCE     DEBITS        CREDITS    END. BALANCE"
    LPRINT "===  ==========================  ======     ============  ============  ============  ============      ============  ============  ============  ============"
END SUB

DEFLNG M, S, Y
SUB IncLine (SM, SY, m, y)
    LPRINT USING "   ##########,.##"; m / 100;
    IF SM = 0 OR m = 0 THEN LPRINT "        0  ";  ELSE LPRINT USING "   ###.##  "; m / SM * 100;
    LPRINT USING " ###########,.##"; y / 100;
    IF SY = 0 OR y = 0 THEN LPRINT "        0" ELSE LPRINT USING "   ###.##"; y / SY * 100
END SUB

DEFSNG M, S, Y
SUB KeyHit (f$)
'    DO: f$ = INKEY$: LOOP WHILE f$ <> ""
    DO: f$ = INKEY$: LOOP WHILE f$ = "": f$ = UCASE$(f$)
END SUB

SUB TimeDate ()
 COLOR 0, 6
 LOCATE 10, 23, 0: PRINT DATE$
 LOCATE 10, 49: PRINT " "; TIME$; " ";
END SUB

DEFINT S
SUB WinMssg (f$)
    PCOPY 0, 1
    SCREEN , , 1, 1
    s = LEN(f$): COLOR 15, 2: LOCATE 10
    LOCATE , 40: PRINT " ษอ"; STRING$(s, "อ"); "อป "
    LOCATE , 40: PRINT " บ "; f$; " บ "
    LOCATE , 40: PRINT " ศอ"; STRING$(s, "อ"); "อผ "
    COLOR 10, 0: LOCATE 11
    LOCATE , 39: PRINT "Û"
    LOCATE , 39: PRINT "Û"
    LOCATE , 39: PRINT STRING$(s + 5, "฿")
    BEEP
    KeyHit f$
    SCREEN , , 0, 0
END SUB

