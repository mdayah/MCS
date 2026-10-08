DEFINT A-Z: DEFLNG L: DEFDBL T
DECLARE SUB Display ()
DECLARE SUB TimeDate ()
DECLARE SUB Heading ()
DECLARE SUB HSummary ()
DECLARE SUB HJournal ()
DECLARE SUB WinMsg (f$)
DECLARE SUB WinAcc (f$)
DECLARE SUB KeyHit (f$)
DECLARE SUB HitKey (f$)
DECLARE SUB Picture (r, c, s, f$)
DECLARE SUB EntryD (r, c, e, b, f$)
DECLARE SUB EntryS (r, c, s, e, b, f$)
DECLARE SUB EntryN (r, c, s, D, e, b, f$)

'$INCLUDE: '..\BI\Accounts.REC'
TYPE Journal
    Dte AS STRING * 10
    Dst AS STRING * 110
    Dsc AS STRING * 32
    END TYPE
   
    DIM SHARED Acc AS Accounts
    DIM SHARED Jrn AS Journal

    DIM Act(11) AS STRING * 2
    DIM Amt(11) AS STRING * 8
    DIM Typ(11) AS STRING * 1
    DIM oAc(10) AS STRING * 2
    DIM oAm(10) AS STRING * 8
    DIM oTy(10) AS STRING * 1
    
    DIM SHARED LineNum AS INTEGER
    DIM SHARED PageNum AS INTEGER
    DIM SHARED Segment AS INTEGER
   
    ON ERROR GOTO Errors
    DEF SEG = 0
    IF (PEEK(&H410) AND &H30) <> &H30 THEN Segment = &HB800 ELSE Segment = &HB000
    DEF SEG
   
    KEY 1, "1": KEY 2, "2": KEY 3, "3": KEY 4, "4": KEY 5, "5"
    KEY 6, "6": KEY 7, "7": KEY 8, "8": KEY 9, "9": KEY 10, "0"
    OPEN "Journal.Num" FOR INPUT AS #1: INPUT #1, LastEnt, EndEnt: CLOSE : CLS
MainMenu: '==================================================================
10  CLOSE : DEF SEG = Segment: BLOAD "Screen.MNU", 0: DEF SEG
20  HitKey f$
    IF f$ = CHR$(27) OR f$ = "0" GOTO Terminate
    GOSUB OpenFiles
    Choice = VAL(f$)
    ON Choice GOTO Entry, Updat, NewEnt, NewSum, MonEnt, MonSum, Account, 10, Period
    GOTO 10
Entry: '=====================================================================
    T1 = 0: T2 = 0: z = 1: f$ = STR$(1 + LOF(2) / LEN(Jrn))
    ERASE Act, Amt, Typ, oAc, oAm, oTy
    DEF SEG = Segment: BLOAD "Screen.JRN", 0: DEF SEG
100 RecNum$ = RIGHT$(STR$(100000 + VAL(f$)), 5)
    LOCATE 10, 5: PRINT RecNum$
110 EntryD 10, 12, e, b, Jrn.Dte: IF e THEN 10 ELSE IF b THEN 110
    IF Jrn.Dte < "!" THEN Jrn.Dte = DATE$: GOTO 110
    r = 1
112 EntryN r + 9, 24, 2, 0, e, b, Act(r): IF e THEN 10
    IF b THEN r = r - 1: IF r < 1 THEN 110 ELSE 112
    IF Act(r) = " 0" THEN WinAcc Act(r): IF Act(r) = "  " THEN 112
    IF Act(r) = "  " THEN
       IF Typ(r) = "D" THEN T1 = T1 - VAL(Amt(r)) ELSE T2 = T2 - VAL(Amt(r))
       FOR x = r TO 10: Act(x) = Act(x + 1): Amt(x) = Amt(x + 1): Typ(x) = Typ(x + 1): NEXT
       IF r < 10 THEN CALL scroll(24, r + 9, 77, 19, 1)
       COLOR 3, 0: LOCATE 19, 24: PRINT "   ณ"; SPC(29); "ณ"; SPC(10); "ณ"; SPC(9);
       COLOR 11, 0
       LOCATE 21, 58: PRINT USING "######.##"; T1
       LOCATE 21, 69: PRINT USING "######.##"; T2
       IF SCREEN(r + 9, 24) = 32 THEN 120 ELSE 112
    END IF
    GET #1, VAL(Act(r)), Acc: IF Acc.Nam < "!" THEN WinAcc Act(r): GOTO 112
    LOCATE r + 9, 24: PRINT Acc.Num: Act(r) = Acc.Num
    LOCATE r + 9, 29: PRINT Acc.Nam
    IF Typ(r) = "C" THEN 116
114 EntryN r + 9, 59, 8, 2, e, b, Amt(r): IF e THEN 10 ELSE IF b THEN 112
    IF VAL(Amt(r)) = 0 THEN 116 ELSE Typ(r) = "D": GOTO 118
116 EntryN r + 9, 70, 8, 2, e, b, Amt(r): IF e THEN 10 ELSE IF b THEN 112
    IF VAL(Amt(r)) = 0 THEN Typ(r) = "D": GOTO 114 ELSE Typ(r) = "C"
118 T1 = 0: T2 = 0: FOR x = 1 TO 10
    IF Typ(x) = "D" THEN T1 = T1 + VAL(Amt(x)) ELSE T2 = T2 + VAL(Amt(x))
    NEXT
    COLOR 11, 0
    LOCATE 21, 58: PRINT USING "######.##"; T1
    LOCATE 21, 69: PRINT USING "######.##"; T2
    r = r + 1: IF r < 11 THEN 112
120 EntryS 21, 24, 32, e, b, Jrn.Dsc: IF e THEN 10 ELSE IF b THEN 110
    Picture 21, 58, 9, T1$
    Picture 21, 69, 9, T2$
    IF T1$ = T2$ THEN
       SOUND 1200, 3: COLOR 4, 7
       LOCATE 23, 25: PRINT " Hit [*] to save journal entry  ": KeyHit f$
       IF f$ <> "*" THEN COLOR 15, 1: LOCATE 23, 25: PRINT "Hit [Esc] to return ot Main Menu": GOTO 110
       f$ = ""
       FOR r = 1 TO 10
       IF Act(r) > "00" THEN
          GET #1, VAL(Act(r)), Acc
          IF Typ(r) = "D" THEN
             Acc.Mdb = Acc.Mdb + VAL(Amt(r)) * 100
             Acc.Ydb = Acc.Ydb + VAL(Amt(r)) * 100
          ELSE
             Acc.Mcr = Acc.Mcr + VAL(Amt(r)) * 100
             Acc.Ycr = Acc.Ycr + VAL(Amt(r)) * 100
          END IF
          PUT #1, VAL(Act(r)), Acc
          f$ = f$ + Act(r) + Amt(r) + Typ(r)
       ELSE
          EXIT FOR
       END IF
       NEXT
       Jrn.Dst = f$
       PUT #2, VAL(RecNum$), Jrn
      
       IF oAc(1) > "00" THEN
          FOR r = 1 TO 10
          IF oAc(r) > "00" THEN
             GET #1, VAL(oAc(r)), Acc
             IF oTy(r) = "D" THEN
                Acc.Mdb = Acc.Mdb - VAL(oAm(r)) * 100
                Acc.Ydb = Acc.Ydb - VAL(oAm(r)) * 100
             ELSE
                Acc.Mcr = Acc.Mcr - VAL(oAm(r)) * 100
                Acc.Ycr = Acc.Ycr - VAL(oAm(r)) * 100
             END IF
             PUT #1, VAL(oAc(r)), Acc
          ELSE
             EXIT FOR
          END IF
          NEXT
          GOTO Updat
       END IF
       GOTO Entry
    END IF
    WinMsg "Unbalanced entry!"
    GOTO 110
Updat: '==================================================================
    T1 = 0: T2 = 0: z = 1: f$ = "     "
    ERASE Act, Amt, Typ, oAc, oAm, oTy
    DEF SEG = Segment: BLOAD "Screen.JRN", 0: DEF SEG
200 EntryN 10, 5, 5, 0, e, b, f$: IF e THEN 10 ELSE IF b THEN 200
    IF VAL(f$) < EndEnt + 1 THEN WinMsg "Belongs to last period": GOTO 200
    IF VAL(f$) > LOF(2) \ LEN(Jrn) THEN WinMsg "No such transaction Nง": GOTO 200
    GET #2, VAL(f$), Jrn
    LOCATE 10, 12: PRINT Jrn.Dte
    FOR r = 1 TO 10
    oAc(r) = MID$(Jrn.Dst, z, 2): Act(r) = oAc(r)
    IF oAc(r) > "00" THEN
       oAm(r) = MID$(Jrn.Dst, z + 2, 8): Amt(r) = oAm(r)
       oTy(r) = MID$(Jrn.Dst, z + 10, 1): Typ(r) = oTy(r)
       GET #1, VAL(oAc(r)), Acc
       LOCATE r + 9, 24: PRINT Acc.Num
       LOCATE r + 9, 29: PRINT Acc.Nam
       IF Typ(r) = "D" THEN LOCATE r + 9, 59: T1 = T1 + VAL(oAm(r)) ELSE LOCATE r + 9, 70: T2 = T2 + VAL(oAm(r))
       PRINT oAm(r)
    ELSE
       EXIT FOR
    END IF
    z = z + 11
    NEXT
    LOCATE 21, 58: PRINT USING "######.##"; T1
    LOCATE 21, 69: PRINT USING "######.##"; T2
    LOCATE 21, 24: PRINT Jrn.Dsc
    GOTO 100
NewEnt: '==================================================================
    IF LastEnt = LOF(2) / LEN(Jrn) THEN WinMsg "No new entries to list": GOTO 20
    LOCATE 14, 30: PRINT "List New Journal Entries."
    FromEnt = LastEnt + 1: GOSUB Journal: LastEnt = LOF(2) / LEN(Jrn)
    GOTO 10
MonEnt: '==================================================================
    IF EndEnt = LOF(2) / LEN(Jrn) THEN WinMsg "No new entries to list": GOTO 20
    LOCATE 16, 30: PRINT "List All Journal Entries."
    FromEnt = EndEnt + 1: GOSUB Journal: GOTO 10
Journal: '==================================================================
    T1 = 0: T2 = 0: PageNum = 0: HJournal
    FOR x = FromEnt TO LOF(2) / LEN(Jrn)
    GET #2, x, Jrn
    LPRINT " "; RIGHT$(STR$(100000 + x), 5); "    "; Jrn.Dte;
    z = 1
    FOR r = 1 TO 10
    Act$ = MID$(Jrn.Dst, z, 2)
    IF Act$ > "00" THEN
       Amt$ = MID$(Jrn.Dst, z + 2, 8)
       Typ$ = MID$(Jrn.Dst, z + 10, 1)
       GET #1, VAL(Act$), Acc
       LPRINT TAB(25);
       LPRINT USING "&    "; Acc.Num; Acc.Nam; "";
       IF Typ$ = "D" THEN LPRINT Amt$: T1 = T1 + VAL(Amt$) ELSE LPRINT SPACE$(14); Amt$: T2 = T2 + VAL(Amt$)
       LineNum = LineNum + 1: IF LineNum > 60 THEN HJournal
    ELSE
       EXIT FOR
    END IF
    z = z + 11
    NEXT
    LPRINT TAB(31); : LPRINT Jrn.Dsc: LPRINT : LineNum = LineNum + 2
    NEXT
    LPRINT : LPRINT TAB(60);
    LPRINT USING "    #######.##"; T1; T2
    RETURN
NewSum: '==================================================================
    IF LastEnt = LOF(2) / LEN(Jrn) THEN WinMsg "No new entries to list": GOTO 20
    LOCATE 15, 30: PRINT "List New Entries Summary."
    FromEnt = LastEnt + 1: GOSUB Summary: GOTO 10
MonSum: '==================================================================
    IF EndEnt = LOF(2) / LEN(Jrn) THEN WinMsg "No new entries to list": GOTO 20
    LOCATE 17, 30: PRINT "List All Entries Summary."
    FromEnt = EndEnt + 1: GOSUB Summary: GOTO 10
Summary: '==================================================================
    CLOSE #3: OPEN "Summary" FOR OUTPUT AS #3
    FOR x = FromEnt TO LOF(2) / LEN(Jrn)
    GET #2, x, Jrn
    z = 1
    FOR r = 1 TO 10
    Act$ = MID$(Jrn.Dst, z, 2)
    IF Act$ > "00" THEN
       Amt$ = MID$(Jrn.Dst, z + 2, 8)
       Typ$ = MID$(Jrn.Dst, z + 10, 1)
       PRINT #3, USING "&&&&&"; Act$; Jrn.Dte; Amt$; Typ$; RIGHT$(STR$(100000 + x), 5)
    ELSE
       EXIT FOR
    END IF
    z = z + 11
    NEXT
    NEXT
    CLOSE #3: SHELL "SortF Summary Summary.Srt /L28 /Q": KILL "Summary"
    PageNum = 0: HSummary
    OPEN "Summary.Srt" FOR RANDOM AS #3 LEN = 28
    FIELD #3, 2 AS A1$, 10 AS B1$, 8 AS C1$, 1 AS D1$, 5 AS E1$, 2 AS F1$
    T1 = 0: T2 = 0: T3 = 0: T4 = 0
    GET #3, 1: p$ = A1$
    FOR x = 1 TO LOF(3) / 28
    GET #3, x: GET #1, VAL(A1$), Acc
    IF p$ <> A1$ THEN
       LPRINT : LPRINT TAB(62); : LPRINT USING "    #######.##"; T1; T2: LPRINT
       T3 = T3 + T1: T4 = T4 + T2: T1 = 0: T2 = 0: p$ = A1$
       LineNum = LineNum + 3: IF LineNum > 60 THEN HSummary
    END IF
    LPRINT USING " &   "; Acc.Num; Acc.Nam; E1$; B1$; "   ";
    IF D1$ = "D" THEN LPRINT C1$: T1 = T1 + VAL(C1$) ELSE LPRINT SPACE$(14); C1$: T2 = T2 + VAL(C1$)
    LineNum = LineNum + 1: IF LineNum > 60 THEN HSummary
    NEXT
    LPRINT : LPRINT TAB(62); : LPRINT USING "    #######.##"; T1; T2
    LPRINT : LPRINT TAB(62); : LPRINT USING "    #######.##"; T1 + T3; T2 + T4
    RETURN
Account: '==================================================================
    DEF SEG = Segment: BLOAD "Screen.ACC", 0: DEF SEG
    b = 1: n = 1: r = 2: GOSUB 750
700 GET #1, n, Acc
    COLOR 15, 1: LOCATE r, 2, 0: PRINT Acc.Num; "ณ"; Acc.Nam;
    KeyHit n$
    COLOR 1, 7: LOCATE r, 2, 0:  PRINT Acc.Num; "ณ"; Acc.Nam;
   
    SELECT CASE n$
    CASE CHR$(27) 'Esc
        GOTO 10
    CASE CHR$(0) + "P", CHR$(0) + "M" 'Dn
        IF n + 1 > 99 THEN 700 ELSE n = n + 1
        IF r + 1 > 24 THEN CALL scroll(2, 2, 31, 24, 1) ELSE r = r + 1
    CASE CHR$(0) + "H", CHR$(0) + "K" 'Up
        IF n - 1 < 1 THEN 700 ELSE n = n - 1
        IF r - 1 < 2 THEN CALL BkScroll(2, 2, 31, 24, 1) ELSE r = r - 1
    CASE CHR$(0) + "I" 'PgUp
        b = n - r - 21: IF b < 1 THEN b = 1
        GOSUB 750: n = x - 25 + r
    CASE CHR$(0) + "Q" 'PgDn
        b = 25 - r + n
        IF b > 77 THEN b = 77: n = r + 75 ELSE n = n + 23
        GOSUB 750
    CASE CHR$(0) + "G" 'Home
        b = 1: GOSUB 750: n = r - 1
    CASE CHR$(0) + "O" 'End
        b = 77: GOSUB 750: n = r + 75
    CASE "D"
        Display
    CASE "E"
        Display
        WinMsg "Hit [Y] to Erase Account": KeyHit f$
        IF f$ = "Y" THEN
            Acc.Nam = "                           "
            Acc.Typ = " ": Acc.Crd = "  "
            Acc.Mbb = 0: Acc.Mdb = 0: Acc.Mcr = 0
            Acc.Ybb = 0: Acc.Ydb = 0: Acc.Ycr = 0
            Acc.Fil = " "
            PUT #1, n, Acc
        END IF
    CASE "M"
        Display
710     EntryS 3, 49, 27, e, b, Acc.Nam: IF e THEN 700 ELSE IF b THEN 710
        IF Acc.Nam < "!" THEN WinMsg "Account name is invalid": GOTO 710
712     EntryS 5, 49, 2, e, b, Acc.Crd:  IF e THEN 700 ELSE IF b THEN 710
        IF Acc.Crd < "00" OR Acc.Crd > "99" THEN WinMsg "Liability account Nง": GOTO 712
714     EntryN 7, 49, 1, 0, e, b, Acc.Typ: IF e THEN 700 ELSE IF b THEN 712
        IF INSTR("12345", Acc.Typ) = 0 THEN WinMsg "Choose 1,2,3,4 or 5": GOTO 714
        WinMsg "Hit [*] to Save Account": KeyHit f$
        IF f$ = "*" THEN
           PUT #1, VAL(Acc.Num), Acc
        ELSEIF f$ = "U" THEN
           Picture 16, 55, 10, Mbb$: Picture 16, 69, 10, Ybb$
           Picture 17, 55, 10, Mdb$: Picture 17, 69, 10, Ydb$
           Picture 18, 55, 10, Mcr$: Picture 18, 69, 10, Ycr$
720        EntryN 16, 55, 10, 2, e, b, Mbb$: IF e THEN 700 ELSE IF b THEN 720
722        EntryN 17, 55, 10, 2, e, b, Mdb$: IF e THEN 700 ELSE IF b THEN 720
724        EntryN 18, 55, 10, 2, e, b, Mcr$: IF e THEN 700 ELSE IF b THEN 722
726        EntryN 16, 69, 10, 2, e, b, Ybb$: IF e THEN 700 ELSE IF b THEN 724
728        EntryN 17, 69, 10, 2, e, b, Ydb$: IF e THEN 700 ELSE IF b THEN 726
730        EntryN 18, 69, 10, 2, e, b, Ycr$: IF e THEN 700 ELSE IF b THEN 728
           WinMsg "Hit [*] to Save Account": KeyHit f$
           IF f$ = "*" THEN
              Acc.Mbb = VAL(Mbb$) * 100: Acc.Ybb = VAL(Ybb$) * 100
              Acc.Mdb = VAL(Mdb$) * 100: Acc.Ydb = VAL(Ydb$) * 100
              Acc.Mcr = VAL(Mcr$) * 100: Acc.Ycr = VAL(Ycr$) * 100
              PUT #1, VAL(Acc.Num), Acc
           END IF
        ELSE
           GOTO 710
        END IF
    CASE ELSE
        WinMsg "Select from highlited keys"
    END SELECT
    GOTO 700
750 COLOR 1, 7: LOCATE 1
    FOR x = b TO b + 22
    GET #1, x, Acc
    LOCATE CSRLIN + 1, 2: PRINT Acc.Num; "ณ"; Acc.Nam;
    NEXT
    RETURN
Period: '==================================================================
    f$ = ""
    LOCATE 23, 20: PRINT "    Type yes to close end of period.     "
900 EntryS 23, 29, 3, e, b, f$: IF e THEN 10 ELSE IF b THEN 900
    IF UCASE$(f$) = "YES" THEN
       LOCATE 16, 30: PRINT "List All Journal Entries."
       FromEnt = EndEnt + 1: GOSUB Journal
       LOCATE 17, 30: PRINT "List All Entries Summary."
       FromEnt = EndEnt + 1: GOSUB Summary
    END IF
    GOTO 10
Backup: '==================================================================
    CLOSE : CLS : PRINT "Ctrl C to suspend Backup."
    SHELL "Backup *.* a:": GOSUB OpenFiles: GOTO 10
OpenFiles: '==================================================================
   OPEN "..\AP\Accounts.Dta" FOR RANDOM AS #1 LEN = LEN(Acc)
   OPEN "Journal .MAS" FOR RANDOM AS #2 LEN = LEN(Jrn)
   RETURN
Errors: '==================================================================
   LOCATE 24, 1: PRINT "Error No. "; ERR; "  Line No. "; ERL;
   f$ = INPUT$(1)
Terminate: '==================================================================
   CLOSE : OPEN "Journal.num" FOR OUTPUT AS #1
   WRITE #1, LastEnt, EndEnt
   CLOSE : CLS : SYSTEM

DATA 31%,28%,31%,30%,31%,30%,31%,31%,30%,31%,30%,31%

DEFSNG A-Z
SUB Display ()
    COLOR 10, 0
    LOCATE 2, 49: PRINT Acc.Num
    LOCATE 3, 49: PRINT Acc.Nam
    LOCATE 5, 49: PRINT Acc.Crd
    LOCATE 7, 49: PRINT Acc.Typ
    LOCATE 16, 53: PRINT USING "#########.##-"; Acc.Mbb / 100
    LOCATE 16, 67: PRINT USING "#########.##-"; Acc.Ybb / 100
    LOCATE 17, 53: PRINT USING "#########.##-"; Acc.Mdb / 100
    LOCATE 17, 67: PRINT USING "#########.##-"; Acc.Ydb / 100
    LOCATE 18, 53: PRINT USING "#########.##-"; Acc.Mcr / 100
    LOCATE 18, 67: PRINT USING "#########.##-"; Acc.Ycr / 100
    LOCATE 19, 53: PRINT USING "#########.##-"; (Acc.Mbb + Acc.Mdb - Acc.Mcr) / 100
    LOCATE 19, 67: PRINT USING "#########.##-"; (Acc.Ybb + Acc.Ydb - Acc.Ycr) / 100
END SUB

SUB Heading ()
     LPRINT CHR$(12); CHR$(27); "@"; : WIDTH "LPT1:", 255: LPRINT CHR$(27); "M"
     PageNum = PageNum + 1: LineNum = 13
     LPRINT "Date: "; DATE$; TAB(61); "     Processed Foods Corporation      "; TAB(153); "Page: "; PageNum
     LPRINT "Time: "; TIME$; TAB(61); "707 Willow Avenue, Knoxville, TN 37915"
     LPRINT :         LPRINT TAB(71); " GENERAL JOURNAL ": LPRINT
END SUB

SUB HitKey (f$)
    DO: f$ = INKEY$: LOOP WHILE f$ <> ""
    DO: f$ = INKEY$: TimeDate: LOOP WHILE f$ = ""
END SUB

SUB HJournal ()
    Heading
    LPRINT TAB(69); "JOURNAL  TRANSACTIONS"
    LPRINT : LPRINT
    LPRINT " ENTRY   TRANSACTION   ACC"
    LPRINT "  NUM       DATE       NUM           ACCOUNT NAME               DEBIT         CREDIT   "
    LPRINT "=======  ===========  =====  ==============================  ============  ============"
END SUB

SUB HSummary ()
    Heading
    LPRINT TAB(69); "TRANSACTIONS  SUMMARY"
    LPRINT : LPRINT
    LPRINT " ACC                                  ENTRY   TRANSACTION"
    LPRINT " NUM           ACCOUNT NAME            NUM       DATE             DEBIT         CREDIT   "
    LPRINT "=====  ============================  =======  ===========      ============  ============"
END SUB

SUB KeyHit (f$)
'    DO: f$ = INKEY$: LOOP WHILE f$ <> ""
    DO: f$ = INKEY$: LOOP WHILE f$ = "": f$ = UCASE$(f$)
END SUB

SUB TimeDate ()
 COLOR 0, 6
 LOCATE 10, 23, 0: PRINT DATE$
 LOCATE 10, 49: PRINT " "; TIME$; " ";
END SUB

DEFINT A-Z
SUB WinAcc (f$)
    SCREEN , , 1, 1
    PCOPY 0, 1
    Bot = 1: r = 5: n = 1: GOSUB T2
T1: GET #1, n, Acc
    COLOR 15, 1: LOCATE r, 41: PRINT USING "&ณ&"; Acc.Num; Acc.Nam
    KeyHit n$
    COLOR 15, 6: LOCATE r, 41: PRINT USING "&ณ&"; Acc.Num; Acc.Nam
    SELECT CASE n$
    CASE CHR$(13)
        f$ = Acc.Num
        GOTO T3
    CASE CHR$(0) + "P", CHR$(0) + "M" 'Dn
        IF n + 1 > 99 GOTO T1 ELSE n = n + 1
        IF r + 1 > 19 THEN CALL scroll(41, 5, 70, 19, 1) ELSE r = r + 1
    CASE CHR$(0) + "H", CHR$(0) + "K" 'Up
        IF n - 1 < 1 GOTO T1 ELSE n = n - 1
        IF r - 1 < 5 THEN CALL BkScroll(41, 5, 70, 19, 1) ELSE r = r - 1
    CASE CHR$(0) + "I" 'PgUp
        Bot = n - r - 10: IF Bot < 1 THEN Bot = 1
        GOSUB T2: n = Bot + r - 5
    CASE CHR$(0) + "Q" 'PgDn
        Bot = 20 - r + n
        IF Bot > 85 THEN Bot = 85: n = 80 + r ELSE n = n + 15
        GOSUB T2
    CASE CHR$(0) + "G" 'Home
        Bot = 1: GOSUB T2
        n = r - 4
    CASE CHR$(0) + "O" 'End
        Bot = 85: GOSUB T2
        n = 80 + r
    CASE ELSE
        f$ = "  ": GOTO T3
    END SELECT
    GOTO T1

T2: COLOR 15, 6: LOCATE 4, 40: PRINT "ษออัอออออออออออออออออออออออออออป"
    FOR x = Bot TO Bot + 14: GET #1, x, Acc
    LOCATE , 40: PRINT USING "บ&ณ&บ"; Acc.Num; Acc.Nam
    NEXT
    LOCATE , 40: PRINT "ศออฯอออออออออออออออออออออออออออผ"
    RETURN
T3: SCREEN , , 0, 0
    COLOR 14, 0
END SUB

DEFSNG A-R, T-Z
SUB WinMsg (f$)
    SCREEN , , 1, 1
    PCOPY 0, 1
    s = LEN(f$): COLOR 15, 2: LOCATE 10
    LOCATE , 40: PRINT " ษอ"; STRING$(s, "อ"); "อป "
    LOCATE , 40: PRINT " บ "; f$; " บ "
    LOCATE , 40: PRINT " ศอ"; STRING$(s, "อ"); "อผ "
    COLOR 10, 0: LOCATE 11
    LOCATE , 39: PRINT "Û"
    LOCATE , 39: PRINT "Û"
    LOCATE , 39: PRINT STRING$(s + 5, "฿")
    BEEP
    SLEEP
    SCREEN , , 0, 0
END SUB

