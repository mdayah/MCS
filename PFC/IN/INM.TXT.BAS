DECLARE SUB MatFile ()
DEFINT A-Z: DEFDBL T: DEFLNG L

DECLARE SUB MatLine (r, L1, L2, L3, L4)
DECLARE SUB MatEdit (r, n)
DECLARE SUB MatDisp (x)
DECLARE SUB MatShow ()
DECLARE SUB MatSort ()
DECLARE SUB MatHdng ()
DECLARE SUB MatFiles ()

DECLARE SUB HiLite (m, p)
DECLARE SUB Heading ()
DECLARE SUB KeyHit (f$)
DECLARE SUB WinMssg (f$)
DECLARE FUNCTION Confirm ()

'$INCLUDE: '..\BI\Library.DEC'
'$INCLUDE: '..\BI\Material.REC'
'$INCLUDE: '..\BI\MatIndex.REC'

   'record variables
    DIM SHARED Mat AS Material
    DIM SHARED Mnx AS MatIndex
   'common variables
    DIM SHARED Top     AS INTEGER
    DIM SHARED Bot     AS INTEGER
    DIM SHARED Menu(6, 6) AS INTEGER
   'common data
    DATA 1,5, 7,8, 16,7, 24,9, 34,6

DEFINT L, T
SUB HiLite (m, p)
    IF p THEN f = 4: b = 7 ELSE f = 14: b = 1
    LOCATE 50, Menu(m, 1) + 40
    f$ = MID$(" Add   Modify   Erase   Display   List ", Menu(m, 1), Menu(m, 2))
    COLOR f, b: PRINT MID$(f$, 1, 2);
    COLOR f - 3, b: PRINT MID$(f$, 3);
END SUB

SUB MatDisp (x)
    IF Bot > 0 AND Top > 0 THEN
       LOCATE 3: COLOR 2, 0
       FOR x = Bot TO Top
       GET #2, x, Mnx: GET #1, Mnx.Num, Mat
       LOCATE , 2: PRINT USING "&³&³&³&³&³&³&³& ³ &"; Mat.Num; Mat.Typ; Mat.Nam; Mat.Fra; Mat.Mes; Mat.Con; Mat.Ref; Mat.Rpt; Mat.Rqt
       IF CSRLIN = 49 THEN EXIT FOR
       NEXT
    ELSE Bot = 1
    END IF
END SUB

SUB MatEdit (r, n)
    p$ = Mnx.Typ + Mnx.Nam
611 EntryU r, 6, 2, e, b, Mat.Typ:     IF e THEN 620 ELSE IF b THEN 611
    IF Mat.Typ < "!" THEN WinMssg "Type please": GOTO 611
612 EntryS r, 9, 32, e, b, Mat.Nam:    IF e THEN 620 ELSE IF b THEN 611
    IF Mat.Nam < "!" THEN WinMssg "Name must not be blank!!!": GOTO 612
613 EntryN r, 42, 4, 0, e, b, Mat.Fra: IF e THEN 620 ELSE IF b THEN 612
    IF Mat.Fra < "   1" THEN WinMssg "Fraction must not be 0": GOTO 613
614 EntryS r, 47, 5, e, b, Mat.Mes:    IF e THEN 620 ELSE IF b THEN 613
    IF Mat.Mes < "!" THEN WinMssg "How about a measure!!!!!!": GOTO 614
615 EntryS r, 53, 4, e, b, Mat.Con:    IF e THEN 620 ELSE IF b THEN 614
    IF Mat.Con < "!" THEN WinMssg "Dont you want a container": GOTO 615
616 EntryN r, 58, 6, 3, e, b, Mat.Ref: IF e THEN 620 ELSE IF b THEN 615
    IF Mat.Ref < "  .001" THEN WinMssg "I must have a price!": GOTO 616
617 EntryN r, 65, 5, 0, e, b, Mat.Rpt: IF e THEN 620 ELSE IF b THEN 616
    IF Mat.Rpt < "    0" THEN WinMssg "Reorder point please!": GOTO 617
618 EntryN r, 73, 5, 0, e, b, Mat.Rqt: IF e THEN 620 ELSE IF b THEN 617
    IF Mat.Rqt < "    0" THEN WinMssg "Reorder quantity!!!!!": GOTO 618
    IF Confirm THEN
       Mat.Num = RIGHT$(STR$(1000 + Mnx.Num), 3)
       Mnx.Typ = Mat.Typ
       Mnx.Nam = Mat.Nam
       PUT #2, n, Mnx
       PUT #1, Mnx.Num, Mat
       IF p$ <> Mnx.Typ + Mnx.Nam THEN
          Top = LOF(1) \ LEN(Mat)
          MatSort
          MatDisp x
          n = r - 2
       END IF
    ELSE
       GOTO 611
    END IF
620
END SUB

DEFLNG L
DEFDBL T
SUB Material ()
    CALL MhDisplayByName(0, 0, "MatList", e)
    MatFile
    Bot = 1: Top = LOF(2) \ LEN(Mnx): MatDisp x
    r = 3: n = 1: m = 4: HiLite m, 1
600 IF n > 0 THEN GET #2, n, Mnx: GET #1, Mnx.Num, Mat
    COLOR 10, 5: LOCATE r, 2: PRINT USING "&³&³&³&³&³&³&³& ³ &  "; Mat.Num; Mat.Typ; Mat.Nam; Mat.Fra; Mat.Mes; Mat.Con; Mat.Ref; Mat.Rpt; Mat.Rqt
    KeyHit n$
    COLOR 2, 0: LOCATE r, 2: PRINT USING "&³&³&³&³&³&³&³& ³ &  "; Mat.Num; Mat.Typ; Mat.Nam; Mat.Fra; Mat.Mes; Mat.Con; Mat.Ref; Mat.Rpt; Mat.Rqt
    IF n$ = CHR$(13) THEN n$ = MID$(" Add   Modify   Erase   Display   List ", 1 + Menu(m, 1), 1)
    SELECT CASE n$
    CASE CHR$(27) 'Esc
        EXIT SUB
    CASE CHR$(0) + "M" 'right
        HiLite m, 0
        m = m + 1: IF m > 5 THEN m = 1
        HiLite m, 1
    CASE CHR$(0) + "K" 'left
        HiLite m, 0
        m = m - 1: IF m < 1 THEN m = 5
        HiLite m, 1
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
        IF Bot + 46 > Top THEN Bot = Top - 45: IF Bot < 1 THEN Bot = 1
        MatDisp x: n = x + r - 48
    CASE CHR$(0) + "G" 'Home
        Bot = 1: MatDisp x: n = r - 2
    CASE CHR$(0) + "O" 'End
        Bot = Top - 45: IF Bot < 1 THEN Bot = 1
        MatDisp x: n = Bot + r - 3
    CASE "L"
        HiLite m, 0
        m = 5: HiLite m, 1
        IF Confirm THEN
           PageNum = 0: MatHdng
           FOR y = 1 TO LOF(1) \ LEN(Mat)
           IF INKEY$ = CHR$(27) THEN EXIT FOR
           GET #2, y, Mnx
           GET #1, Mnx.Num, Mat
           IF Mat.Nam > "!" THEN
              LineNum = LineNum + 1: IF LineNum > 60 THEN MatHdng
              LPRINT USING "   & "; Mat.Typ; Mat.Num; Mat.Nam; Mat.Fra; Mat.Mes; Mat.Con;
              LPRINT USING "     & / & "; Mat.Ref; Mat.Mes;
              LPRINT USING "  #####.## &  "; VAL(Mat.Rpt) / VAL(Mat.Fra); Mat.Con; VAL(Mat.Rqt) / VAL(Mat.Fra); Mat.Con
           END IF
           NEXT
        END IF
    CASE "E"
        HiLite m, 0: m = 3: HiLite m, 1
        L1 = Mat.Ybp + Mat.Ypp + Mat.Ykp + Mat.Ywp
        IF L1 <> 0 THEN
           WinMssg "Active item, no erase"
        ELSE
           IF Confirm THEN
              Mnx.Typ = "þþ"
              Mnx.Nam = "þþþþþþþþþþþþþþþþþþþþþþþþþþþþþþþþ"
              PUT #1, Mnx.Num
              PUT #1, Mnx.Num, Mat.Num
              PUT #2, n, Mnx
              MatSort
              Bot = 1: n = 1: r = 3
              MatDisp x

           END IF
        END IF
    CASE "D"
        HiLite m, 0
        m = 4: HiLite m, 1
        MatShow
    CASE "A"
        HiLite m, 0: m = 1: HiLite m, 1: y = 0
        FOR z = 1 TO Top: GET #2, z, Mnx                 'see if a deleted
        IF LEFT$(Mnx.Nam, 1) = "þ" THEN y = z: EXIT FOR  'record is found
        NEXT                                             'in master file
        IF y = 0 THEN Mnx.Num = 1 + LOF(1) \ LEN(Mat): y = Mnx.Num 'append if not found
        IF Mnx.Num > 999 THEN
           WinMssg "Materials Master is full"
        ELSE
           GET #1, Mnx.Num, Mat
           COLOR 2, 0: LOCATE r, 2: PRINT USING "###³  ³                                ³    ³     ³    ³      ³      ³       "; Mnx.Num
           MatEdit r, y
        END IF
    CASE "M"
        HiLite m, 0: m = 2: HiLite m, 1
        MatEdit r, n
    CASE ELSE
        WinMssg "Select from highlited keys"
    END SELECT
    GOTO 600
END SUB

DEFSNG A-Z
SUB MatFile ()
    CLOSE
    OPEN "..\IN\Material.MAS" FOR RANDOM AS #1 LEN = LEN(Mat)
    OPEN "..\IN\Material.INX" FOR RANDOM AS #2 LEN = LEN(Mnx)
END SUB

SUB MatHdng ()
    Heading
    LPRINT TAB(70); "  MATERIALS LISTING  "
    LPRINT
    LPRINT
    LPRINT "  Type   Num              Description               Units  Measure  Container   Reference Cost    Reorder Point  Reorder Quantity"
    LPRINT "  ====   ===    ================================    =====  =======  =========   ==============    =============  ================"
END SUB

DEFINT A-Z
SUB MatInit ()
    FOR y = 1 TO 5
    FOR x = 1 TO 2
        READ Menu(y, x)
    NEXT
    NEXT
END SUB

DEFLNG L
DEFSNG A-K, M-Q, S-Z
SUB MatLine (r, L1, L2, L3, L4)
    LOCATE r, 21: PRINT USING "#######.##"; L1 / 100;
    LOCATE r, 32: PRINT USING "#######.##"; L2 / 100;
    LOCATE r, 43: IF L1 <> 0 THEN PRINT USING "###.##"; L2 / L1;  ELSE PRINT "      ";
    LOCATE r, 51: PRINT USING "#######.##"; L3 / 100;
    LOCATE r, 62: PRINT USING "#######.##"; L4 / 100;
    LOCATE r, 73: IF L3 <> 0 THEN PRINT USING "###.##"; L4 / L3;  ELSE PRINT "      ";
END SUB

DEFSNG L, R
SUB MatShow ()
    PCOPY 0, 1: CALL MhDisplayByName(0, 0, "Material", e)
    
    COLOR 11, 3
    LOCATE 10, 14: PRINT Mat.Typ; "-"; Mat.Num
    LOCATE 12, 14: PRINT Mat.Nam
    LOCATE 14, 14: PRINT LTRIM$(Mat.Fra); " "; RTRIM$(Mat.Mes); "/"; Mat.Con
    LOCATE 10, 66: PRINT Mat.Ref; "/"; Mat.Mes
    LOCATE 13, 68: PRINT Mat.Rpt; " "; Mat.Mes
    LOCATE 14, 68: PRINT Mat.Rqt; " "; Mat.Mes
    
    COLOR 14, 3: MatLine 21, Mat.Mbq, Mat.Mbp, Mat.Ybq, Mat.Ybp
    COLOR 14, 3: MatLine 22, Mat.Mpq, Mat.Mpp, Mat.Ypq, Mat.Ypp
    COLOR 15, 1: MatLine 24, Mat.Mbq + Mat.Mpq, Mat.Mbp + Mat.Mpp, Mat.Ybq + Mat.Ypq, Mat.Ybp + Mat.Ypp
    COLOR 14, 3: MatLine 26, Mat.Mkq, Mat.Mkp, Mat.Ykq, Mat.Ykp
    COLOR 14, 3: MatLine 27, Mat.Mwq, Mat.Mwp, Mat.Ywq, Mat.Ywp
    COLOR 14, 3: MatLine 28, 0, 0, Mat.Ygq, Mat.Ygp
    COLOR 15, 1: MatLine 30, Mat.Mkq + Mat.Mwq, Mat.Mkp + Mat.Mwp, Mat.Ykq + Mat.Ywq + Mat.Ygq, Mat.Ykp + Mat.Ywp + Mat.Ygp
    COLOR 14, 3: MatLine 32, Mat.Mbq + Mat.Mpq - Mat.Mkq - Mat.Mwq, Mat.Mbp + Mat.Mpp - Mat.Mkp - Mat.Mwp, Mat.Ybq + Mat.Ypq - Mat.Ykq - Mat.Ywq - Mat.Ygq, Mat.Ybp + Mat.Ypp - Mat.Ykp - Mat.Ywp - Mat.Ygp
    
    KeyHit f$: PCOPY 1, 0
END SUB

SUB MatSort ()
    CLOSE
    LOCATE 1
    SHELL "SortF ..\IN\Material.INX ..\IN\Material /L36 /+1,34 /Q"
    KILL "..\IN\Material.INX"
    NAME "..\IN\Material" AS "..\IN\Material.INX"
    MatFile
END SUB

