DECLARE FUNCTION FindCod% (f$)
DECLARE SUB OpenFiles ()
DECLARE SUB KeyPres (f$)
DECLARE FUNCTION Confirm% (g%, f$)
DEFINT A-Z
DEFDBL A, I, O
   
   '$INCLUDE: '..\Include\Config.Dec'
   '$INCLUDE: '..\Include\LoadCfg.DEC'
   
    SCREEN 0, 0, 0, 0: WIDTH 80, 50
    CALL MhBlinkOff

    SHELL "Inv-Pur"
    SHELL "Inv-Inx"

10 'COLOR 14, 0: CLS
   'PRINT "1 - Calculate Depreciation."
   'PRINT "2 - Verify Depreciation.   "
   'KeyPres f$
   'IF f$ = "1" THEN 100
   'IF f$ = "2" THEN 200
   'CLS
   'END

100 'IF Confirm(1, "calculate depreciation") = 0 THEN 10
    COLOR 15, 1
    LOCATE 1, 1:  PRINT "Serial No   Purchased   Cost  Life   Age   Status   Week   Month    Year   Total";
    LOCATE 50, 1: PRINT "Serial No   Purchased   Cost  Life   Age   Status   Week   Month    Year   Total";
    
    VIEW PRINT 2 TO 49
    COLOR 3, 0: LOCATE 49, 1

    OpenFiles
   
   'clear inventory depreciation--------------------------------
    FOR x = 1 TO LOF(10) \ LEN(Inv)          '              
    GET #10, x, Inv                          'retrieve inventory
    Inv.Mde = 0                              'clear Month
    Inv.Yde = 0                              'clear Year
    Inv.Tde = 0                              'clear Total
    PUT #10, x, Inv                          'and save
    NEXT

   'clear activity depreciation----------------------------------
    GET #22, 1, Act                          'retrieve activity
    FOR z = 1 TO 5                           'and clear day
    Act.Dep(z) = 0                           'week, month
    NEXT                                     'year and total
    PUT #22, 1, Act                          'snd save
     
    w$ = RIGHT$(EndWek, 4) + LEFT$(EndWek, 2) + MID$(EndWek, 4, 2)
    m$ = RIGHT$(EndMon, 4) + LEFT$(EndMon, 2) + MID$(EndMon, 4, 2)
    y$ = RIGHT$(EndYer, 4) + LEFT$(EndYer, 2) + MID$(EndYer, 4, 2)

    SHELL "Sortf ..\DataFile\Inventor.Inx ..\DataFile\Inventor.Tmp /L33 /+31,1 /+30,1 /+29,1 /+28,1 /+1,27 /Q"
    OPEN "..\DataFile\Inventor.Tmp" FOR RANDOM AS #11 LEN = LEN(Inx)

    FOR x = 1 TO LOF(11) \ LEN(Inx)           'DEPRECIATION
        GET #11, x, Inx
        GET #10, Inx.Num, Inv
        Last$ = EndDay
        IF FindCod(Inv.Cod) = 0 THEN ERROR 200    'retrieve code
        SELECT CASE Inv.Sta
               CASE 0 TO 8
                    f = 0: Last$ = EndDay
               CASE 9 TO 14
                    f = 1: Last$ = Inv.Dta
               CASE 15
                    f = 0: Last$ = Inv.Dta
        END SELECT
        p = VAL(Cod.Dep) * DaysAvg                'life in days
        a = DateDif&(Inv.Dtp, Last$)              'items age
        q = DateDif&(Inv.Dta, EndDay)             'items age
        o = a
        IF a > p THEN a = p                       'if exceeds life
        IF a = 0 THEN IF Inv.Sta > 8 AND Inv.Sta < 15 THEN a = 1
        FOR t = 1 TO a                            'dep. value
            d$ = DayMath$(Inv.Dtp, t)
            d$ = RIGHT$(d$, 4) + LEFT$(d$, 2) + MID$(d$, 4, 2)
            i = 200 * VAL(Inv.Prc) * (p - t + 1) / (p ^ 2 + p)
            IF i < 0 THEN EXIT FOR
        
            IF d$ > w$ THEN
               IF f THEN i = 100 * VAL(Inv.Prc) - it
               iw = iw + i
            END IF
            IF d$ > m$ THEN
               IF f THEN i = 100 * VAL(Inv.Prc) - it
               im = im + i
            END IF
            IF d$ > y$ THEN
               IF f THEN i = 100 * VAL(Inv.Prc) - it
               iy = iy + i
            END IF
            IF d$ > "        " THEN
               it = it + i
            END IF
        NEXT
    
        IF Inv.Tde + i > 100 * VAL(Inv.Prc) THEN  'adjust dep
           i = 100 * VAL(Inv.Prc) - Inv.Tde       'value to
        END IF                                    'equal cost

        PRINT USING "& & & #### ######   ##  "; Inv.Ser; Inv.Dtp; Inv.Prc; p; o; Inv.Sta;
        PRINT USING " ####.##"; iw / 100; im / 100; iy / 100; it / 100;

        Inv.Mde = Inv.Mde + im                    'Depreciate
        Inv.Yde = Inv.Yde + iy                    '
        Inv.Tde = Inv.Tde + it                    '----------

        i = 0
        aw = aw + iw: iw = 0
        am = am + im: im = 0
        ay = ay + iy: iy = 0
        at = at + it: it = 0
        PUT #10, Inx.Num, Inv
    NEXT                                      '
                                              
    GET #22, 1, Act                           '
        Act.Dep(1) = 0                        'update depreciation
        Act.Dep(2) = aw                       'update depreciation
        Act.Dep(3) = am                       'update depreciation
        Act.Dep(4) = ay                       'update depreciation
        Act.Dep(5) = at                       'update depreciation
    PUT #22, 1, Act                           '
    CLOSE
    KILL "..\DataFile\Inventor.Tmp"
   'WinMssg "Inventory depreciation completed"
   'END
'------------------------------------------------------------------------
200 'IF Confirm(1, "test depreciation") = 0 THEN 10
    OpenFiles
    CLS : COLOR 15, 1
    VIEW PRINT
    LOCATE 1, 1:  PRINT "Serial No   Received    Cost   Status    Inv.Dep      Test                      ";
    LOCATE 50, 1: PRINT "Serial No   Received    Cost   Status    Inv.Dep      Test                      ";

    VIEW PRINT 2 TO 49
    COLOR 3, 0: LOCATE 49, 1
    
    FOR x = 1 TO LOF(10) \ LEN(Inv)           'DEPRECIATION
        GET #10, x, Inv
        IF FindCod(Inv.Cod) = 0 THEN ERROR 200    'retrieve code
        p = VAL(Cod.Dep) * DaysAvg                'life in days

        SELECT CASE Inv.Sta
               CASE 0 TO 8
                    Last$ = EndDay
               CASE 9 TO 14
                    Last$ = DayMath$(Inv.Dtp, p)
               CASE 15
                    Last$ = Inv.Dta
        END SELECT
        a = DateDif&(Inv.Dtp, Last$)              'items age
        IF a > p THEN a = p                       'if exceeds life
        IF a = 0 THEN IF Inv.Sta < 15 THEN a = 1
        
        i = 100 * VAL(Inv.Prc) * (2 * p - 1 - a + 2) * (a - 1 + 1) / (p ^ 2 + p)

        PRINT USING "& & &    ##      ######      ######"; Inv.Ser; Inv.Dtp; Inv.Prc; Inv.Sta; Inv.Tde; i
        Picture 48, 54, 6, n$
        IF ABS(Inv.Tde - VAL(n$)) > 1 THEN KeyPres f$
    NEXT
    CLOSE
   'WinMssg "Inventory depreciation completed"
    END

DEFINT A, I, O
FUNCTION Confirm (g, f$)
    r = 30
    PCOPY 0, 1
    COLOR 17, 6: LOCATE r + 1, 30: PRINT STRING$(15 + LEN(f$), " ");
    COLOR 17, 6: LOCATE r + 2, 30: PRINT "  Press * to "; f$; "  ";
    COLOR 8, 0: Picture r + 2, POS(0), 1, c$: PRINT c$;
    COLOR 17, 6: LOCATE r + 3, 30: PRINT STRING$(15 + LEN(f$), " ");
    COLOR 8, 0: Picture r + 3, POS(0), 1, c$: PRINT c$;
    COLOR 8, 0: Picture r + 4, 31, 15 + LEN(f$), c$: LOCATE r + 4, 31: PRINT c$;
    SOUND 350, .5: KeyPres f$
    IF f$ = "*" THEN Confirm = 1: SOUND 1200, .3: SOUND 1000, .2
    PCOPY 1, 0
END FUNCTION

FUNCTION FindCod (f$)
   b = 1: t = LOF(1) \ LEN(Cod)
   DO UNTIL (t < b)
      m = (t + b) \ 2: GET #1, m, Cod
      IF f$ = Cod.Cod THEN FindCod = 1: EXIT DO
      IF f$ > Cod.Cod THEN b = m + 1 ELSE t = m - 1
   LOOP
END FUNCTION

DEFSNG A-Z
SUB KeyPres (f$)
    DO: f$ = INKEY$: LOOP WHILE f$ = ""
    f$ = UCASE$(f$)
END SUB

SUB OpenFiles ()
    CLOSE 1:  OPEN "..\Master\Codes   .Mas" FOR RANDOM AS #1 LEN = LEN(Cod)
    CLOSE 10: OPEN "..\DataFile\Inventor.Mas" FOR RANDOM AS #10 LEN = LEN(Inv)
    CLOSE 22: OPEN "..\DataFile\Activity.Mas" FOR RANDOM AS #22 LEN = LEN(Act)
END SUB

SUB WinMssg (f$)
    r = 16
    PCOPY 0, 3
    COLOR 17, 7
    LOCATE r + 1, 5: PRINT STRING$(4 + LEN(f$), " ");
    LOCATE r + 2, 5: PRINT "  "; f$; "  ";
    LOCATE r + 3, 5: PRINT STRING$(4 + LEN(f$), " ");
    COLOR 8, 0
    Picture r + 2, 4, 1, b$: LOCATE r + 2, 4: PRINT b$;
    Picture r + 3, 4, 1, b$: LOCATE r + 3, 4: PRINT b$;
    Picture r + 4, 4, 4 + LEN(f$), b$: LOCATE r + 4, 4: PRINT b$;
    SOUND 350, 3: KeyPres f$
    PCOPY 3, 0
END SUB

