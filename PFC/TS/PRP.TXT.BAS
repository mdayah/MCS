DEFINT A-Z
DEFLNG L
DECLARE FUNCTION Julian& (D0$)
DECLARE FUNCTION DayMath$ (d1$, s)
DECLARE FUNCTION FJulian$ (L)
DECLARE SUB Heading ()
DECLARE SUB TotalHours ()
DECLARE SUB DailyHours (x, Y)
DECLARE SUB RoundQ ()
DECLARE SUB SaveWin ()
DECLARE SUB RestWin ()
DECLARE SUB TimeDate ()
DECLARE SUB KeyHit (f$)
DECLARE SUB HitKey (f$)
DECLARE SUB WinEmp (f$)
DECLARE SUB Picture (r, c, s, f$)
DECLARE SUB EntryT (e, b)
DECLARE SUB EntryD (r, c, e, b, f$)
DECLARE SUB EntryS (r, c, s, e, b, f$)
DECLARE SUB EntryU (r, c, s, e, b, f$)
DECLARE SUB EntryN (r, c, s, d, e, b, f$)

TYPE Employee
		 Num AS STRING * 2
		 Nam AS STRING * 24
		 Ssn AS STRING * 11
		 Pay AS STRING * 8
		 Bil AS STRING * 8
		 END TYPE
TYPE TimeCard
		 Clk AS STRING * 112
		 Thr AS STRING * 42
		 Hrs AS STRING * 6
		 Reg AS STRING * 6
		 Ovt AS STRING * 6
		 END TYPE
TYPE Index
		 Grp AS STRING * 1
		 Nam AS STRING * 24
		 Num AS STRING * 2
		 END TYPE

		 DIM SHARED Emp AS Employee
		 DIM SHARED Inx AS Index
		 DIM Tim AS TimeCard
		
		 DIM SHARED Day(1 TO 12) AS INTEGER
		 DIM SHARED Clk(0 TO 6, 0 TO 3) AS STRING * 4
		 DIM SHARED Hrs(0 TO 6) AS STRING * 6
		 DIM SHARED Thr(0 TO 2) AS SINGLE
		 DIM SHARED d       AS INTEGER
		 DIM SHARED t       AS INTEGER
		 DIM SHARED FDat    AS STRING
		 DIM SHARED TDat    AS STRING
		 DIM SHARED LineNum AS INTEGER
		 DIM SHARED PageNum AS INTEGER
		 DIM SHARED Segment AS INTEGER
		 DIM WeekDay$(0 TO 6)
		
		ON ERROR GOTO Errors

		FOR Y = 1 TO 12: READ Day(Y): NEXT
		FOR Y = 0 TO 6: READ WeekDay$(Y): NEXT

KEY OFF: KEY 1, "1": KEY 2, "2": KEY 3, "3": KEY 4, "4": KEY 5, "5"
				 KEY 6, "6": KEY 7, "7": KEY 8, "8": KEY 9, "9": KEY 10, "0"
		CLS
MainMenu: '==================================================================
10  DEF SEG = Segment: BLOAD "Screen.MNU", 0: DEF SEG
20  HitKey f$
		IF f$ = CHR$(27) OR f$ = "0" GOTO Terminate
		Choice = VAL(f$)
		ON Choice GOTO TimeCard, TimeSheet, Employee, ListEmp
		GOTO 10
TimeCard: '==================================================================
		GOSUB SortEmp
		DEF SEG = Segment: BLOAD "Screen.Tim", 0: DEF SEG
		ERASE Clk, Hrs, Thr
110 EntryN 5, 30, 2, 0, e, b, Emp.Num: IF e THEN 10 ELSE IF b THEN 110
		IF Emp.Num < " 1" THEN WinEmp f$: IF f$ = "" THEN 110
		GET #1, VAL(Emp.Num), Emp
		IF Emp.Nam < "!" THEN BEEP: GOTO 110
		LOCATE 5, 30: PRINT Emp.Num; " "; Emp.Nam;
		GET #2, VAL(Emp.Num), Tim

		   x = 0: COLOR 14, 0
		   FOR d = 0 TO 6: FOR t = 0 TO 3
		   Clk(d, t) = MID$(Tim.Clk, 1 + x, 4): x = x + 4
		   LOCATE 7 + 2 * d, 34 + 5 * t: PRINT Clk(d, t)
		   NEXT t, d
		   x = 0: COLOR 15, 2
		   FOR d = 0 TO 6
		   Hrs(d) = MID$(Tim.Thr, 1 + x, 6): x = x + 6
		   Thr(0) = Thr(0) + VAL(Hrs(d))
		   LOCATE 7 + 2 * d, 56: PRINT Hrs(d)
		   NEXT d
		   TotalHours
		   COLOR 15, 6

112 FOR d = 0 TO 6: FOR t = 0 TO 3
		EntryT e, b: IF e THEN 10 ELSE IF b = -1 THEN EXIT FOR
		IF b THEN t = t - 2: IF t < -1 THEN t = 2: d = d - 1: IF d < 0 THEN d = 6
		NEXT t
		IF b = -1 THEN EXIT FOR
		NEXT d
		IF b = -1 THEN
		   RoundQ
		   LOCATE 25, 18: PRINT "  One moment please,  S A V I N G  Timecard  ";
		   Picture 21, 56, 6, Tim.Hrs
		   Picture 22, 56, 6, Tim.Reg
		   Picture 23, 56, 6, Tim.Ovt
		   f$ = "": FOR d = 0 TO 6: FOR t = 0 TO 3: f$ = f$ + Clk(d, t): NEXT t, d: Tim.Clk = f$
		   f$ = "": FOR d = 0 TO 6: f$ = f$ + Hrs(d): NEXT d: Tim.Thr = f$
		   PUT #2, VAL(Emp.Num), Tim
		   b = 0: ErrSw1 = 1: ErrSw4 = 1
		   GOTO TimeCard
		END IF
		GOTO 112
TimeSheet: '===================================================================
		GOSUB SortEmp
200 LOCATE 13, 30: PRINT "Print Employees Timecards."
		ERASE Thr: ErrSw1 = 0
		LOCATE 23, 20: PRINT "Enter work week starting date:           "
210 EntryD 23, 51, e, b, Ending$: IF e THEN 10 ELSE IF b THEN 210
		IF Ending$ < "0" THEN BEEP: GOTO 210
		FOR x = 1 TO 99
		TimeDate
		GET #6, x, Inx
		GET #2, VAL(Inx.Num), Tim
		IF Tim.Hrs > "  0.00" THEN
				GET #1, VAL(Inx.Num), Emp
				LOCATE 23, 20: PRINT USING " & & & "; Emp.Num; Emp.Nam; Emp.Ssn
				LPRINT CHR$(27); "@"; CHR$(27); "M";
				WIDTH LPRINT 255
				LPRINT : LPRINT : LPRINT
				LPRINT TAB(19); "1"; TAB(27); "2"; TAB(39); Emp.Ssn; TAB(65); Emp.Nam
				LPRINT : LPRINT : LPRINT
		   
				Y = 0
				FOR d = 0 TO 6: FOR t = 0 TO 3
				Clk(d, t) = MID$(Tim.Clk, 1 + Y, 4): Y = Y + 4
				IF ASC(Clk(d, t)) = 0 THEN Clk(d, t) = "    "
				NEXT t, d
		   
				Y = 0
				FOR d = 0 TO 6
				Hrs(d) = MID$(Tim.Thr, 1 + Y, 6): Y = Y + 6
				LPRINT TAB(27); LEFT$(DayMath$(Ending$, d), 5);
				LPRINT TAB(35); Clk(d, 0);
				IF VAL(Clk(d, 3)) > 0 THEN
				   LPRINT TAB(43); Clk(d, 3);
				ELSE
				   LPRINT TAB(43); Clk(d, 1);
				END IF
				DailyHours I, O
				LPRINT USING "##.## "; O / 100;
				LPRINT Hrs(d)
				LPRINT
				NEXT d
		   
				LPRINT TAB(53); Tim.Hrs; TAB(62); "Processed Foods Corporation"
				LPRINT : LPRINT : LPRINT : LPRINT : LPRINT : LPRINT : LPRINT
				LPRINT TAB(61); Tim.Reg; TAB(70); Emp.Pay; TAB(82); Tim.Ovt
				LPRINT
				LPRINT TAB(62); LEFT$(DayMath$(Ending$, 6), 5)
				LPRINT
				LPRINT TAB(61); Tim.Reg; TAB(70); Emp.Bil
				LPRINT
				LPRINT
				LPRINT : LPRINT : LPRINT : LPRINT : LPRINT : LPRINT
		END IF
		NEXT x
		CLOSE
		NAME "TimeCard.Mas" AS "TC-" + LEFT$(DATE$, 5) + ".DTA"
		SHELL "copy Timecard.TMP Timecard.Mas"
		GOTO 10
Employee: '==================================================================
		GOSUB SortEmp
		DEF SEG = Segment: BLOAD "Screen.EMP", 0: DEF SEG : f$ = "  "
500 EntryN 8, 37, 2, 0, e, b, Emp.Num: IF e THEN 10 ELSE IF b THEN 500
		IF Emp.Num < " 1" THEN WinEmp f$: IF f$ = "" THEN 500
		GET #1, VAL(Emp.Num), Emp
		LOCATE 8, 37: PRINT Emp.Num
		LOCATE , 37:  PRINT Emp.Nam
		LOCATE , 37:  PRINT Emp.Ssn
		LOCATE , 37:  PRINT Emp.Pay
		LOCATE , 37:  PRINT Emp.Bil
510 EntryS 9, 37, 24, e, b, Emp.Nam:    IF e THEN 10 ELSE IF b THEN 500
511 EntryS 10, 37, 11, e, b, Emp.Ssn:   IF e THEN 10 ELSE IF b THEN 510
512 EntryN 11, 37, 8, 2, e, b, Emp.Pay: IF e THEN 10 ELSE IF b THEN 511
	IF Emp.Pay < "    0.01" THEN BEEP: GOTO 512
513 EntryN 12, 37, 8, 2, e, b, Emp.Bil: IF e THEN 10 ELSE IF b THEN 512
	IF Emp.Bil < "    0.01" THEN BEEP: GOTO 513
		IF Emp.Nam > "!" THEN
		   COLOR 15, 4: LOCATE 14, 17: SOUND 1200, 2
		   PRINT "  Press [*] to save or [E] to erase employee  ";
		   KeyHit f$
		   IF f$ = "*" THEN
				  Inx.Grp = " "
				  Inx.Nam = Emp.Nam
				  Inx.Num = Emp.Num
				  PUT #1, VAL(Emp.Num), Emp
				  PUT #4, VAL(Emp.Num), Inx
				  Sort = 1
				  GOTO Employee
		   END IF
		   IF f$ = "E" THEN
			  f$ = Emp.Num
			  PUT #1, VAL(f$):
			  GET #1, VAL(f$), Emp
			  Emp.Num = f$
			  PUT #1, VAL(f$), Emp
			  Inx.Grp = "ÿ"
			  Inx.Nam = Emp.Nam
			  Inx.Num = Emp.Num
			  PUT #4, VAL(Emp.Num), Inx
			  Sort = 1
			  GOTO Employee
		   END IF
		   COLOR 14, 4: LOCATE 14, 17
		   PRINT " Press [Esc] to return to menu without saving "
		END IF
		GOTO 510
ListEmp: '===================================================================
		GOSUB SortEmp
		PageNum = 0: Heading
		FOR x = 1 TO 99
		GET #6, x, Inx
		GET #1, VAL(Inx.Num), Emp
		IF Emp.Nam > "!" THEN
		   LPRINT USING "&  "; Emp.Num; Emp.Nam; Emp.Ssn; Emp.Pay; Emp.Bil
		   LineNum = LineNum + 1: IF LineNum > 60 THEN Heading
		END IF
		NEXT
		GOTO 10
SortEmp: '===================================================================
		CLOSE
		IF Sort THEN
		   SHELL "Sortf Employee.INX Employee.NAM /L27 /+1,27 /Q"
		   Sort = 0
		END IF
OpenFiles: '=================================================================
		OPEN "Employee.MAS" FOR RANDOM AS #1 LEN = LEN(Emp)
		OPEN "TimeCard.MAS" FOR RANDOM AS #2 LEN = LEN(Tim)
		OPEN "Employee.INX" FOR RANDOM AS #4 LEN = LEN(Inx)
		OPEN "Employee.NAM" FOR RANDOM AS #6 LEN = LEN(Inx)
		RETURN
Errors: '====================================================================
		LOCATE 24, 1: PRINT "Error number "; ERR; "  Line number "; ERL; : f$ = INPUT$(1)
Terminate: '=================================================================
		CLS : CLOSE : SYSTEM
ArrayData: '=================================================================
		DATA 31%,28%,31%,30%,31%,30%,31%,31%,30%,31%,30%,31%
		DATA "Monday   ", "Tuesday  ","Wednesday", "Thursday ", "Friday   ", "Saturday ", "Sunday   "

DEFINT L
SUB DailyHours (Hours, Lunch)
		'In = 100 * VAL(LEFT$(Clk(d, 0), 2)) + VAL(RIGHT$(Clk(d, 0), 2)) / .6
		'Ou = 100 * VAL(LEFT$(Clk(d, 3), 2)) + VAL(RIGHT$(Clk(d, 3), 2)) / .6
		'IF Ou < In THEN Hours = 1200 + Ou - In ELSE Hours = Ou - In
		'In = 100 * VAL(LEFT$(Clk(d, 1), 2)) + VAL(RIGHT$(Clk(d, 1), 2)) / .6
		'Ou = 100 * VAL(LEFT$(Clk(d, 2), 2)) + VAL(RIGHT$(Clk(d, 2), 2)) / .6
		'IF Ou < In THEN Lunch = 1200 + Ou - In ELSE Lunch = Ou - In
	   
		 In = 100 * VAL(LEFT$(Clk(d, 0), 2)) + VAL(RIGHT$(Clk(d, 0), 2)) / .6
		 Ou = 100 * VAL(LEFT$(Clk(d, 1), 2)) + VAL(RIGHT$(Clk(d, 1), 2)) / .6
		 IF Ou < In THEN Befor = 1200 + Ou - In ELSE Befor = Ou - In
		 In = 100 * VAL(LEFT$(Clk(d, 2), 2)) + VAL(RIGHT$(Clk(d, 2), 2)) / .6
		 Ou = 100 * VAL(LEFT$(Clk(d, 3), 2)) + VAL(RIGHT$(Clk(d, 3), 2)) / .6
		 IF Ou < In THEN After = 1200 + Ou - In ELSE After = Ou - In
		 Hours = Befor + After
		 IF Clk(d, 1) > "   1" AND Clk(d, 2) > "   1" THEN
			In = 100 * VAL(LEFT$(Clk(d, 1), 2)) + VAL(RIGHT$(Clk(d, 1), 2)) / .6
			Ou = 100 * VAL(LEFT$(Clk(d, 2), 2)) + VAL(RIGHT$(Clk(d, 2), 2)) / .6
			IF Ou < In THEN Lunch = 1200 + Ou - In ELSE Lunch = Ou - In
		 ELSE
			Lunch = 0
		 END IF
		 Hours = Hours + Lunch
END SUB

DEFSNG A-R, T-Z
FUNCTION DayMath$ (d1$, s)
		DayMath$ = FJulian$(Julian&(d1$) + s)
END FUNCTION

DEFINT A-R, T-Z
SUB EntryD (r, c, e, b, f$)
		 e = 0: b = 0: f = 1
		 COLOR 15, 1: LOCATE r, c, 0: PRINT f$;
		 x = 0
d10: LOCATE r, c + x, 1
		 IF x = 2 THEN PRINT "-"; : x = x + 1
		 IF x = 5 THEN PRINT "-19"; : x = x + 3
		 DO: ky$ = INKEY$: LOOP WHILE ky$ = ""
		 IF ky$ = CHR$(27) THEN e = 1: EXIT SUB             '<escape>
		 IF ky$ = CHR$(0) + "M" THEN f = 0: GOTO d15'right
		 IF ky$ = CHR$(0) + "K" THEN
				IF x = 3 OR x = 6 THEN x = x - 2 ELSE x = x - 1
				IF x < 0 THEN b = 1: GOTO d20
		 END IF
		 IF ky$ = CHR$(0) + "H" THEN b = 1: GOTO d20
		 IF ky$ = CHR$(0) + "P" THEN GOTO d20
		 IF f THEN                                          '<First >
				IF ky$ = CHR$(8) THEN b = 1: GOTO d30           '<BkSpc >
				IF ky$ = CHR$(13) GOTO d30                      '<Enter >
				f = 0: PRINT SPACE$(10): LOCATE r, c
		 END IF
		 IF ky$ = CHR$(13) GOTO d20                         '<Return>
		 IF ky$ = CHR$(8) THEN                              '<BkSpc >
				IF x = 3 OR x = 6 THEN x = x - 2 ELSE x = x - 1
				PRINT " "; : IF x < 0 THEN b = 1: f$ = "          ": GOTO d30
		 END IF
		 IF INSTR("0123456789", ky$) = 0 THEN GOTO d10      '<Print >
		 PRINT ky$                                          '<Reject>
d15: x = x + 1: IF x > 9 THEN x = 9: SOUND 640, 1
		 GOTO d10
d20: Picture r, c, 10, f$
		 Month = VAL(LEFT$(f$, 2))
		 Day = VAL(MID$(f$, 4, 2))
		 Year = VAL(RIGHT$(f$, 2))
		 IF (Year MOD 4) THEN Day(2) = 28 ELSE Day(2) = 29
		 IF Month > 12 OR Month < 1 THEN x = 0: BEEP: b = 0: GOTO d10
		 IF Day > Day(Month) OR Day < 1 THEN x = 2: BEEP: b = 0: GOTO d10
		 IF RIGHT$(f$, 4) > "1999" OR RIGHT$(f$, 4) < "1970" THEN x = 6: BEEP: b = 0: GOTO d10
d30: COLOR 14, 0: LOCATE r, c, 0: PRINT f$;
END SUB

SUB EntryN (r, c, s, d, e, b, f$)
		 e = 0: b = 0: f = 1
		 p$ = STRING$(s, "#"): IF d > 0 THEN MID$(p$, s - d, 1) = "."
		 c$ = STRING$(s, "9"): IF d > 0 THEN MID$(c$, s - d, 1) = "."
		 COLOR 15, 1: LOCATE r, c, 0: PRINT f$;
n10: LOCATE r, c + x, 1
		 DO: ky$ = INKEY$: LOOP WHILE ky$ = ""
		 IF ky$ = CHR$(27) THEN e = 1: GOTO n30
		 IF ky$ = CHR$(0) + "M" THEN x = x + 1: IF x = s THEN f = 0: GOTO n20 ELSE GOTO n10 'right
		 IF ky$ = CHR$(0) + "K" THEN x = x - 1: IF x < 0 THEN b = 1: GOTO n20 ELSE GOTO n10 'left
		 IF ky$ = CHR$(0) + "H" THEN b = 1: GOTO n20
		 IF ky$ = CHR$(0) + "P" THEN GOTO n20
		 IF INSTR(" 0123456789.*" + CHR$(13) + CHR$(8), ky$) = 0 THEN GOTO n10
		 IF f THEN
				IF ky$ = "*" THEN b = -1: GOTO n30
				IF ky$ = CHR$(13) GOTO n30
				IF ky$ = CHR$(8) THEN b = 1: GOTO n30
				PRINT SPACE$(s); : LOCATE r, c: f = 0
		 END IF
		 IF ky$ = CHR$(13) THEN GOTO n20
		 IF ky$ = CHR$(8) THEN PRINT " "; : x = x - 1: IF x < 0 THEN b = 1: GOTO n20 ELSE GOTO n10
		 PRINT ky$;
n15: x = x + 1: IF x > s - 1 THEN SOUND 640, 1: x = s - 1
		 GOTO n10
n20: Picture r, c, s, f$: LOCATE r, c
		 IF VAL(f$) > VAL(c$) THEN BEEP: x = s - 1: GOTO n10
		 IF VAL(f$) > 0 THEN PRINT USING p$; VAL(f$);  ELSE PRINT SPACE$(s);
		 Picture r, c, s, f$
n30: COLOR 14, 0: LOCATE r, c, 0: PRINT f$;
END SUB

STATIC SUB EntryS (r, c, s, e, b, f$)
		 x = 0: e = 0: b = 0: f = 1
		 COLOR 15, 1: LOCATE r, c, 0: PRINT f$;
s10: LOCATE r, c + x, 1
		 DO: ky$ = INKEY$: LOOP WHILE ky$ = ""
		 IF ky$ = CHR$(27) THEN e = 1: GOTO s30
		 IF ky$ = CHR$(0) + "M" THEN f = 0: x = x + 1: IF x = s THEN f = 0: GOTO s20 ELSE GOTO s10
		 IF ky$ = CHR$(0) + "K" THEN x = x - 1: IF x < 0 THEN b = 1: GOTO s20 ELSE GOTO s10
		 IF ky$ = CHR$(0) + "H" THEN b = 1: GOTO s20
		 IF ky$ = CHR$(0) + "P" THEN GOTO s20
		 IF f THEN
				IF ky$ = CHR$(8) THEN b = 1: GOTO s30
				IF ky$ = CHR$(13) THEN GOTO s30
				PRINT SPC(s); : LOCATE r, c: f = 0
		 END IF
		 IF ky$ = CHR$(8) THEN PRINT " "; : x = x - 1: IF x < 0 THEN b = 1: GOTO s20
		 IF ky$ = CHR$(13) THEN GOTO s20
		 IF ky$ < CHR$(32) THEN GOTO s10
		 LOCATE r, c + x: PRINT ky$;
s15: x = x + 1: IF x > s - 1 THEN SOUND 640, .2: x = x - 1
		 GOTO s10
s20: Picture r, c, s, f$
s30: COLOR 14, 0: LOCATE r, c, 0: PRINT f$;
END SUB

SUB EntryT (e, b)
		 r = 7 + 2 * d: c = 34 + 5 * t
t10: EntryN r, c, 4, 0, e, b, Clk(d, t): IF e THEN EXIT SUB ELSE IF b GOTO t30
		 IF Clk(d, t) > "2400" THEN BEEP: GOTO t10
		 IF Clk(d, 1) > "    " AND Clk(d, 0) < "   1" THEN BEEP: GOTO t10
		 IF Clk(d, 2) > "    " AND Clk(d, 1) < "   1" THEN BEEP: GOTO t10
		 IF Clk(d, 3) > "    " AND Clk(d, 0) < "   1" THEN BEEP: GOTO t10
		 Thr(0) = Thr(0) - VAL(Hrs(d))
		 DailyHours Hours, Lunch
		 COLOR 15, 2: LOCATE r, 56, 0: PRINT USING "###.##"; (Hours - Lunch) / 100
		 Picture r, 56, 6, s$
		 Hrs(d) = s$: Thr(0) = Thr(0) + VAL(s$)
		 TotalHours
t30: COLOR 14, 0: LOCATE r, c, 0: PRINT Clk(d, t);
END SUB

SUB EntryU (r, c, s, e, b, f$)
		 x = 0: e = 0: b = 0: f = 1
		 COLOR 15, 1: LOCATE r, c, 0: PRINT f$;
u10: LOCATE r, c + x, 1
		 DO: ky$ = INKEY$: LOOP WHILE ky$ = ""
		 IF ky$ = CHR$(27) THEN e = 1: GOTO u30
		 IF ky$ = CHR$(0) + "M" THEN f = 0: x = x + 1: IF x = s THEN f = 0: GOTO u20 ELSE GOTO u10
		 IF ky$ = CHR$(0) + "K" THEN x = x - 1: IF x < 0 THEN b = 1: GOTO u20 ELSE GOTO u10
		 IF ky$ = CHR$(0) + "H" THEN b = 1: GOTO u20
		 IF ky$ = CHR$(0) + "P" THEN GOTO u20
		 IF f THEN
				IF ky$ = CHR$(8) THEN b = 1: GOTO u30
				IF ky$ = CHR$(13) THEN GOTO u30
				PRINT SPC(s); : LOCATE r, c: f = 0
		 END IF
		 IF ky$ = CHR$(8) THEN PRINT " "; : x = x - 1: IF x < 0 THEN b = 1: GOTO u20
		 IF ky$ = CHR$(13) THEN GOTO u20
		 IF ky$ < CHR$(32) THEN GOTO u10
		 LOCATE r, c + x: PRINT UCASE$(ky$);
u15: x = x + 1: IF x > s - 1 THEN SOUND 640, .2: x = x - 1
		 GOTO u10
u20: Picture r, c, s, f$
u30: COLOR 14, 0: LOCATE r, c, 0: PRINT f$;
END SUB

DEFLNG A-Z
FUNCTION FJulian$ (J)
				t1 = J - 1721119
				Y1 = INT((4 * t1 - 1) / 146097)
				t1 = 4 * t1 - 1 - 146097 * Y1
				d1 = INT(t1 / 4)
				t1 = INT((4 * d1 + 3) / 1461)
				d1 = 4 * d1 + 3 - 1461 * t1
				d1 = INT((d1 + 4) / 4)
				m1 = INT((5 * d1 - 3) / 153)
				d1 = 5 * d1 - 3 - 153 * m1
				d1 = INT((d1 + 5) / 5)
				Y1 = 100 * Y1 + t
				IF m1 < 10 THEN
				   m1 = m1 + 3
				ELSE
				   m1 = m1 - 9
				   Y1 = Y1 + 1
				END IF
				d1$ = RIGHT$("00" + MID$(STR$(d1), 2), 2)
				m1$ = RIGHT$("00" + MID$(STR$(m1), 2), 2)
				FJulian$ = m1$ + "-" + d1$ + "-" + RIGHT$(STR$(Y1), 4)
END FUNCTION

DEFSNG A-Z
SUB Heading ()
		 LPRINT CHR$(12); CHR$(27); "@"; : WIDTH "LPT1:", 255
		 LPRINT CHR$(27); "E";
		 PageNum = PageNum + 1: LineNum = 13
		 LPRINT "Date: "; DATE$; TAB(45); "     PROCESSED FOODS CORPORATION      "; TAB(125); "Page: "; PageNum
		 LPRINT "Time: "; TIME$; TAB(45); "707 Willow Avenue, Knoxville, TN 37915"
		 LPRINT :         LPRINT TAB(45); "          COBBLE  EMPLOYEES           ": LPRINT
		 LPRINT "No  Employee Name             Social Sec.  Pay Rate  Billing "
		 LPRINT "==  ========================  ===========  ========  ========"
END SUB

SUB HitKey (f$)
		DO: f$ = INKEY$: LOOP WHILE f$ <> ""
		DO: f$ = INKEY$: TimeDate: LOOP WHILE f$ = ""
END SUB

DEFLNG A-Z
FUNCTION Julian (D0$)
		Mn = VAL(MID$(D0$, 1, 2))
		Dy = VAL(MID$(D0$, 4, 2))
		Yr = VAL(MID$(D0$, 7, 4))
		IF Mn > 2 THEN
		   Temp = Mn - 3
		   Temp2 = Yr
		ELSE
		   Temp = Mn + 9
		   Temp2 = Yr - 1
		END IF
		Temp3 = INT(Temp2 / 100): T4 = Temp2 - 100 * Temp3
		Julian = INT(146097 * Temp3 / 4) + Dy + INT(1461 * T4 / 4) + 1721119 + INT((153 * Temp + 2) / 5)
END FUNCTION

DEFSNG A-Z
SUB KeyHit (f$)
		DO: f$ = INKEY$: LOOP WHILE f$ <> ""
		DO: f$ = INKEY$: LOOP WHILE f$ = "": f$ = UCASE$(f$)
END SUB

DEFINT A-Z
SUB Picture (x, Y, s, f$)
		f$ = ""
		FOR z = Y TO Y + s - 1
		f$ = f$ + CHR$(SCREEN(x, z))
		NEXT
END SUB

DEFSNG A-Z
SUB RestWin ()
		CALL MhMove(VARSEG(Wind(0)), 0, 4000, Segment, 0)
END SUB

SUB RoundQ ()
		H = Thr(0) - FIX(Thr(0))
		SELECT CASE H
		   CASE IS > .874
				  H = 1
		   CASE IS > .624
				  H = .75
		   CASE IS > .374
				  H = .5
		   CASE IS > .124
				  H = .25
		   CASE ELSE
				  H = 0
		END SELECT
		Thr(0) = FIX(Thr(0)) + H
		TotalHours
END SUB

SUB SaveWin ()
		CALL MhMove(Segment, 0, 4000, VARSEG(Wind(0)), 0)
END SUB

SUB TimeDate ()
 COLOR 0, 6
 LOCATE 10, 22, 0: PRINT DATE$
 LOCATE 10, 49: PRINT " "; TIME$; " ";
END SUB

DEFINT A-Z
SUB TotalHours ()
		IF Thr(0) > 40 THEN Thr(1) = 40: Thr(2) = Thr(0) - 40 ELSE Thr(1) = Thr(0): Thr(2) = 0
		COLOR 11, 6
		LOCATE 21, 56: PRINT USING "###.##"; Thr(0)
		LOCATE 22, 56: PRINT USING "###.##"; Thr(1)
		LOCATE 23, 56: PRINT USING "###.##"; Thr(2)
END SUB

SUB WinEmp (f$)
		SaveWin
		Bot = 1: Top = 99: r = 5: n = 1: GOSUB T2
t1: GET #6, n, Inx
		COLOR 15, 1: LOCATE r, 41: PRINT USING "&ณ&"; Inx.Num; Inx.Nam
		KeyHit n$
		COLOR 15, 6: LOCATE r, 41: PRINT USING "&ณ&"; Inx.Num; Inx.Nam
		SELECT CASE n$
		CASE CHR$(13)
				Picture r, 41, 2, f$
				GET #1, VAL(f$), Emp
				GOTO T3
		CASE CHR$(0) + "P", CHR$(0) + "M" 'Dn
				IF n + 1 > 99 GOTO t1 ELSE n = n + 1
				IF r + 1 > 19 THEN CALL scroll(41, 5, 67, 19, 1) ELSE r = r + 1
		CASE CHR$(0) + "H", CHR$(0) + "K" 'Up
				IF n - 1 < 1 GOTO t1 ELSE n = n - 1
				IF r - 1 < 5 THEN CALL BkScroll(41, 5, 67, 19, 1) ELSE r = r - 1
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
				f$ = "": GOTO T3
		END SELECT
		GOTO t1

T2: COLOR 15, 6: LOCATE 4, 40: PRINT "ษออัออออออออออออออออออออออออป"
		FOR x = Bot TO Bot + 14: GET #6, x, Inx
		LOCATE , 40: PRINT USING "บ&ณ&บ"; Inx.Num; Inx.Nam
		NEXT
		LOCATE , 40: PRINT "ศออฯออออออออออออออออออออออออผ"
		RETURN
T3: RestWin
		COLOR 14, 0
END SUB

