DEF SEG = 0'determine type of monitor
IF (PEEK(&H410) AND &H30) <> &H30 THEN SG = &HB800 ELSE SG = &HB000
CLS
COLOR 11, 1

PRINT : PRINT : PRINT
LOCATE , 21: PRINT "ษออออออออออออออออออออออออออออออออออออออป"
LOCATE , 21: PRINT "บ                                      บ"
LOCATE , 21: PRINT "บ                                      บ"
LOCATE , 21: PRINT "วฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤถ"
LOCATE , 21: PRINT "บ                                      บ"
LOCATE , 21: PRINT "วฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤถ"
LOCATE , 21: PRINT "บ Written by                M. Dayah   บ"
LOCATE , 21: PRINT "ฬออออออัอออออออออออออออออออออออออออออออน"
LOCATE , 21: PRINT "บ  F1  ณ  Print Trial Balance.         บ"
LOCATE , 21: PRINT "บ  F2  ณ  Print Income Statement.      บ"
LOCATE , 21: PRINT "บ  F3  ณ  Print Balance Sheet.         บ"
LOCATE , 21: PRINT "บ  F4  ณ                               บ"
LOCATE , 21: PRINT "บ  F5  ณ  Income Statement Picture.    บ"
LOCATE , 21: PRINT "บ  F6  ณ  Balance Sheet Picture.       บ"
LOCATE , 21: PRINT "บ  F7  ณ                               บ"
LOCATE , 21: PRINT "บ  F8  ณ  End-of-Month Closing.        บ"
LOCATE , 21: PRINT "บ  F9  ณ  End-of-Year Closing.         บ"
LOCATE , 21: PRINT "บ  F0  ณ  Exit Financial Statements.   บ"
LOCATE , 21: PRINT "ศออออออฯอออออออออออออออออออออออออออออออผ"
COLOR 14, 0: LOCATE 5, 22: PRINT "     Processed Foods Corporation      "
             LOCATE 6, 22: PRINT "       CUSTOM  FOODS  DIVISION        "
COLOR 10, 4: LOCATE 8, 22: PRINT "        FINANCIAL  STATEMENTS         "
COLOR 15, 0: LOCATE 10, 35: PRINT " MAIN MENU "
DEF SEG = SG: BSAVE "Screen.Mnu", 0, 4000

