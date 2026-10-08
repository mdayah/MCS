'*****THIS PROGRAM WILL GENERATE THE SCREENS FOR ACCOUNTS RECEIVALBE PROGRAM.
DEF SEG = 0'determine type of monitor
IF (PEEK(&H410) AND &H30) <> &H30 THEN SG = &HB800 ELSE SG = &HB000
OUT &H3D8, 9

COLOR 11, 1: CLS
PRINT : PRINT : PRINT
LOCATE , 21: PRINT "ษออออออออออออออออออออออออออออออออออออออป"
LOCATE , 21: PRINT "บ                                      บ"
LOCATE , 21: PRINT "บ                                      บ"
LOCATE , 21: PRINT "วฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤถ"
LOCATE , 21: PRINT "บ                                      บ"
LOCATE , 21: PRINT "วฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤถ"
LOCATE , 21: PRINT "บ Written by                M. Dayah   บ"
LOCATE , 21: PRINT "ฬออออออัอออออออออออออออออออออออออออออออน"
LOCATE , 21: PRINT "บ  F1  ณ  Enter New Transactions.      บ"
LOCATE , 21: PRINT "บ  F2  ณ  Update Old Transaction.      บ"
LOCATE , 21: PRINT "บ  F3  ณ  List New Journal Entries.    บ"
LOCATE , 21: PRINT "บ  F4  ณ  List New Entries Summary.    บ"
LOCATE , 21: PRINT "บ  F5  ณ  List All Journal Entries.    บ"
LOCATE , 21: PRINT "บ  F6  ณ  List All Entries Summary.    บ"
LOCATE , 21: PRINT "บ  F7  ณ  Modify Chart of Accounts.    บ"
LOCATE , 21: PRINT "บ  F8  ณ  Backup All Data Files.       บ"
LOCATE , 21: PRINT "บ  F9  ณ  Close End-of-Period.         บ"
LOCATE , 21: PRINT "บ  F0  ณ  Exit General Ledger.         บ"
LOCATE , 21: PRINT "ศออออออฯอออออออออออออออออออออออออออออออผ"
COLOR 14, 0: LOCATE 5, 22: PRINT "     Processed Foods Corporation      "
             LOCATE 6, 22: PRINT "       CUSTOM  FOODS  DIVISION        "
COLOR 11, 1: LOCATE 8, 27: PRINT "G E N E R A L   L E D G E R"
COLOR 15, 0: LOCATE 10, 35: PRINT " MAIN MENU "
DEF SEG = SG: BSAVE "Screen.Mnu", 0, &H1000

COLOR 3
PRINT "ฺNoย     A C C O U N T         ฟ ษออออออออออออัออออออออออออออออออออออออออออออออป";
PRINT "ณ  ณ                           ณ บ Account No.ณ                                บ";
PRINT "ณ  ณ                           ณ บ Discriptionณ                                บ";
PRINT "ณ  ณ                           ณ วฤฤฤฤฤฤฤฤฤฤฤฤลฤฤฤฤยฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤถ";
PRINT "ณ  ณ                           ณ บ   Credit toณ    ณ                           บ";
PRINT "ณ  ณ                           ณ วฤฤฤฤฤฤฤฤฤฤฤฤลฤฤฤฤลฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤถ";
PRINT "ณ  ณ                           ณ บ        Typeณ    ณ    1  Asset               บ";
PRINT "ณ  ณ                           ณ วฤฤฤฤฤฤฤฤฤฤฤฤมฤฤฤฤู    2  Liability           บ";
PRINT "ณ  ณ                           ณ บ                      3  Equity              บ";
PRINT "ณ  ณ                           ณ บ                      4  Revenu              บ";
PRINT "ณ  ณ                           ณ บ                      5  Expense             บ";
PRINT "ณ  ณ                           ณ ศอออออออออออออออออออออออออออออออออออออออออออออผ";
PRINT "ณ  ณ                           ณ ษอออออออออออออออออัอออออออออออออัอออออออออออออป";
PRINT "ณ  ณ                           ณ บ                 ณ  M O N T H  ณ   Y E A R   บ";
PRINT "ณ  ณ                           ณ บ                 รฤฤฤฤฤฤฤฤฤฤฤฤฤลฤฤฤฤฤฤฤฤฤฤฤฤฤถ";
PRINT "ณ  ณ                           ณ บ Begining Balanceณ             ณ             บ";
PRINT "ณ  ณ                           ณ บ           Debitsณ             ณ             บ";
PRINT "ณ  ณ                           ณ บ          Creditsณ             ณ             บ";
PRINT "ณ  ณ                           ณ บ   Ending Balanceณ             ณ             บ";
PRINT "ณ  ณ                           ณ ศอออออออออออออออออฯอออออออออออออฯอออออออออออออผ";
PRINT "ณ  ณ                           ณ ษอออออออออปษออออออออออออออออปษออออออออออออออออป";
PRINT "ณ  ณ                           ณ บ Display บบ      Move down บบ      Move Up   บ";
PRINT "ณ  ณ                           ณ บ Modify  บบ PgDn Next page บบ PgUp Page back บ";
PRINT "ณ  ณ                           ณ บ Erase   บบ End  Last Page บบ Home First Pageบ"; : LOCATE 25, 1
PRINT "ภNUม     C U S T O M E R       ู ศอออออออออผศออออออออออออออออผศออออออออออออออออผ";
OUT &H3D8, 9
COLOR 1, 15
FOR x = 2 TO 24: LOCATE x, 2
PRINT "  ณ                           ";
NEXT

COLOR 1, 3: LOCATE 1, 2: PRINT "No"; : LOCATE 1, 5: PRINT "      A C C O U N T        ";
         LOCATE 25, 2: PRINT "No"; : LOCATE 25, 5: PRINT "      A C C O U N T        ";
         LOCATE 14, 53: PRINT "  M O N T H  ";
         LOCATE 14, 67: PRINT "   Y E A R   ";
COLOR 14, 0
LOCATE 22, 36: PRINT "D"; : LOCATE , 47: PRINT CHR$(25); : LOCATE , 65: PRINT CHR$(24)
LOCATE , 36: PRINT "M"; : LOCATE , 47: PRINT "PgDn"; : LOCATE , 65: PRINT "PgUp"
LOCATE , 36: PRINT "E"; : LOCATE , 47: PRINT "End"; : LOCATE , 65: PRINT "Home";
DEF SEG = SG: BSAVE "screen.ACC", 0, &H1000
CLS
COLOR 3, 1:
PRINT
PRINT
PRINT
LOCATE , 3: PRINT "ษอออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออป"
LOCATE , 3: PRINT "บ ÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛ JOURNAL TRASACTIONS ENTRY ÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛ บ"
LOCATE , 3: PRINT "ศอออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออออผ"
LOCATE , 3: PRINT "ษอออออออัออออออออออัออออัอออออออออออออออออออออออออออออัออออออออออัออออออออออป"
LOCATE , 3: PRINT "บ TRANS ณ   DATE   ณ NO ณ        ACCOUNT NAME         ณ  DEBIT   ณ  CREDIT  บ"
LOCATE , 3: PRINT "วฤฤฤฤฤฤฤลฤฤฤฤฤฤฤฤฤฤลฤฤฤฤลฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤลฤฤฤฤฤฤฤฤฤฤลฤฤฤฤฤฤฤฤฤฤถ"
LOCATE , 3: PRINT "บ       ณ          ณ    ณ                             ณ          ณ          บ"
LOCATE , 3: PRINT "วฤฤฤฤฤฤฤมฤฤฤฤฤฤฤฤฤฤด    ณ                             ณ          ณ          บ"
LOCATE , 3: PRINT "บ                  ณ    ณ                             ณ          ณ          บ"
LOCATE , 3: PRINT "บ                  ณ    ณ                             ณ          ณ          บ"
LOCATE , 3: PRINT "บ                  ณ    ณ                             ณ          ณ          บ"
LOCATE , 3: PRINT "บ                  ณ    ณ                             ณ          ณ          บ"
LOCATE , 3: PRINT "บ                  ณ    ณ                             ณ          ณ          บ"
LOCATE , 3: PRINT "บ                  ณ    ณ                             ณ          ณ          บ"
LOCATE , 3: PRINT "บ                  ณ    ณ                             ณ          ณ          บ"
LOCATE , 3: PRINT "บ                  ณ    ณ                             ณ          ณ          บ"
LOCATE , 3: PRINT "วฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤลฤฤฤฤมฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤฤลฤฤฤฤฤฤฤฤฤฤลฤฤฤฤฤฤฤฤฤฤถ"
LOCATE , 3: PRINT "บ      DISCRIPTION ณ                                  ณ          ณ          บ"
LOCATE , 3: PRINT "ศออออออออออออออออออฯออออออออออออออออออออออออออออออออออฯออออออออออฯออออออออออผ": COLOR 15, 1
LOCATE , 3: PRINT "                      Hit [Esc] to return to Main Menu                       "
COLOR 14
LOCATE 5, 5: PRINT "ÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛ JOURNAL TRASACTIONS ENTRY ÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛ"
COLOR 11, 1: LOCATE 8, 5: PRINT "TRANS"; : LOCATE , 15: PRINT "DATE";
LOCATE , 24: PRINT "NO"; : LOCATE , 36: PRINT "ACCOUNT NAME";
LOCATE , 60: PRINT "DEBIT"; : LOCATE , 71: PRINT "CREDIT"
LOCATE 21, 10: PRINT "DISCRIPTION"
DEF SEG = SG: BSAVE "screen.JRN", 0, &H1000

