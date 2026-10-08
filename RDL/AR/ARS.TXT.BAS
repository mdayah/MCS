Segment = &HB800

COLOR 7, 0: CLS
PRINT
PRINT "ЩЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЫЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭбЭЭЭЭЭЭЭЭЭЭЭЭЭЭбЭЭЭЭЭЭЭЭЛ";
PRINT "К                     К                                Г Invoice Date Г        К";
PRINT "К Invoice NЇ ллллллл  К Client NЇ [  ]                 Г     Due Date Г        К";
PRINT "К                     К                                Г    Date Paid Г        К";
PRINT "К                     К                                Г Check Number Г        К";
PRINT "К                     К                                Г  Amount Paid Г$       К";
PRINT "ЬЭЭЭЭЭЭЭЭЭЭЭЭЭбЭЭЭбЭЭЭЪЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭбЭЭЭЭЭиЭЭбЭЭЭЭЭЭбЭЭЭЭЯбЭЭЭЭЭЭЭЙ";
PRINT "К   Patient   ГNumГ         Discription          ГPriceГQtГAmountГ Tax Г Total К";
PRINT "ЧФФФФФФФФФФФФФХФФФХФФФФФФФФФФФФФФФФФФФФФФФФФФФФФФХФФФФФХФФХФФФФФФХФФФФФХФФФФФФФЖ";
PRINT "К             Г   Г                              Г     Г  Г      Г     Г       К";
PRINT "К             Г   Г                              Г     Г  Г      Г     Г       К";
PRINT "К             Г   Г                              Г     Г  Г      Г     Г       К";
PRINT "К             Г   Г                              Г     Г  Г      Г     Г       К";
PRINT "К             Г   Г                              Г     Г  Г      Г     Г       К";
PRINT "К             Г   Г                              Г     Г  Г      Г     Г       К";
PRINT "К             Г   Г                              Г     Г  Г      Г     Г       К";
PRINT "К             Г   Г                              Г     Г  Г      Г     Г       К";
PRINT "ЧФФФФФФФФФФФФФСФФФСФФФФФФФФФФФФФФФФФФФФФФФФФФФФФФСФФФФФСФФХФФФФФФХФФФФФХФФФФФФФЖ";
PRINT "К                                                    TotalГ      Г     Г       К";
PRINT "ШЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЯЭЭЭЭЭЭЯЭЭЭЭЭЯЭЭЭЭЭЭЭМ";
COLOR 0, 7: LOCATE 1, 1
PRINT "   Enter invoice number you wish to update or hit ["; CHR$(17); "й] to add a new invoice.    ";
LOCATE 22, 1
PRINT "   [BkSpc ]   back space or back field       [ - ]   lookup Procedure number    ";
PRINT "   [Enter ]   field exit or next field       [ + ]   lookup Materials number    ";
PRINT "   [Escape]   quit and return to menue       [ љ ]   delete field or linefull   ";
COLOR 12, 0: LOCATE 5, 72: PRINT "**-**-**": LOCATE , 72: PRINT "Not Paid"
DEF SEG = Segment: BSAVE "SCREEN.INV", 0, &H1000
STOP
CLS
PRINT "12345678901234567890123456789012345678901234567890123456789012345678901234567890"
PRINT
PRINT " лллллллллллллллллллллллллллллллллллллллллллллллллллллллллллллллллллллллллллллл"
PRINT " лллллкФФФФФФФФПллкФФФФФФФФПллкФФФПлкФФФПллкФФФФПкФФФФПллкФФФПллкФФФФФФФПлллллл"
PRINT " лллллРП кФФФП ГллРП кФФФП ГллРП кйлРП кйллРП кПРйкП кйллРП кйллГ кФФФП Глллллл"
PRINT " ллллллГ ГлллГ ГлллГ ГлллГ ГлллГ РФФФй ГллллГ ГРПкйГ ГллллГ ГлллГ Гллкй РПллллл"
PRINT " ллллллГ ГлллГ ГлллГ РФФФй ГлллРФФП кФФйллллГ ГкйРПГ ГллллГ ГлллГ ГллРФФФйллллл"
PRINT " ллллллГ ГлллГ ГлллГ кФФФП ГллллллГ ГлллллллГ ГРФФйГ ГллллГ ГлллГ ГллкФФФПллллл"
PRINT " ллллллГ ГлллГ ГлллГ ГлллГ ГллллллГ ГлллллллГ ГллллГ ГллллГ ГлллГ ГллРП кйллллл"
PRINT " лллллкй РФФФй Гллкй РПлкй РПллллкй РПлллллкй РПллкй РПллкй РПллГ РФФФй Глллллл"
PRINT " лллллРФФФФФФФФйллРФФФйлРФФФйллллРФФФйлллллРФФФйллРФФФйллРФФФйллРФФФФФФФйлTMллл"
PRINT " лллллллллллллллллллллллллллллллллллллллллллллллллллллллллллллллллллллллллллллл"
PRINT " "
PRINT " Custom designed software and systems for small business at affordable prices. "
PRINT " "
PRINT "    Manufacturing, retail and services applications to meet your needs that"
PRINT "    require minimum work and realtime updating to maintain up to the minute"
PRINT "    detail of your business current standing.  No posting at end of every data"
PRINT "    entry session or closing of your daily transactions at the end of day."
PRINT ""
PRINT "    for systems, maitainance or consulting services call:  MICHEL A. DAYAH"
PRINT "                                                           2420 Congress Pk"
PRINT "                                                           Athens, TN 37303";
LOCATE 25, 1:
PRINT "12345678901234567890123456789012345678901234567890123456789012345678901234567890";
DEF SEG = Segment: BSAVE "SCREEN.LOG", 0, &H1000: DEF SEG
CLS
PRINT : PRINT : PRINT
LOCATE , 21: PRINT "ЩЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЛ"
LOCATE , 21: PRINT "К                                      К"
LOCATE , 21: PRINT "К                                      К"
LOCATE , 21: PRINT "ЧФФФФФФФФФФФФФФФФФФФФФФФФФФФФФФФФФФФФФФЖ"
LOCATE , 21: PRINT "К                                      К"
LOCATE , 21: PRINT "ЧФФФФФФФФФФФФФФФФФФФФФФФФФФФФФФФФФФФФФФЖ"
LOCATE , 21: PRINT "К Written by                M. Dayah   К"
LOCATE , 21: PRINT "ЬЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЙ"
LOCATE , 21: PRINT "К  F1љљљEnter or Update Invoices.      К"
LOCATE , 21: PRINT "К  F2љљљPrint New Invoices.            К"
LOCATE , 21: PRINT "К  F3љљљEnter Check or Cash Receipts.  К"
LOCATE , 21: PRINT "К  F4љљљPrint New Check Receipts.      К"
LOCATE , 21: PRINT "К  F5љљљAccounts Receivable Reports.   К"
LOCATE , 21: PRINT "К  F6љљљMaintain Clients Master File.  К"
LOCATE , 21: PRINT "К  F7љљљMaintain Job Procedure File.   К"
LOCATE , 21: PRINT "К  F8љљљMaintain Materials File.       К"
LOCATE , 21: PRINT "К  F9љљљUtilities Menu.                К"
LOCATE , 21: PRINT "К  F0љљљExit Accounts Receivable.      К"
LOCATE , 21: PRINT "ШЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭМ"
COLOR 0, 7
LOCATE 8, 22: PRINT "        R E C E I V A B L E S         "
COLOR 13, 0
LOCATE 5, 22: PRINT "     ROGERS'  DENTAL  LABORATORY      "
LOCATE 6, 22: PRINT "4 South White Street, Athens, TN 37371"
LOCATE 10, 35: PRINT " MAIN MENU "
DEF SEG = Segment: BSAVE "SCREEN.MNU", 0, &H1000: DEF SEG

LOCATE 10, 35: PRINT "  REPORTS  ": COLOR 0, 7
LOCATE 12, 29: PRINT "Print Clients Summary.        "
LOCATE , 29: PRINT "Print Procedures Summary.     "
LOCATE , 29: PRINT "Print Materials Summary.      "
LOCATE , 29: PRINT "Print Aging of Receivables.   "
LOCATE , 29: PRINT "Print Receivables Cash Flow.  "
LOCATE , 29: PRINT "Invoices & Receipts Register. "
LOCATE , 29: PRINT "Print Selected Invoices.      "
LOCATE , 29: PRINT "Print a Selected Statement.   "
LOCATE , 29: PRINT "Print Client Address Labels.  "
LOCATE , 29: PRINT "Return to Main Menu.          "
DEF SEG = Segment: BSAVE "SCREEN.RPT", 0, &H1000: DEF SEG

LOCATE 10, 35: PRINT "  UTILITY  ": COLOR 7, 0
LOCATE 12, 29: PRINT "End-of-Month Closing.         "
LOCATE , 29: PRINT "End-of-Year Closing.          "
LOCATE , 29: PRINT "                              "
LOCATE , 29: PRINT "                              "
LOCATE , 29: PRINT "Dump Old Invoices.            "
LOCATE , 29: PRINT "                              "
LOCATE , 29: PRINT "                              "
LOCATE , 29: PRINT "Backup All Data Files.        "
LOCATE , 29: PRINT "Restore All Data Files.       "
LOCATE , 29: PRINT "Return to Main Menu.          "
PRINT
DEF SEG = Segment: BSAVE "SCREEN.UTI", 0, &H1000: DEF SEG
STOP

COLOR 7, 0: CLS
PRINT " Щ Ы NUM бPATIENT бINV DATEбDUE DATEб  PAID  б CHECK  бCHARGESбPAYMENTб  DUE  Л"
PRINT " К К     Г        Г        Г        Г        Г        Г       Г       Г       К"
PRINT " К К     Г        Г        Г        Г        Г        Г       Г       Г       К"
PRINT " К К     Г        Г        Г        Г        Г        Г       Г       Г       К"
PRINT " К К     Г        Г        Г        Г        Г        Г       Г       Г       К"
PRINT " К К     Г        Г        Г        Г        Г        Г       Г       Г       К"
PRINT " К К     Г        Г        Г        Г        Г        Г       Г       Г       К"
PRINT " К К     Г        Г        Г        Г        Г        Г       Г       Г       К"
PRINT " К К     Г        Г        Г        Г        Г        Г       Г       Г       К"
PRINT " К К     Г        Г        Г        Г        Г        Г       Г       Г       К"
PRINT " К К     Г        Г        Г        Г        Г        Г       Г       Г       К"
PRINT " К К     Г        Г        Г        Г        Г        Г       Г       Г       К"
PRINT " К К     Г        Г        Г        Г        Г        Г       Г       Г       К"
PRINT " К К     Г        Г        Г        Г        Г        Г       Г       Г       К"
PRINT " К К     Г        Г        Г        Г        Г        Г       Г       Г       К"
PRINT " К К     Г        Г        Г        Г        Г        Г       Г       Г       К"
PRINT " К К     Г        Г        Г        Г        Г        Г       Г       Г       К"
PRINT " К К     Г        Г        Г        Г        Г        Г       Г       Г       К"
PRINT " К К     Г        Г        Г        Г        Г        Г       Г       Г       К"
PRINT " К К     Г        Г        Г        Г        Г        Г       Г       Г       К"
PRINT " К К     Г        Г        Г        Г        Г        Г       Г       Г       К"
PRINT " К К     Г        Г        Г        Г        Г        Г       Г       Г       К"
PRINT " К К     Г        Г        Г        Г        Г        Г       Г       Г       К"
PRINT " ШЭЪЭЭЭЭЭЯЭЭЭЭЭЭЭЭЯЭЭЭЭЭЭЭЭЯЭЭЭЭЭЭЭЭЯЭЭЭЭЭЭЭЭЯЭЭЭЭЭЭЭЭЯЭЭЭЭЭЭЭЯЭЭЭЭЭЭЭЯЭЭЭЭЭЭЭМ"; : LOCATE 25, 2: COLOR 0, 7
PRINT "  [ ]move up   [ ]move down   [ ]next page   [EФй]view invoice   [Esc]return  ";
LOCATE 25, 5: PRINT CHR$(24);
LOCATE 25, 18: PRINT CHR$(25);
LOCATE 25, 33: PRINT CHR$(26);
LOCATE 25, 48: PRINT CHR$(17);
LOCATE 1, 3: PRINT CHR$(18)
LOCATE 1, 5: PRINT " NUM ";
LOCATE 1, 11: PRINT "PATIENT ";
LOCATE 1, 20: PRINT "INV-DATE";
LOCATE 1, 29: PRINT "DUE-DATE";
LOCATE 1, 38: PRINT "  PAID  ";
LOCATE 1, 47: PRINT " CHECK  ";
LOCATE 1, 56: PRINT "CHARGES";
LOCATE 1, 64: PRINT "PAYMENT";
LOCATE 1, 72: PRINT "  DUE  ";
DEF SEG = Segment: BSAVE "Screen.LST", 0, &H1000

COLOR 0, 7: CLS
PRINT " IDГ   C L I E N T    N A M E      ЩЭЭЭЭЭбЭЭЭЭЭЭЭЭбЭЭЭЭЭЭЭЭбЭЭЭЭЭЭЭЛ  ЩЭЭЭЭЭЭЭЛ ";
PRINT "                                   К NUM ГINV DATEГDUE DATEГCHARGESК  КPAYMENTК ";
PRINT "                                   ЧФФФФФХФФФФФФФФХФФФФФФФФХФФФФФФФЖ  ЧФФФФФФФЖ ";
PRINT "                                   К     Г        Г        Г       К  К       К ";
PRINT "                                   К     Г        Г        Г       К  К       К ";
PRINT "                                   К     Г        Г        Г       К  К       К ";
PRINT "                                   К     Г        Г        Г       К  К       К ";
PRINT "                                   К     Г        Г        Г       К  К       К ";
PRINT "                                   К     Г        Г        Г       К  К       К ";
PRINT "                                   К     Г        Г        Г       К  К       К ";
PRINT "                                   К     Г        Г        Г       К  К       К ";
PRINT "                                   К     Г        Г        Г       К  К       К ";
PRINT "                                   К     Г        Г        Г       К  К       К ";
PRINT "                                   К     Г        Г        Г       К  К       К ";
PRINT "                                   К     Г        Г        Г       К  К       К ";
PRINT "                                   К     Г        Г        Г       К  К       К ";
PRINT "                                   К     Г        Г        Г       К  К       К ";
PRINT "                                   К     Г        Г        Г       К  К       К ";
PRINT "                                   ЧФФФФФСФФФФФФФФСФФФФФФФФХФФФФФФФЖ  ЧФФФФФФФЖ ";
PRINT "                                   К                  TotalГ       К  К       К ";
PRINT "                                   ШЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЯЭЭЭЭЭЭЭМ  ШЭЭЭЭЭЭЭМ ";
PRINT "                                   ЩЭЭЭЭЭЭЭЭЭЭЭЭбЭЭЭЭЭЭЭЭбЭЭЭЭЭЭЭЭЭЭЭЭбЭЭЭЭЭЭЭЛ ";
PRINT "                                   К  Check DateГ        ГCheck AmountГ       К ";
PRINT "                                   КCheck NumberГ        Г      CreditГ       К "; : LOCATE 25, 1
PRINT " IDГ   C L I E N T    N A M E      ШЭЭЭЭЭЭЭЭЭЭЭЭЯЭЭЭЭЭЭЭЭЯЭЭЭЭЭЭЭЭЭЭЭЭЯЭЭЭЭЭЭЭМ ";
COLOR 7, 0
FOR x = 2 TO 24: LOCATE x, 2: PRINT "  Г                              "; : NEXT
DEF SEG = Segment: BSAVE "SCREEN.PAY", 0, &H1000

CLS : COLOR 0, 7
PRINT " NoГ   C L I E N T    N A M E      ЩЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЛЩЭЭЭЭЭЭЭЭЛ ";
PRINT "                                   К лллллллллллллллллллллллллллллл КК        К ";
PRINT "                                   К лллллллллллллллллллллллллллллл КК        К ";
PRINT "                                   К лллллллллллллллллллллллллллллл КК        К ";
PRINT "                                   К лллллллллллллллллллллллллллллл КК        К ";
PRINT "                                   ШЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭМШЭЭЭЭЭЭЭЭМ ";
PRINT "                                   ЩЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭбЭЭЭЭЭЭЭЭЭЭЭбЭЭЭЭЭЭЭЭЭЭЭЛ ";
PRINT "                                   К                  Г M O N T H Г  Y E A R  К ";
PRINT "                                   ЧФФФФФФФФФФФФФФФФФФХФФФФФФФФФФФХФФФФФФФФФФФЖ ";
PRINT "                                   К     Gross Amount Г           Г           К ";
PRINT "                                   К        Sales Tax Г           Г           К ";
PRINT "                                   ЧФФФФФФФФФФФФФФФФФФХФФФФФФФФФФФХФФФФФФФФФФФЖ ";
PRINT "                                   К    Total Charges Г           Г           К ";
PRINT "                                   К Previous Balance Г           Г           К ";
PRINT "                                   ЧФФФФФФФФФФФФФФФФФФХФФФФФФФФФФФХФФФФФФФФФФФЖ ";
PRINT "                                   К      Net Charges Г           Г           К ";
PRINT "                                   К   Total Receipts Г           Г           К ";
PRINT "                                   ЧФФФФФФФФФФФФФФФФФФХФФФФФФФФФФФХФФФФФФФФФФФЖ ";
PRINT "                                   К      Balance Due Г           Г           К ";
PRINT "                                   ШЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЯЭЭЭЭЭЭЭЭЭЭЭЯЭЭЭЭЭЭЭЭЭЭЭМ ";
PRINT "                                    use option's first letter or keys as shown  ";
PRINT "                                   ЩЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЛ ";
PRINT "                                   К                                          К ";
PRINT "                                   К                                          К "; : LOCATE 25, 1
PRINT "Patient:                           ШЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭМ ";
COLOR 7, 0
FOR x = 2 TO 24: LOCATE x, 2: PRINT "  Г                              "; : NEXT
LOCATE 23, 37: PRINT " [ ]move up  [ ]move down  [ESC]main menu ";
LOCATE 24, 37: PRINT "Display Update Erase Invoices Check Search";
LOCATE 5, 38: PRINT "Telephone:"
COLOR 13, 0
LOCATE 23, 39: PRINT CHR$(24); : LOCATE , 51: PRINT CHR$(25); : LOCATE , 65: PRINT "ESC"
LOCATE 24, 37: PRINT "D"; : LOCATE , 45: PRINT "U";
LOCATE , 52: PRINT "E"; : LOCATE , 58: PRINT "I"; : LOCATE , 67: PRINT "C"; : LOCATE , 73: PRINT "S";
DEF SEG = Segment: BSAVE "SCREEN.CUS", 0, &H1000
STOP
COLOR 0, 7: CLS
PRINT " NumГ     P R O C E D U R E        ЩЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЛЩЭЭЭЭЭЭЭЭЛ ";
PRINT "                                   К лллллллллллллллллллллллллллллл КК        К ";
PRINT "                                   К лллллллллллллллллллллллллллллл КК        К ";
PRINT "                                   К лллллллллллллллллллллллллллллл КК        К ";
PRINT "                                   К лллллллллллллллллллллллллллллл КК        К ";
PRINT "                                   ШЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭМШЭЭЭЭЭЭЭЭМ ";
PRINT "                                   ЩЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭбЭЭЭЭЭЭЭЭЭЭЭбЭЭЭЭЭЭЭЭЭЭЭЛ ";
PRINT "                                   К                  Г M O N T H Г  Y E A R  К ";
PRINT "                                   ЧФФФФФФФФФФФФФФФФФФХФФФФФФФФФФФХФФФФФФФФФФФЖ ";
PRINT "                                   К  Total number of Г           Г           К ";
PRINT "                                   К       procedures Г           Г           К ";
PRINT "                                   К        performed Г           Г           К ";
PRINT "                                   К         to date: Г           Г           К ";
PRINT "                                   ЧФФФФФФФФФФФФФФФФФФХФФФФФФФФФФФХФФФФФФФФФФФЖ ";
PRINT "                                   КTotal Charges for Г           Г           К ";
PRINT "                                   К       procedures Г           Г           К ";
PRINT "                                   К        performed Г           Г           К ";
PRINT "                                   К         to date: Г           Г           К ";
PRINT "                                   ШЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЯЭЭЭЭЭЭЭЭЭЭЭЯЭЭЭЭЭЭЭЭЭЭЭМ ";
PRINT "                                                                                ";
PRINT "                                    use option's first letter or keys as shown  ";
PRINT "                                   ЩЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЛ ";
PRINT "                                   К                                          К ";
PRINT "                                   К  Display          Update          Erase  К "; : LOCATE 25, 1
PRINT " NumГ     P R O C E D U R E        ШЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭМ ";
COLOR 7, 0
LOCATE 4, 38: PRINT "     Price of procedure:      "
LOCATE 5, 38: PRINT "     Taxable (Yes / No):      "
FOR x = 2 TO 24: LOCATE x, 2: PRINT "   Г                              "; : NEXT
LOCATE 23, 37: PRINT " [ ]move up  [ ]move down  [ESC]main menu ";
LOCATE 24, 37: PRINT "  Display          Update          Erase  ";
COLOR 14
LOCATE 23, 39: PRINT CHR$(24); : LOCATE , 51: PRINT CHR$(25); : LOCATE , 65: PRINT "ESC";
LOCATE 24, 39: PRINT "D"; : LOCATE , 56: PRINT "U"; : LOCATE , 72: PRINT "E";
DEF SEG = Segment: BSAVE "SCREEN.Pro", 0, &H1000
COLOR 0, 7
LOCATE 1, 6: PRINT "      M A T E R I A L S       "
LOCATE 25, 6: PRINT "      M A T E R I A L S       ";
LOCATE 11, 38: PRINT " single items of ";
LOCATE 12, 38: PRINT "  materials used ";
LOCATE 16, 38: PRINT "    materials or ";
LOCATE 17, 38: PRINT "      teeth used ";
COLOR 7, 0
LOCATE 3, 38: PRINT "         Items in a set:      "
LOCATE 4, 38: PRINT "Price of a complete set:      "
LOCATE 5, 38: PRINT " Price of a single item:      "

DEF SEG = Segment: BSAVE "SCREEN.Mat", 0, &H1000
STOP
COLOR 7, 0: CLS
PRINT "12345678901234567890123456789012345678901234567890123456789012345678901234567890";
PRINT "ЩЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЫЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЫЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЛ"
PRINT "КNum      C L I E N T     КNum      C L I E N T     КNum     C L I E N T      К"
PRINT "ЧФФФФФФФФФФФФФФФФФФФФФФФФФзФФФФФФФФФФФФФФФФФФФФФФФФФзФФФФФФФФФФФФФФФФФФФФФФФФФЖ"
PRINT "К061ллллллллллллллллллллллК081ллллллллллллллллллллллК101ллллллллллллллллллллллК"
PRINT "К062ллллллллллллллллллллллК082ллллллллллллллллллллллК102ллллллллллллллллллллллК"
PRINT "К063ллллллллллллллллллллллК083ллллллллллллллллллллллК103ллллллллллллллллллллллК"
PRINT "К064ллллллллллллллллллллллК084ллллллллллллллллллллллК104ллллллллллллллллллллллК"
PRINT "К065ллллллллллллллллллллллК085ллллллллллллллллллллллК105ллллллллллллллллллллллК"
PRINT "К066ллллллллллллллллллллллК086ллллллллллллллллллллллК106ллллллллллллллллллллллК"
PRINT "К067ллллллллллллллллллллллК087ллллллллллллллллллллллК107ллллллллллллллллллллллК"
PRINT "К068ллллллллллллллллллллллК088ллллллллллллллллллллллК108ллллллллллллллллллллллК"
PRINT "К069ллллллллллллллллллллллК089ллллллллллллллллллллллК109ллллллллллллллллллллллК"
PRINT "К070ллллллллллллллллллллллК090ллллллллллллллллллллллК110ллллллллллллллллллллллК"
PRINT "К071ллллллллллллллллллллллК091ллллллллллллллллллллллК111ллллллллллллллллллллллК"
PRINT "К072ллллллллллллллллллллллК092ллллллллллллллллллллллК112ллллллллллллллллллллллК"
PRINT "К073ллллллллллллллллллллллК093ллллллллллллллллллллллК113ллллллллллллллллллллллК"
PRINT "К074ллллллллллллллллллллллК094ллллллллллллллллллллллК114ллллллллллллллллллллллК"
PRINT "К075ллллллллллллллллллллллК095ллллллллллллллллллллллК115ллллллллллллллллллллллК"
PRINT "К076ллллллллллллллллллллллК096ллллллллллллллллллллллК116ллллллллллллллллллллллК"
PRINT "К077ллллллллллллллллллллллК097ллллллллллллллллллллллК117ллллллллллллллллллллллК"
PRINT "К078ллллллллллллллллллллллК098ллллллллллллллллллллллК118ллллллллллллллллллллллК"
PRINT "К079ллллллллллллллллллллллК099ллллллллллллллллллллллК119ллллллллллллллллллллллК"
PRINT "К080ллллллллллллллллллллллК100ллллллллллллллллллллллК120ллллллллллллллллллллллК"
PRINT "ШЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭЭМ"; : LOCATE 25, 1
PRINT "                             Hit any key to continue                           ";
COLOR 0, 7
LOCATE 2, 5:  PRINT "  M A T E R I A L S   "
LOCATE 2, 31: PRINT "  M A T E R I A L S   "
LOCATE 2, 57: PRINT "  M A T E R I A L S   "
DEF SEG = Segment: BSAVE "SCREEN.VWM", 0, &H1000: DEF SEG

