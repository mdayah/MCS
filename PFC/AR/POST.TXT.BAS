DEFINT A-Z

'$INCLUDE: '..\BI\Products.REC'
'$INCLUDE: '..\BI\Customer.REC'
'$INCLUDE: '..\BI\Orders.REC'

    DIM Pro AS Products
    DIM Cus AS Customer
    DIM Ord AS Orders

    OPEN "..\IN\Products.MAS" FOR RANDOM AS #1 LEN = LEN(Pro)
    OPEN "..\AR\Customer.MAS" FOR RANDOM AS #3 LEN = LEN(Cus)
    OPEN "..\OE\Orders  .MAS" FOR RANDOM AS #5 LEN = LEN(Ord)

    FOR x = 1 TO LOF(3) \ LEN(Cus)
        GET #3, x, Cus
        Cus.Mgr = 0: Cus.Ygr = 0
        Cus.Mcr = 0: Cus.Ycr = 0
        Cus.Mtx = 0: Cus.Ytx = 0
        Cus.Mfr = 0: Cus.Yfr = 0
        Cus.Moc = 0: Cus.Yoc = 0
        Cus.Mnt = 0: Cus.Ynt = 0
        Cus.Mco = 0: Cus.Yco = 0
        PUT #3, x, Cus
    NEXT
    FOR x = 1 TO LOF(1) \ LEN(Pro)
        GET #1, x, Pro
        Pro.Msq = 0: Pro.Ysq = 0
        Pro.Msc = 0: Pro.Ysc = 0
        Pro.Msp = 0: Pro.Ysp = 0
        Pro.Msw = 0: Pro.Ysw = 0
        PUT #1, x, Pro
    NEXT
    FOR y = 1 TO LOF(5) \ LEN(Ord)
        GET #5, y, Ord
        PRINT Ord.Inv
        d$ = RIGHT$(Ord.Din, 2) + LEFT$(Ord.Din, 2) + MID$(Ord.Din, 4, 2)
        IF d$ >= "920101" THEN
           GET #3, VAL(Ord.Cus), Cus
           FOR x = 1 TO 25
                IF VAL(Ord.Itm(x)) > 0 THEN
                   GET #1, VAL(Ord.Itm(x)), Pro
                   IF d$ >= "920501" THEN
                      Pro.Msq = Pro.Msq + (VAL(Ord.Qts(x)) * VAL(Pro.Fra) * 100)
                      Pro.Msw = Pro.Msw + VAL(Ord.Wts(x)) * 100
                      Pro.Msc = Pro.Msc + VAL(Ord.Cst(x)) * 100
                      Pro.Msp = Pro.Msp + VAL(Ord.Prc(x)) * 100
                      Cus.Mco = Cus.Mco + VAL(Ord.Cst(x)) * 100
                   END IF
                   Pro.Ysq = Pro.Ysq + (VAL(Ord.Qts(x)) * VAL(Pro.Fra) * 100)
                   Pro.Ysw = Pro.Ysw + VAL(Ord.Wts(x)) * 100
                   Pro.Ysc = Pro.Ysc + VAL(Ord.Cst(x)) * 100
                   Pro.Ysp = Pro.Ysp + VAL(Ord.Prc(x)) * 100
                   Cus.Yco = Cus.Yco + VAL(Ord.Cst(x)) * 100
                   PUT #1, VAL(Ord.Itm(x)), Pro
                ELSE EXIT FOR
                END IF
            NEXT
            IF d$ >= "920501" THEN
               Cus.Mgr = Cus.Mgr + VAL(Ord.Grs) * 100
               Cus.Mcr = Cus.Mcr + VAL(Ord.Crd) * 100
               Cus.Mtx = Cus.Mtx + VAL(Ord.Tax) * 100
               Cus.Mfr = Cus.Mfr + VAL(Ord.Frt) * 100
               Cus.Moc = Cus.Moc + VAL(Ord.Chg) * 100
               Cus.Mnt = Cus.Mnt + VAL(Ord.Net) * 100
            END IF
            Cus.Ygr = Cus.Ygr + VAL(Ord.Grs) * 100
            Cus.Ycr = Cus.Ycr + VAL(Ord.Crd) * 100
            Cus.Ytx = Cus.Ytx + VAL(Ord.Tax) * 100
            Cus.Yfr = Cus.Yfr + VAL(Ord.Frt) * 100
            Cus.Yoc = Cus.Yoc + VAL(Ord.Chg) * 100
            Cus.Ynt = Cus.Ynt + VAL(Ord.Net) * 100
            PUT #3, VAL(Ord.Cus), Cus
        END IF
    NEXT
    END

