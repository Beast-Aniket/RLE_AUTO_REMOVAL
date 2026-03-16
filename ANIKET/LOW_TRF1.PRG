*** TRF OF COLL,PP6,PP7
**** SJK - 28/1/2015
CLOS ALL
CLEAR ALL
CLEAR

sele 1
use BA6MRK7.DBF
index on SEAT_NO to seat1


sele 2
use ba6.DBF
index on SEAT_NO to seat2


set rela to SEAT_NO into a


SET FILT TO (A->SEAT_NO=B->SEAT_NO) &&&&.AND.(A->SUB_CD =02) .AND.A->UNT=1 &&&&&.and.a->coll_no=723.and.b->coll=723
*GO TOP

REPL ALL b->rcco18 with '07'
*REPL ALL A->NAME WITH  B->NAME
*REPL ALL A->BARCODE1 WITH B->BARCODE
SET FILT TO
CLOS ALL
*****************
