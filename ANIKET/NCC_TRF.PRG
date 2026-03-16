*** TRF OF COLL,PP6,PP7
**** SJK - 28/1/2015
CLOS ALL
CLEAR ALL
CLEAR

sele 1
use bf6mrk.dbf
index on SEAT_NO to seat1
*index on PRN to seat1

sele 2
use bf6ncc.DBF
index on SEAT_NO to seat2
*index on PRN to seat2

set rela to SEAT_NO into a
*set rela to PRN into a


SET FILT TO (A->SEAT_NO=B->SEAT_NO)
BROW FIEL A->SEAT_NO,A->NAME,B->SEAT_NO,B->NAME
**repl all a->flg_2299 WITH 'Y'

set filt to 
wait
*****************
CLOS ALL
