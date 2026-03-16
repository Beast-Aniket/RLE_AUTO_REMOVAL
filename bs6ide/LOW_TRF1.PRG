*** TRF OF COLL,PP6,PP7
**** SJK - 28/1/2015
CLOS ALL
CLEAR ALL
CLEAR

sele 1
use BS6MRK.DBF
index on PRN to seat1


sele 2
use BS5RSLT.O18

index on PRN to seat2


set rela to PRN into a


SET FILT TO (A->PRN=B->PRN)
BROW FIEL A->NAME,B->NAME

REPL ALL A->sem5_O18 WITH B->TOTGPA
CLOS ALL