*** TRF OF COLL,PP6,PP7
**** SJK - 28/1/2015
CLOS ALL
CLEAR ALL
CLEAR

sele 1
use BCMMRK.DBF
index on PRN to seat1


sele 2
use BCM5UP.A19

index on PRN to seat2


set rela to PRN into a


SET FILT TO (A->PRN=B->PRN)
BROW FIEL A->NAME,B->NAME,A->GPA_SEM5,B->TOTGPA

REPL ALL A->sem5 WITH B->TOTGPA
CLOS ALL