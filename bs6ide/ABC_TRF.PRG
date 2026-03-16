*** TRF OF COLL,PP6,PP7
**** SJK - 28/1/2015
CLOS ALL
CLEAR ALL
CLEAR

sele 1
use bS6mrk
REPL ALL ABC_ADD WITH  ' '
index on PRN to seat1


sele 2
use F:\HOME\POST\ABCID\ABCID
*USE E:\D_BACKUP\PREO23\MKCL\BCM6CBCS\BCM6CBCS
index on PRN to seat2


set rela to PRN into a


SET FILT TO (A->PRN=B->PRN)
*GO TOP

BROW FIEL a->PRN,a->name,b->PRN,b->name
repl all a->ABC_ADD WITH B->ABCID
SET FILT TO
CLOS ALL
*****************
