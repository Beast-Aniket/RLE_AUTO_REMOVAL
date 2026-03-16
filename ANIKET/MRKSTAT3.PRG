IF PCNO > 0 .and.   coll_no = mcoll
   pcnt = pcnt + 1
**   if coll_no #mcoll
**      pcnt = pcnt -1
**   endif
ENDIF
IF MCNO > 0.and. coll_no = mcoll 
   mcnt = mcnt + 1
ENDIF   
**?COLL_NO,MCNT,PCNT
*WAIT
mcno3 = mcno
pcno3 = pcno
if (mcno3 # mcno2 + 1  .AND. MCNO3 # 0 .AND.COLL_NO=MCOLL.AND.MSR#1)
**if (mcno3 # mcno2 + 1  .AND. MCNO3 # 0 )
   mstr1 = mstr1 + ' - ' + alltrim(str(mcno2)) + ','+alltrim(str(mcno3)) 
endif	
if (pcno3 # pcno2 + 1  .AND. PCNO3 # 0.AND.COLL_NO=MCOLL.AND.PSR#1)
**if (pcno3 # pcno2 + 1  .AND. PCNO3 # 0)
   pstr1 = pstr1 + ' - ' + alltrim(str(pcno2)) + ','+alltrim(str(pcno3))
endif	
return
