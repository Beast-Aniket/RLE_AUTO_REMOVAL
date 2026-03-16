**** - TO PRINT COLLEGEWISE COUNT , EXAM : M.COM-I

set echo oFF
set talk OFF
SET STEP OFF
CLOS ALL
CLEA ALL

set safe off
TOT_CNT=0
PGNO=0
mperiod = space(20)
opt  = space(3)
EXAM =SPACE(3)
E_NM = SPACE(40)
MPERIOD = 'NOV.2018'
*MPERIOD = 'APRIL 2015'

set devi to scre
clea
@3,20    SAY "Program for Collegewise Count"
@4,20    say "------------------------------"
@5,10    SAY "Enter Period :"
@5,45    get mperiod
@6,10    say "Enter Exam :"
@6,45    get EXAM
**@7,10    say "(REV)/(OLD) :"
**@7,45    get opt
read

IF EXAM = 'BI5'
   E_NM = "B.Com.(A & F)(SEM-V)(CBCS)" 
ENDIF


sele 1
use BA6MRK
inde on str(coll_NO) to cent

GO TOP

COL=EXAM+'COL.DBF'
sele 2
use &COL
inde on coll_no to colMOD
use &COL inde colMOD

MFILE=EXAM+"COUNT.txt"

set prin to &MFILE
SET DEVI TO PRIN

DO TIT

SELE 1
MCEN = coll_no          &&1
SUM=0
do while .NOT. EOF()    &&MCEN <= 12
    TOT_CNT=0
    SELE 2
    SEEK A->COLL_NO
    IF PROW() >55
    @ PROW()+1,0 SAY REPL("-",80)    
      DO TIT
    ENDIF
        
    @ PROW()+1,3 SAY COLL_NO
    @ PROW(),20 SAY S_NAME
**    @ PROW()+1,5 SAY REPL("-",80)

    
    SELE 1
       do while (COLL_NO = mcen)
           TOT_CNT = TOT_CNT + 1
    	   SKIP
       ENDDO
       MCEN = coll_no 
    @ PROW(),46 SAY TOT_CNT PICT '99999'    
    @ PROW()+1,0 SAY " "
*    @ PROW()+1,0 SAY REPL("-",80)

    SUM=SUM+TOT_CNT

ENDDO
 @ PROW()+1,0 SAY REPL("-",80) 
 @ PROW()+1,20 SAY "TOTAL FORMS RECEIVED : "
 @ PROW(),46 SAY ALLTRIM(STR(SUM))
** @ PROW()+1,0 SAY REPL("-",80)

EJECT
SET PRINT TO
CLOSE ALL
SET DEVICE TO SCREEN
SET TALK ON
MODI COMM &MFILE

procedure tit
eject
PGNO=PGNO+1
@ PROW()+1,5 SAY "                    UNIVERSITY OF MUMBAI"
@ PROW(),65 SAY "PAGE NO : "
@ PROW(),75 SAY PGNO PICT "9999"
@ PROW()+1,1 SAY "COLLEGEWISE COUNT FOR "+E_NM+" "+"EXAMINATION HELD IN "+TRIM(MPERIOD)
@ PROW()+1,0 SAY REPL("-",80)
@ PROW()+1,1 SAY "COLL NO.          COLLEGE NAME         NO. OF FORMS"
@ PROW()+1,0 SAY REPL("-",80)
RETU

