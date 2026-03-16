SET SAFE ON
SET DELE ON
SET TALK OFF
clos all
clea all

MPER     = 'MARCH 2025'
RSLTDATE = 'MAY 22, 2025'
PROG_NO = '2C00456'

MC = 1
sTORE 0 TO MCNO1, PCNO1,pcno2,MCNO2,MR1
STORE 0 TO CM,CP
STORE ' ' TO MSTR1,PSTR1
NRW='N'
store 0 to fc,tc
FC = 1
set devi to scre
clea
@4,10 say '(N)ORMAL/(R)ESERVED/(W)HOLE ? ' GET NRW PICT "!" VALID NRW$'NRW'
@5,10 SAY 'Enter Period?' GET mpER
@7,10 say 'Result Date?' get rsltdate
@9,10 SAY 'Enter The Starting Marksheet No. ' get mcno1 pict '9999999'
@10,10 SAY 'Enter The Starting Passing No. ' get pcno1 pict '9999999'
@11,10 say 'From college : ' get fc pict "9999"
@11,45 say 'to   college : ' get tc pict "9999"
READ

use BA6mrk 
inde on str(coll_no)+str(seat_no,8) to BA6clst
USE BA6MRK INDE BA6CLST
LOCA FOR SUBSTR(NAME,1,12)='TRANSFRED TO'
DELE NEXT 1
SET DELE ON

***SET STEP ON
DO CASE
   CASE NRW='N'
	set filt to res=space(3).and.coll_no>=fc.and.coll_no<=tc	     &&.and.coll_no<=60
   CASE NRW='R'
	set filt to res#space(3).and.coll_no>=fc.and.coll_no<=tc	     &&.and.coll_no<=60	
   otherwise
    set filt to coll_no>=fc.and.coll_no<=tc	&&&&.AND. RP1='Y'
ENDCASE
go top

IF READKEY()=268
   RETU
ENDIF   
MRR=0
STORE 0 TO MRR,MRCC,MRPV,MR12,MR21,MR22,MABS,MADC,MF,MP,MS,MI,M12,M21,M22,MD,MRLE
STORE 0 TO TRR,TRCC,TRPV,TR12,TR21,TR22,TABS,TADC,TF,TP,TS,TI,TD,T12,T21,T22,mcnt,pcnt,TRLE
IF NRW#'W'
MCNT=1
PCNT=1
ELSE
STORE 0 TO MCNT,PCNT
ENDIF

MCOLL=COLL_NO
IF NRW='N'
   SET PRIN TO NBA6STAT.TXT
ELSE
   IF NRW='R'
      SET PRIN TO RBA6STAT.TXT
   ELSE   
      SET PRIN TO BA6CSUM.TXT
   ENDIF   
ENDIF

SET PRIN ON

SET DEVI TO PRIN

PROG_HEAD = ' PROG_NO : ' + PROG_NO
HEAD1= 'STATISTICS FOR B.Com.(Acc. & Fin.)(SEM-VI)(CBCGS) ' + ALLTRIM(MPER) + '   RESULT DATE : ' + ALLTRIM(RSLTDATE)

?PROG_HEAD
?HEAD1
*?'-----------------------------------------------------------------'
IF NRW#'W'
DO WHILE MCNO=0  .AND. !EOF()
SKIP
MCNT=0
ENDDO
mstr1 = alltrim(str(mcno))

SELE 1
GO TOP
DO WHILE PCNO=0 .AND. !EOF()
SKIP
PCNT=0
ENDDO
pstr1 = alltrim(str(pcno))
ENDIF
GO TOP

************
************
do while .not. eof()
IF MCNO # 0
   mcno2 = mcno
ENDIF
IF PCNO # 0
   pcno2 = pcno
ENDIF

	do case
	
		case res = 'RR'
		MRR=MRR+1
		TRR=TRR+1
	
		case res = 'RLE'
		MRLE=MRLE+1
		TRLE=TRLE+1

		case res = 'RCC'
		MRCC=MRCC+1
		TRCC=TRCC+1

		case res = 'RPV'
		MRPV=MRPV+1
		TRPV=TRPV+1
	
		case res = 'R12'
		MR12=MR12+1
		TR12=TR12+1

		case res = 'R21'
		MR21=MR21+1
		TR21=TR21+1

		case res = 'R22'
		MR22=MR22+1
		TR22=TR22+1

		case FREM = 'ADC'
		MADC=MADC+1
		TADC=TADC+1
	
		case RSLT = 'A' .or. frem='NULL'
		MABS=MABS+1
		TABS=TABS+1
	
		case FREM = '12'
		M12=M12+1
		T12=T12+1

		case FREM = '21'
		M21=M21+1
		T21=T21+1

		case FREM = '22'
		M22=M22+1
		T22=T22+1

		case RSLT = 'F'.AND. (FREM = "   " .OR. FREM="12   " .OR.  FREM="21   " .OR.  FREM="22   " )  .AND. (RES='   ')
		MF=MF+1
		TF=TF+1

		case RSLT = 'P'.AND. (FREM = "     " ) .AND. (RES='   ')
		MP=MP+1
		TP=TP+1

		case RSLT = 'S'.AND. (FREM = "     " ) .AND. (RES='   ')
		MS=MS+1
		TS=TS+1

		case RSLT = 'I'.AND. (FREM = "     " ) .AND. (RES='   ')
		MI=MI+1
		TI=TI+1

        case RSLT = 'D'
        MD=MD+1
        TD=TD+1
		

	endcase
    IF RSLT$'ISPF'.and.frem#'ADC'.and.frem#'NULL'.and.res=space(3)
		CM=CM+1
    ENDIF
    IF RSLT$'ISP'.and.frem#'ADC'.and.frem#'NULL'.and.res=space(3)		
		CP=CP+1
    ENDIF		
	skip
	IF MCNO > 0 .OR. PCNO > 0
       do mrkstat3
    ENDIF
***	skip
	
    **
	IF COLL_NO # MCOLL
       mstr1 = mstr1 + ' - ' + alltrim(str(mcno2)) + ','
       pstr1 = pstr1 + ' - ' + alltrim(str(pcno2)) + ','
	   DO MSTAT
       mstr1 = ' '
       pstr1 = ' '
       MCNO2=MCNO
       PCNO2=PCNO
       IF NRW#'W'
       mcnt=1
       pcnt=1
       ELSE
       mcnt=0
       pcnt=0
       ENDIF
       m1rec = recno()
       if mcno = 0
       do while mcno = 0.AND.!EOF().AND.NRW#'W'
          skip
          IF MCNO # 0
             mstr1 = alltrim(str(mcno))+' '
             MCNT=0
          ENDIF
       enddo
       IF !EOF()
       goto m1rec
       ENDIF
       else
          mstr1 = alltrim(str(mcno))+' '
       endif
       if pcno = 0  
       do while pcno = 0.AND.!EOF().AND.NRW#'W'
          skip
          IF PCNO # 0
             pstr1 = alltrim(str(pcno))
             PCNT=0
          ENDIF
       enddo
       IF !EOF()
       goto m1rec
       ENDIF
       else
          pstr1 = alltrim(str(pcno))
       endif
		MCOLL=COLL_NO
		*RETU
		
		STORE 0 TO MRR,MRCC,MRPV,MR12,MR21,MR22,MABS,MADC,MF,MP,MS,MI,M12,M21,M22,MD,MRLE
         MC = MC+ 1
	ENDIF
    IF MC > 6       EJECT   
       ? ''
       ?PROG_HEAD
       ?HEAD1
*?'-----------------------------------------------------------------'       
       MC = 1
    ENDIF   	
enddo
*
**DO TSTAT
IF NRW#'W'
DO  M_CANC
      ?'MARKSHEETS CANCELLED: ' + mstr1
      ?
do p_canc      
      ?'PASSING CANCELLED: ' + pstr1
      ?
ENDIF      
DO TSTAT   
 SET PRIN OFF
SET PRIN TO


RETURN
*
PROC MSTAT
?'------------------------------------------------------------------------------------------'
?'COLLEGE NO : '+STR(MCOLL,4)
?'RR = ',STR(MRR,4), 'RCC = ', STR(MRCC,4), 'RPV = ', STR(MRPV,4),  'R12 = ', STR(MR12,4), 'RLE = ', STR(MRLE,4), 'R22 = ', STR(MR22,4), 'DIST. =', STR(MD,4)
?'FIRST = ',STR(MI,5),'SECOND = ',STR(MS,5),'PASS = ',STR(MP,5),'FAIL = ',STR(MF,5), '12 = ', STR(M12,4),  '21 = ', STR(M21,4),  '22 = ', STR(M22,4)
?'MARKSHEET : ',STR(MF+MP+MS+MI+MD+M12+M21+M22,4),'PASSING : ',STR(MP+MS+MI+MD,4),'ABSENT : ',STR(MABS,4),' ADC : ', STR(MADC,4)
?'TOTAL : ', STR(MRR+MRCC+MRPV+MR12+MR21+MR22+MD+MI+MS+MP+MF+MABS+MADC+M12+M21+M22)
if mcnt=0
mstr1=''
endif
if pcnt=0
pstr1=''
endif
?
**?chr(27)+chr(120)+chr(1)+'MARKSHEETS   : '&&&& + mstr1
?'MARKSHEETS   : '&&&& + mstr1
?
?'PASSSING NO. : '&&&& + pstr1
?
RETURN

****
proc m_canc
sele 1
SET SAFE OFF
inde on mcno to mm
IF NRW='N'
	SET FILT TO MCNO>0.and.res=space(3).and.coll_no>=fc.and.coll_no<=tc	      &&.and.coll_no<=60
ENDIF
IF NRW='R'
	SET FILT TO MCNO>0.and.res#space(3).and.coll_no>=fc.and.coll_no<=tc	      &&.and.coll_no<=60
ENDIF	
if nrw='W'
   set filt to coll_no>=fc.and.coll_no<=tc	.AND. RP1='Y'
endif

go top
**** marksheets
seek mcno1
if !found()
   GO TOP
   mstr1 = alltrim(str(mcno1))+'-'+alltrim(str(Mcno-1))   
else
   mstr1 = ''  
ENDIF   

do while !eof()
   mcno2 = mcno
   skip
   IF EOF()
      EXIT
   ENDIF
   if mcno # mcno2 + 1
      mstr1 = mstr1 + ','+  alltrim(str(mcno2+1)) + ' - ' + ALLTRIM(STR(MCNO-1))
      IF LEN(MSTR1)>=50
         ?'MARKSHEETS CANCELLED: ' + mstr1
         ?
        MSTR1=' '
      ENDIF
   endif
enddo
retu
proc p_canc
***  passing
sele 1
inde on pcno to pp
IF NRW='N'
	SET FILT TO PCNO>0.and.res=space(3).and.coll_no>=fc.and.coll_no<=tc	            &&.and.coll_no<=60
ENDIF
IF NRW='R'
	SET FILT TO PCNO>0.and.res#space(3).and.coll_no>=fc.and.coll_no<=tc	      &&.and.coll_no<=6	0
ENDIF	
if nrw='W'
   set filt to coll_no>=fc.and.coll_no<=tc	.AND. RP1='Y'
endif
***SET FILT TO PCNO>0 .and.res=space(3)             &&.and.coll_no<=60
go top
seek pcno1
if !found()
    GO TOP
    pstr1 = alltrim(str(pcno1))+'-'+alltrim(str(pcno-1))
else
   pstr1 = ''  
endif
do while !eof()
   pcno2 = pcno
   skip
   IF EOF()
      EXIT
   ENDIF
   if Pcno # Pcno2 + 1
      Pstr1 = Pstr1 + ','+  alltrim(str(Pcno2+1)) + ' - ' + ALLTRIM(STR(PCNO-1))
      IF LEN(PSTR1)>=50
         ?'PASSING CANCELLED: ' + Pstr1
         ?
        PSTR1=' '
      ENDIF
   endif
enddo

return 

PROC TSTAT

?'FINAL STATISTICS  '
?
?'RR = ',STR(TRR,4), 'RCC = ', STR(TRCC,4), 'RPV = ', STR(TRPV,4),  'RLE = ', STR(TRLE,5), 'R21 = ', STR(TR21,4), 'R22 = ', STR(TR22,4), 'DIST.= ', STR(TD,4)
?
?'FIRST = ',STR(TI,5),'SECOND = ',STR(TS,5),'PASS = ',STR(TP,5),'FAIL = ',STR(TF,5), '12 = ', STR(T12,4),  '21 = ', STR(T21,4),  '22 = ', STR(T22,4)
?
?'MARKSHEET : ',STR(TF+TP+TS+TI+TD+T12+T21+T22,5),'PASSING : ',STR(TP+TS+TI+TD,5),'ABSENT : ',STR(TABS,4),' ADC : ', STR(TADC,4)
?
?'TOTAL : ', STR(TRR+TRCC+TRPV+TR12+TR21+TR22+TI+TD+TS+TP+TF+TABS+TADC+T12+T21+T22,5)
?
?
?
RETURN
