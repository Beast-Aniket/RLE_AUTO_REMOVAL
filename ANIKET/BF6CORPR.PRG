*:*****************************************************************************
*:
*: Procedure file: F:\HOME\POST\O16\MACBCS\MA2SEM1\RMP\MA2ORPR.PRG
*:
*:         System: MA2ORPR.PRG
*:         Author: 
*:      Copyright (c) 1911, 
*:  Last modified: 04/03/117     12:54
*:
*:  Procs & Fncts: CEN
*:               : COL
*:               : PGHEAD
*:               : PGFOOT
*:               : DETAIL
*:               : EXGR
*:               : SUB_HEAD2
*:               : SUB_HEAD
*:
*:          Calls: SPACE()            (function  in ?)
*:               : READKEY()          (function  in ?)
*:               : STR()              (function  in ?)
*:               : EOF()              (function  in ?)
*:               : CEN                (procedure in MA2ORPR.PRG)
*:               : COL                (procedure in MA2ORPR.PRG)
*:               : PGHEAD             (procedure in MA2ORPR.PRG)
*:               : PROW()             (function  in ?)
*:               : PGFOOT             (procedure in MA2ORPR.PRG)
*:               : DETAIL             (procedure in MA2ORPR.PRG)
*:
*:           Uses: MA2CEN.DBF         
*:               : &MM                
*:               : MA2MRK.DBF         
*:               : MA2SUB.DBF         
*:               : MA2COL.DBF         
*:
*:        Indexes: CENT.IDX           
*:               : LK.IDX             
*:               : SEAT1.IDX          
*:               : CLSEAT.IDX         
*:               : SUB.IDX            
*:               : COLL.IDX           
*:
*:    Other Files: MA2ORPR.CEN
*:               : MA2ORPR.COL
*:
*:      Documented 04/03/11 at 13:03               FoxDoc  version 2.10f
*:*****************************************************************************

****************************************************************
*************** PROGRAM TO PRINT OFFICE REGISTER ***************
****************** BFM6 (CBCS) 1ST HALF, 2019 ******************
****************************************************************

clos all
clea
set talk off

store  space(3) to examm
store  space(20) to peri
store  space(20) to rslt_date

public  or,sem2,mcent,mcen_name,pgno,m_coll,r,mcen,mcol,mpr,m1,m2

*store "AUGUST 9, 2019"  to  rslt_date   &&& RLE DATE
store "MAY 22, 2025"  to  rslt_date   &&& RLE DATE
store "MARCH 2025"    to  mprd
examm = 'BA6'

mflg=0
hd_flg=0
store 0 to or,sem2,pgno,r,m1,m2,mname,pp3,pp4
store space(10) to mcen_name
m_coll = space(6)
mopt='N'
group=0
mp2_cd=0
mp3_cd=0
mp4_cd=0
mmed=0
mlan=0
mpr = space(6)
m2=99999

@ 10,10 say 'ENTER CE(N)TRE/C(O)LLEGE : ' get mopt pict '!'
read

set devi to scre

@4,2 say "ENTER EXAM NAME (e.g. BA6) :"get examm pict '@!'
**@6,2 SAY "ENTER PERIOD :"GET PERI

read
if readkey()= 12. .or. readkey()= 268
   exit
endif

mm=examm+'MRK.DBF'

sele 3
use BA6cen
inde on cent_no to cent

sele 1
use &mm
index on str(coll_no)+str(seat_no) to lk
go top
if mopt='N'
   inde on seat_no to seat1
endif
GO TOP
pp1=p1_cd
pp2=p2_cd
pp3=p3_cd
pp4=p4_cd
pp5=p5_cd
pp6=p6_cd

if mopt='O'
   inde on str(coll_no)+str(seat_no) to clseat  
   use BA6mrk inde clseat
**      do col
      mcoll = a->coll_no
      mcoll_name = mcol   
endif
go top
set devi to prin


sele 2
use BA6sub
inde on sub_cd to sub


sele 4
use BA6col
inde on coll_no to coll
set filt to coll_no>0

set prin to examm+"OR.cen"
set devi to prin


sele 1
*SET FILT TO rslt='P'
*SET FILT TO DUMMY1='O'
*set filt to cls_43#0
*SET FILT TO DUMMY=' '
*SET FILT TO FLG_229='Y'.AND.RSLT='F'
*SET FILT TO TOT_229<10.AND.TOT_229#0
**SET FILT TO DXY='Y'
**set filt to rp1='Y'
*SET FILT TO CLS_43#0
**SET FILT TO RCC1=' '
*SET FILT TO (RES#' '.OR.FREM#' ')
**SET FILT TO (RES#' '.OR.FREM#' ')
*SET FILT TO RSLT#'A'.OR.FREM#'PPR'
go top

pgno=0
mcoll=coll_no
do while !eof()
   if mopt='N'
      do cen
      mcent = a->cent_no
      mcen_name = mcen
   endif
   if mopt='O'
      ? a->coll_no
      do col
      mcoll = a->coll_no
      mcoll_name = mcol
   endif
   if mopt = 'O'   
      MF='BA_D'+ALLTRIM(STR(MCOLL))+'.TXT'  && 7/9/17
      SET PRINT TO &MF && 7/9/17
   endif   
   do pghead
   if mopt='N'
      do while ((cent_no = mcent) .and. (.not. eof()))
         do col
         mcoll_name = mcol
         if (prow() > 46)
            do pgfoot
            do pghead
         endif
         sele 1
         if hd_flg = 1
            *                if (med = mmed) .AND. (mlan=lng)
            *                ELSE
            **                   do medprt
            *                endif
         endif
         *SEEK STR(A->SEAT_NO)
         *IF FOUND()
         do detail
         *ENDIF
         sele 1
         pp1=p1_cd
         pp2=p2_cd
         pp3=p3_cd
         pp4=p4_cd
         pp5=p5_cd
         pp6=p6_cd
         
**         skip +2
         skip
         ***** enter seat_no to exit
         
         mflg = 0
         
         if seat_no = m2
            ? pgno
            do pgfoot
            modi comm BA6orpr.*
            close all
            retu   &&exit
         endif
         
      enddo
      
   endif
   
   if mopt='O'
      do while ((coll_no = mcoll) .and. (.not. eof()))
         do cen
         mcen_name = mcen
         if prow() > 46      && 60
            do pgfoot
            do pghead
         endif
         sele 1
         if hd_flg = 1
            **                if (med = mmed) .AND. (mlan=lng)
            **                ELSE
            **                   do medprt
            **                endif
         endif
         *SEEK STR(A->SEAT_NO)
         *IF FOUND()
         do detail
         *ENDIF
         sele 1
         pp1=p1_cd
         pp2=p2_cd
         pp3=p3_cd
         pp4=p4_cd
         pp5=p5_cd
         pp6=p6_cd
         skip
         ***** enter seat_no to exit
         mflg = 0
         if seat_no = m2  &&COLLEGE 7
            ?pgno
            do pgfoot
            close all
            retu   &&exit
         endif
         
      enddo
      
   endif
   
   do pgfoot
enddo
eject
set print to
close all
return


*!*****************************************************************************
*!
*!      Procedure: PGHEAD
*!
*!      Called by: BA6ORPR.PRG                       
*!
*!          Calls: PROW()             (function  in ?)
*!               : ALLTRIM()          (function  in ?)
*!               : SUBSTR()           (function  in ?)
*!               : REPL()             (function  in ?)
*!               : STR()              (function  in ?)
*!
*!*****************************************************************************
proc pghead
eject
mflg = 1
pgno = pgno + 1
***if mopt='N'
***     @ PROW()+1,110 SAY RSLT_DATE
***endif
***IF MOPT='O'
   @ prow()+1,35 say "UNIVERSITY OF MUMBAI"
   @ prow()  ,110 say rslt_date && 110
***ENDIF

@ prow()+1,5 say "  OFFICE REGISTER FOR THE T.Y.B.Com. (Accouting & Finance) (Semester-VI) (CBCGS) EXAMINATION HELD IN "+ mprd

if mopt='N'
**   @ prow()+1,1 say "(LOWER EXAM DECLARED RESULTS)"
   @ prow()+1,32 say "CENTRE : "
   @ prow(),41 say mcent pict "999"
   @ prow(),45 say mcen_name
endif
if mopt='O'
   do col   
   @ prow()+1,32 say "COLLEGE : "
   @ prow(),42 say a.coll_no pict "9999"
   @ prow(),47 say alltrim(substr(d->coll_name,1,60))
endif
@ prow(),110 say "PAGE : "
@ prow(),117 say pgno pict "9999"
sele 1

@ prow()+1,1 say repl('-',150)
if mopt="N"
   @prow()+1,1  say "SEAT_NO  NAME                                                                  PRN                               COLLEGE"
endif
if mopt="O"
   @prow()+1,1  say "SEAT_NO  NAME                                                                  PRN                                CENTRE"
endif


@prow()+1,1 say  '  <-----Course-I-----> <-----Course-II----> <----Course-III----> <----Course-IV-----> <-----Course-V-----> <-----Course-VI---->  TOTAL '
@prow()+1,1 say  '  Theory  (75/30)      Theory  (75/30)      Theory  (75/30)      Theory  (75/30)      Theory  (75/30)      Theory  (75/30)       MARKS        ABCID'
@prow()+1,1 say  '  Internal(25/10)      Internal(25/10)      Internal(25/10)      Internal(25/10)      Internal(25/10)      Internal(25/10)       (600)  RESULT REMARK '
@prow()+1,1 say  '  TOT    GP   G  C G*C TOT    GP   G  C G*C TOT    GP   G  C G*C TOT    GP   G  C G*C TOT    GP   G  C G*C TOT    GP   G  C G*C    äC  äCG  SGPI '
@prow()+1,1 say  repl('-',150)


sele 2

   loca for sub_cd=a->p1_cd .and. unt = '1'
   @ prow()+1,2 say "("+alltrim(str(q_cd))+") "+str(sub_cd,2)+": "+ALLTRIM(sub_name1)
   loca for sub_cd=a->p2_cd .and. unt = '1'
   @ prow(),50 say  "("+alltrim(str(q_cd))+") "+str(sub_cd,2)+": "+ALLTRIM(sub_name1)
   loca for sub_cd=a->p3_cd .and. unt = '1'
   @ prow(),104 say "("+alltrim(str(q_cd))+") "+str(sub_cd,2)+": "+ALLTRIM(sub_name1)
   loca for sub_cd=a->p4_cd .and. unt = '1'
   @ prow()+1,2 say  "("+alltrim(str(q_cd))+") "+str(sub_cd,2)+": "+ALLTRIM(sub_name1)
   loca for sub_cd=a->p5_cd .and. unt = '1'
   @ prow(),50 say "("+alltrim(str(q_cd))+") "+str(sub_cd,2)+": "+ALLTRIM(sub_name1)
   loca for sub_cd=a->p6_cd .and. unt = '1'
   @ prow(),104 say  "( --- ) "+str(sub_cd,2)+": "+ALLTRIM(sub_name1)
   @ prow()+1,1 say repl('-',150)

sele 1
retu



*!*****************************************************************************
*!
*!      Procedure: DETAIL
*!
*!      Called by: BA6ORPR.PRG                       
*!
*!          Calls: SUB_HEAD           (procedure in BA6ORPR.PRG)
*!               : SUB_HEAD2          (procedure in BA6ORPR.PRG)
*!               : PROW()             (function  in ?)
*!               : STR()              (function  in ?)
*!               : ALLTRIM()          (function  in ?)
*!               : REPL()             (function  in ?)
*!
*!*****************************************************************************
proc detail

if (a.p1_cd=pp1) .and. (a.p2_cd=pp2) .and. (a.p3_cd=pp3) .and. (a.p4_cd=pp4) .and. (a.p5_cd=pp5)  .and. (a.p6_cd=pp6)
else
   do sub_head
endif
sele 1
@prow()+1,1 say seat_no
if sex=2
   @prow(), 10   say "/"
endif
@prow(),11 say name
*@prow(),65 say "("+ALLTRIM(PRN)+")"
*@prow(),85 say dxy2
@prow(),78 say "("+ALLTRIM(PRN)+")"
@prow(),98 say dxy2

if mopt='N'
   sele 4
   seek a->coll_no
*   @ prow(),100 say D.COLL_NO pict "9999"
*   @ prow(),104 say ":"+D->S_NAME
   @ prow(),109 say D.COLL_NO pict "9999"
   @ prow(),113 say ":"+D->S_NAME

ENDIF
if mopt='O'
   sele 4
   seek a->cent_no
   @ prow(),100 say c.cent_no pict "999"
   @ prow(),103 say ":"+C->CENT_NAME
ENDIF


sele 1

***************** LINE-1 : Theory Marks & Remarks

***** COURSE - I *****
 do case
   CASE  p1_t_rm='A'
		  @prow()+2,5 say p1_t_rm

   CASE  p1_t_rm='E' .OR. p1_t_rm='+' .OR. p1_t_rm='F'
		  @prow()+2,4 say p1_t+p1_t_ex   pict '99'
		  @prow(),6 say p1_t_rm
		  if p1_t_229 > 0
			@prow(),7 say '#'
			@prow(),8 say p1_t_229 pict '9'
		  endif

   CASE  p1_t_rm=' '
		  @prow()+2,4 say p1_t+p1_t_ex   pict '99'
		  if p1_t_229 > 0
			@prow(),6 say '#'
			@prow(),7 say p1_t_229 pict '9'
		    if p1_t_42 > 0
			  @prow(),8 say '@'+ALLTRIM(STR(P1_T_42))
		    endif
		    if p1_t_45 > 0
			  @prow(),8 say '*'
		    endif
		  else
		    if p1_t_42 > 0
			  @prow(),6 say '@'+ALLTRIM(STR(P1_T_42))
**			  @prow(),7 say p1_t_42 pict '9' 
		    endif
		    if p1_t_45 > 0
			  @prow(),6 say '*'
		    endif
		  endif
 endcase

**if p1_t_rm='A'
**   @prow()+2,5 say p1_t_rm
**else
**   @prow()+2,4 say p1_t+p1_t_ex   pict '99'
**   @prow(),6 say p1_t_rm
**endif
**if p1_t_42 > 0
**   @prow(),7 say '@'
**   @prow(),8 say p1_t_42 pict '9'
**endif
**if p1_t_45 > 0
**   @prow(),7 say '*'
**endif
**if p1_t_229 > 0
**   @prow(),9 say '#'
**   @prow(),10 say p1_t_229 pict '9'
**endif

if p1_t_rm='A'
   @prow(),14 say '--'
else
   @prow(),14 say gth1
endif
if p1_t_rm = '+'
   @prow(),16 say "$"
endif


***** COURSE - II *****
 do case
   CASE  p2_t_rm='A'
		  @prow(),26 say p2_t_rm

   CASE  p2_t_rm='E' .OR. p2_t_rm='+'.or. p2_t_rm='F'
		  @prow(),25 say p2_t+p2_t_ex   pict '99'
		  @prow(),27 say p2_t_rm
		  if p2_t_229 > 0
			@prow(),28 say '#'
			@prow(),29 say p2_t_229 pict '9'
		  endif

   CASE  p2_t_rm=' '
		  @prow(),25 say p2_t+p2_t_ex   pict '99'
		  if p2_t_229 > 0
			@prow(),27 say '#'
			@prow(),28 say p2_t_229 pict '9'
		    if p2_t_42 > 0
			  @prow(),29 say '@'+ALLTRIM(STR(P2_T_42))
***			  @prow(),30 say p2_t_42 pict '9'
		    endif
		    if p2_t_45 > 0
			  @prow(),29 say '*'
		    endif
		  else
		    if p2_t_42 > 0
			  @prow(),27 say '@'+ALLTRIM(STR(P2_T_42))
**			  @prow(),28 say p2_t_42 pict '9'
		    endif
		    if p2_t_45 > 0
			  @prow(),27 say '*'
		    endif
		  endif
 endcase

**if p2_t_rm='A'
**   @prow(),26 say p2_t_rm
**else
**   @prow(),25 say p2_t+p2_t_ex   pict '99'
**   @prow(),27 say p2_t_rm
**endif
**if p2_t_42 > 0
**   @prow(),28 say '@'
**   @prow(),29 say p2_t_42 pict '9'
**endif
**if p2_t_45 > 0
**   @prow(),28 say '*'
**endif
**if p2_t_229 > 0
**   @prow(),30 say '#'
**   @prow(),31 say p2_t_229 pict '9'
**endif

if p2_t_rm='A'
   @prow(),35 say '--'
else
   @prow(),35 say gth2
endif
if p2_t_rm = '+'
   @prow(),37 say "$"
endif



***** COURSE - III *****
 do case
   CASE  p3_t_rm='A'
		  @prow(),47 say p3_t_rm

   CASE  p3_t_rm='E' .OR. p3_t_rm='+'.or. p3_t_rm='F'
		  @prow(),46 say p3_t+p3_t_ex   pict '99'
		  @prow(),48 say p3_t_rm
		  if p3_t_229 > 0
			@prow(),49 say '#'
			@prow(),50 say p3_t_229 pict '9'
		  endif

   CASE  p3_t_rm=' '
		  @prow(),46 say p3_t+p3_t_ex   pict '99'
		  if p3_t_229 > 0
			@prow(),48 say '#'
			@prow(),49 say p3_t_229 pict '9'
		    if p3_t_42 > 0
			  @prow(),50 say '@'+ALLTRIM(STR(P3_T_42))
**			  @prow(),51 say p3_t_42 pict '9'
		    endif
		    if p3_t_45 > 0
			  @prow(),50 say '*'
		    endif
		  else
		    if p3_t_42 > 0
			  @prow(),48 say '@'+ALLTRIM(STR(P3_T_42))
**			  @prow(),49 say p3_t_42 pict '9'
		    endif
		    if p3_t_45 > 0
			  @prow(),48 say '*'
		    endif
		  endif
 endcase

**if p3_t_rm='A'
**   @prow(),47 say p3_t_rm
**else
**   @prow(),46 say p3_t+p3_t_ex   pict '99'
**   @prow(),48 say p3_t_rm
**endif
**if p3_t_42 > 0
**   @prow(),49 say '@'
**   @prow(),50 say p3_t_42 pict '9'
**endif
**if p3_t_45 > 0
**   @prow(),49 say '*'
**endif
**if p3_t_229 > 0
**   @prow(),51 say '#'
**   @prow(),52 say p3_t_229 pict '9'
**endif

if p3_t_rm='A'
   @prow(),56 say '--'
else
   @prow(),56 say gth3 
endif
if p3_t_rm = '+'
   @prow(),58 say "$"
endif


***** COURSE - IV *****
 do case
   CASE  p4_t_rm='A'
		  @prow(),68 say p4_t_rm

   CASE  p4_t_rm='E' .OR. p4_t_rm='+'.or. p4_t_rm='F'
		  @prow(),67 say p4_t+p4_t_ex   pict '99'
		  @prow(),69 say p4_t_rm
		  if p4_t_229 > 0
			@prow(),70 say '#'
			@prow(),71 say p4_t_229 pict '9'
		  endif

   CASE  p4_t_rm=' '
		  @prow(),67 say p4_t+p4_t_ex   pict '99'
		  if p4_t_229 > 0
			@prow(),69 say '#'
			@prow(),70 say p4_t_229 pict '9'
		    if p4_t_42 > 0
			  @prow(),71 say '@'+ALLTRIM(STR(P4_T_42))
**			  @prow(),72 say p4_t_42 pict '9'
		    endif
		    if p4_t_45 > 0
			  @prow(),71 say '*'
		    endif
		  else
		    if p4_t_42 > 0
			  @prow(),69 say '@'+ALLTRIM(STR(P4_T_42))
**			  @prow(),70 say p4_t_42 pict '9'
		    endif
		    if p4_t_45 > 0
			  @prow(),69 say '*'
		    endif
		  endif
 endcase

**if p4_t_rm='A'
**   @prow(),68 say p4_t_rm
**else
**   @prow(),67 say p4_t+p4_t_ex   pict '99'
**   @prow(),69 say p4_t_rm
**endif
**if p4_t_42 > 0
**   @prow(),70 say '@'
**   @prow(),71 say p4_t_42 pict '9'
**endif
**if p4_t_45 > 0
**   @prow(),70 say '*'
**endif
**if p4_t_229 > 0
**   @prow(),72 say '#'
**   @prow(),73 say p4_t_229 pict '9'
**endif

if p4_t_rm='A'
   @prow(),77 say '--'
else
   @prow(),77 say gth4
endif
if p4_t_rm = '+'
   @prow(),79 say "$"
endif


***** COURSE - V *****
 do case
   CASE  p5_t_rm='A'
		  @prow(),89 say P5_t_rm

   CASE  p5_t_rm='E' .OR. p5_t_rm='+'.or. p5_t_rm='F'
		  @prow(),88 say P5_t+P5_t_ex   pict '99'
		  @prow(),90 say P5_t_rm
		  if p5_t_229 > 0
			@prow(),91 say '#'
			@prow(),92 say p5_t_229 pict '9'
		  endif

   CASE  p5_t_rm=' '
		  @prow(),88 say P5_t+P5_t_ex   pict '99'
		  if p5_t_229 > 0
			@prow(),90 say '#'
			@prow(),91 say p5_t_229 pict '9'
		    if P5_t_42 > 0
			  @prow(),92 say '@'+ALLTRIM(STR(P5_T_42))
**			  @prow(),93 say P5_t_42 pict '9'
		    endif
		    if P5_t_45 > 0
			  @prow(),92 say '*'
		    endif
		  else
		    if P5_t_42 > 0
			  @prow(),90 say '@'+ALLTRIM(STR(P5_T_42))
**			  @prow(),91 say P5_t_42 pict '9'
		    endif
		    if P5_t_45 > 0
			  @prow(),90 say '*'
		    endif
		  endif
 endcase

**if P5_t_rm='A'
**   @prow(),89 say P5_t_rm
**else
**   @prow(),88 say P5_t+P5_t_ex   pict '99'
**   @prow(),90 say P5_t_rm
**endif
**if P5_t_42 > 0
**   @prow(),91 say '@'
**   @prow(),92 say P5_t_42 pict '9'
**endif
**if P5_t_45 > 0
**   @prow(),91 say '*'
**endif
**if p5_t_229 > 0
**   @prow(),93 say '#'
**   @prow(),94 say p5_t_229 pict '9'
**endif

if P5_t_rm='A'
   @prow(),98 say '--'
else
   @prow(),98 say gth5
endif
if p5_t_rm = '+'
   @prow(),100 say "$"
endif


***** COURSE - VI *****
 do case
   CASE  p6_t_rm='A'
		  @prow(),110 say P6_t_rm

   CASE  p6_t_rm='E' .OR. p6_t_rm='+'.or. p6_t_rm='F'
		  @prow(),109 say P6_t+P6_t_ex   pict '99'
		  @prow(),111 say P6_t_rm
		  if p6_t_229 > 0
			@prow(),112 say '#'
			@prow(),113 say p6_t_229 pict '9'
		  endif

   CASE  p6_t_rm=' '
		  @prow(),109 say P6_t+P6_t_ex   pict '99'
		  if p6_t_229 > 0
			@prow(),111 say '#'
			@prow(),112 say p6_t_229 pict '9'
		    if P6_t_42 > 0
			  @prow(),113 say '@'+ALLTRIM(STR(P6_T_42))
***			  @prow(),114 say P6_t_42 pict '9'
		    endif
		    if P6_t_45 > 0
			  @prow(),113 say '*'
		    endif
		  else
		    if P6_t_42 > 0
			  @prow(),111 say '@'+ALLTRIM(STR(P6_T_42))
**			  @prow(),112 say P6_t_42 pict '9'
		    endif
		    if P6_t_45 > 0
			  @prow(),111 say '*'
		    endif
		  endif
 endcase

**if P6_t_rm='A'
**   @prow(),110 say P6_t_rm
**else
**   @prow(),109 say P6_t+P6_t_ex   pict '99'
**   @prow(),111 say P6_t_rm
**endif
**if P6_t_42 > 0
**   @prow(),112 say '@'
**   @prow(),113 say P6_t_42 pict '9'
**endif
**if P6_t_45 > 0
**   @prow(),112 say '*'
**endif
**if p6_t_229 > 0
**   @prow(),114 say '#'
**   @prow(),115 say p6_t_229 pict '9'
**endif

if P6_t_rm='A'
   @prow(),119 say '--'
else
   @prow(),119 say gth6
endif
if p6_t_rm = '+'
   @prow(),121 say "$"
endif


***************** LINE-2 : Internal Marks & Remarks

***** COURSE - I *****
 do case
   CASE  p1_i_rm='A'
		  @prow()+1,5 say p1_i_rm

   CASE  p1_i_rm='E' .OR. p1_i_rm='+' .OR. P1_I_RM='F'
		  @prow()+1,4 say p1_i   pict '99'
		  @prow(),6 say p1_i_rm
		  if p1_i_229 > 0
			@prow(),7 say '#'
			@prow(),8 say p1_i_229 pict '9'
		  endif

   CASE  p1_i_rm=' '
		  @prow()+1,4 say p1_i   pict '99'
		  if p1_i_229 > 0
			@prow(),6 say '#'
			@prow(),7 say p1_i_229 pict '9'
		    if p1_i_42 > 0
			  @prow(),8 say '@'
			  @prow(),9 say p1_i_42 pict '9'
		    endif
		    if p1_i_45 > 0
			  @prow(),8 say '*'
		    endif
		  else
		    if p1_i_42 > 0
			  @prow(),6 say '@'
			  @prow(),7 say p1_i_42 pict '9'
		    endif
		    if p1_i_45 > 0
			  @prow(),6 say '*'
		    endif
		  endif
 endcase

**if p1_i_rm='A'
**   @prow()+1,5 say p1_i_rm
**else
**   @prow()+1,4 say p1_i   pict '99'
**   @prow(),6 say p1_i_rm
**endif
**if p1_i_42 > 0
**   @prow(),7 say '@'
**   @prow(),8 say p1_i_42 pict '9'
**endif
**if p1_i_45 > 0
**   @prow(),7 say '*'
**endif
**if p1_i_229 > 0
**   @prow(),9 say '#'
**   @prow(),10 say p1_i_229 pict '9'
**endif

if p1_i_rm='A'
   @prow(),14 say '--'
else
   @prow(),14 say gin1
endif
if p1_I_rm = '+'
   @prow(),16 say "$"
endif


***** COURSE - II *****
 do case
   CASE  p2_i_rm='A'
		  @prow(),26 say p2_i_rm

   CASE  p2_i_rm='E' .OR. p2_i_rm='+' .OR. P2_I_RM='F'
		  @prow(),25 say p2_i   pict '99'
		  @prow(),27 say p2_i_rm
		  if p2_i_229 > 0
			@prow(),28 say '#'
			@prow(),29 say p2_i_229 pict '9'
		  endif

   CASE  p2_i_rm=' '
		  @prow(),25 say p2_i   pict '99'
		  if p2_i_229 > 0
			@prow(),27 say '#'
			@prow(),28 say p2_i_229 pict '9'
		    if p2_i_42 > 0
			  @prow(),29 say '@'
			  @prow(),30 say p2_i_42 pict '9'
		    endif
		    if p2_i_45 > 0
			  @prow(),29 say '*'
		    endif
		  else
		    if p2_i_42 > 0
			  @prow(),27 say '@'
			  @prow(),28 say p2_i_42 pict '9'
		    endif
		    if p2_i_45 > 0
			  @prow(),27 say '*'
		    endif
		  endif
 endcase

**if p2_i_rm='A'
**   @prow(),26 say p2_i_rm
**else
**   @prow(),25 say p2_i   pict '99'
**   @prow(),27 say p2_i_rm
**endif
**if p2_i_42 > 0
**   @prow(),28 say '@'
**   @prow(),29 say p2_i_42 pict '9'
**endif
**if p2_i_45 > 0
*   @prow(),28 say '*'
**endif
**if p2_i_229 > 0
**   @prow(),30 say '#'
**   @prow(),31 say p2_i_229 pict '9'
**endif

if p2_i_rm='A'
   @prow(),35 say '--'
else
   @prow(),35 say gin2
endif
if p2_I_rm = '+'
   @prow(),37 say "$"
endif


***** COURSE - III *****
 do case
   CASE  p3_i_rm='A'
		  @prow(),47 say p3_i_rm

   CASE  p3_i_rm='E' .OR. p3_i_rm='+' .OR. P3_I_RM='F'
		  @prow(),46 say p3_i   pict '99'
		  @prow(),48 say p3_i_rm
		  if p3_i_229 > 0
			@prow(),49 say '#'
			@prow(),50 say p3_i_229 pict '9'
		  endif

   CASE  p3_i_rm=' '
		  @prow(),46 say p3_i   pict '99'
		  if p3_i_229 > 0
			@prow(),48 say '#'
			@prow(),49 say p3_i_229 pict '9'
		    if p3_i_42 > 0
			  @prow(),50 say '@'
			  @prow(),51 say p3_i_42 pict '9'
		    endif
		    if p3_i_45 > 0
			  @prow(),50 say '*'
		    endif
		  else
		    if p3_i_42 > 0
			  @prow(),48 say '@'
			  @prow(),49 say p3_i_42 pict '9'
		    endif
		    if p3_i_45 > 0
			  @prow(),48 say '*'
		    endif
		  endif
 endcase

**if p3_i_rm='A'
**   @prow(),47 say p3_i_rm
**else
**   @prow(),46 say p3_i   pict '99'
**   @prow(),48 say p3_i_rm
**endif
**if p3_i_42 > 0
**   @prow(),49 say '@'
**   @prow(),50 say p3_i_42 pict '9'
**endif
**if p3_i_45 > 0
**   @prow(),49 say '*'
**endif
**if p3_i_229 > 0
**   @prow(),51 say '#'
**   @prow(),52 say p3_i_229 pict '9'
**endif

if p3_i_rm='A'
   @prow(),56 say '--'
else
   @prow(),56 say gin3
endif
if p3_I_rm = '+'
   @prow(),58 say "$"
endif


***** COURSE - IV *****
 do case
   CASE  p4_i_rm='A'
		  @prow(),68 say p4_i_rm

   CASE  p4_i_rm='E' .OR. p4_i_rm='+' .OR. P4_I_RM='F'
		  @prow(),67 say p4_i   pict '99'
		  @prow(),69 say p4_i_rm
		  if p4_i_229 > 0
			@prow(),70 say '#'
			@prow(),71 say p4_i_229 pict '9'
		  endif

   CASE  p4_i_rm=' '
		  @prow(),67 say p4_i   pict '99'
		  if p4_i_229 > 0
			@prow(),69 say '#'
			@prow(),70 say p4_i_229 pict '9'
		    if p4_i_42 > 0
			  @prow(),71 say '@'
			  @prow(),72 say p4_i_42 pict '9'
		    endif
		    if p4_i_45 > 0
			  @prow(),71 say '*'
		    endif
		  else
		    if p4_i_42 > 0
			  @prow(),69 say '@'
			  @prow(),70 say p4_i_42 pict '9'
		    endif
		    if p4_i_45 > 0
			  @prow(),69 say '*'
		    endif
		  endif
 endcase

**if p4_i_rm='A'
**   @prow(),68 say p4_i_rm
**else
**   @prow(),67 say p4_i   pict '99'
**   @prow(),69 say p4_i_rm
**endif
**if p4_i_42 > 0
**   @prow(),70 say '@'
**   @prow(),71 say p4_i_42 pict '9'
**endif
**if p4_i_45 > 0
**   @prow(),70 say '*'
**endif
**if p4_i_229 > 0
**   @prow(),72 say '#'
**   @prow(),73 say p4_i_229 pict '9'
**endif

if p4_i_rm='A'
   @prow(),77 say '--'
else
   @prow(),77 say gin4
endif
if p4_I_rm = '+'
   @prow(),79 say "$"
endif


***** COURSE - V *****
 do case
   CASE  p5_i_rm='A'
		  @prow(),89 say P5_I_rm

   CASE  p5_i_rm='E' .OR. p5_i_rm='+' .OR. P5_I_RM='F'
		  @prow(),88 say p5_i   pict '99'
		  @prow(),90 say P5_I_rm
		  if p5_i_229 > 0
			@prow(),91 say '#'
			@prow(),92 say p5_i_229 pict '9'
		  endif

   CASE  p5_i_rm=' '
		  @prow(),88 say p5_i   pict '99'
		  if p5_i_229 > 0
			@prow(),90 say '#'
			@prow(),91 say p5_i_229 pict '9'
		    if P5_I_42 > 0
			  @prow(),92 say '@'
			  @prow(),93 say P5_I_42 pict '9'
		    endif
		    if P5_I_45 > 0
			  @prow(),92 say '*'
		    endif
		  else
		    if P5_I_42 > 0
			  @prow(),90 say '@'
			  @prow(),91 say P5_I_42 pict '9'
		    endif
		    if P5_I_45 > 0
			  @prow(),90 say '*'
		    endif
		  endif
 endcase

**if P5_I_rm='A'
**   @prow(),89 say P5_I_rm
**else
**   @prow(),88 say P5_I   pict '99'
**   @prow(),90 say P5_I_rm
**endif
**if P5_I_42 > 0
**   @prow(),91 say '@'
**   @prow(),92 say P5_I_42 pict '9'
**endif
**if P5_I_45 > 0
**   @prow(),91 say '*'
**endif
**if p5_i_229 > 0
**   @prow(),93 say '#'
**   @prow(),94 say p5_i_229 pict '9'
**endif

if P5_I_rm='A'
   @prow(),98 say '--'
else
   @prow(),98 say gin5
endif
if p5_I_rm = '+'
   @prow(),100 say "$"
endif


***** COURSE - VI *****
 do case
   CASE  p6_i_rm='A'
		  @prow(),110 say p6_I_rm

   CASE  p6_i_rm='E' .OR. p6_i_rm='+' .OR. P6_I_RM='F'
		  @prow(),109 say p6_I   pict '99'
		  @prow(),111 say p6_I_rm
		  if p6_I_229 > 0
			@prow(),112 say '#'
			@prow(),113 say p6_I_229 pict '9'
		  endif

   CASE  p6_i_rm=' '
		  @prow(),109 say p6_I   pict '99'
		  if p6_i_229 > 0
			@prow(),111 say '#'
			@prow(),112 say p6_i_229 pict '9'
		    IF p6_I_42 > 0
			  @prow(),113 say '@'
			  @prow(),114 say p6_I_42 pict '9'
		    endif
		    if p6_I_45 > 0
			  @prow(),113 say '*'
		    endif
		  else
		    IF p6_I_42 > 0  
			  @prow(),111 say '@'
			  @prow(),112 say p6_I_42 pict '9'
		    endif
		    if p6_I_45 > 0  
			  @prow(),111 say '*'
		    endif
		  endif
 endcase

**if p6_I_rm='A'
**   @prow(),110 say p6_I_rm
**else
**   @prow(),109 say p6_I   pict '99'
**   @prow(),111 say p6_I_rm
**endif
**IF p6_I_42 > 0  
**   @prow(),112 say '@'
**   @prow(),113 say p6_I_42 pict '9'
**endif
**if p6_I_45 > 0  
**   @prow(),112 say '*'
**endif
**if p6_i_229 > 0
**   @prow(),114 say '#'
**   @prow(),115 say p6_i_229 pict '9'
**endif

if p6_I_rm='A'
   @prow(),119 say '--'
else
   @prow(),119 say gin6
endif
if p6_I_rm = '+'
   @prow(),121 say "$"
endif


***********************
totmrk = p1_t+p1_t_ex+p2_t+p2_t_ex+p3_t+p3_t_ex+p4_t+p4_t_ex+p5_t+p5_t_ex+p6_t+p6_t_ex+p1_i+p2_i+p3_i+p4_i+p5_i+p6_i
totord = p1_t_42+p2_t_42+p3_t_42+p4_t_42+p5_t_42+p6_t_42+p1_i_42+p2_i_42+p3_i_42+p4_i_42+p5_i_42+p6_i_42+p1_44+p2_44+p3_44+p4_44+p5_44+p6_44

@prow(),130 say trans(totmrk,'999')
if totord > 0
  @prow(),133 say "@"+ALLTRIM(STR(totord))

endif

if flg_229 ='Y'
   @ prow(),136 say '#10'
endif

@prow(),141 say rslt

**@prow(),150 say RL_dATE

if res # ' ' .AND. frem # ' '
   @prow(),143 say res
   @prow(),147 say frem
else
   if res # ' '
      @prow(),146 say res
   endif
   if frem # ' '
      @prow(),146 say frem
   endif
endif



***************** LINE-3 : Total (Th+In)

******** COURSE - I ********
if p1_t_rm$' E+'  .and. p1_i_rm$' E+'
   @prow()+1,3 say p1_t+p1_t_ex+p1_i  pict '999'
else
   @prow()+1,4 say  '--'
endif

if p1_t_229+p1_i_229> 0
   @prow(),6 say '#'
   @prow(),7 say p1_t_229+p1_i_229 pict '9'
   if p1_t_42+p1_i_42> 0
      @prow(),8 say '@'+ALLTRIM(STR(P1_T_42+P1_I_42))
***      @prow(),9 say p1_t_42+p1_i_42 pict '9'
   endif
   if p1_44 > 0
      @prow(),8 say '@'
      @prow(),9 say p1_44 pict '9'
   endif
else
   if p1_t_42+p1_i_42> 0
      @prow(),6 say '@'+ALLTRIM(STR(P1_T_42+P1_I_42))
***      @prow(),7 say p1_t_42+p1_i_42 pict '9'
   endif
   if p1_44 > 0
      @prow(),6 say '@'
      @prow(),7 say p1_44 pict '9'
   endif
endif

sumcet=0
if p1_t_rm$' E+' .and. p1_i_rm$' E+'
   @prow(),11  say  alltrim(str(gp1))
   @prow(),14  say  gr1
   if p1_t_rm = '+' .and. p1_I_rm = '+'
      @prow(),16 say "$"
   endif
   @prow(),18  say  cr1 pict '9'
   @prow(),20  say  (gp1 * cr1) pict '99'
   sumcet= cr1 + sumcet
else
   @prow(),11  say '-'
   @prow(),14  say '-'
   @prow(),18  say '-'
   @prow(),20  say '--'
endif

******** COURSE - II ********
if p2_t_rm$' E+'  .and. p2_i_rm$' E+'
   @prow(),24 say p2_t+p2_t_ex+p2_i  pict '999'
else
   @prow(),25 say  '--'
endif

if p2_t_229+p2_i_229> 0
   @prow(),27 say '#'
   @prow(),28 say p2_t_229+p2_i_229 pict '9'
   if p2_t_42+p2_i_42> 0
      @prow(),29 say '@'+ALLTRIM(STR(P2_T_42+P2_I_42))
**      @prow(),30 say p2_t_42+p2_i_42 pict '9'
   endif
   if p2_44 > 0
      @prow(),29 say '@'
      @prow(),30 say p2_44 pict '9'
   endif
else
   if p2_t_42+p2_i_42> 0
      @prow(),27 say '@'+ALLTRIM(STR(P2_T_42+P2_I_42))
***      @prow(),28 say p2_t_42+p2_i_42 pict '9'
   endif
   if p2_44 > 0
      @prow(),27 say '@'
      @prow(),28 say p2_44 pict '9'
   endif
endif

if p2_t_rm$' E+' .and. p2_i_rm$' E+'
   @prow(),32 say  alltrim(str(gp2))
   @prow(),35 say  gr2
   if p2_t_rm = '+' .and. p2_I_rm = '+'
      @prow(),37 say "$"
   endif
   @prow(),39 say  cr2 pict '9'
   @prow(),41 say  (gp2 * cr2) pict '99'
   sumcet= cr2 + sumcet
else
   @prow(),32 say '-'
   @prow(),35 say '-'
   @prow(),39 say '-'
   @prow(),41 say '--'
endif

******** COURSE - III ********
if p3_t_rm$' E+'  .and. p3_i_rm$' E+'
   @prow(),45 say p3_t+p3_t_ex+p3_i  pict '999'
else
   @prow(),46 say  '--'
endif
if p3_t_229+p3_i_229> 0
   @prow(),48 say '#'
   @prow(),49 say p3_t_229+p3_i_229 pict '9'
   if p3_t_42+p3_i_42> 0
      @prow(),50 say '@'+ALLTRIM(STR(P3_T_42+P3_I_42))
***      @prow(),51 say p3_t_42+p3_i_42 pict '9'
   endif
   if p3_44 > 0
      @prow(),50 say '@'
      @prow(),51 say p3_44 pict '9'
   endif
else
   if p3_t_42+p3_i_42> 0
      @prow(),48 say '@'+ALLTRIM(STR(P3_T_42+P3_I_42))
**      @prow(),49 say p3_t_42+p3_i_42 pict '9'
   endif
   if p3_44 > 0
      @prow(),48 say '@'
      @prow(),49 say p3_44 pict '9'
   endif
endif

if p3_t_rm$' E+' .and. p3_i_rm$' E+'
   @prow(),53 say  alltrim(str(gp3))
   @prow(),56 say  gr3
   if p3_t_rm = '+' .and.  p3_I_rm = '+'
      @prow(),58 say "$"
   endif
   @prow(),60 say  cr3 pict '9'
   @prow(),62 say  (gp3 * cr3) pict '99'
   sumcet= cr3 + sumcet
else
   @prow(),53 say '-'
   @prow(),56 say '-'
   @prow(),60 say '-'
   @prow(),62 say '--'
endif

******** COURSE - IV ********
if p4_t_rm$' E+'  .and. p4_i_rm$' E+'
   @prow(),66 say p4_t+p4_t_ex+p4_i  pict '999'
else
   @prow(),67 say  '--'
endif
if p4_t_229+p4_i_229> 0
   @prow(),69 say '#'
   @prow(),70 say p4_t_229+p4_i_229 pict '9'
   if p4_t_42+p4_i_42> 0
      @prow(),71 say '@'+ALLTRIM(STR(P4_T_42+P4_I_42))
***      @prow(),72 say p4_t_42+p4_i_42 pict '9'
   endif
   if p4_44 > 0
      @prow(),71 say '@'
      @prow(),72 say p4_44 pict '9'
   endif
else
   if p4_t_42+p4_i_42> 0
      @prow(),69 say '@'+ALLTRIM(STR(P4_T_42+P4_I_42))
**      @prow(),70 say p4_t_42+p4_i_42 pict '9'
   endif
   if p4_44 > 0
      @prow(),69 say '@'
      @prow(),70 say p4_44 pict '9'
   endif
endif

if p4_t_rm$' E+' .and. p4_i_rm$' E+'
   @prow(),74 say  alltrim(str(gp4))
   @prow(),77 say  gr4
   if p4_t_rm = '+' .and.  p4_I_rm = '+'
      @prow(),79 say "$"
   endif
   @prow(),81 say  cr4 pict '9'
   @prow(),83 say  (gp4 * cr4) pict '99'
   sumcet= cr4 + sumcet
else
   @prow(),74 say '-'
   @prow(),77 say '-'
   @prow(),81 say '-'
   @prow(),83 say '--'
endif

******** COURSE - V ********
if p5_t_rm$' E+'  .and. p5_i_rm$' E+'
   @prow(),87 say p5_t+p5_t_ex+p5_i  pict '999'
else
   @prow(),88 say  '--'
endif
if p5_t_229+p5_i_229> 0
   @prow(),90 say '#'
   @prow(),91 say p5_t_229+p5_i_229 pict '9'
   if p5_t_42+p5_i_42> 0
      @prow(),92 say '@'+ALLTRIM(STR(P5_T_42+P5_I_42))
***      @prow(),93 say p5_t_42+p5_i_42 pict '9'
   endif
   if p5_44 > 0
      @prow(),92 say '@'
      @prow(),93 say p5_44 pict '9'
   endif
else
   if p5_t_42+p5_i_42> 0
      @prow(),90 say '@'+ALLTRIM(STR(P5_T_42+P5_I_42))
**      @prow(),91 say p5_t_42+p5_i_42 pict '9'
   endif
   if p5_44 > 0
      @prow(),90 say '@'
      @prow(),91 say p5_44 pict '9'
   endif
endif

if p5_t_rm$' E+' .and. p5_i_rm$' E+'
   @prow(),95 say  alltrim(str(gp5))
   @prow(),98 say  gr5
   if p5_t_rm = '+' .and. p5_I_rm = '+'
      @prow(),100 say "$"            
   endif
   @prow(),102 say  cr5 pict '9'
   @prow(),104 say  (gp5 * cr5) pict '99'
   sumcet= cr5 + sumcet
else
   @prow(),95  say '-'
   @prow(),98  say '-'
   @prow(),102 say '-'
   @prow(),104 say '--'
endif

******** COURSE - VI ********
if p6_t_rm$' E+'  .and. p6_i_rm$' E+'
   @prow(),108 say P6_t+P6_t_ex+P6_I  pict '999'
else
   @prow(),109 say  '--'
endif
if p6_t_229+p6_i_229> 0
   @prow(),111 say '#'
   @prow(),112 say p6_t_229+p6_i_229 pict '9'
   if P6_t_42+P6_i_42> 0
      @prow(),113 say '@'+ALLTRIM(STR(P6_T_42+P6_I_42))
***      @prow(),114 say P6_t_42+P6_i_42 pict '9'
   endif
   if P6_44 > 0
      @prow(),113 say '@'
      @prow(),114 say P6_44 pict '9'
   endif
else
   if P6_t_42+P6_i_42> 0
      @prow(),111 say '@'+ALLTRIM(STR(P6_T_42+P6_I_42))
***      @prow(),112 say P6_t_42+P6_i_42 pict '9'
   endif
   if P6_44 > 0
      @prow(),111 say '@'
      @prow(),112 say P6_44 pict '9'
   endif
endif

if p6_t_rm$' E+' .and. p6_i_rm$' E+'
   @prow(),116 say  alltrim(str(gp6))      && 23/8/17
   @prow(),119 say  gr6
   if p6_t_rm = '+' .and.  p6_I_rm = '+'
      @prow(),121 say "$"
   endif
   @prow(),123 say cr6 pict '9'
   @prow(),125 say (gp6 * cr6) pict '99'
   sumcet= cr6 + sumcet
else
   @prow(),116 say '-'
   @prow(),119 say '-'
   @prow(),123 say '-'
   @prow(),125 say '--'
endif


sele 1
@prow(),132 say sumcet pict '99'
@prow(),136 say totcg pict '999'

if rslt='P'
   @prow(),140 say totgpa pict '99.99'
   if flg_229 = 'Y'
      @prow(),145 say '#'+TRANS((TOT_229/100),'9.99')
   endif
else
   @prow(),142 say '--'
   if flg_229 = 'Y'
      @prow(),145 say '#'+TRANS((TOT_229/100),'9.99')
   endif
endif
***@prow(),137 say grade


***************** LINE-4 : Lower Examination GPI & CGPI

@ prow()+2,4 say "SGPI : "

IF SEM1_GPI < 4.00
   @ prow(),13  say "SEM-I : ---- ;"
ELSE
   @ prow(),13  say "SEM-I : " + TRANS(SEM1_GPI,"99.99") + " ;"
ENDIF

IF SEM2_GPI < 4.00
   @ prow(),35  say "SEM-II : ---- ;"
ELSE
   @ prow(),35  say "SEM-II : " + TRANS(SEM2_GPI,"99.99") + " ;"
ENDIF

IF SEM3_GPI < 4.00
   @ prow(),56  say "SEM-III : ---- ;"
ELSE
   @ prow(),56  say "SEM-III : " + TRANS(SEM3_GPI,"99.99") + " ;"
ENDIF

IF SEM4_GPI < 4.00
   @ prow(),78  say "SEM-IV : ---- ;"
ELSE
   @ prow(),78  say "SEM-IV : " + TRANS(SEM4_GPI,"99.99") + " ;"
ENDIF

IF SEM5_GPI < 4.00
   @ prow(),99  say "SEM-V : ---- ;"
ELSE
   @ prow(),99  say "SEM-V : " + TRANS(SEM5_GPI,"99.99") + " ;"
ENDIF

@ prow(),120  say "CGPI : "
**IF RSLT='P' .AND. RES=' ' .AND. FREM=' '
IF (RSLT='P')  &&&&.AND. (RES=' ' .OR. RES='RPV').AND. FREM=' '
   @ prow(),127  say TRANS(CGPI,"99.99")
   IF CLS_43 > 0
      @ prow(),133  say "@"+TRANS(CLS_43,"9.99")
   ENDIF
ELSE
   @ prow(),128  say "--"
ENDIF
**   @ prow(), 140 say rl_date
******

   
   if abcid #' '
      @ prow(),142  say "("+alltrim(abcid)+")"
   else
      if prn<'2021' and abcid=' '
      @ prow(),142  say " "
      else 
      @ prow(),142  say "(- - - - - - )"
   endif
   endif
******

@ prow()+1,1 say repl('-',150)
retu



*!*****************************************************************************
*!
*!      Procedure: PGFOOT
*!
*!      Called by: BA6ORPR.PRG                       
*!
*!          Calls: PROW()             (function  in ?)
*!               : REPL()             (function  in ?)
*!
*!*****************************************************************************
proc pgfoot
******
@ prow()+1,1 say repl('-',150)
@ prow()+1,1 say "#:0.229; @:O.5042A/O.5043A/O.5044A; *:O.5045A; /:FEMALE; AA/ABS: ABSENT; P: PASSES; F: FAIL; E: EXMP CAN BE CLAIMED; 50%-5.38 ; 55%-6.07 ; 60%-6.76 ; "
@ prow()+1,1 say "70%-8.14; ~: Dyslexia; +: MARKS CARRIED FORWARD; $: GRADE CARRIED FORWARD; RCC: O.5050; RPV: PROVISIONAL; NULL: NULL & VOID.; RLE: LOWER EXAM NOT CLEARED;"
@ prow()+1,1 say "RR: RESERVED; ADC: ADMISSION CANCELLED; C: CREDIT POINTS; G: GRADE POINTS; GPA: GRADE POINT AVERAGE=SUM OF CxG / SUM OF C; PPR:PASSED PREVIOUSLY IN REVAL.;"
@ prow()+1,1 say "RRA: RESERVED DUE TO ABCID UNAVAILABILITY;"
@ prow()+1,1 say "%Marks        :  Above 80       70-79.99      60-69.99         55-59.99       50-54.99         45-49.99        40-44.99     Less than 40"
@ prow()+1,1 say "Grade / Gr.Pt :   O / 10         A+ / 9         A / 8           B+ / 7          B / 6            C / 5           D / 4          F / 0"
**@ prow()+1,1 say "%Marks : Above 80  70-79.99    60-69.99    55-59.99    50-54.99     45-49.99    40-44.99 Less than 40"
**@ prow()+1,1 say " Grade :    O         A+          A           B+          B            C           D          F"
**@ prow()+1,1 say " Gr.Pt :   10         9           8           7           6            5           4          0"
@ prow()+1,1 say repl('-',150)

******


**@ prow()+1,1 say repl('-',150)
**@ prow()+1,1 say "#:0.229; @:O.5042A/O.5043A/O.5044A; *:O.5045A; /:FEMALE; AA/ABS: ABSENT; P: SUCCESSFUL; F: UNSUCCESSFUL; E: EXMP CAN BE CLAIMED; ~: Dyslexia;"
**@ prow()+1,1 say "+: MARKS CARRIED FORWARD; $: GRADE CARRIED FORWARD; ADC: ADMISSION CANCELLED; RCC: O.5050; RPV: PROVISIONAL; RR: RESERVED; C: CREDIT POINTS EARNED;"
**@ prow()+1,1 say "G: GRADE POINTS; äC: SUM OF C; äCG: SUM OF CxG; SGPI: SEMESTER GRADE PERFORMANCE INDEX = äCG/äC; CGPI: CUMULATIVE GRADE PERFORMANCE INDEX;"
**@ prow()+1,1 say "%Marks        :  Above 80       70-79.99      60-69.99         55-59.99       50-54.99         45-49.99        40-44.99     Less than 40"
**@ prow()+1,1 say "Grade / Gr.Pt :   O / 10         A+ / 9         A / 8           B+ / 7          B / 6            C / 5           D / 4          F / 0"

**@ prow()+1,1 say "%Marks : Above 80  70-79.99    60-69.99    55-59.99    50-54.99     45-49.99    40-44.99 Less than 40"
**@ prow()+1,1 say " Grade :    O         A+          A           B+          B            C           D          F"
**@ prow()+1,1 say " Gr.Pt :   10         9           8           7           6            5           4          0"
**@ prow()+1,1 say repl('-',150)
return



*!*****************************************************************************
*!
*!      Procedure: CEN
*!
*!      Called by: BA6ORPR.PRG                       
*!
*!*****************************************************************************
proc cen
mcen=' '
sele 3

seek a->cent_no
mcen=cent_name
retu


*!*****************************************************************************
*!
*!      Procedure: COL
*!
*!      Called by: BA6ORPR.PRG                       
*!
*!          Calls: SUBSTR()           (function  in ?)
*!
*!*****************************************************************************
proc col

mcol=' '
sele 4
seek a->coll_no
mcol = substr(coll_name,1,25)
retu

*!*****************************************************************************
*!
*!      Procedure: EXGR
*!
*!          Calls: PROW()             (function  in ?)
*!               : STR()              (function  in ?)
*!
*!*****************************************************************************
proc exgr

****
r = prow()+1
if p1_t_ex > 0
   @ r,75 say a->p1_
   @ r,76 say str(p1_t_ex,2)   pict "@T"  && FUNCTION "T" pict "99"
endif
if p2_t_ex > 0
   @ r,83 say "*"
   @ r,84 say  str(p2_t_ex,2)   pict "@T"  && FUNCTION "T" PICT "99"
endif
if p3_t_ex > 0
   @ r,91 say "*"
   @ r,92 say  str(p3_t_ex,2)   pict "@T"  && FUNCTION "T" PICT "99"
endif
if p4_t_ex > 0
   @ r,99 say "*"
   @ r,83 say  str(p4_t_ex,2)   pict "@T"  && FUNCTION "T" PICT "99"
endif
***
return

*!*****************************************************************************
*!
*!      Procedure: SUB_HEAD
*!
*!      Called by: DETAIL             (procedure in BA6ORPR.PRG)
*!
*!          Calls: PROW()             (function  in ?)
*!               : STR()              (function  in ?)
*!
*!*****************************************************************************
proc sub_head
if mflg=0
   sele 2
   loca for sub_cd=a->p1_cd .and. unt = '1'
   @ prow()+1,2 say "("+alltrim(str(q_cd))+") "+str(sub_cd,1)+": "+ALLTRIM(sub_name1)
   loca for sub_cd=a->p2_cd .and. unt = '1'
   @ prow(),50  say "("+alltrim(str(q_cd))+") "+str(sub_cd,1)+": "+ALLTRIM(sub_name1)
   loca for sub_cd=a->p3_cd .and. unt = '1'
   @ prow(),104 say "("+alltrim(str(q_cd))+") "+str(sub_cd,1)+": "+ALLTRIM(sub_name1)
   loca for sub_cd=a->p4_cd .and. unt = '1'
   @ prow()+1,2 say "("+alltrim(str(q_cd))+") "+str(sub_cd,1)+": "+ALLTRIM(sub_name1)
   loca for sub_cd=a->p5_cd .and. unt = '1'
   @ prow(),50  say "("+alltrim(str(q_cd))+") "+str(sub_cd,1)+": "+ALLTRIM(sub_name1)
   loca for sub_cd=a->p6_cd .and. unt = '1'
   @ prow(),104 say  "( --- ) "+str(sub_cd,2)+": "+ALLTRIM(sub_name1)
@ prow()+1,1 say repl('-',150)
SELE 1
endif
retu

** do medprt
hd_flg=1
pgno = pgno + 1
return

*** EOP: Pghead
*: EOF: BA6ORPR.PRG
