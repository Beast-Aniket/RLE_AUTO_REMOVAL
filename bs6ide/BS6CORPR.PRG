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
*************** B.Sc. (I.T.)(CBCS) 1ST HALF,2019 ***************
****************************************************************

clos all
clea
set talk off


store  space(3) to examm
store  space(20) to peri
store  space(20) to rslt_date

public  or,sem2,mcent,mcen_name,pgno,m_coll,r,mcen,mcol,mpr,m1,m2
store "NOVEMBER 06, 2025"  to  rslt_date
store "SEPTEMBER 2025"    to  mprd
mflg=0
examm = 'BS6'



*set talk on
*set step on

mflg=0
hd_flg=0
store 0 to or,sem2,pgno,r,m1,m2,mname,pp3,pp4
** PGNO=1
store space(10) to mcen_name
m_coll  = space(6)
mopt='N'
group=0
mp2_cd=0
mp3_cd=0
mp4_cd=0
mmed= 0
mlan= 0
mpr = space(6)
m2=99999

@ 10,10 say 'ENTER CE(N)TRE/C(O)LLEGE : ' get mopt pict '!'
read

set devi to scre

*clea
@4,2 say "ENTER EXAM NAME (e.g. BS6) :"get examm pict '@!'
**@6,2 SAY "ENTER PERIOD :"GET PERI

read
if readkey()= 12. .or. readkey()= 268
   exit
endif

mm=examm+'MRK.DBF'
**MM='TEST.DBF'

sele 3
use BS6cen
inde on CENT_NO to cent

sele 1
use &mm
index on str(coll_no)+str(seat_no) to lk
go top

if mopt='N'
   inde on seat_no to seat1
   use BS6mrk inde seat1
   set prin to BS6orpr.cen
endif
GO TOP
pp1=p1_cd
pp2=p2_cd
pp3=p3_cd
pp4=p4_cd
pp5=p5_cd


if mopt='O'
   inde on str(coll_no)+str(seat_no) to clseat  
   use BS6mrk inde clseat
*      do col
      mcoll = a->coll_no
      mcoll_name = mcol   
   set prin to BS6orpr.col
endif
*SET FILT TO DUMMY='2'

*SET FILT TO DUM='1'
**SET FILT TO TOT_229<10 .AND.FLG_229='Y'
**set filt to dxy='Y'
**set filt to FLG_229='Y'
**set filt to (RES#' '.OR. FREM#' ').AND. no_pay=' '
*SET FILT TO FLG_229=' '
**SET FILT TO SEAT_NO=3021520.OR.SEAT_NO=3021521.OR.SEAT_NO=3021522.OR.SEAT_NO=3021523
**SET FILT TO RCC1=' '
**SET FILT TO FREM=' '
go top
brow

set devi to prin


sele 2
use BS6sub
inde on SUB_cd to sub


sele 4
use BS6col
inde on coll_no to coll
set filt to coll_no>0

set prin to examm+"OR.CEN"
set devi to prin

sele 1
pgno=0
go top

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
      MF='COLL'+ALLTRIM(STR(MCOLL))+'.TXT'  && 7/9/17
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
         *SEEK STR(A->SEAT_NO,4)
         *IF FOUND()
         do detail
         *ENDIF
         sele 1
         pp1=p1_cd
         pp2=p2_cd
         pp3=p3_cd
         pp4=p4_cd
         pp5=p5_cd
         
**         skip +3
         skip
         ***** enter seat_no to exit
         
         mflg = 0
         
         if seat_no = m2
            ? pgno
            do pgfoot
            modi comm BS6orpr.*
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
         *SEEK STR(A->SEAT_NO,4)
         *IF FOUND()
         do detail
         *ENDIF
         sele 1
         pp1=p1_cd
         pp2=p2_cd
         pp3=p3_cd
         pp4=p4_cd
         pp5=p5_cd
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
*!      Called by: BS6ORPR.PRG                       
*!
*!          Calls: PROW()             (function  in ?)
*!               : ALLTRIM()          (function  in ?)
*!               : SUBSTR()           (function  in ?)
*!               : REPL()             (function  in ?)
*!               : STR()              (function  in ?)
*!
*!*****************************************************************************
procedure pghead
eject
mflg = 1
pgno = pgno + 1
if mopt='N'
   ***        @ PROW()+1,110 SAY RSLT_DATE
endif
***IF MOPT='O'
@ prow()+1,35 say "UNIVERSITY OF MUMBAI"
@ prow()  ,110 say rslt_date && 110
***ENDIF
@ prow()+1,5 say "OFFICE REGISTER FOR THE B.Sc.(Information Technology) (Semester-VI) (CBCGS)(CDOE) EXAMINATION HELD IN "+ mprd


if mopt='N'
*   @ prow()+1,1 say "(LOWER EXAM DECLARED RESULTS)"
   @ prow()+1,32 say "CENTRE : "
   @ prow(),41 say mcent pict "999"
   @ prow(),45 say mcen_name
endif
if mopt='O'
   do col   
*   @ prow()+1,1 say "(RLE/RPV DECLARED RESULTS-01)"
*   @ prow(),32 say "COLLEGE : "
   @ prow()+1,32 say "COLLEGE : "
   @ prow(),42 say a.coll_no pict "9999"
   @ prow(),47 say alltrim(substr(d->coll_name,1,75))
endif
@ prow(),110 say "PAGE : "
@ prow(),117 say pgno pict "9999"

sele 1
@ prow()+1,1 say repl('-',145)

if mopt="N"
   @prow()+1,1  say " SEAT_NO  NAME                                                              PRN                         COLLEGE"
endif
if mopt="O"
   @prow()+1,1  say " SEAT_NO  NAME                                                              PRN                          CENTRE"
endif

@prow()+1,1 say '     <-----Course-I----->   <-----Course-II----->  <-----Course-III---->  <-----Course-IV----->   <-----Course-V------> '
@prow()+1,1 say '     Th(75/30)              Th(75/30)              Th(75/30)              Th(75/30)               Th(75/30)                 TOTAL         ABCID'
@prow()+1,1 say '     In(25/10)              In(25/10)              In(25/10)              In(25/10)               In(25/10)                 MARKS   RESULT REMARK'
@prow()+1,1 say '     TOT     GP G   C G*C   TOT     GP G   C  G*C  TOT     GP G   C  G*C  TOT     GP  G   C  G*C  TOT     GP  G   C  G*C   äC  äCG   GPA '
@prow()+1,1 say '     Pr(150/60)             Pr(50/20)              Pr(50/20)              Pr(50/20)               Pr(50/20) '
@prow()+1,1 say  repl('-',145)


 sele 2
   loca for sub_cd=a->p1_cd .and. unt = '1'
   @ prow()+1,1 say str(sub_cd,2)+":"+(sub_name1)
   loca for sub_cd=a->p2_cd .and. unt = '1'
   @ prow(),30  say str(sub_cd,2)+":"+(sub_name1)
   loca for sub_cd=a->p3_cd .and. unt = '1'
   @ prow(),60 say str(sub_cd,2)+":"+(sub_name1)
   loca for sub_cd=a->p4_cd .and. unt = '1'
   @ prow(),90 say  str(sub_cd,2)+":"+(sub_name1)
   loca for sub_cd=a->p5_cd .and. unt = '1'
   @ prow(),120 say str(sub_cd,2)+":"+(sub_name1)
   *
   loca for sub_cd=a->p6_cd .and. unt = '1'
   @ prow()+1,1 say str(sub_cd,2)+":"+(sub_name1)
   loca for sub_cd=a->p7_cd .and. unt = '1'
   @ prow(),30  say str(sub_cd,2)+":"+(sub_name1)
   loca for sub_cd=a->p8_cd .and. unt = '1'
   @ prow(),60 say str(sub_cd,2)+":"+(sub_name1)
   loca for sub_cd=a->p9_cd .and. unt = '1'
   @ prow(),90 say  str(sub_cd,2)+":"+(sub_name1)
   loca for sub_cd=a->p10_cd .and. unt = '1'
   @ prow(),120 say str(sub_cd,2)+":"+(sub_name1)

   @ prow()+1,1 say repl('-',145)
sele 1
retu



*!*****************************************************************************
*!
*!      Procedure: DETAIL
*!
*!      Called by: BS6CORPR.PRG                       
*!
*!          Calls: SUB_HEAD           (procedure in BS6ORPR.PRG)
*!               : SUB_HEAD2          (procedure in BS6ORPR.PRG)
*!               : PROW()             (function  in ?)
*!               : STR()              (function  in ?)
*!               : ALLTRIM()          (function  in ?)
*!               : REPL()             (function  in ?)
*!
*!*****************************************************************************
proc detail

if (a.p1_cd=pp1) .and. (a.p2_cd=pp2) .and. (a.p3_cd=pp3) .and. (a.p4_cd=pp4) .and. (a.p5_cd=pp5)
else
   do sub_head
endif
sele 1
@prow()+1,1 say seat_no
if sex=2
   @prow(), 10   say "/"
endif
@prow(),11 say name
@prow(),72 say "("+ALLTRIM(PRN)+")"
@ prow(),90  say DXY2
if mopt='N'
   sele 4
   seek a->coll_no
   @ prow(),100 say D.COLL_NO pict "9999"
   @ prow(),104 say ":"+D->S_NAME
ENDIF
if mopt='O'
   sele 4
   seek a->cent_no
   @ prow(),100 say C.CENT_NO pict "999"
   @ prow(),103 say ":"+C->CENT_NAME
ENDIF


sele 1

***************** LINE-1 : Theory Marks & Remarks

***** COURSE - I *****
if p1_t_rm='A'
   @prow()+2,7 say p1_t_rm
else
   @prow()+2,6 say p1_t+p1_t_ex   pict '99'
   @prow(),8 say p1_t_rm
endif

if p1_t_229 > 0
   @prow(),9  say '#'
   @prow(),10 say p1_t_229 pict '9'

   if p1_t_42 > 0 .AND. FLG5044=' '
      @prow(),11 say '@'
      @prow(),12 say p1_t_42 pict '9'
   endif
   if p1_t_45 > 0
      @prow(),12 say '*'
   endif
else
   if p1_t_42 > 0 .AND. FLG5044=' '
      @prow(),9 say '@'
      @prow(),10 say p1_t_42 pict '9'
   endif
   if p1_t_45 > 0
      @prow(),9 say '*'
   endif
endif

if p1_t_rm='A'
   @prow(),17 say '--'
else
   @prow(),17 say gth1
endif
if p1_t_rm = '+'
   @prow(),19 say "$"
endif


***** COURSE - II *****
if p2_t_rm='A'
   @prow(),30 say p2_t_rm
else
   @prow(),29 say p2_t+p2_t_ex   pict '99'
   @prow(),31 say p2_t_rm
endif

if p2_t_229 > 0
   @prow(),32 say '#'
   @prow(),33 say p2_t_229 pict '9'

   if p2_t_42 > 0 .AND. FLG5044=' '
      @prow(),34 say '@'
      @prow(),35 say p2_t_42 pict '9'
   endif
   if p2_t_45 > 0
      @prow(),35 say '*'
   endif
else
   if p2_t_42 > 0 .AND. FLG5044=' '
      @prow(),32 say '@'
      @prow(),33 say p2_t_42 pict '9'
   endif
   if p2_t_45 > 0
      @prow(),32 say '*'
   endif
endif

if p2_t_rm='A'
   @prow(),40 say '--'
else
   @prow(),40 say gth2
endif
if p2_t_rm = '+'
   @prow(),42 say "$"
endif


***** COURSE - III *****
if p3_t_rm='A'
   @prow(),53 say p3_t_rm
else
   @prow(),52 say p3_t+p3_t_ex   pict '99'
   @prow(),54 say p3_t_rm
endif

if p3_t_229 > 0
   @prow(),55 say '#'
   @prow(),56 say p3_t_229 pict '9'

   if p3_t_42 > 0 .AND. FLG5044=' '
      @prow(),57 say '@'
      @prow(),58 say p3_t_42 pict '9'
   endif
   if p3_t_45 > 0
      @prow(),58 say '*'
   endif
else
   if p3_t_42 > 0 .AND. FLG5044=' '
      @prow(),55 say '@'
      @prow(),56 say p3_t_42 pict '9'
   endif
   if p3_t_45 > 0
      @prow(),55 say '*'
   endif
endif

if p3_t_rm='A'
   @prow(),63 say '--'
else
   @prow(),63 say gth3 
endif
if p3_t_rm = '+'
   @prow(),65 say "$"
endif


***** COURSE - IV *****
if p4_t_rm='A'
   @prow(),76 say p4_t_rm
else
   @prow(),75 say p4_t+p4_t_ex   pict '99'
   @prow(),77 say p4_t_rm
endif

if p4_t_229 > 0
   @prow(),78 say '#'
   @prow(),79 say p4_t_229 pict '9'

   if p4_t_42 > 0 .AND. FLG5044=' '
      @prow(),80 say '@'
      @prow(),81 say p4_t_42 pict '9'
   endif
   if p4_t_45 > 0
      @prow(),81 say '*'
   endif
else
   if p4_t_42 > 0 .AND. FLG5044=' '
      @prow(),78 say '@'
      @prow(),79 say p4_t_42 pict '9'
   endif
   if p4_t_45 > 0
      @prow(),78 say '*'
   endif
endif

if p4_t_rm='A'
   @prow(),87 say '--'
else
   @prow(),87 say gth4
endif
if p4_t_rm = '+'
   @prow(),89 say "$"
endif


***** COURSE - V *****
if P5_t_rm='A'
   @prow(),100 say P5_t_rm
else
   @prow(),99  say P5_t+P5_t_ex   pict '99'
   @prow(),101 say P5_t_rm
endif

if p5_t_229 > 0
   @prow(),102 say '#'
   @prow(),103 say p5_t_229 pict '9'

   if P5_t_42 > 0 .AND. FLG5044=' '
      @prow(),104 say '@'
      @prow(),105 say P5_t_42 pict '9'
   endif
   if P5_t_45 > 0
      @prow(),105 say '*'
   endif
else
   if P5_t_42 > 0 .AND. FLG5044=' '
      @prow(),102 say '@'
      @prow(),103 say P5_t_42 pict '9'
   endif
   if P5_t_45 > 0
      @prow(),102 say '*'
   endif
endif

if P5_t_rm='A'
   @prow(),111 say '--'
else
   @prow(),111 say gth5
endif
if p5_t_rm = '+'
   @prow(),113 say "$"
endif



***************** LINE-2 : Internal Marks & Remarks

***** COURSE - I *****
if p1_i_rm='A'
   @prow()+1,7 say p1_i_rm
else
   @prow()+1,6 say p1_i   pict '99'
   @prow(),8 say p1_i_rm
endif

if p1_i_229 > 0
   @prow(),9  say '#'
   @prow(),10 say p1_i_229 pict '9'

   if p1_i_42 > 0
      @prow(),11 say '@'
      @prow(),12 say p1_i_42 pict '9'
   endif
   if p1_i_45 > 0
      @prow(),12 say '*'
   endif
else
   if p1_i_42 > 0
      @prow(),9 say '@'
      @prow(),10 say p1_i_42 pict '9'
   endif
   if p1_i_45 > 0
      @prow(),9 say '*'
   endif
endif

if p1_i_rm='A'
   @prow(),17 say '--'
else
   @prow(),17 say gin1
endif
if p1_I_rm = '+'
   @prow(),19 say "$"
endif


***** COURSE - II *****
if p2_i_rm='A'
   @prow(),30 say p2_i_rm
else
   @prow(),29 say p2_i   pict '99'
   @prow(),31 say p2_i_rm
endif

if p2_i_229 > 0
   @prow(),32 say '#'
   @prow(),33 say p2_i_229 pict '9'

   if p2_i_42 > 0
      @prow(),34 say '@'
      @prow(),35 say p2_i_42 pict '9'
   endif
   if p2_i_45 > 0
      @prow(),35 say '*'
   endif
else
   if p2_i_42 > 0
      @prow(),32 say '@'
      @prow(),33 say p2_i_42 pict '9'
   endif
   if p2_i_45 > 0
      @prow(),32 say '*'
   endif
endif

if p2_i_rm='A'
   @prow(),40 say '--'
else
   @prow(),40 say gin2
endif
if p2_I_rm = '+'
   @prow(),42 say "$"
endif


***** COURSE - III *****
if p3_i_rm='A'
   @prow(),53 say p3_i_rm
else
   @prow(),52 say p3_i   pict '99'
   @prow(),54 say p3_i_rm
endif

if p3_i_229 > 0
   @prow(),55 say '#'
   @prow(),56 say p3_i_229 pict '9'

   if p3_i_42 > 0
      @prow(),57 say '@'
      @prow(),58 say p3_i_42 pict '9'
   endif
   if p3_i_45 > 0
      @prow(),58 say '*'
   endif
else
   if p3_i_42 > 0
      @prow(),55 say '@'
      @prow(),56 say p3_i_42 pict '9'
   endif
   if p3_i_45 > 0
      @prow(),55 say '*'
   endif
endif

if p3_i_rm='A'
   @prow(),63 say '--'
else
   @prow(),63 say gin3
endif
if p3_I_rm = '+'
   @prow(),65 say "$"
endif


***** COURSE - IV *****
if p4_i_rm='A'
   @prow(),76 say p4_i_rm
else
   @prow(),75 say p4_i   pict '99'
   @prow(),77 say p4_i_rm
endif

if p4_i_229 > 0
   @prow(),78 say '#'
   @prow(),79 say p4_i_229 pict '9'

   if p4_i_42 > 0
      @prow(),80 say '@'
      @prow(),81 say p4_i_42 pict '9'
   endif
   if p4_i_45 > 0
      @prow(),81 say '*'
   endif
else
   if p4_i_42 > 0
      @prow(),78 say '@'
      @prow(),79 say p4_i_42 pict '9'
   endif
   if p4_i_45 > 0
      @prow(),78 say '*'
   endif
endif

if p4_i_rm='A'
   @prow(),87 say '--'
else
   @prow(),87 say gin4
endif
if p4_I_rm = '+'
   @prow(),89 say "$"
endif


***** COURSE - V *****
if P5_I_rm='A'
   @prow(),100 say P5_I_rm
else
   @prow(),99  say P5_I   pict '99'
   @prow(),101 say P5_I_rm
endif

if p5_i_229 > 0
   @prow(),102 say '#'
   @prow(),103 say p5_i_229 pict '9'

   if P5_I_42 > 0
      @prow(),104 say '@'
      @prow(),105 say P5_I_42 pict '9'
   endif
   if P5_I_45 > 0
      @prow(),105 say '*'
   endif
else
   if P5_I_42 > 0
      @prow(),102 say '@'
      @prow(),103 say P5_I_42 pict '9'
   endif
   if P5_I_45 > 0
      @prow(),102 say '*'
   endif
endif

if P5_I_rm='A'
   @prow(),111 say '--'
else
   @prow(),111 say gin5
endif
if p5_I_rm = '+'
   @prow(),113 say "$"
endif



***************** LINE-3 : Total (Th+In)

sumcet=0

******** COURSE - I ********
if p1_t_rm$' E+'  .and. p1_i_rm$' E+'
   @prow()+1,5 say p1_t+p1_t_ex+p1_i  pict '999'
else
   @prow()+1,6 say  '--'
endif

if p1_t_229+p1_i_229> 0
   @prow(),8 say '#'
   @prow(),9 say p1_t_229+p1_i_229 pict '9'
   if p1_t_42+p1_i_42> 0  
      @prow(),10 say '@'
      @prow(),11 say p1_t_42+p1_i_42 pict '9'
   endif
else
   if p1_t_42+p1_i_42> 0  
      @prow(),8 say '@'
      @prow(),9 say p1_t_42+p1_i_42 pict '9'
   endif
endif

if p1_t_rm$' E+' .and. p1_i_rm$' E+'
   @prow(),14  say  alltrim(str(gp1))
   @prow(),17  say  gr1
   if p1_t_rm = '+' .and. p1_I_rm = '+'
      @prow(),19 say "$"
   endif
   @prow(),21  say  cr1 pict '9'
   @prow(),24  say  (gp1 * cr1) pict '99'
   sumcet= cr1 + sumcet
else
   @prow(),14  say '-'
   @prow(),17  say '-'
   @prow(),21  say '--'
   @prow(),24  say '--'
endif


******** COURSE - II ********
if p2_t_rm$' E+'  .and. p2_i_rm$' E+'
   @prow(),28 say p2_t+p2_t_ex+p2_i  pict '999'
else
   @prow(),29 say  '--'
endif

if p2_t_229+p2_i_229> 0
   @prow(),31 say '#'
   @prow(),32 say p2_t_229+p2_i_229 pict '9'
   if p2_t_42+p2_i_42> 0   
      @prow(),33 say '@'
      @prow(),34 say p2_t_42+p2_i_42 pict '9'
   endif
else
   if p2_t_42+p2_i_42> 0   
      @prow(),31 say '@'
      @prow(),32 say p2_t_42+p2_i_42 pict '9'
   endif
endif

if p2_t_rm$' E+' .and. p2_i_rm$' E+'
   @prow(),37 say  alltrim(str(gp2))
   @prow(),40 say  gr2
   if p2_t_rm = '+' .and. p2_I_rm = '+'
      @prow(),42 say "$"
   endif
   @prow(),44 say  cr2 pict '9'
   @prow(),47 say  (gp2 * cr2) pict '99'
   sumcet= cr2 + sumcet
else
   @prow(),37 say '-'
   @prow(),40 say '-'
   @prow(),44 say '--'
   @prow(),47 say '--'
endif


******** COURSE - III ********
if p3_t_rm$' E+'  .and. p3_i_rm$' E+'
   @prow(),51 say p3_t+p3_t_ex+p3_i  pict '999'
else
   @prow(),52 say  '--'
endif

if p3_t_229+p3_i_229> 0
   @prow(),54 say '#'
   @prow(),55 say p3_t_229+p3_i_229 pict '9'
   if p3_t_42+p3_i_42> 0   
      @prow(),56 say '@'
      @prow(),57 say p3_t_42+p3_i_42 pict '9'
   endif
else
   if p3_t_42+p3_i_42> 0   
      @prow(),54 say '@'
      @prow(),55 say p3_t_42+p3_i_42 pict '9'
   endif
endif

if p3_t_rm$' E+' .and. p3_i_rm$' E+'
   @prow(),60 say  alltrim(str(gp3))
   @prow(),63 say  gr3
   if p3_t_rm = '+' .and.  p3_I_rm = '+'
      @prow(),65 say "$"
   endif
   @prow(),67 say  cr3 pict '9'
   @prow(),70 say  (gp3 * cr3) pict '99'
   sumcet= cr3 + sumcet
else
   @prow(),60 say '-'
   @prow(),63 say '-'
   @prow(),67 say '--'
   @prow(),70 say '--'
endif


******** COURSE - IV ********
if p4_t_rm$' E+'  .and. p4_i_rm$' E+'
   @prow(),74 say p4_t+p4_t_ex+p4_i  pict '999'
else
   @prow(),75 say  '--'
endif

if p4_t_229+p4_i_229> 0
   @prow(),77 say '#'
   @prow(),78 say p4_t_229+p4_i_229 pict '9'
   if p4_t_42+p4_i_42> 0
      @prow(),79 say '@'
      @prow(),80 say p4_t_42+p4_i_42 pict '9'
   endif
else
   if p4_t_42+p4_i_42> 0   
      @prow(),77 say '@'
      @prow(),78 say p4_t_42+p4_i_42 pict '9'
   endif
endif

if p4_t_rm$' E+' .and. p4_i_rm$' E+'
   @prow(),83 say  alltrim(str(gp4))
   @prow(),87 say  gr4
   if p4_t_rm = '+' .and.  p4_I_rm = '+'
      @prow(),89 say "$"
   endif
   @prow(),91 say  cr4 pict '9'
   @prow(),94 say  (gp4 * cr4) pict '99'
   sumcet= cr4 + sumcet
else
   @prow(),83 say '-'
   @prow(),87 say '-'
   @prow(),91 say '--'
   @prow(),94 say '--'
endif


******** COURSE - V ********
if p5_t_rm$' E+'  .and. p5_i_rm$' E+'
   @prow(),98 say p5_t+p5_t_ex+p5_i  pict '999'
else
   @prow(),99 say  '--'
endif

if p5_t_229+p5_i_229> 0
   @prow(),101 say '#'
   @prow(),102 say p5_t_229+p5_i_229 pict '9'
   if p5_t_42+p5_i_42> 0   
      @prow(),103 say '@'
      @prow(),104 say p5_t_42+p5_i_42 pict '9'
   endif
else
   if p5_t_42+p5_i_42> 0   
      @prow(),102 say '@'
      @prow(),103 say p5_t_42+p5_i_42 pict '9'
   endif
endif

if p5_t_rm$' E+' .and. p5_i_rm$' E+'
   @prow(),107 say  alltrim(str(gp5))
   @prow(),111 say  gr5
   if p5_t_rm = '+' .and.  p5_I_rm = '+'
      @prow(),113 say "$"            
   endif
   @prow(),115 say  cr5 pict '9'
   @prow(),118 say  (gp5 * cr5) pict '99'
   sumcet= cr5 + sumcet
else
   @prow(),107 say '-'
   @prow(),111 say '-'
   @prow(),115 say '--'
   @prow(),118 say '--'
endif


totmrk = p1_t+p1_t_ex+p2_t+p2_t_ex+p3_t+p3_t_ex+p4_t+p4_t_ex+p5_t+p5_t_ex+p1_i+p2_i+p3_i+p4_i+p5_i+p6_p+p7_p+p8_p+p9_p+p10_p
totord = p1_t_42+p2_t_42+p3_t_42+p4_t_42+p5_t_42+p1_i_42+p2_i_42+p3_i_42+p4_i_42+p5_i_42+p6_p_42+p7_p_42+p8_p_42+p9_p_42+p10_p_42
ord229 = p1_t_229+p2_t_229+p3_t_229+p4_t_229+p5_t_229+p1_i_229+p2_i_229+p3_i_229+p4_i_229+p5_i_229+p6_p_229+p7_p_229+p8_p_229+p9_p_229+p10_p_229

@prow(),125 say trans(totmrk,'999')
do case
   case ord229 > 0 .AND. totord = 0
      @prow(),128 say "#"
      @prow(),129 say alltrim(str(ord229))

   case ord229 = 0 .AND. totord > 0
      @prow(),128 say "@"
      @prow(),129 say alltrim(str(totord))

   case ord229 > 0 .AND. totord > 0
      @prow(),128 say "#"
      @prow(),129 say alltrim(str(ord229))
      @prow(),131 say "@"
      @prow(),132 say alltrim(str(totord))

endcase

@prow(),136 say rslt

if res # ' ' .AND. frem # ' '
   @prow(),139 say res
   @prow(),143 say frem
else
   if res # ' '
      @prow(),139 say res
   endif
   if frem # ' '
      @prow(),139 say frem
   endif
endif



***************** LINE-4 : Practical Marks & Remarks

******** COURSE - VI ********
if p6_p_rm='A'
   @prow()+1,7 say p6_p_rm
else
   @prow()+1,5 say p6_p  pict '999'
   @prow(),8 say p6_p_rm
endif

if p6_p_229 > 0
   @prow(),9  say '#'
   @prow(),10 say p6_p_229 pict '9'

   if p6_p_42 >0  
      @prow(),11 say '@'
      @prow(),12 say p6_p_42 pict '9'
   endif
   if p6_p_45 >0  
      @prow(),11 say '*'
   endif
else
   if p6_p_42 >0  
      @prow(),9 say '@'
      @prow(),10 say p6_p_42 pict '9'
   endif
   if p6_p_45 >0  
      @prow(),9 say '*'
   endif
endif

if p6_p_rm$' E+'
   @prow(),14  say  alltrim(str(gp6))
   @prow(),17  say  gr6
   if p6_p_rm = '+' 
      @prow(),19 say "$"
   endif
   @prow(),21  say  cr6 pict '9'
   @prow(),24  say  (gp6 * cr6) pict '99'
   sumcet= cr6 + sumcet
else
   @prow(),14  say '-'
   @prow(),17  say '-'
   @prow(),21  say '--'
   @prow(),24  say '--'
endif


******** COURSE - VII ********
if p7_p_rm='A'
   @prow(),30 say p7_p_rm
else
   @prow(),29 say p7_p pict '99'
   @prow(),31 say p7_p_rm
endif

if p7_p_229 > 0
   @prow(),32 say '#'
   @prow(),33 say p7_p_229 pict '9'

   if p7_p_42> 0   
      @prow(),34 say '@'
      @prow(),35 say p7_p_42 pict '9'
   endif
   if p7_p_45 >0  
      @prow(),34 say '*'
   endif
else
   if p7_p_42> 0   
      @prow(),32 say '@'
      @prow(),33 say p7_p_42 pict '9'
   endif
   if p7_p_45 >0  
      @prow(),32 say '*'
   endif
endif

if p7_p_rm$' E+' 
   @prow(),37 say  alltrim(str(gp7))
   @prow(),40 say  gr7
   if p7_p_rm = '+' 
      @prow(),42 say "$"
   endif
   @prow(),44 say  cr7 pict '9'
   @prow(),47 say  (gp7 * cr7) pict '99'
   sumcet= cr7 + sumcet
else
   @prow(),37 say '-'
   @prow(),40 say '-'
   @prow(),44 say '--'
   @prow(),47 say '--'
endif


******** COURSE - VIII ********
if p8_p_rm='A'
   @prow(),53 say p8_p_rm
else
   @prow(),52 say p8_p  pict '99'
   @prow(),54 say p8_p_rm
endif

if p8_p_229 > 0
   @prow(),55 say '#'
   @prow(),56 say p8_p_229 pict '9'

   if p8_p_42> 0   
      @prow(),57 say '@'
      @prow(),58 say p8_p_42 pict '9'
   endif
   if p8_p_45 >0  
      @prow(),57 say '*'
   endif
else
   if p8_p_42> 0   
      @prow(),55 say '@'
      @prow(),56 say p8_p_42 pict '9'
   endif
   if p8_p_45 >0  
      @prow(),55 say '*'
   endif
endif

if p8_p_rm$' E+' 
   @prow(),60 say  alltrim(str(gp8))
   @prow(),63 say  gr8
   if p8_p_rm = '+' 
      @prow(),65 say "$"
   endif
   @prow(),67 say  cr8 pict '9'
   @prow(),70 say  (gp8 * cr8) pict '99'
   sumcet= cr8 + sumcet
else
   @prow(),60 say '-'
   @prow(),63 say '-'
   @prow(),67 say '--'
   @prow(),70 say '--'
endif


******** COURSE - IX ********
if p9_p_rm='A'
   @prow(),76 say p9_p_rm
else
   @prow(),75 say p9_p  pict '99'
   @prow(),77 say p9_p_rm
endif

if p9_p_229 > 0
   @prow(),78 say '#'
   @prow(),79 say p9_p_229 pict '9'

   if p9_p_42> 0   
      @prow(),80 say '@'
      @prow(),81 say p9_p_42 pict '9'
   endif
   if p9_p_45 >0  
      @prow(),80 say '*'
   endif
else
   if p9_p_42> 0   
      @prow(),78 say '@'
      @prow(),79 say p9_p_42 pict '9'
   endif
   if p9_p_45 >0  
      @prow(),78 say '*'
   endif
endif

if p9_p_rm$' E+' 
   @prow(),83 say  alltrim(str(gp9))
   @prow(),87 say  gr9
   if p9_p_rm = '+' 
      @prow(),89 say "$"
   endif
   @prow(),91 say  cr9 pict '9'
   @prow(),94 say  (gp9 * cr9) pict '99'
   sumcet= cr9 + sumcet
else
   @prow(),83 say '-'
   @prow(),87 say '-'
   @prow(),91 say '--'
   @prow(),94 say '--'
endif


******** COURSE - X ********
if p10_p_rm='A'
   @prow(),100 say p10_p_rm
else
   @prow(),99  say p10_p  pict '99'
   @prow(),101 say p10_p_rm
endif

if p10_p_229 > 0
   @prow(),102 say '#'
   @prow(),103 say p10_p_229 pict '9'

   if p10_p_42> 0   
      @prow(),104 say '@'
      @prow(),105 say p10_p_42 pict '9'
   endif
   if p10_p_45 >0  
      @prow(),104 say '*'
   endif
else
   if p10_p_42> 0   
      @prow(),102 say '@'
      @prow(),103 say p10_p_42 pict '9'
   endif
   if p10_p_45 >0  
      @prow(),102 say '*'
   endif
endif

if p10_p_rm$' E+' 
   @prow(),107 say  alltrim(str(gp10))
   @prow(),111 say  gr10
   if p10_p_rm = '+' 
      @prow(),113 say "$"            
   endif
   @prow(),115 say  cr10 pict '9'
   @prow(),118 say  (gp10 * cr10) pict '99'
   sumcet= cr10 + sumcet
else
   @prow(),107 say '-'
   @prow(),111 say '-'
   @prow(),115 say '--'
   @prow(),118 say '--'
endif


sele 1
@prow(),124 say sumcet pict '99'
@prow(),128 say totcg pict '999'

if rslt='P'
   @prow(),133 say totgpa pict '99.99'
   if flg_229 = 'Y'
      sg229 = 10 - (p1_t_229+p2_t_229+p3_t_229+p4_t_229+p5_t_229+p1_i_229+p2_i_229;
      		+p3_i_229+p4_i_229+p5_i_229+p6_p_229+p7_p_229+p8_p_229+p9_p_229+p10_p_229)

      IF SG229 > 0
		 @prow(),139 say '#'+TRANS((SG229/100),'9.99')
      ENDIF
   endif
else
   @prow(),134 say '--'
   if flg_229 = 'Y' .AND. TOT_229>0
      @prow(),137 say '#'+TRANS(TOT_229/100,'9.99')
   endif
endif



***************** LINE-5 : Lower Examination GPI & CGPI

@ prow()+2,4 say "SGPI : "
@ prow(),13  say "SEM-I : " + TRANS(SEM1_GPI,"99.99") + " ;"
@ prow(),35  say "SEM-II : " + TRANS(SEM2_GPI,"99.99") + " ;"
@ prow(),56  say "SEM-III : " + TRANS(SEM3_GPI,"99.99") + " ;"
@ prow(),78  say "SEM-IV : " + TRANS(SEM4_GPI,"99.99") + " ;"
@ prow(),99  say "SEM-V : " + TRANS(SEM5_GPI,"99.99") + " ;"

@ prow(),120  say "CGPI : "
*IF RSLT='P' .AND. RES=' ' .AND. FREM=' '
IF (RSLT='P') .AND. (RES=' ' .OR. RES='RPV'.OR. RES='RRA').AND. FREM=' '
   @ prow(),127  say TRANS(CGPI,"99.99")
   IF GCGPI_O43 > 0
      @ prow(),133  say "@"+TRANS(GCGPI_O43,"9.99")
   ENDIF
ELSE
   @ prow(),128  say "--"
ENDIF
*   @ prow(),139  say RL_DATE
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

@ prow()+1,1 say repl('-',145)
retu



*!*****************************************************************************
*!
*!      Procedure: PGFOOT
*!
*!      Called by: BS6ORPR.PRG                       
*!
*!          Calls: PROW()             (function  in ?)
*!               : REPL()             (function  in ?)
*!
*!*****************************************************************************
proc pgfoot
@ prow()+1,1 say repl('-',145)
@ prow()+1,1 say "#:0.229; @:O.5042A/O.5043A/O.5044A; *:O.5045A; /:FEMALE; AA/ABS: ABSENT; P: SUCCESSFUL; F: UNSUCCESSFUL; E: EXMP CAN BE CLAIMED;"
@ prow()+1,1 say "~: Dyslexia; +: MARKS CARRIED FORWARD; $: GRADE CARRIED FORWARD; RCC: O.5050; RPV: PROVISIONAL; NULL: NULL & VOID.; PPR:PASS IN REVAL"
@ prow()+1,1 say "RR: RESERVED; ADC: ADMISSION CANCELLED; C: CREDIT POINTS; G: GRADE POINTS; GPA: GRADE POINT AVERAGE=SUM OF CxG / SUM OF C;"
@ prow()+1,1 say "RRA: RESERVED DUE TO ABCID UNAVAILABILITY;"
@ prow()+1,1 say "%Marks        :  Above 80       70-79.99      60-69.99         55-59.99       50-54.99         45-49.99        40-44.99     Less than 40"
@ prow()+1,1 say "Grade / Gr.Pt :   O / 10         A+ / 9         A / 8           B+ / 7          B / 6            C / 5           D / 4          F / 0"
**@ prow()+1,1 say "%Marks : Above 80  70-79.99    60-69.99    55-59.99    50-54.99     45-49.99    40-44.99 Less than 40"
**@ prow()+1,1 say " Grade :    O         A+          A           B+          B            C           D          F"
**@ prow()+1,1 say " Gr.Pt :   10         9           8           7           6            5           4          0"
@ prow()+1,1 say repl('-',145)
return

retu




*!*****************************************************************************
*!
*!      Procedure: CEN
*!
*!      Called by: BS6ORPR.PRG                       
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
*!      Called by: BS6ORPR.PRG                       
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
*!      Called by: DETAIL             (procedure in BS6ORPR.PRG)
*!
*!          Calls: PROW()             (function  in ?)
*!               : STR()              (function  in ?)
*!
*!*****************************************************************************
proc sub_head
if mflg=0
   sele 2
   loca for sub_cd=a->p1_cd .and. unt = '1'
   @ prow()+1,1 say str(sub_cd,2)+":"+(sub_name1)
   loca for sub_cd=a->p2_cd .and. unt = '1'
   @ prow(),30  say str(sub_cd,2)+":"+(sub_name1)
   loca for sub_cd=a->p3_cd .and. unt = '1'
   @ prow(),60 say str(sub_cd,2)+":"+(sub_name1)
   loca for sub_cd=a->p4_cd .and. unt = '1'
   @ prow(),90 say  str(sub_cd,2)+":"+(sub_name1)
   loca for sub_cd=a->p5_cd .and. unt = '1'
   @ prow(),120 say str(sub_cd,2)+":"+(sub_name1)
   *
   loca for sub_cd=a->p6_cd .and. unt = '1'
   @ prow()+1,1 say str(sub_cd,2)+":"+(sub_name1)
   loca for sub_cd=a->p7_cd .and. unt = '1'
   @ prow(),30  say str(sub_cd,2)+":"+(sub_name1)
   loca for sub_cd=a->p8_cd .and. unt = '1'
   @ prow(),60 say str(sub_cd,2)+":"+(sub_name1)
   loca for sub_cd=a->p9_cd .and. unt = '1'
   @ prow(),90 say  str(sub_cd,2)+":"+(sub_name1)
   loca for sub_cd=a->p10_cd .and. unt = '1'
   @ prow(),120 say str(sub_cd,2)+":"+(sub_name1)

   @ prow()+1,1 say repl('-',145)
sele 1
ENDIF   
retu

** do medprt
hd_flg=1
pgno = pgno + 1
return


*** EOP: Pghead


*: EOF: BS6ORPR.PRG
