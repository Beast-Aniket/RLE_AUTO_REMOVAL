*:*****************************************************************************
*:
*:        Program: D:\HOME\POST\A19\BSCIT\BS6CBCS\BS6CMST.PRG
*:
*:         System: BS6CB MARKSHEET
*:         Author: 
*:      Copyright (c) 1911, 
*:  Last modified: 08/27/117     12:06
*:
*:          Calls: SPACE()            (function  in ?)
*:               : READKEY()          (function  in ?)
*:               : STR()              (function  in ?)
*:               : EOF()              (function  in ?)
*:               : CHR()              (function  in ?)
*:               : SUBSTR()           (function  in ?)
*:               : ALLTRIM()          (function  in ?)
*:               : LTRIM()            (function  in ?)
*:               : MRKSTAT2.PRG
*:
*:           Uses: MA1MRK.DBF         
*:               : MA1SUB.DBF         
*:
*:        Indexes: MA1MRK.IDX         
*:
*:    Other Files: &FNAME
*:
*:      Documented 02/05/11 at 12:24               FoxDoc  version 2.10f
*:*****************************************************************************

**** Statement of Marks Printing for B.SC.I.T.(SEM.V)(CBCS) ****

set step off
set talk off
set echo off
set stat on

!del *.idx

public sem2,r,srno,ordi,tsrno,i,tot,m1,m2,fname,ma1_tot,mdate,mper,f1,f2,nrw,oe
mmed =  0
mlan =  0
mmd =  "            "
mlg =  "            "
nrw = " "
store 0 to sem2,r,srno,ordi,tsrno,i,tot,m1,m2,ma1_tot,f1,f2,mseat,eno
fname = space(3)

mper  = "MAY 2019"
mdate = "JUNE 24, 2019"
**mdate = "  "
mexam = "B. Sc. (Information Technology)(Semester-VI)(CBCGS)"
**mexam = "BACHELOR OF SCIENCE (INFORMATION TECHNOLOGY)(SEM-VI)(CBCGS)"  &&& (THREE YEAR DEGREE COURSE)

mcno1=0
eo='O'
opt=' '
oe=space(1)
srno=1
set device to screen
clea
@ 4,10   say  "(O)ne/(M)any : "
@ 5,10   say  "From College : "
@ 7,10   say  "To   College : "
@ 9,5 say "Result Date : "
@ 11,5 say "Exam Period : "
@ 12,5 say "Enter start seatno: "
@ 13,5 say "Enter sr.no.: "
@ 14,5 say "Enter R(E)V/(O)LD: "
opt="M"
@ 4,35 get  opt pict "!" valid opt$'OM'
m1=1
m2=9999
oe='E'
mcno1 = 1
@ 5,35   get  m1  pict "9999"
@ 7,35   get  m2  pict "9999"
@ 9,35  get mdate
@ 11,35 get mper
@ 12,35 get mseat
@ 13,35 get srno
@ 14,35 get oe pict "!"
@ 15,10 say "ENTER STARTING PRINTED SERIAL NO : " get mcno1 pict '999999' valid mcno1 > 0
read
if readkey()=268
   retu
endif
***NRW=OE
if opt='O'
   @ 12,50 say "Enter start seatno: " get eno pict '9999999'
   read
endif
*SRNO = 1

sele 1
use BS6MRK
inde on str(coll_no)+str(seat_no) to BS6MRK
go top

sele 2
use BS6SUB
index on sub_cd to x
go top

**fname = "BS6CMST.TXT"
fname = "BS6CMST.RP"
set print to &fname
set devi to print
r = 0

sele 1
set filter to frem = space(4)  .and. res = space(3) .AND. RSLT $ 'PF' .AND. seat_no=3035578 &&&&rp='P' &&&SEAT_NO#3037774 .AND. RP='R'  &&&&.AND. COLL_NO>=866
go top
brow fiel coll_no,seat_no,rslt,res,frem

if mseat=0
   seek str(m1)     &&+ STR(M2,4)    &&&TO BE REMOVED
else
   seek str(m1)+str(mseat)
endif

go top
do while .not. eof()  &&&& .and.  sch = "E"
**   SET PRINT TO
**   SET PRIN TO 'MSTC'+ALLTRIM(STR(MCOLL_NO,4))+'.BS6'
   mcoll_no = coll_no

   do while coll_no = mcoll_no  && PMC
   MCRED=0
   @ r+1,1   say chr(27)+chr(67)+chr(48)   && 8"
   @ r+1,10  say chr(27)+chr(120)+chr(4)    &&  OCR-A    TYPE
   @ r+5,56  say " CCF:"
**   @ R+5,56 SAY "CCFR:"
   @ r+5,61 say a->coll_no function "L" pict "9999"
   @ r+5,65 say ":"
**   @ r+5,66 say srno function "L" pict "9999"
   @ R+5,66 SAY A->MSR FUNCTION "L" PICT "9999"
   @ r+9,1  say chr(27)+chr(120)+chr(01)
**   r=r-1
   if a->sex = 2
      @ r+9,22 say "/"
      @ r+9,23 say a->name
   else
      @ r+9,22 say a->name
   endif
   @ r+11,19 say mexam
   @ r+13,1  say chr(27)+chr(120)+chr(6)
   @ r+13,22 say mper
   @ r+15,18 say seat_no pict '99999999' &&R+15
   @ r+15,45 say "PRN : " + (PRN) &&R+15
   r=r+24


  ***************** paper 1 *****************
    sele 2
    cl=4
    loca for sub_cd=a->p1_cd
    r=r+1
    @ r,-2  say alltrim(mcourse)+" "+ALLTRIM(sub_name1)
**    @ r,-2  say alltrim(str(q_cd))+"   "+ALLTRIM(sub_name1)
    @r,cl+33  say B->Credits
    sele 1
    ***CL=CL+75
    do case
      case  (p1_t_rm $ "FE+ " .or. p1_i_rm $ "FE+ " )
         if p1_t_rm = 'A'
            @ r,cl+39  say "--"
         else
            @ r,cl+39  say GTH1
            if p1_t_rm = '+'
               @ r,cl+41  say '$'
            endif
         endif
         if p1_i_rm = 'A'
            @ r,cl+44  say "--"
         else
            @ r,cl+44  say GIN1
            if p1_i_rm = '+'
               @ r,cl+46  say '$'
            endif
         endif
         if p1_t_rm$' E+' .and. p1_i_rm$' E+'
            @ r,cl+50  say alltrim(GR1)
            if p1_t_rm = '+' .and. p1_i_rm = '+'
               @ r,cl+52  say  '$'
            endif
            @ r,cl+56  say alltrim(str(CR1))
            @ r,cl+62  say alltrim(str(GP1))
            @ r,cl+67  say alltrim(str(GP1*CR1))
            MCRED = MCRED+CR1
         else
            IF P1_T_RM= 'F' .AND. P1_I_RM = 'F'
               @ r,cl+50  say 'F'
            ELSE
               @ r,cl+50  say "--"
            ENDIF
            @ r,cl+56  say "--"
            @ r,cl+62  say "--"
            @ r,cl+67  say "--"
         endif
      otherwise
         @ r,cl+39  say "--"
         @ r,cl+44  say "--"
         @ r,cl+50  say "--"
         @ r,cl+56  say "--"
         @ r,cl+62  say "--"
         @ r,cl+67  say "--"
    endcase
    r=r+1
  **************** End of paper 1 ***************

   
  ***************** paper 2 *****************
    sele 2
    cl=4
    loca for sub_cd=a->p2_cd
    r=r+1
    @ r,-2  say alltrim(mcourse)+" "+ALLTRIM(sub_name1)
**    @ r,-2  say alltrim(str(q_cd))+"   "+ALLTRIM(sub_name1)
    @r,cl+33  say B->Credits
    sele 1
    ***CL=CL+75
    do case
      case  (p2_t_rm $ "FE+ " .or. p2_i_rm $ "FE+ " )
         if p2_t_rm = 'A'
            @ r,cl+39  say "--"
         else
            @ r,cl+39  say GTH2
            if p2_t_rm = '+'
               @ r,cl+41  say '$'
            endif
         endif
         if p2_i_rm = 'A'
            @ r,cl+44  say "--"
         else
            @ r,cl+44  say GIN2
            if p2_i_rm = '+'
               @ r,cl+46  say '$'
            endif
         endif
         if p2_t_rm$' E+' .and. p2_i_rm$' E+'
            @ r,cl+50  say alltrim(GR2)
            if p2_t_rm = '+' .and. p2_i_rm = '+'
               @ r,cl+52  say  '$'
            endif
            @ r,cl+56  say alltrim(str(CR2))
            @ r,cl+62  say alltrim(str(GP2))
            @ r,cl+67  say alltrim(str(GP2*CR2))
            MCRED = MCRED+CR2
         else
            IF P2_T_RM= 'F' .AND. P2_I_RM = 'F'
               @ r,cl+50  say 'F'
            ELSE
               @ r,cl+50  say "--"
            ENDIF
            @ r,cl+56  say "--"
            @ r,cl+62  say "--"
            @ r,cl+67  say "--"
         endif
      otherwise
         @ r,cl+39  say "--"
         @ r,cl+44  say "--"
         @ r,cl+50  say "--"
         @ r,cl+56  say "--"
         @ r,cl+62  say "--"
         @ r,cl+67  say "--"
    endcase
    r=r+1
  **************** End of paper 2 ***************


  ***************** paper 3 *****************
    sele 2
    cl=4
    loca for sub_cd=a->p3_cd
    r=r+1
    @ r,-2  say alltrim(mcourse)+" "+ALLTRIM(sub_name1)
**    @ r,-2  say alltrim(str(q_cd))+"   "+ALLTRIM(sub_name1)
    @r,cl+33  say B->Credits
    sele 1
    ***CL=CL+75
    do case
      case  (p3_t_rm $ "FE+ " .or. p3_i_rm $ "FE+ " )
         if p3_t_rm = 'A'
            @ r,cl+39  say "--"
         else
            @ r,cl+39  say GTH3
            if p3_t_rm = '+'
               @ r,cl+41  say '$'
            endif
         endif
         if p3_i_rm = 'A'
            @ r,cl+44  say "--"
         else
            @ r,cl+44  say GIN3
            if p3_i_rm = '+'
               @ r,cl+46  say '$'
            endif
         endif
         if p3_t_rm$' E+' .and. p3_i_rm$' E+'
            @ r,cl+50  say alltrim(GR3)
            if p3_t_rm = '+' .and. p3_i_rm = '+'
               @ r,cl+52  say  '$'
            endif
            @ r,cl+56  say alltrim(str(CR3))
            @ r,cl+62  say alltrim(str(GP3))
            @ r,cl+67  say alltrim(str(GP3*CR3))
            MCRED = MCRED+CR3
         else
            IF P3_T_RM= 'F' .AND. P3_I_RM = 'F'
               @ r,cl+50  say 'F'
            ELSE
               @ r,cl+50  say "--"
            ENDIF
            @ r,cl+56  say "--"
            @ r,cl+62  say "--"
            @ r,cl+67  say "--"
         endif
      otherwise
         @ r,cl+39  say "--"
         @ r,cl+44  say "--"
         @ r,cl+50  say "--"
         @ r,cl+56  say "--"
         @ r,cl+62  say "--"
         @ r,cl+67  say "--"
    endcase
    r=r+1
  **************** End of paper 3 ***************

   
  ***************** paper 4 *****************
    sele 2
    cl=4
    loca for sub_cd=a->p4_cd
    r=r+1
    @ r,-2  say alltrim(mcourse)+" "+ALLTRIM(sub_name1)
**    @ r,-2  say alltrim(str(q_cd))+"   "+ALLTRIM(sub_name1)
    @r,cl+33  say B->Credits
    sele 1
    ***CL=CL+75
    do case
      case  (p4_t_rm $ "FE+ " .or. p4_i_rm $ "FE+ " )
         if p4_t_rm = 'A'
            @ r,cl+39  say "--"
         else
            @ r,cl+39  say GTH4
            if p4_t_rm = '+'
               @ r,cl+41  say '$'
            endif
         endif
         if p4_i_rm = 'A'
            @ r,cl+44  say "--"
         else
            @ r,cl+44  say GIN4
            if p4_i_rm = '+'
               @ r,cl+46  say '$'
            endif
         endif
         if p4_t_rm$' E+' .and. p4_i_rm$' E+'
            @ r,cl+50  say alltrim(GR4)
            if p4_t_rm = '+' .and. p4_i_rm = '+'
               @ r,cl+52  say  '$'
            endif
            @ r,cl+56  say alltrim(str(CR4))
            @ r,cl+62  say alltrim(str(GP4))
            @ r,cl+67  say alltrim(str(GP4*CR4))
            MCRED = MCRED+CR4
         else
            IF P4_T_RM= 'F' .AND. P4_I_RM = 'F'
               @ r,cl+50  say 'F'
            ELSE
               @ r,cl+50  say "--"
            ENDIF
            @ r,cl+56  say "--"
            @ r,cl+62  say "--"
            @ r,cl+67  say "--"
         endif
      otherwise
         @ r,cl+39  say "--"
         @ r,cl+44  say "--"
         @ r,cl+50  say "--"
         @ r,cl+56  say "--"
         @ r,cl+62  say "--"
         @ r,cl+67  say "--"
    endcase
    r=r+1
  **************** End of paper 4 ***************


  ***************** paper 5 *****************
    sele 2
    cl=4
    loca for sub_cd=a->p5_cd
    r=r+1
    @ r,-2  say alltrim(mcourse)+" "+ALLTRIM(sub_name1)
**    @ r,-2  say alltrim(str(q_cd))+"   "+ALLTRIM(sub_name1)
    @r,cl+33  say B->Credits
    sele 1
    ***CL=CL+75
    do case
      case  (p5_t_rm $ "FE+ " .or. p5_i_rm $ "FE+ " )
         if p5_t_rm = 'A'
            @ r,cl+39  say "--"
         else
            @ r,cl+39  say GTH5
            if p5_t_rm = '+'
               @ r,cl+41  say '$'
            endif
         endif
         if p5_i_rm = 'A'
            @ r,cl+44  say "--"
         else
            @ r,cl+44  say GIN5
            if p5_i_rm = '+'
               @ r,cl+46  say '$'
            endif
         endif
         if p5_t_rm$' E+' .and. p5_i_rm$' E+'
            @ r,cl+50  say alltrim(GR5)
            if p5_t_rm = '+' .and. p5_i_rm = '+'
               @ r,cl+52  say  '$'
            endif
            @ r,cl+56  say alltrim(str(CR5))
            @ r,cl+62  say alltrim(str(GP5))
            @ r,cl+67  say alltrim(str(GP5*CR5))
            MCRED = MCRED+CR5
         else
            IF P5_T_RM= 'F' .AND. P5_I_RM = 'F'
               @ r,cl+50  say 'F'
            ELSE
               @ r,cl+50  say "--"
            ENDIF
            @ r,cl+56  say "--"
            @ r,cl+62  say "--"
            @ r,cl+67  say "--"
         endif
      otherwise
         @ r,cl+39  say "--"
         @ r,cl+44  say "--"
         @ r,cl+50  say "--"
         @ r,cl+56  say "--"
         @ r,cl+62  say "--"
         @ r,cl+67  say "--"
    endcase
    r=r+1
  **************** End of paper 5 ***************


  ***************** paper 6 *****************
    sele 2
    cl=4
    loca for sub_cd=a->p6_cd
    r=r+1
    @ r,-2  say alltrim(mcourse)+" "+ALLTRIM(sub_name1)
    @r,cl+33  say B->Credits
    sele 1
    ***CL=CL+75
    do case
      case  p6_p_rm $ "E+ "
            @ r,cl+39  say GR6
            if p6_p_rm = '+'
               @ r,cl+41  say '$'
            endif
            @ r,cl+44  say "--"
            @ r,cl+50  say alltrim(GR6)
            if p6_p_rm = '+'
               @ r,cl+52  say  '$'
            endif
            @ r,cl+56  say alltrim(str(CR6))
            @ r,cl+62  say alltrim(str(GP6))
            @ r,cl+67  say alltrim(str(GP6*CR6))
            MCRED = MCRED+CR6
      case  p6_p_rm = 'F'
            @ r,cl+39  say 'F'
            @ r,cl+44  say "--"
            @ r,cl+50  say "--"   &&& 'F'
            @ r,cl+56  say "--"
            @ r,cl+62  say "--"
            @ r,cl+67  say "--"
      case  p6_p_rm = 'A'
         @ r,cl+39  say "--"
         @ r,cl+44  say "--"
         @ r,cl+50  say "--"
         @ r,cl+56  say "--"
         @ r,cl+62  say "--"
         @ r,cl+67  say "--"
      otherwise
         wait "Case has to be added" 
    endcase
    r=r+1
  **************** End of paper 6 ***************


  ***************** paper 7 *****************
    sele 2
    cl=4
    loca for sub_cd=a->p7_cd
    r=r+1
    @ r,-2  say alltrim(mcourse)+" "+ALLTRIM(sub_name1)
    @r,cl+33  say B->Credits
    sele 1
    ***CL=CL+75
    do case
      case  p7_p_rm $ "E+ "
            @ r,cl+39  say GR7
            if p7_p_rm = '+'
               @ r,cl+41  say '$'
            endif
            @ r,cl+44  say "--"
            @ r,cl+50  say alltrim(GR7)
            if p7_p_rm = '+'
               @ r,cl+52  say  '$'
            endif
            @ r,cl+56  say alltrim(str(CR7))
            @ r,cl+62  say alltrim(str(GP7))
            @ r,cl+67  say alltrim(str(GP7*CR7))
            MCRED = MCRED+CR7
      case  p7_p_rm = 'F'
            @ r,cl+39  say 'F'
            @ r,cl+44  say "--"
            @ r,cl+50  say "--"   &&& 'F'
            @ r,cl+56  say "--"
            @ r,cl+62  say "--"
            @ r,cl+67  say "--"
      case  p7_p_rm = 'A'
         @ r,cl+39  say "--"
         @ r,cl+44  say "--"
         @ r,cl+50  say "--"
         @ r,cl+56  say "--"
         @ r,cl+62  say "--"
         @ r,cl+67  say "--"
      otherwise
         wait "Case has to be added" 
    endcase
    r=r+1
  **************** End of paper 7 ***************


  ***************** paper 8 *****************
    sele 2
    cl=4
    loca for sub_cd=a->p8_cd
    r=r+1
    @ r,-2  say alltrim(mcourse)+" "+ALLTRIM(sub_name1)
    @r,cl+33  say B->Credits
    sele 1
    ***CL=CL+75
    do case
      case  p8_p_rm $ "E+ "
            @ r,cl+39  say GR8
            if p8_p_rm = '+'
               @ r,cl+41  say '$'
            endif
            @ r,cl+44  say "--"
            @ r,cl+50  say alltrim(GR8)
            if p8_p_rm = '+'
               @ r,cl+52  say  '$'
            endif
            @ r,cl+56  say alltrim(str(CR8))
            @ r,cl+62  say alltrim(str(GP8))
            @ r,cl+67  say alltrim(str(GP8*CR8))
            MCRED = MCRED+CR8
      case  p8_p_rm = 'F'
            @ r,cl+39  say 'F'
            @ r,cl+44  say "--"
            @ r,cl+50  say "--"   &&& 'F'
            @ r,cl+56  say "--"
            @ r,cl+62  say "--"
            @ r,cl+67  say "--"
      case  p8_p_rm = 'A'
         @ r,cl+39  say "--"
         @ r,cl+44  say "--"
         @ r,cl+50  say "--"
         @ r,cl+56  say "--"
         @ r,cl+62  say "--"
         @ r,cl+67  say "--"
      otherwise
         wait "Case has to be added" 
    endcase
    r=r+1
  **************** End of paper 8 ***************


  ***************** paper 9 *****************
    sele 2
    cl=4
    loca for sub_cd=a->p9_cd
    r=r+1
    @ r,-2  say alltrim(mcourse)+" "+ALLTRIM(sub_name1)
    @r,cl+33  say B->Credits
    sele 1
    ***CL=CL+75
    do case
      case  p9_p_rm $ "E+ "
            @ r,cl+39  say GR9
            if p9_p_rm = '+'
               @ r,cl+41  say '$'
            endif
            @ r,cl+44  say "--"
            @ r,cl+50  say alltrim(GR9)
            if p9_p_rm = '+'
               @ r,cl+52  say  '$'
            endif
            @ r,cl+56  say alltrim(str(CR9))
            @ r,cl+62  say alltrim(str(GP9))
            @ r,cl+67  say alltrim(str(GP9*CR9))
            MCRED = MCRED+CR9
      case  p9_p_rm = 'F'
            @ r,cl+39  say 'F'
            @ r,cl+44  say "--"
            @ r,cl+50  say "--"   &&& 'F'
            @ r,cl+56  say "--"
            @ r,cl+62  say "--"
            @ r,cl+67  say "--"
      case  p9_p_rm = 'A'
         @ r,cl+39  say "--"
         @ r,cl+44  say "--"
         @ r,cl+50  say "--"
         @ r,cl+56  say "--"
         @ r,cl+62  say "--"
         @ r,cl+67  say "--"
      otherwise
         wait "Case has to be added" 
    endcase
    r=r+1
  **************** End of paper 9 ***************


  ***************** paper 10 *****************
    sele 2
    cl=4
    loca for sub_cd=a->p10_cd
    r=r+1
    @ r,-2  say alltrim(mcourse)+" "+ALLTRIM(sub_name1)
    @r,cl+33  say B->Credits
    sele 1
    ***CL=CL+75
    do case
      case  p10_p_rm $ "E+ "
            @ r,cl+39  say GR10
            if p10_p_rm = '+'
               @ r,cl+41  say '$'
            endif
            @ r,cl+44  say "--"
            @ r,cl+50  say alltrim(GR10)
            if p10_p_rm = '+'
               @ r,cl+52  say  '$'
            endif
            @ r,cl+56  say alltrim(str(CR10))
            @ r,cl+62  say alltrim(str(GP10))
            @ r,cl+67  say alltrim(str(GP10*CR10))
            MCRED = MCRED+CR10
      case  p10_p_rm = 'F'
            @ r,cl+39  say 'F'
            @ r,cl+44  say "--"
            @ r,cl+50  say "--"   &&& 'F'
            @ r,cl+56  say "--"
            @ r,cl+62  say "--"
            @ r,cl+67  say "--"
      case  p10_p_rm = 'A'
         @ r,cl+39  say "--"
         @ r,cl+44  say "--"
         @ r,cl+50  say "--"
         @ r,cl+56  say "--"
         @ r,cl+62  say "--"
         @ r,cl+67  say "--"
      otherwise
         wait "Case has to be added" 
    endcase
    r=r+1
  **************** End of paper 10 ***************

  ** r=r+17
**   r=r+10
   r=r+9

   cl=4
   @ r,cl+33  say  "20"
   @ r,cl+56  say  alltrim(str(MCRED))
   if rslt = 'F' .OR. rslt = 'A'
      @ r,cl+67  say '---'
   else
      @ r,cl+67  say TOTCG  function "L" pict "999"
   endif

   R=R+3
   @ R,12 SAY "SGPI"
   @ R,17 SAY "CREDITS"
   @ R,36 SAY "SGPI"
   @ R,41 SAY "CREDITS"
   @ R,61 SAY "SGPI"
   @ R,66 SAY "CREDITS"

   r=r+1
   @ R,12 SAY "----"
   @ R,17 SAY "-------"
   @ R,36 SAY "----"
   @ R,41 SAY "-------"
   @ R,61 SAY "----"
   @ R,66 SAY "-------"

   R=R+1
   @ R,2  SAY "SEM-I  :"
   @ R,11 SAY SEM1_GPI
   IF SEM1_GPI > 0
     @ R,19 SAY SEM1_CR
   ELSE
     @ R,19 SAY "--"
   ENDIF

   @ R,26 SAY "SEM-II :"
   @ R,35 SAY SEM2_GPI
   IF SEM2_GPI > 0
     @ R,43 SAY SEM2_CR
   ELSE
     @ R,43 SAY "--"
   ENDIF

   @ R,50 SAY "SEM-III :"
   @ R,60 SAY SEM3_GPI
   IF SEM3_GPI > 0
     @ R,68 SAY SEM3_CR
   ELSE
     @ R,68 SAY "--"
   ENDIF

   R=R+1
   @ R,2  SAY "SEM-IV :"
   @ R,11 SAY SEM4_GPI
   IF SEM4_GPI > 0
     @ R,19 SAY SEM4_CR
   ELSE
     @ R,19 SAY "--"
   ENDIF

   @ R,26 SAY "SEM-V  :"
   @ R,35 SAY SEM5_GPI
   IF SEM5_GPI > 0
     @ R,43 SAY SEM5_CR
   ELSE
     @ R,43 SAY "--"
   ENDIF

   @ R,50 SAY "SEM-VI  :"
   IF TOTGPA> 0
     @ R,60 SAY TOTGPA
     @ R,68 SAY alltrim(str(MCRED))
   ELSE
     @ R,60 SAY " --- "
     @ R,68 SAY "--"
   ENDIF

   R=R+1
   if flg_229='Y'
     @ R,60 say '#'+TRANS((TOT_229/100),'9.99')
   endif


*********   
   r=r+1  &&r=r+8

   do case
      case rslt="P"
         mrslt="SUCCESSFUL"
      case rslt="F"   &&.AND. FREM = " "
         mrslt="UNSUCCESSFUL"
      case rslt="A"
         mrslt="ABS"
   endcase

   @ r,8  say mrslt  && CL-13
   if rslt # "F"
      @ r,28  say "CGPI : "
      @ r,35  say  CGPI  &&CL+23
      **     @ r,cl+47  SAY  Grade
      IF GCGPI_O43 > 0
         @ prow(),41 say "@"
         @ prow(),42 say GCGPI_O43 PICT '9.99'
      ENDIF
   endif

   ************************
   
   r=r+2
   ****   r=r-5
   @ r,1 say chr(27)+chr(120)+chr(4)
   ***   @ r+1,1 SAY chr(214)
   @ r+1,16 say  mdate
   @ r+1,40 say chr(27)+chr(120)+chr(06)

   r = r + 9
   
   **    EJECT
   *  R=0
*   if srno > 500 .and. srno <= 1000 .and. a->coll_no = mcoll_no .and. f1 = 0
*      set prin to
*      ***         R = 0
**      fname = "M"+oe+ltrim(str(m1,3))+"1.BS6"
*      set prin to &fname
*      f1 = 1
*   endif
*   if srno > 1000 .and. a->coll_no = mcoll_no .and. f2 = 0
*      set prin to
*      **         R = 0
*      fname = "M"+oe+ltrim(str(m1,3))+"2.BS6"
*      set prin to &fname
*      f2 = 1
*   endif

   srno = srno + 1
   sele 1
   if opt='O'.and.seat_no=eno
      exit
   endif
   do mrkstat2 with 'M'
   skip
   if coll_no > m2 .or. eof()
      set prin to
      ?mcoll_no,srno-1
      exit
   endif
   if coll_no # mcoll_no
      srno = 1
   endif

  enddo && PMC
enddo
eject
return
*: EOF: BS6CMST.PRG
