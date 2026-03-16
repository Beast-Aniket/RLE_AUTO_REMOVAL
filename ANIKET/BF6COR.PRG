
close all
clear all
clear

set stat on
set safe off
set talk off
set dele on
set cent on
set print to
set devi to screen

!del *.idx
stor 0  to mseat,fcnt
ndisp = ' '
mwt = 'Y'
***  pap,tot_pap
paps =6
tot_pap=6
mcntf = 0
**@ 5,5 say "Enter The Examination : " get mexam pict "!!!"
**@ 7,5 say "Enter The Seat Number : " get mseat pict '99999'
**read

mcount=0
mexam = 'BA6'

mmrk = mexam+'mrk.dbf'
msub = mexam+'sub.dbf'

sele 1
use &mmrk
inde on seat_no to xx
use &mmrk inde xx

** set FILT to name # 'TRANSFE'
**SET FILT TO SCH='710'
**set filt to p5_cd # 0 .and. p6_cd#0
Set filt to seat_no= 8089115
**SET FILT TO DUMMY='X'
**SET FILT TO DUMMY2='S'
GO TOP
brow
do repl_cred
go top

do init2
sele 1
go top
**if mseat > 0
**   locate for seat_no = mseat
**endif
*

sele 2
use &msub
inde on str(sub_cd)+unt to su

sele 3
use grades3
*

store .f. to abs_flg, flg_42, car_flg, flg_45, flg_43  &&&& Initially all the flags are false
Store 0 to ap_tot,ex_tot,permiss,no_of_fhd,av_mrks,min_pass,sec_pass,fst_pass
store 0 to ob_tot,min_pass,max_pass,no_of_phd,tot_per,tot_cls,no_of_chd,tno_of_fhd
store 0 to pcd1,pcd2,pcd3,pcd4
store 0 to ptt1,ptt2,ptt3,ptt4
store 0 to pit1,pit2,pit3,pit4
store 0 to pi1,pi2,pi3,pi4,mtot_42
store 0 to pte1,pte2,pte3,pte4,pte5,pte6,pte7,pte8,pte9,atkt
store 0 to pie1,pie2,pie3,pie4
store 0 to pt421,pt422,pt423,pt424,pt425,pt426,pt427,pt428,pt429,pt4262,pt4272
store 0 to pi421,pi422,pi423,pi424
store 0 to pt291,pt292,pt293,pt294,pt295,pt296,pt297,pt298,pt299,pt2962,pt2972
store 0 to pi291,pi292,pi293,pi294
store 0 to pt451,pt452,pt453,pt454,pt455,pt456,pt457,pt458,pt459,pt4562,pt4572
store 0 to pi451,pi452,pi453,pi454
store ' ' to ptr1,ptr2,ptr3,ptr4,ptr5,ptr6,ptr7,ptr8,ptr9,mclass
*
store 0 to o29,o291,o292,o293,o294,o295,o296,o297
store 0 to pc1,pc2,pc3,pc4,pc5,pc6,pc7,pc8,pc9
store 0 to pt1,pt2,pt3,pt4,pt5,pt6,pt7,pt8,pt9,pt62,pt72
store 0 to pe1,pe2,pe3,pe4,pe5,pe6,pe7,pe8,pe9,pe62,pe72
store 0 to p421,p422,p423,p424,p425,p426,p427,p428,p429,p4262,p4272
store 0 to p291,p292,p293,p294,p295,p296,p297,p298,p299,p2962,p2972
store 0 to p451,p452,p453,p454,p455,p456,p457,p458,p459,p4562,p4572
store 0 to mmin1,mmin2,mmin3,mmin4,mmin5,mmin6
store 0 to mmax1,mmax2,mmax3,mmax4,mmax5,mmax6
store 0 to per1,per2,per3,per4,per5,per6,per7,per8,per9
store ' ' to pr1,pr2,pr3,pr4,pr5,pr6,pr7,pr8,pr9,pr62,pr72
FRESH = .T.

*
tot_pap = 6

* -- End Variables -- *
sele 1
repl all frem with " "
go top

*
* brow
do while !eof()
  do init     &&with tot_pap     && Initialising the variables
   *
**   do chk_abs with paps  && Procedure to check if Absent
**   if abs_flg
**      skip
**      loop
**   endif
   *
   do chk_abs1
 if abs_flg = .f.
   if flg_229 = 'Y'
      do o_229_fst with tot_pap
   endif
   *
**   set talk on
**   set step on
   do o_42     &&&&& Procedure to Calculate Ord. 5042
   *
   mtot_42 = p1_t_42+p2_t_42+p3_t_42+p4_t_42+p5_t_42+p6_t_42+p1_i_42+p2_i_42+p3_i_42+p4_i_42+p5_i_42+p6_i_42
   if mtot_42 = 0 .AND. FRESH
      do o_45    &&&&& Procedure to Calculate Ord. 5045
   endif
   mtot_42 = p1_t_42+p2_t_42+p3_t_42+p4_t_42+p5_t_42+p6_t_42+p1_i_42+p2_i_42+p3_i_42+p4_i_42+p5_i_42+p6_i_42+;
             p1_t_45+p2_t_45+p3_t_45+p4_t_45+p5_t_45+p6_t_45+p1_i_45+p2_i_45+p3_i_45+p4_i_45+p5_i_45+p6_i_45
   *
   sele 1
   if flg_229 = 'Y' .and. mclass = 'F'
      do o_229 with tot_pap
   endif
   *
   do result with paps     &&&&&  Procedure to put teh Remarks of individual fields and  FREM, RES
   do calresult
   do totcr
   DO chk_abs2
 endif
***   ? seat_no
   if rslt = 'P'
      if sem1_GPI>=4.00 .and. sem2_GPI>=4.00 .and. sem3_GPI>=4.00 .and. sem4_GPI>=4.00.and. sem5_GPI>=4.00
         tot_cgpa = (sem1_GPI+sem2_GPI+sem3_GPI+sem4_GPI+sem5_GPI+totgpa+(tot_229*.01))
         cgpi1 = (tot_cgpa) / 6
         repl cgpi with cgpi1
      else
         **       REPL FREM WITH "RLE"
         repl res with "RLE"
         repl cgpi   with 0
      endif
   else
      repl cgpi   with 0
      repl TOTgpa   with 0
   endif
   mtot_42 = p1_t_42+p2_t_42+p3_t_42+p4_t_42+p5_t_42+p6_t_42+p1_i_42+p2_i_42+p3_i_42+p4_i_42+p5_i_42+p6_i_42+;
             p1_t_45+p2_t_45+p3_t_45+p4_t_45+p5_t_45+p6_t_45+p1_i_45+p2_i_45+p3_i_45+p4_i_45+p5_i_45+p6_i_45+;
             P1_44+P2_44+P3_44+P4_44+P5_44+P6_44
   if MTOT_42=0 
      do O_43
   endif

   if mtot_42=0 .and. res#'RLE'  .and. fresh .and. a.cls_43 = 0 .AND. RSLT # 'F'
      do dist_grace
      do calresult
      if rslt = 'P'
      if sem1_GPI>=4.00 .and. sem2_GPI>=4.00 .and. sem3_GPI>=4.00 .and. sem4_GPI>=4.00.and. sem5_GPI>=4.00
            tot_cgpa = (sem1_GPI+sem2_GPI+sem3_GPI+sem4_GPI+sem5_GPI+totgpa+(tot_229*.01))
            cgpi1 = (tot_cgpa) / 6
            repl cgpi with cgpi1
         else
            repl res with "RLE"
            repl cgpi   with 0
         endif
      else
         repl cgpi   with 0
         repl TOTgpa   with 0
      endif
   endif


   mcount=mcount+1
   sele 1
   IF .NOT. EOF()
      skip
   ENDIF   
enddo
*do repl_cred
clos all
retu
*****  Prg. Termination
 

****
proc chk_abs1
if (p1_t_rm$ "+A" .and. p1_i_rm $ "+A".and. p2_t_rm$"+A".and.p2_i_rm $ "+A".and.p3_t_rm$"A+".and.p3_i_rm $ "A+".and.p4_t_rm$"A+".and.p4_i_rm $ "+A".and.p5_t_rm$"+A" .AND. P5_I_RM $ 'A+' .and.p6_t_rm$"+A" .AND. P6_I_RM $'A+')
   DO CALRESULT
   abs_flg = .t.
   repl rslt with 'A'
   repl frem with "ABS"
else
   abs_flg = .f.
endif
retu

proc chk_abs
     para  paps
     i = 1
     abs_flg = .t.
do while i <= paps
   ptrM = "p"+alltrim(str(i))+"_T_rm"
   pirm= "p"+alltrim(str(i))+"_i_rm"
   pcd = "pc"+alltrim(str(i))
** if (!&ptrM $ "A+" .AND. !&pirm $ "A+")
   if (&ptrM $ "A+" .AND. &pirm $ "A+")
      abs_flg = .t.
   else
      abs_flg = .f.
   endif
   i = i + 1
enddo

if abs_flg
   repl rslt with 'A'
   if mexam='BCM'
      if rfy = 2 .or. rsy = 2
         mf = alltrim(str(rfy))+alltrim(str(rsy))
      else
         mf = 'ABS'
      endif
   else
      mf = 'ABS'
   endif
   repl frem with mf
endif
return


*!*****************************************************************************
*!
*!      Procedure: INIT
*!
*!          Calls: ALLTRIM()          (function  in ?)
*!               : STR()              (function  in ?)
*!
*!*****************************************************************************
procedure init
**parameter paps
*do exm_case

i = 1
atkt   = 0
ap_tot = 0
ex_tot = 0
ob_tot = 0
no_of_fhd = 0     &&&& Fail Heads
no_of_chd = 0
mclass = " "
fresh = .t.
tot_pap=6
do while i <= tot_pap
   thd   = 6
   clhd  = 6
   tothd = 10
   sele 1
   pc  = "p"+alltrim(str(i))+"_cd"     &&&& Subject Code
   pt  = "p"+alltrim(str(i))+"_t"      &&&& Obt. Theory Marks
   pr  = "p"+alltrim(str(i))+"_t_rm"   &&&& Theory Remarks
   pe  = "p"+alltrim(str(i))+"_t_ex"   &&&& Subject Exams. Grace
   p42 = "p"+alltrim(str(i))+"_t_42"   &&&& Subject O.5042
   p44 = "p"+alltrim(str(i))+"_44"   &&&& Subject O.5042
   p45 = "p"+alltrim(str(i))+"_t_45"   &&&& Subject O.5045
   pt29 = "p"+alltrim(str(i))+"_t_229"  &&&& Subject O.229 (NCC/NSS)
   *   ph  = "p"+alltrim(str(i))+"_t + p"+alltrim(str(i))+"_t_ex + p"+alltrim(str(i))+"_t_42 + p"+alltrim(str(i))+"_t_45 + p"+alltrim(str(i))+"_t_229"  &&&& Total of the Passing Head
   pi   = "p"+alltrim(str(i))+"_i"      &&&& Obt. Theory Marks
   pirm = "p"+alltrim(str(i))+"_i_rm"   &&&& Theory Remarks
   pie  = "p"+alltrim(str(i))+"_i_ex"   &&&& Subject Exams. Grace
   pi42 = "p"+alltrim(str(i))+"_i_42"   &&&& Subject O.5042
   pi45 = "p"+alltrim(str(i))+"_i_45"   &&&& Subject O.5045
   pi29 = "p"+alltrim(str(i))+"_i_229"  &&&& Subject O.229 (NCC/NSS)
   pih  = "p"+alltrim(str(i))+"_i + p"+alltrim(str(i))+"_i_ex + p"+alltrim(str(i))+"_t_42 + p"+alltrim(str(i))+"_t_45 + p"+alltrim(str(i))+"_i_229"  &&&& Total of the Passing Head
   
   * Remove Previous Marks & remarks
   if &pr $ "EF"
      repl &pr with " "
   endif
   repl &p42 with 0
   repl &p44 with 0
   repl &p45 with 0
   repl &pt29 with 0
   repl &pi42 with 0
   repl &pi45 with 0
   repl &pi29 with 0
   *
   pcd = "pc"+alltrim(str(i))
   ptt = "pt"+alltrim(str(i))
   ptr = "pr"+alltrim(str(i))
   pte = "pe"+alltrim(str(i))
   pt42= "p42"+alltrim(str(i))
   pt45= "p45"+alltrim(str(i))
   pt29= "PT29"+alltrim(str(i))
   *   pht = "ph"+alltrim(str(i))
   per = "per"+alltrim(str(i))    &&&& Variable To Store Permissible Mrks Of The Head
   
   *
   pit = "pi"+alltrim(str(i))
   pir = "p"+alltrim(str(i))+"_i_rm"
   pie = "pe"+alltrim(str(i))
   pi42= "p42"+alltrim(str(i))
   pi45= "p45"+alltrim(str(i))
   pi29= "PT29"+alltrim(str(i))
   phi = "ph"+alltrim(str(i))
   peri= "per"+alltrim(str(i))    &&&& Variable To Store Permissible Mrks Of The Head
   if &pir $ "EF"
      repl &pirm with " "
   endif
   repl cls_43 with 0   
   repl flg5044 with ' '
   *
   &pcd = &pc
   &ptt = &pt
   &ptr = &pr
   &pte = &pe
   &pt42= &p42
   &pt45= &p45
   *   &pht = &ph
   &pt29= &pt29
   
   *   &pit = &pi
   *   &pit = &pir
   *   &pite = &pie
   *   &pi42= &pi42
   *   &pi45= &pi45
   *   &phi = &phi
   *   &pi29= &PT29i
   munt = '1'
   
   *
   sele   2
   seek   str(&pcd)+munt
   ma  =  "mmax"+alltrim(str(i))
   mn  =  "mmin"+alltrim(str(i))
   
   &ma =  75
   &mn =  30
   if i <= 6 .and. i >4
**      &ma =  100
**      *      &mn =  40
   endif
   sele 1
   if &ptr # '+'
      ap_tot = ap_tot + &ma   &&&& Appearing Total
      **      ob_tot = ob_tot + &ph
   else
      FRESH=.F.
      if i # 9
         no_of_chd = no_of_chd + 1  &&&&& To Find Out A Repeater Candidate
      endif
      ***      ob_tot = ob_tot + 50
      atkt = atkt + 1
   endif
   ex_tot = ex_tot + &ma       &&&& Exam Total
   **   ob_tot = ob_tot + &ph
   *  do range with &ma
   &per = permiss
   if &ptt+&pte < &mn .and. &ptr # '+'
      no_of_fhd = no_of_fhd + 1
   endif
   if &pir = '+'
      fresh = .f.
   endif
   if &ptt+&pte >= &mn + 10 .and. i # 9 .and. &ptr # '+'
      *      atkt = atkt + 1
   endif
   *
   i = i + 1
enddo
***                   repl tot_rm with ' '
** ?  seat_no

** min_pass = .5*ap_tot   && BPB
if a->flg_229 = 'Y'
   ob_tot = ob_tot + 10
endif

*** do range with ap_tot

tot_per = permiss
tno_of_fhd = no_of_fhd
return

***

*!*****************************************************************************
*!
*!      Procedure: O_229
*!
*!      Called by: MA2OR3.PRG                        
*!
*!          Calls: ALLTRIM()          (function  in ?)
*!               : STR()              (function  in ?)
*!
*!*****************************************************************************
procedure o_229
parameter paps
mrks_229 = 10
***store .f. to flg_229
fiper = 0
i = 1
tot229=0
do while i <= paps
   ptr   = "pr"+alltrim(str(i))
   pcd   = "pc"+alltrim(str(i))
   ptt   = "pt"+alltrim(str(i))
   pte   = "pe"+alltrim(str(i))
   pt29  = "p"+alltrim(str(i))+"_t_229"   &&&& Subject O.5042
   fiper = .05 * 75
   ma  =  "mmax"+alltrim(str(i))
   mn  =  "mmin"+alltrim(str(i))
   &ma= 75
   fi    = 4
   if fiper > fi
      fiper = fi
   endif
   &mn   = 30
   per  = "per"+alltrim(str(i))
   diff = &mn - (&ptt+&pte)
   if !&ptr  $ 'A+'
      if diff > 0      &&&&&.and. mrks_229 >= diff
         if diff <= fiper+&per
            if diff >= fiper
               &pt29 = fiper
            else
               &pt29 = &mn - (&ptt+&pte)
            endif
            if (&pt29+&ptt+&pte) = &mn
               no_of_fhd = no_of_fhd - 1
               ***               tno_of_fhd = no_of_fhd       &&&&& mks 3/6/02
            endif
            *
            ***ob_tot = ob_tot + &PT29
            mrks_229 = mrks_229 - (&pt29)
         endif
      endif
   endif
   repl &pt29 with &pt29
***   tot229 = tot229+&pt29
   i = i + 1
enddo
if mrks_229 < 0    &&&&.and. no_of_fhd > 0
   i = 1
   mrks_given = 10
   do while i <= paps
      ptr  = "pr"+alltrim(str(i))
      pcd  = "pc"+alltrim(str(i))
      ptt  = "pt"+alltrim(str(i))
      pte  = "pe"+alltrim(str(i))
      pit = "pi"+alltrim(str(i))
      pir = "p"+alltrim(str(i))+"_i_rm"
      **      PT29 = "PT29"+alltrim(str(i))
**      pt29  = "p"+alltrim(str(i))+"_t_229"   &&&& Subject O.5042
      pi29  = "p"+alltrim(str(i))+"_i_229"   &&&& Subject O.5042
      ma   = "mmax"+alltrim(str(i))
      mn   = "mmin"+alltrim(str(i))
      &ma  =25
      &mn  =10
      per  = "per"+alltrim(str(i))
      fiper= .05 * &ma
      fi   = 3
      if fiper > fi
         fiper = fi
      endif
      
      diff = &mn - (&pi)
      if !&ptr  $ 'A+'
         if diff > 0      &&&&&.and. mrks_229 >= diff
            if diff <= fiper+&per
               if diff > fiper
                  &pi29 = 0
                  ***no_of_fhd = no_of_fhd + 1
                  ***tno_of_fhd = no_of_fhd
               else
                  if mrks_given >= &pi29
                     mrks_given = mrks_given - &pi29
                  else
                     &pi29 = 0
                     no_of_fhd = no_of_fhd + 1
                     tno_of_fhd = no_of_fhd
                  endif
               endif
               *
               ***ob_tot = ob_tot + &PT29
               ***mrks_229 = mrks_229 - (&PT29)
            endif
         endif
      endif
      repl &pi29 with &pi29
**      tot229 = tot229+&pi29
      i = i + 1
   enddo
   
endif
*
***repl a.tot_229 with (10-tot229)
return
****

*!*****************************************************************************
*!
*!      Procedure: O_229_FST
*!
*!      Called by: MA2OR3.PRG                        
*!
*!          Calls: ALLTRIM()          (function  in ?)
*!               : STR()              (function  in ?)
*!
*!*****************************************************************************
procedure o_229_fst
parameter paps
mrks_229 = 10
i = 1
tot229=0
do while i <= paps
   pt =   "p"+alltrim(str(i))+"_t"
   ptex = "p"+alltrim(str(i))+"_t_ex"
   pt29 = "p"+alltrim(str(i))+"_t_229"
   ptr = "p"+alltrim(str(i))+"_t_rm"
   pi =   "p"+alltrim(str(i))+"_i"
   piex = "p"+alltrim(str(i))+"_i_ex"
   pi29 = "p"+alltrim(str(i))+"_i_229"
   pir = "p"+alltrim(str(i))+"_i_rm"
   if a.&ptr#"A" .and. a.&ptr#"+"
      if (a.&pt+a.&ptex) < 25  .and. (a.&pt+a.&ptex) > 19
         repl a.&pt29 with 4
      endif
      if (a.&pt+a.&ptex) < 30  .and. (a.&pt+a.&ptex) > 24
         repl a.&pt29 with (30-(a.&pt+a.&ptex))
      endif
      tot229=tot229+a.&pt29
      if tot229>10
         tot229=tot229-a.&pt29
         repl a.&pt29 with (10-tot229)
      endif
   endif
      
   if a.&pir#"A" .and. a.&pir#"+"
      if (a.&pi) < 7 .and. (a.&pi) > 4
         repl a.&pi29 with 2
      endif
      if (a.&pi) < 10  .and. (a.&pi) > 6
         repl a.&pi29 with (10-(a.&pi))
      endif
      tot229=tot229+a.&pi29
      if tot229>10
         tot229=tot229-a.&pi29
         repl a.&pi29 with (10-tot229)
      endif
   endif
   i = i + 1
enddo
REPL A.TOT_229 WITH 10-TOT229
return


procedure o_42
m=1
sele 1
mcntf=0
mcnta=0
tot_mrk=0
tot42=0
do while m<=6
   pt    = "p"+alltrim(str(m))+"_t"
   p42   = "p"+alltrim(str(m))+"_t_42"
   ptex  = "p"+alltrim(str(m))+"_t_ex"
   p29  = "p"+alltrim(str(m))+"_t_229"
   if (a.&pt+a.&ptex) < 30
      mcntf=mcntf+1
   endif
   if (a.&pt+a.&ptex+a.&p29) > 26 .and. (a.&pt+a.&ptex+a.&p29) < 30
      repl a.&p42 with (30-(a.&pt+a.&ptex+a.&p29))
      tot42=tot42+a.&p42
**      repl a.flg_42 with "@"
      if tot42>6
         tot42=tot42-a.&p42
         repl a.&p42 with (6-tot42)
      endif
   endif
   if (a.&pt+a.&ptex+a.&p42+a.&p29)<30
      repl a.&p42 with 0
      mclass='F'
**      repl a.flg_42 with " "
   endif
      
   pi    = "p"+alltrim(str(m))+"_i"      
   pi42  = "p"+alltrim(str(m))+"_i_42"      
   pi29  = "p"+alltrim(str(m))+"_i_229"      
   if (a.&pi) < 10
      mcntf=mcntf+1
   endif   
   if (a.&pi+a.&pi29) > 7 .and. (a.&pi+a.&pi29) < 10
      repl a.&pi42 with (10-(a.&pi+a.&pi29)) 
      tot42=tot42+a.&pi42
**      repl a.flg_42 with "@"
      if tot42>6
         tot42=tot42-a.&pI42
         repl a.&pi42 with (6-tot42) 
      endif   
   endif   
   if (a.&pi+a.&pi42+a.&pi29)<10
      repl a.&p42 with 0
      mclass='F'
**      repl a.flg_42 with " "
   endif  
   m=m+1
enddo

return

*!*****************************************************************************
*!
*!      Procedure: O_45
*!
*!      Called by: MA2OR3.PRG                        
*!
*!          Calls: ALLTRIM()          (function  in ?)
*!               : STR()              (function  in ?)
*!
*!*****************************************************************************
procedure o_45
m=1
sele 1
**  mcntf=0
**  mcnta=0
tot_mrk=0
tot45=0
do while m<=6
   pt    = "p"+alltrim(str(m))+"_t"
   p45   = "p"+alltrim(str(m))+"_t_45"
   p42   = "p"+alltrim(str(m))+"_t_42"
   p29   = "p"+alltrim(str(m))+"_t_229"
   ptex  = "p"+alltrim(str(m))+"_t_ex"
   prm   = "p"+alltrim(str(m))+"_t_rm"
   mtot_42 = p1_t_42+p2_t_42+p3_t_42+p4_t_42+p5_t_42+p6_t_42+p1_i_42+p2_i_42+p3_i_42+p4_i_42+p5_i_42+p6_i_42
   if mcntf=1 .and. mtot_42=0 .and. ((a.&pt+a.&ptex+a.&p29) > 23 .and. (a.&pt+a.&ptex+a.&p29) < 30)
      repl a.&p45 with (30-(a.&pt+a.&ptex+a.&p29))
      tot45=tot45+a.&p45
      mclass=' '
**      repl a.flg_42 with "*"
   endif
   m=m+1
enddo
m=1
do while m<=6
   pi    = "p"+alltrim(str(m))+"_i"
   pi45  = "p"+alltrim(str(m))+"_i_45"
   pi29  = "p"+alltrim(str(m))+"_i_229"
   prm   = "p"+alltrim(str(m))+"_i_rm"
   if mcntf=1 .and. mtot_42=0 .and. ((a.&pi+a.&pi29) > 6 .and. (a.&pi+a.&pi29) < 10)
      repl a.&pi45 with (10-(a.&pi+a.&pi45+a.&pi29))
      mclass=' '
**      repl a.flg_42 with "*"
   endif
   m=m+1
enddo
return


*!*****************************************************************************
*!
*!      Procedure: O_43
*!
*!*****************************************************************************
procedure o_43
do  case
case cgpi>=8.04.and.cgpi<8.14
   repl  cls_43 with 8.14-cgpi
**   repl  cgrade with 'O'
   
case cgpi>=6.66 .and.cgpi<6.76
   repl cls_43 with 6.76-cgpi
**   repl cgrade with 'A'
   
case cgpi>=5.97.and.cgpi<6.07
   repl cls_43 with 6.07-cgpi
**   repl cgrade with 'B'
   
case cgpi>=5.28.and.cgpi<5.38
   repl cls_43 with 5.38-cgpi
**   repl cgrade with 'C'
endcase   

return
*
*!*****************************************************************************
*!
*!      Procedure: RESULT
*!
*!      Called by: MA2OR3.PRG                        
*!
*!          Calls: ALLTRIM()          (function  in ?)
*!               : STR()              (function  in ?)
*!
*!*****************************************************************************
procedure result
parameter paps
if mclass="F"
   i = 1
   *
   do while i <= paps
      pt  = "p"+alltrim(str(i))+"_t"      &&&& Obt. Theory Marks
      ptex  = "p"+alltrim(str(i))+"_t_ex" &&&& Obt. Theory Marks
      pr  = "p"+alltrim(str(i))+"_t_rm"   &&&& Theory Remarks
      p42 = "p"+alltrim(str(i))+"_t_42"   &&&& Subject O.5042
      p45 = "p"+alltrim(str(i))+"_t_45"   &&&& Subject O.5045
      p44 = "p"+alltrim(str(i))+"_44"   &&&& Subject O.5044
      pt29 = "p"+alltrim(str(i))+"_t_229"  &&&& Subject O.229
      *
**      pcd = "pc"+alltrim(str(i))
**      pte = "pe"+alltrim(str(i))
**      ptt = "pt"+alltrim(str(i))
**      ptr = "pr"+alltrim(str(i))
**      pt42= "p42"+alltrim(str(i))
**      pt45= "p45"+alltrim(str(i))
**      pt29= "PT29"+alltrim(str(i))
**      per = "per"+alltrim(str(i))    &&&& Variable To Store Permissible Mrks Of The Head
      *
      mn = "mmin"+alltrim(str(i))
      mn=30
      if &pr $ "Z "
         if (&pt+&p42+&p45+&pt29+&ptex) >= mn
         else
            REPL A.TOT_229 WITH A.TOT_229+A.&PT29
            repl &pt29 with 0
            repl &p42 with 0
            repl &p44 with 0
            repl &p45 with 0
            if (&pt+&ptex+&p42+&p45+&pt29) < mn
               repl &pr with "F"
            endif
         endif
      endif
      i = i + 1
   enddo
   ******  For Internal
   i = 1
   *
   do while i <= 6
      pi  = "p"+alltrim(str(i))+"_i"      &&&& Obt. Theory Marks
      pri = "p"+alltrim(str(i))+"_i_rm"   &&&& Theory Remarks
      pi42 = "p"+alltrim(str(i))+"_i_42"   &&&& Subject O.5042
      pi45 = "p"+alltrim(str(i))+"_i_45"   &&&& Subject O.5045
      pi29 = "p"+alltrim(str(i))+"_i_229"  &&&& Subject O.229
      p44 = "p"+alltrim(str(i))+"_44"   &&&& Subject O.5044
      *
      per = "per"+alltrim(str(i))    &&&& Variable To Store Permissible Mrks Of The Head
      *
      mn = "mmin"+alltrim(str(i))
      
      if &pri $ "Z "
         if (&pi+&pi42+&pi45+&pi29) >= 10
            **            repl &pr with "E"
         else
            REPL A.TOT_229 WITH A.TOT_229+A.&PI29
            repl &pi29 with 0
            repl &pi42 with 0
            repl &pi45 with 0
            repl &p44  with 0
            if (&pi+&pi42+&pi45+&pi29) < 10
               repl &pri with "F"
            endif
         endif
      endif
      *
      i = i + 1
   enddo
   
   repl rslt with mclass
   if ob_tot < min_pass
      repl tot_rm with "F"
   endif
   *
   if mexam = 'BCM'
      if rsy = 2 .and. rfy = 1
         repl frem with "21"
      endif
      if rsy = 1 .and. rfy = 2
         repl frem with "12"
      endif
      if rsy = 2 .and. rfy = 2
         repl fres with "22"
      endif
   endif
else
   repl rslt with mclass
   if mexam='BCM'
      if rsy = 2 .and. rfy = 1
         repl res with "R21"
      endif
      if rsy = 1 .and. rfy = 2
         repl res with "R12"
      endif
      if rsy = 2 .and. rfy = 2
         repl res with "R22"
      endif
   endif
endif

return

*****
*!*****************************************************************************
*!
*!      Procedure: CALRESULT
*!
*!      Called by: MA2OR3.PRG                        
*!
*!          Calls: ALLTRIM()          (function  in ?)
*!               : STR()              (function  in ?)
*!               : INT()              (function  in ?)
*!               : FOUND()            (function  in ?)
*!               : FAILCHK            (procedure in MA2OR3.PRG)
*!
*!*****************************************************************************
proc calresult
*IF SEAT_NO  4908
*   SET STEP ON
*   SET TALK ON
*ENDIF

	if rslt$"DISP ".and. mtot_42=0  .AND. FRESH && car_flg= .f.
*****       DO  DIST_GRACE
    endif   
m=1
sele 3
tot_cg=0
tot_cr=0
mcntf=0
mcnta=0
tot_mrk=0
tot_pap = 6
do while m<=tot_pap
   pt    = "p"+alltrim(str(m))+"_t"
   ptex  = "p"+alltrim(str(m))+"_t_ex"
   pgr   = "gr"+alltrim(str(m))
   p42   = "p"+alltrim(str(m))+"_t_42"
   p45   = "p"+alltrim(str(m))+"_t_45"
   p29   = "p"+alltrim(str(m))+"_t_229"
   pgp   = "gp"+alltrim(str(m))
   pcr   = "cr"+alltrim(str(m))
   prm   = "p"+alltrim(str(m))+"_t_rm"
   p44   = "p"+alltrim(str(m))+"_44"
   pgth  = "gth"+alltrim(str(m))

   sele 3
   loca for ((a.&pt+a.&ptex+a.&p29+a.&p42+a.&p45)*(4/3))>=c.lr .and. ((a.&pt+a.&ptex+a.&p29+a.&p42+a.&p45)*(4/3))<=c.hr
   repl a.&pgth  with c.gr    &&&&& Grade of Only Theory 23/03/2017 MKS
**   repl a.&pgr  with c.gr
   if a.&prm#"A"
      repl a.&pgp  with c.gp
   else
      repl a.&pgp  with 0
   endif
****      repl a.&pcr  with c.cr
****   if a.&pgr="F"
   if a.&pgth="F"
      mcntf=mcntf+1
   endif
   if a.&prm="A"
      mcnta=mcnta+1
   endif
**   tot_mrk=tot_mrk+a.&pt+a.&ptex+a.&p42+a.&p45

   pi    = "p"+alltrim(str(m))+"_i"
   pigr  = "gr"+alltrim(str(m))
   pi42  = "p"+alltrim(str(m))+"_i_42"
   pi45  = "p"+alltrim(str(m))+"_i_45"
   pi29  = "p"+alltrim(str(m))+"_i_229"
   pigp  = "gp"+alltrim(str(m))
   picr  = "cr"+alltrim(str(m))
   pirm  = "p"+alltrim(str(m))+"_i_rm"
   p44   = "p"+alltrim(str(m))+"_44"
   pgin  = "gin"++alltrim(str(m))

   loca for ((a.&pi+a.&pi42+a.&pi45+a.&pi29)*(4))>=c.lr .and. ((a.&pi+a.&pi42+a.&pi45+a.&pi29)*(4))<=c.hr
   repl a.&pgin  with c.gr    &&&&& Grade of Only Internal 23/03/2017 MKS
     
   sele 3
   loca for (a.&pt+a.&ptex+a.&p29+a.&p42+a.&p45+a.&pi+a.&pi29+a.&pi42+a.&pi45+a.&p44)>=c.lr .and. (a.&pt+a.&ptex+a.&p29+a.&p42+a.&p45+a.&pi+a.&pi29+a.&pi42+a.&pi45+a.&p44)<=c.hr
   if !a.&pirm$"AF" .AND. !a.&prm$"AF"
      repl a.&pigp with c.gp
      repl a.&pigr with c.gr
   else
      repl a.&pigp with 0
      if a.&pirm="A" .OR. a.&prm="A"
         repl a.&pigr with ' '
      else
         repl a.&pigr with 'F'
      endif
   endif

*****      repl a.&picr with c.cr
   tot_cg=tot_cg+(a.&picr*a.&pigp)
   if (a.&pi+a.&pi29+a.&pi42+a.&pi45)<10
      mcntf=mcntf+1
   endif
   if a.&pirm="A"
      mcnta=mcnta+1
   endif
**   tot_mrk=tot_mrk+a.&pi+a.&pi42+a.&pi45+A.&PI29
   m=m+1
enddo

*  m=1
*  mflg_abs=1
*  do while m < tot_pap
*     ptrm    = "p"+alltrim(str(m))+"_t_rm"
*     pirm    = "p"+alltrim(str(m))+"_i_rm"
*     if m<=4
*        if (!a.&ptrm$"A+") .and. (!a.&pirm$"A+")
*           mflg_abs=0
*        endif
*     else
*        if (!&ptrm$"A+")
*           mflg_abs=0
*        endif
*     endif
*     m=m+1
*  enddo
fcnt=0
if mcntf>0
   repl a.rslt with "F"
	      if (a->p1_t+a->p1_t_ex < 30) .or. (a->p1_i < 10)
             fcnt=fcnt+1
		  endif   
          if (a->p2_t+a->p2_t_ex < 30) .or. (a->p2_i < 10)
             fcnt=fcnt+1
          endif   
          if (a->p3_t+a->p3_t_ex < 30) .or. (a->p3_i < 10)
             fcnt=fcnt+1
          endif   
          if (a->p4_t+a->p4_t_ex < 30) .or. (a->p4_i < 10)
             fcnt=fcnt+1
          endif   
          if (a->p5_t+a->p5_t_ex < 30) .or. (a->p5_i < 10)
             fcnt=fcnt+1
          endif   
          if (a->p6_t+a->p6_t_ex < 30) .or. (a->p6_i < 10)
             fcnt=fcnt+1
          endif   

          if fcnt < 3 
***             repl a->frem with "ATKT"
          endif    
endif
if mcntf=0
   repl a.rslt with "P"
endif
repl a.totcg with tot_cg
repl a.totgpa  with (tot_cg/20)

*sele 3
***loca for int(a.gpa)=c.gp
**  IF INT(A.TOTGPA) < 4
**     loca for c.gp =0
**  ELSE
**     loca for int(a.TOTGPA)=c.gp 
**  ENDIF
if found()
***   repl a.grade  with c.gr
else
   *     Wait  "Record not found in grades file...!!"
endif

m=1
do while m<=tot_pap
   pt    = "p"+alltrim(str(m))+"_t"
   ptex  = "p"+alltrim(str(m))+"_t_ex"
   pgr   = "gr"+alltrim(str(m))
   p42   = "p"+alltrim(str(m))+"_t_42"
   p45   = "p"+alltrim(str(m))+"_t_45"
   pt29  = "p"+alltrim(str(m))+"_t_229"
   pgp   = "gp"+alltrim(str(m))
   pcr   = "cr"+alltrim(str(m))
   prm   = "p"+alltrim(str(m))+"_t_rm"
   pi    = "p"+alltrim(str(m))+"_i"
   piex  = "p"+alltrim(str(m))+"_i_ex"
   pigr  = "p"+alltrim(str(m))+"_i_gr"
   pi42  = "p"+alltrim(str(m))+"_i_42"
   pi45  = "p"+alltrim(str(m))+"_i_45"
   pi29  = "p"+alltrim(str(m))+"_i_229"
   pigp  = "p"+alltrim(str(m))+"_i_gp"
   picr  = "p"+alltrim(str(m))+"_i_cp"
   pirm  = "p"+alltrim(str(m))+"_i_rm"
   p44   = "p"+alltrim(str(m))+"_44"
   if a.rslt="F" .and. (a.&prm=" " .or. a.&prm="Z")
      sele 1
      if (a.&pt+a.&ptex+a.&p42+a.&p45+a.&pt29)<30
         repl a.&prm  with "F"
      else
         repl a.&prm  with "E"
      endif
      sele 3
   endif
      
   if a.rslt="F" .and. (a.&pirm=" " .or. a.&pirm="Z")
      if (a.&pi+a.&pi42+a.&pi45+a.&pi29)<10
         repl a.&pirm  with "F"
      else
         repl a.&pirm  with "E"
      endif
   endif
   m=m+1
enddo
if a.rslt="F"
   do failchk
endif
sele 1
retu

*!*****************************************************************************
*!
*!      Procedure: FAILCHK
*!
*!      Called by: CALRESULT          (procedure in MA2OR3.PRG)
*!
*!          Calls: ALLTRIM()          (function  in ?)
*!               : STR()              (function  in ?)
*!
*!*****************************************************************************
proc failchk
tot_cg=0
*
m=1
do while m<=tot_pap
   pt    = "p"+alltrim(str(m))+"_t"
   ptex  = "p"+alltrim(str(m))+"_t_ex"
   pgr   = "gr"+alltrim(str(m))
   p42   = "p"+alltrim(str(m))+"_t_42"
   p45   = "p"+alltrim(str(m))+"_t_45"
   pt29  = "p"+alltrim(str(m))+"_t_229"
   pgp   = "gp"+alltrim(str(m))
   pcr   = "cr"+alltrim(str(m))
   prm   = "p"+alltrim(str(m))+"_t_rm"
   pi    = "p"+alltrim(str(m))+"_i"
   piex  = "p"+alltrim(str(m))+"_i_ex"
   pigr  = "gr"+alltrim(str(m))
   pi42  = "p"+alltrim(str(m))+"_i_42"
   pi45  = "p"+alltrim(str(m))+"_t_45"
   pigp  = "gp"+alltrim(str(m))
   picr  = "cr"+alltrim(str(m))
   pirm  = "p"+alltrim(str(m))+"_i_rm"
   p44   = "p"+alltrim(str(m))+"_44"
   pgth  = "gth"+alltrim(str(m))
   pgin  = "gin"+alltrim(str(m))
   if (!a.&prm $ "A+")  
      sele 1
      if a.&p42 > 0
         repl  a.&p42 with 0
         repl  a.&prm with "F"
      endif
      if a.&p45 > 0
         repl  a.&p45 with 0
         repl  a.&prm with "F"
      endif
      if a.&pt29 > 0
         REPL A.TOT_229 WITH A.TOT_229+A.&PT29
         repl  a.&pt29 with 0
         repl  a.&prm with "F"
      endif
   endif   
   if (!a.&pirm $ "A+")         
      sele 1
      if  a.&pi42 > 0
         repl  a.&pi42 with 0
         repl  a.&pirm with "F"
      endif
      if  a.&pi45 > 0
         repl  a.&pi45 with 0
         repl  a.&pirm with "F"
      endif
      if  a.&pi29 > 0
         REPL A.TOT_229 WITH A.TOT_229+A.&PI29
         repl  a.&pi29 with 0
         repl  a.&pirm with "F"
      endif
      sele 3
      loca for ((a.&pt+a.&ptex+a.&p42+a.&p45)*(4/3))>=c.lr .and. ((a.&pt+a.&ptex+a.&p42+a.&p45)*(4/3))<=c.hr
      repl a.&pgth  with c.gr
*      if a.&prm#"A"
*         repl a.&pgp  with c.gp
*      else
*         repl a.&pgp  with 0
*      endif
*****         repl a.&pcr  with c.cr
*      sele 3
*      loca for ((a.&pt+a.&ptex+a.&p42+a.&p45+a.&pt29+a.&pi+a.&pi42+a.&pi45+a.&pi29+a.&p44)*(4/3))>=c.lr .and. ((a.&pt+a.&ptex+a.&p42+a.&p45+a.&pt29+a.&pi+a.&pi42+a.&pi45+a.&pi29+a.&p44)*(4/3))<=c.hr
*      repl a.&pigr  with c.gr
*      if a.&pirm#"A"
*         repl a.&pigp  with c.gp
*      else
*         repl a.&pigp  with 0
*      endif
*****         repl a.&picr  with c.cr
      sele 3
   endif
   sele 3
   loca for ((a.&pi+a.&pi29+a.&pi42+a.&pi45)*(4))>=c.lr .and. ((a.&pi+a.&pi29+a.&pi42+a.&pi45)*(4))<=c.hr
   repl a.&pgin  with c.gr
*   if a.&prm#"A"
*      repl a.&pgp  with c.gp
*   else
*      repl a.&pgp  with 0
*   endif
****      repl a.&pcr  with c.cr
   sele 3
   loca for (a.&pt+a.&ptex+a.&p42+a.&p45+a.&pt29+a.&pi+a.&pi42+a.&pi45+a.&pi29+a.&p44)>=c.lr .and. (a.&pt+a.&ptex+a.&p42+a.&p45+a.&pt29+a.&pi+a.&pi42+a.&pi45+a.&pi29+a.&p44)<=c.hr
   if !a.&pirm$"AF" .AND. !a.&prm$"AF"
      repl a.&pigp with c.gp
      repl a.&pigr with c.gr
   else
      repl a.&pigp with 0
      if a.&pirm="A" .OR. a.&prm="A"
         repl a.&pigr with ' '
      else
         repl a.&pigr with 'F'
      endif
   endif
****      repl a.&picr  with c.cr

   tot_cg=tot_cg+(a.&picr*a.&pigp)
   repl a.totcg with tot_cg
**   repl a.totgpa with (tot_cg/20)
   m=m+1
enddo

repl  a->totgpa   with 0
**repl  a->grade with " "
sele 1
retu

*!*****************************************************************************
*!
*!      Procedure: TOTCR
*!
*!      Called by: MA2OR3.PRG                        
*!
*!          Calls: ALLTRIM()          (function  in ?)
*!               : STR()              (function  in ?)
*!
*!*****************************************************************************

proc totcr
*	if rslt$"DISP".and. flg_42=" "  && car_flg= .f.
*       DO  DIST_GRACE
*    endif   
    SELE 1
	tot_pap=6
	m=1
	prm   = "p"+alltrim(str(m))+"_t_rm"
	pirm   = "p"+alltrim(str(m))+"_i_rm"
	tot_cr=0
	pcr   = "p"+alltrim(str(m))+"_cp"
	do while m<=tot_pap
	   prm   = "p"+alltrim(str(m))+"_t_rm"
	   pirm   = "p"+alltrim(str(m))+"_i_rm"
	   pcr   = "cr"+alltrim(str(m))
   	   if (a.&prm#"F") .and. (a.&prm#"A") .and.(a.&pirm#"F") .and. (a.&pirm#"A")
          tot_cr=tot_cr+a.&pcr
	   endif
       m=m+1
    enddo
    m=1
    repl  a->credits with tot_cr
**    repl  a->gr5 with a->p5_gr
**    repl  a->gr6 with a->p6_gr
**    do grd_grace
retu

*****
proc init2
**REPL ALL FLG_42  WITH " " 
repl all p1_t_rm with " " for p1_t_rm $"FE"
repl all p2_t_rm with " " for p2_t_rm $"FE"
repl all p3_t_rm with " " for p3_t_rm $"FE"
repl all p4_t_rm with " " for p4_t_rm $"FE"
repl all p5_t_rm with " " for p5_t_rm $"FE"
repl all p6_t_rm with " " for p6_t_rm $"FE"

repl all p1_i_rm with " " for p1_i_rm $"FE"
repl all p2_i_rm with " " for p2_i_rm $"FE"
repl all p3_i_rm with " " for p3_i_rm $"FE"
repl all p4_i_rm with " " for p4_i_rm $"FE"
repl all p5_i_rm with " " for p5_i_rm $"FE"
repl all p6_i_rm with " " for p6_i_rm $"FE"

repl all res with '   '
repl all frem with '   '
repl all rslt with ' '
return

proc chk_abs2
if (p1_t_rm$ "A+" .and. p1_i_rm $ "A+".and. p2_t_rm$"A+".and.p2_i_rm $ "A+".and.p3_t_rm$"A+".and.p3_i_rm $ "A+".and.p4_t_rm$"A+".and.p4_i_rm $ "A+".and.p5_t_rm$"A+" .and.p5_i_rm $ "A+".and.p6_t_rm$"A+".and.p6_i_rm $ "A+")
   DO CALRESULT
   abs_flg = .t.
   repl rslt with 'A'
   repl frem with "ABS"
else
   abs_flg = .f.
endif
retu

****
Proc  grd_grace
  SELE 1
  Org = p1_t_42+p2_t_42+p3_t_42+p4_t_42+p5_t_42+p6_t_42+p1_i_42+p2_i_42+p3_i_42+p4_i_42+p5_i_42+p6_i_42;
       +p1_t_45+p2_t_45+p3_t_45+p4_t_45+p5_t_45+p6_t_45+p1_i_45+p2_i_45+p3_i_45+p4_i_45+p5_i_45+p6_i_45
  IF ORG=0 .AND. FLG_42=" " .AND. RSLT="P" .and. car_flg= .f.
    If flg_229 # "Y"
      do case
         case gpa <= 6.99 .and. gpa >= 6.93
              REPL CLS_43 WITH  (7-gpa) 
              REPL FLG_42 WITH  "@"  
              REPL grade WITH "O"
         case gpa <= 5.99 .and. gpa >= 5.93
              REPL CLS_43  WITH (6-gpa) 
              REPL FLG_42 WITH  "@"  
              REPL grade WITH  "A"
         case gpa <= 4.99 .and. gpa >= 4.93
              REPL CLS_43 WITH (5-gpa) 
              REPL FLG_42 WITH  "@"  
              REPL grade WITH "B"
         case gpa <= 3.99 .and. gpa >= 3.93
              REPL CLS_43 WITH (4-gpa) 
              REPL FLG_42 WITH "@"  
              REPL grade  WITH  "C"
         case gpa <= 2.99 .and. gpa >= 2.93
              REPL CLS_43 WITH (3-gpa) 
              REPL FLG_42 WITH  "@"  
              REPL grade WITH  "D"
       ENDCASE       
    Else 
      do case
         case gpa <= 6.99 .and. gpa >= 6.86
              REPL CLS_43 WITH (7-gpa) 
              REPL FLG_42 WITH  "#"  
              REPL grade WITH  "O"
              
         case gpa <= 5.99 .and. gpa >= 5.86
              REPL CLS_43 WITH (6-gpa) 
              REPL FLG_42 WITH  "#"  
              REPL grade WITH  "A"
              
         case gpa <= 4.99 .and. gpa >= 4.86
              REPL CLS_43 WITH (5-gpa) 
              REPL FLG_42 WITH  "#"  
              REPL grade WITH "B"
              
         case gpa <= 3.99 .and. gpa >= 3.86
              REPL CLS_43 WITH (4-gpa) 
              REPL FLG_42 WITH "#"  
              REPL grade WITH  "C"
              
         case gpa <= 2.99 .and. gpa >= 2.86
              REPL CLS_43 WITH (3-gpa) 
              REPL FLG_42 WITH  "#"  
              REPL grade WITH  "D"
       ENDCASE       
    Endif
  ENDIF 
Return



****
Proc REPL_CRED
     go top
*        set filt to   P5_CD=0 .AND. P6_CD=0
*            repl all  P1_I_CP  WITH  6
*            repl all  P2_I_CP  WITH  6
*            repl all  P3_I_CP  WITH  6
*            repl all  P4_I_CP  WITH  6
*        set filt to   P5_CD>0 .AND. P6_CD=0
*            repl all  P1_I_CP  WITH  6
*            repl all  P2_I_CP  WITH  6
*            repl all  P3_I_CP  WITH  6
*            repl all  P4_I_CP  WITH  3
*            repl all  P5_I_CP  WITH  3
*        set filt to   P5_CD > 0 .AND. P6_CD > 0
            repl all  cr1  WITH  4
            repl all  cr2  WITH  3
            repl all  cr3  WITH  3
            repl all  cr4  WITH  3
            repl all  cr5  WITH  3
            repl all  cr6  WITH  4
     go top
RETU

*****
PROC  DIST_GRACE
      MSUB_CNT = 0 
      IF (A.P1_T+A.P1_I)>76  .AND.  (A.P1_T+A.P1_I)<80 .AND. FRESH
         MSUB_CNT = MSUB_CNT+1
**         REPL FLG_42   WITH  "@"
         REPL GR1  WITH  "O"
         REPL GP1  WITH  10
         REPL P1_44  WITH  (80 - (A.P1_T+A.P1_I))
      ENDIF

      IF (A.P2_T+A.P2_I)>76  .AND.  (A.P2_T+A.P2_I)<80 .AND. FRESH
         MSUB_CNT = MSUB_CNT+1
**         REPL FLG_42   WITH  "@"
         REPL GR2  WITH  "O"
         REPL GP2  WITH  10
         REPL P2_44  WITH  (80 - (A.P2_T+A.P2_I))
      ENDIF

      IF (A.P3_T+A.P3_I)>76  .AND.  (A.P3_T+A.P3_I)<80 .AND. MSUB_CNT<2 .AND. FRESH
         MSUB_CNT = MSUB_CNT+1
**         REPL FLG_42   WITH  "@"
         REPL GR3  WITH  "O"
         REPL GP3  WITH  10
         REPL P3_44    WITH  (80 - (A.P3_T+A.P3_I))
      ENDIF


      IF (A.P4_T+A.P4_I)>76  .AND.  (A.P4_T+A.P4_I)<80 .AND. MSUB_CNT<2 .AND. FRESH
         MSUB_CNT = MSUB_CNT+1
**         REPL FLG_42   WITH  "@"
         REPL GR4  WITH  "O"
         REPL GP4  WITH  10
         REPL P4_44    WITH  (80 - (A.P4_T+A.P4_I))
      ENDIF

      IF (A.P5_T+A.P5_I)>76  .AND.  (A.P5_T+A.P5_I)<80 .AND. MSUB_CNT<2 .AND. FRESH
         MSUB_CNT = MSUB_CNT+1
**         REPL FLG_42   WITH  "@"
         REPL GR5  WITH  "O"
         REPL GP5  WITH  10
         REPL P5_44    WITH  (80 - (A.P5_T+A.P5_I))
      ENDIF
    

      IF (A.P6_T+A.P6_I)>76  .AND.  (A.P6_T+A.P6_I)<80 .AND. MSUB_CNT<2 .AND. FRESH
         MSUB_CNT = MSUB_CNT+1
**         REPL FLG_42   WITH  "@"
         REPL GR6  WITH  "O"
         REPL GP6  WITH  10
         REPL P6_44    WITH  (80 - (A.P6_T+A.P6_I))
      ENDIF

RETU


*** End of the program - MKS
*: EOF: BF5COR.PRG
