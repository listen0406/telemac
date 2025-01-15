!                     **************************
                      SUBROUTINE SOLVE_MUMPS_PAR
!                     **************************
!
     &(NPOIN,NSEGB,GLOSEG,MAXSEG,DA,XA,XINC,RHS,TYPEXT,KNOLG,
     & NPOIN_TOT,SSOLVE,LABEL2,LUFILE2)
!
!***********************************************************************
!  BIEF VERSION 7.1
!***********************************************************************
!
!brief    PARALLEL DIRECT SYSTEM SOLUTION WITH MUMPS PACKAGE
!+
!history  O. BOITEAU (PERICLES)
!+        08/12/2014
!+    Upgrade until MUMPS 5.7.3c
!+    optimized strategies, self-correctness scenario, error management
!+    management of several linear systems (maximum NMXINS one) at the
!+    same time with the hypothesis:
!+     - We recognise the linear system by its label and controls its
!+       profil. If this one changes, we destroy this MUMPS occurence
!+       re-initialize it. But, they are not supposed to change along
!+       a TELEMAC simulation for a given category of problems 
!+       (for examples in telema3d: PPE, PROPAGATION...). 
!+      - So we can reuse the ordering or the analysis, but, each time,
!+        the matrix real values change. So we can't reuse, 
!+        in direct solver mode, the factorized matrix !
!+    and the (modifiable) constraints:
!+      - for all theses systems, independantly of their profil
!+        we apply the same MUMPS parameters and self-correctness 
!+        scenario
!
!history  C. DENIS (SINETICS)
!+        26/02/2010
!+        V6P0
!+     First version
!
!history  J-M HERVOUET (LNHE)
!+        23/11/2015
!+        V7P1
!+   Correction in the case of non symmetric matrix.
!+   Decommenting the deallocation of allocatable arrays.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| NPOIN          |-->| NUMBER OF POINTS IN THE PROCESSOR.
!| ...            |-->| ...
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     PARALLEL SOLVING USING MUMPS
      USE DECLARATIONS_PARALLEL
      USE DECLARATIONS_TELEMAC
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!     structures MPI et MUMPS
!#if defined HAVE_MUMPS
!      INCLUDE 'smumps_struc.h'
!      INCLUDE 'dmumps_struc.h'
!#endif
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)             :: NPOIN,NSEGB,MAXSEG,NPOIN_TOT
      INTEGER, INTENT(IN)             :: GLOSEG(MAXSEG,2),LABEL2,LUFILE2
      DOUBLE PRECISION, INTENT(INOUT) :: XA(*),RHS(NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: XINC(NPOIN),DA(NPOIN)
      CHARACTER(LEN=1), INTENT(IN)    :: TYPEXT
      INTEGER, INTENT(IN)             :: KNOLG(*)
      INTEGER, INTENT(IN)             :: SSOLVE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
#if defined HAVE_MUMPS
! In module declarations_telemac.f, declaration of MUMPS global objects
!      INCLUDE 'smumps_struc.h'
!      INCLUDE 'dmumps_struc.h'
!      INTEGER :: NMXINS
!      PARAMETER (NMXINS=50)
!      TYPE (SMUMPS_STRUC) , TARGET :: SMPS(NMXINS)
!      TYPE(SMUMPS_STRUC), POINTER :: MUMPS_PARS => NULL()
!      TYPE (DMUMPS_STRUC) , TARGET :: DMPS(NMXINS)
!      TYPE(DMUMPS_STRUC), POINTER :: MUMPS_PARD => NULL()
!      INTEGER :: SMPS_DIM(NMXINS,4), DMPS_DIM(NMXINS,4)
!      COMMON /MUMPSS/ SMPS
!      COMMON /MUMPSD/ DMPS
!      COMMON /MUMPSI/ SMPS_DIM, DMPS_DIM
!
! Here, local variables for MUMPS management
!
      DOUBLE PRECISION ,ALLOCATABLE :: TEMP1(:),TEMP2(:),RMUMPS(:)
      INTEGER, ALLOCATABLE :: TEMP3(:), IMUMPS(:)
      INTEGER I,J,K,ERR,NBELEM,IER, IAUX, KTRI, NPOIN2, N2, IFACT,
     &        IFACTM, N_MUMPS, NZ_MUMPS, SYM_MUMPS, INFOG1, INFOG2, 
     &        RANGMPI, INIV, INPREC, NAUX, MAJOR_VER, MINOR_VER, 
     &        PCENTPIVOT, RAM, INFOG21, INFOG30,
     &        INTNZ, INTN, INTSYM, INTNZL, INDINS
      DOUBLE PRECISION :: RAUX, EPSBLR, RMEGA, T1, T2
      LOGICAL :: LPIVOTSTAT, LDEFAULT, DOANALYSIS, ANALYSISDONE,
     &           DOORDERING, LFILE, FACTODONE, LTRY
      CHARACTER(LEN=12) :: KMSG
      CHARACTER(LEN=80) :: KVERS, KNOM, KRENUM, KPRE, KMEM,
     &                     KPOST, KBUFF80
!
      INTEGER :: IANAL, IFACTO, ISOLVE, IPRE, MAXI, MAXR, RAMMAX
      DOUBLE PRECISION :: RMIN, RMAX, TANAL, TFACTO, TSOLVE, TPRE                    
      LOGICAL :: LMANALYSIS, LTRI, LMONIT, LRHSDIST, LMORDERING,
     &           LSIMPLE, LFIRST
      CHARACTER(LEN=80) :: KACCE
!
      DATA LFIRST/.TRUE./
      DATA TANAL/0.d0/,TFACTO/0.d0/,TSOLVE/0.d0/,TPRE/0.d0/
      DATA IANAL/0/,IFACTO/0/,ISOLVE/0/,IPRE/0/
      DATA RAMMAX/-1/
      SAVE RMUMPS
      SAVE IMUMPS
      SAVE LMANALYSIS, LTRI, LMONIT, LRHSDIST, LMORDERING,
     &     LSIMPLE, LFIRST
      SAVE RMIN, RMAX, TANAL, TFACTO, TSOLVE, TPRE
      SAVE KACCE
      SAVE IANAL, IFACTO, ISOLVE, IPRE, MAXI, MAXR, RAMMAX
!
!------------------------------------------------
!-- SETTINGS AND INITIALIZATION
!------------------------------------------------
!
      IF (LMONIT) THEN
        CALL MPI_BARRIER(COMM,IER)
        CALL CPU_TIME(T1)
      ENDIF
! -- Constant
      KNOM='<solve_mumps_par> '
      RMEGA=1.D+6
      IFACTM=3
      RAM=0
! -- Input verification
      IF ((SSOLVE.NE.0).AND.(SSOLVE.NE.2)) THEN
        WRITE(LU,*)'*************************************************'
        WRITE(LU,*)KNOM//' *** Coding Error ****, Wrong SSCODE value !'
        WRITE(LU,*)'*************************************************'
        CALL PLANTE(1)
        STOP
      ENDIF
      IF ((LABEL2.LT.1).OR.(LABEL2.GT.20)) THEN
        WRITE(LU,*)'*************************************************'
        WRITE(LU,*)KNOM//' *** Coding Warning ****, Wrong LABEL value !'
        WRITE(LU,*)'*************************************************'
      ENDIF
!
!------------------------------------------------
!-- TELEMAC PARAMETRIZATION FOR MUMPS
!------------------------------------------------
! only the fist time for all the linear systems (same parameters and self-correctness)
      IF (LFIRST) THEN
!
! -- Initialize the MUMPS occurence management
        SMPS_DIM=-999
        DMPS_DIM=-999
        INDINS=-999
! -- Advanced Settings
        LMANALYSIS=.TRUE.   ! Mutualize analysis (time red.)
        LMORDERING=.FALSE.   ! Mutualize ordering (time red.) 
        LTRI=.FALSE.          ! .true. filtering of tiny or huge matrix terms (time/RAM red.)
        RMIN=1.D-30
        RMAX=1.D+30
        LMONIT=.FALSE. ! To measure precisely time spend in MUMPS steps
        INIV=1 ! verbose mode=2, standard mode=1
        INPREC=8 ! 8, 9, 10... or <0                      (robusteness)
        EPSBLR=1.D-6 ! if <0, more agressive BLR variant (time reduction)
        KACCE='FR+' ! 'FR', 'FR+' (time reduction), 'LR+' (time red.), 'LR++' (time and RAM red.)
        LPIVOTSTAT  =.FALSE. ! .true. less robust but quicker     (time reduction and robustness)
        LRHSDIST=.FALSE. ! MUMPS uses directly distributed dense RHS
        LSIMPLE=.FALSE. ! MUMPS work directly in single precision (time and RAM red.)
!
! -- Standard Setting
        KPRE='AUTO' ! 'AUTO' ou 'SANS'
        KRENUM='AUTO' ! 'AUTO'/'AMD'/'AMF'/'SCOTCH'/'PTSCOTCH'/'PORD'& (time and RAM reduction)
     &             ! 'METIS'/'PARMETIS'/'QAMD'
        KMEM = 'IC' ! 'IC'/'OOC'                                       (time and RAM reduction)
        KPOST = 'MINI' ! 'AUTO' ou 'MINI' ou 'SANS' ou 'FORCE'         (time reduction and precision)
        PCENTPIVOT=35 ! percentage increase of the work space for pivoting
!
! -- Default parametrization
        LDEFAULT=.FALSE.
        IF (LDEFAULT) THEN
          LMANALYSIS=.TRUE.
          LMORDERING=.FALSE.
          LTRI=.FALSE.
          RMIN=1.D-100
          RMAX=1.D+100
          LMONIT=.FALSE.
          INIV=1
          INPREC=8
          KACCE='FR+'
          EPSBLR=0.D0
          KPRE='AUTO'
          KRENUM='AUTO'
          KMEM='IC'
          KPOST='MINI'
          PCENTPIVOT=35
          LPIVOTSTAT=.FALSE.
          LRHSDIST=.FALSE.
          LSIMPLE=.FALSE.
        ENDIF
! -- Reading file if it exists
        LFILE=.FALSE.
        IF (LUFILE2.GT.0) INQUIRE(UNIT=LUFILE2,EXIST=LFILE,ERR=5)
    5   CONTINUE
        IF (LFILE) THEN
          open(unit=LUFILE2,form='formatted',status='old')
          read(LUFILE2,*)KBUFF80,LMANALYSIS
          read(LUFILE2,*)KBUFF80,LMORDERING
          read(LUFILE2,*)KBUFF80,LTRI
          read(LUFILE2,*)KBUFF80,RMIN
          read(LUFILE2,*)KBUFF80,RMAX
          read(LUFILE2,*)KBUFF80,LMONIT
          read(LUFILE2,*)KBUFF80,INIV
          read(LUFILE2,*)KBUFF80,INPREC
          read(LUFILE2,*)KBUFF80,KACCE
          read(LUFILE2,*)KBUFF80,EPSBLR
          read(LUFILE2,*)KBUFF80,KPRE
          read(LUFILE2,*)KBUFF80,KRENUM
          read(LUFILE2,*)KBUFF80,KMEM
          read(LUFILE2,*)KBUFF80,KPOST
          read(LUFILE2,*)KBUFF80,PCENTPIVOT
          read(LUFILE2,*)KBUFF80,LPIVOTSTAT
          read(LUFILE2,*)KBUFF80,LRHSDIST
          read(LUFILE2,*)KBUFF80,LSIMPLE
          close(LUFILE2)
          IF (INIV.GE.2) THEN
            WRITE(LU,*)
            WRITE(LU,*)'MUMPS PARAMETERS READ IN FILE=',LMANALYSIS,
     &        LMORDERING,LTRI,RMIN,RMAX,LMONIT,INIV,INPREC,
     &        TRIM(ADJUSTL(KACCE)),EPSBLR,TRIM(ADJUSTL(KPRE)),
     &        TRIM(ADJUSTL(KRENUM)),TRIM(ADJUSTL(KMEM)),
     &        TRIM(ADJUSTL(KPOST)),PCENTPIVOT,LPIVOTSTAT,
     &        LRHSDIST,LSIMPLE
            WRITE(LU,*)
          ENDIF
        ENDIF
! -- Options Incompatibility
        IF (LMANALYSIS.AND.LMORDERING) THEN
          LMORDERING=.FALSE.
          WRITE(LU,*)'************************************************'
          WRITE(LU,*)KNOM//' Incompatibility beetween MUMPS options'
          WRITE(LU,*)'LMANALYSIS and LMORDERING !!!'
          WRITE(LU,*)' LMORDERING is desactivated, LMANALYSIS prevails'
          WRITE(LU,*)' ADVICE: next time, desactivate LMORDERING'
          WRITE(LU,*)'************************************************'
        ENDIF
        IF (LMANALYSIS.AND.LTRI) THEN
          LTRI=.FALSE.
          WRITE(LU,*)'************************************************'
          WRITE(LU,*)KNOM//' Incompatibility beetween MUMPS options'
          WRITE(LU,*)'LTRI and LMANALYSIS !!!'
          WRITE(LU,*)' LTRI is desactivated, LMANALYSIS prevails'
          WRITE(LU,*)' ADVICE: next time, desactivate LTRI'
          WRITE(LU,*)'************************************************'
        ENDIF
        IF ((LRHSDIST).AND.(KACCE(1:3).EQ.'FR+')) THEN
          LRHSDIST=.FALSE.
          WRITE(LU,*)'************************************************'
          WRITE(LU,*)KNOM//' Incompatibility beetween MUMPS options'
          WRITE(LU,*)'LRHSDIST and KACCE=FR+ !!!'
          WRITE(LU,*)' LRHSDIST is desactivated, KACCE prevails'
          WRITE(LU,*)' ADVICE: next time, desactivate LRHSDIST'
          WRITE(LU,*)'************************************************'
        ENDIF
      ENDIF ! IF (LFIRST)

!
!------------------------------------------------
!-- MUMPS INITIALIZATION
!------------------------------------------------      
!
!
! --  CHARACTERISTICS OF THE MATRIX: INTN, INTNZ, INTNZL, INTSYM
      INTN=-999
      INTNZL=-999
      INTSYM=-999
      IF (SSOLVE.EQ.2) THEN
! for example: artemis
        INTN = 2*NPOIN_TOT
      ELSE IF (SSOLVE.EQ.0) THEN
! for example: telemac3d
        INTN = NPOIN_TOT
      ENDIF
      IF (TYPEXT.EQ.'S') THEN
        INTNZL = NPOIN+NSEGB
        INTSYM=2
      ELSE
        INTNZL = NPOIN+2*NSEGB
        INTSYM=0
      ENDIF
      INTNZ=-999
      CALL MPI_ALLREDUCE(INTNZL,INTNZ,1,MPI_INTEGER,MPI_SUM,COMM,IER)
      IF (IER.LT.0) THEN
        WRITE(LU,*)'**********************************************'
        WRITE(LU,*)KNOM//' ** MPI_ALLREDUCE 1 Error !!!'
        WRITE(LU,*)'**********************************************'
        CALL PLANTE(1)
        STOP
      ENDIF
! -- Find the MUMPS occurence
      ANALYSISDONE=.FALSE.
      INFOG1=0
      INDINS=-999
      IF (LSIMPLE) THEN
        DO K=1,NMXINS
          IF (SMPS_DIM(K,4).EQ.LABEL2) THEN !Same MUMPS occurence
            IF ((SMPS_DIM(K,1).NE.INTN).OR.(SMPS_DIM(K,2).NE.INTNZ)
     &       .OR.(SMPS_DIM(K,3).NE.INTSYM)) THEN 
              WRITE(LU,*)'*******************************************'
              WRITE(LU,*)KNOM//' ** Inconsistency n°1 in SMPS_DIM !!!'
              WRITE(LU,*)' We destroy and re-create MUMPS occurence'
              WRITE(LU,*)'*******************************************'
              ! Destroy MUMPS occurence and re-create it next line
              MUMPS_PARS=>SMPS(K)
              MUMPS_PARS%JOB = -2
              CALL SMUMPS(MUMPS_PARS)
              SMPS_DIM(K,1)=-999
              SMPS_DIM(K,2)=-999
              SMPS_DIM(K,3)=-999
              SMPS_DIM(K,4)=-999
              INDINS=-999
            ELSE
              INDINS=K
              MUMPS_PARS=>SMPS(INDINS)
              ANALYSISDONE=.TRUE.
              EXIT
            ENDIF
          ENDIF
          IF (SMPS_DIM(K,4).EQ.-999) THEN !First available indice
            IF ((SMPS_DIM(K,1).NE.-999).OR.(SMPS_DIM(K,2).NE.-999)
     &       .OR.(SMPS_DIM(K,3).NE.-999)) THEN
              WRITE(LU,*)'*******************************************'
              WRITE(LU,*)KNOM//' ** Inconsistency n°2 in SMPS_DIM !!!'
              WRITE(LU,*)'*******************************************'
              CALL PLANTE(1)
              STOP               
            ENDIF
            INDINS=K
            MUMPS_PARS=>SMPS(INDINS)
            MUMPS_PARS%COMM = COMM
            MUMPS_PARS%PAR = 1
            IF (TYPEXT.EQ.'S') THEN
              MUMPS_PARS%SYM = 2
            ELSE
              MUMPS_PARS%SYM = 0
            ENDIF
            MUMPS_PARS%JOB = -1
            CALL SMUMPS(MUMPS_PARS)
            INFOG1=MUMPS_PARS%INFOG(1)
            MUMPS_PARS%N=INTN
            MUMPS_PARS%NZ_LOC=INTNZL
            SMPS_DIM(INDINS,1)=INTN
            SMPS_DIM(INDINS,2)=INTNZ
            SMPS_DIM(INDINS,3)=INTSYM
            SMPS_DIM(INDINS,4)=LABEL2
            EXIT
          ELSE
            !Other MUMPS occurence
          ENDIF
        ENDDO           
      ELSE
        DO K=1,NMXINS
          IF (DMPS_DIM(K,4).EQ.LABEL2) THEN !Same MUMPS occurence
            IF ((DMPS_DIM(K,1).NE.INTN).OR.(DMPS_DIM(K,2).NE.INTNZ)
     &       .OR.(DMPS_DIM(K,3).NE.INTSYM)) THEN 
              WRITE(LU,*)'*******************************************'
              WRITE(LU,*)KNOM//' ** Inconsistency n°1 in DMPS_DIM !!!'
              WRITE(LU,*)' We destroy and re-create MUMPS occurence'
              WRITE(LU,*)'*******************************************'
              ! Destroy MUMPS occurence and re-create it next line
              MUMPS_PARD=>DMPS(K)
              MUMPS_PARD%JOB = -2
              CALL DMUMPS(MUMPS_PARD)
              DMPS_DIM(K,1)=-999
              DMPS_DIM(K,2)=-999
              DMPS_DIM(K,3)=-999
              DMPS_DIM(K,4)=-999
              INDINS=-999
            ELSE
              INDINS=K
              MUMPS_PARD=>DMPS(INDINS)
              ANALYSISDONE=.TRUE.
              EXIT
            ENDIF
          ENDIF
          IF (DMPS_DIM(K,4).EQ.-999) THEN !First available indice
            IF ((DMPS_DIM(K,1).NE.-999).OR.(DMPS_DIM(K,2).NE.-999)
     &       .OR.(DMPS_DIM(K,3).NE.-999)) THEN
              WRITE(LU,*)'*******************************************'
              WRITE(LU,*)KNOM//' ** Inconsistency n°2 in DMPS_DIM !!!'
              WRITE(LU,*)'*******************************************'
              CALL PLANTE(1)
              STOP               
            ENDIF
            INDINS=K
            MUMPS_PARD=>DMPS(INDINS)
            MUMPS_PARD%COMM = COMM
            MUMPS_PARD%PAR = 1
            IF (TYPEXT.EQ.'S') THEN
              MUMPS_PARD%SYM = 2
            ELSE
              MUMPS_PARD%SYM = 0
            ENDIF
            MUMPS_PARD%JOB = -1
            CALL DMUMPS(MUMPS_PARD)
            INFOG1=MUMPS_PARD%INFOG(1)
            MUMPS_PARD%N=INTN
            MUMPS_PARD%NZ_LOC=INTNZL
            DMPS_DIM(INDINS,1)=INTN
            DMPS_DIM(INDINS,2)=INTNZ
            DMPS_DIM(INDINS,3)=INTSYM
            DMPS_DIM(INDINS,4)=LABEL2
            EXIT
          ELSE
            !Other MUMPS occurence
          ENDIF
        ENDDO
      ENDIF !IF LSIMPLE
      IF (INDINS.LT.0) THEN
        WRITE(LU,*)'**********************************************'
        WRITE(LU,*)KNOM//' ** Increase NMXINS parameter'
        WRITE(LU,*)'        two many MUMPS linear systems !!!'
        WRITE(LU,*)'**********************************************'
        CALL PLANTE(1)
        STOP
      ENDIF
!
      IF (INFOG1.NE.0) THEN
        WRITE(KMSG,'(I3)')INFOG1
        WRITE(LU,*)'**********************************************'
      ENDIF
      IF (INFOG1.LT.0) THEN
        WRITE(LU,*)KNOM//' ** MUMPS Initialization step error='
     &             //TRIM(ADJUSTL(KMSG))//' !!!'
      ELSE IF (INFOG1.GT.0) THEN
        WRITE(LU,*)KNOM//' ** MUMPS Initialization step warning='
     &               //TRIM(ADJUSTL(KMSG))//' !!!'
      ENDIF
      IF (INFOG1.NE.0) THEN
        WRITE(LU,*)'**********************************************'
      ENDIF
      IF (INFOG1.LT.0) THEN
        CALL PLANTE(1)
        STOP
      ENDIF
!
      IF (LSIMPLE) THEN
        MUMPS_PARS%OOC_TMPDIR='.' ! In case
        RANGMPI=MUMPS_PARS%MYID
      ELSE
        MUMPS_PARD%OOC_TMPDIR='.' ! In case
        RANGMPI=MUMPS_PARD%MYID
      ENDIF
      IF (RANGMPI.NE.0) INIV=1 ! Only master MPI print data
      IF (INIV.GE.2) WRITE(LU,*)KNOM//' N/NZ/SYM/INDINS/ANALYSISDONE=',
     &                          INTN,INTNZ,INTSYM,INDINS,ANALYSISDONE
!
!------------------------------------------------
!-- MUMPS PARAMETRIZATION
!------------------------------------------------
!
      IF (LFIRST) THEN
! CHECK MUMPS VERSION NUMBER
        IF (LSIMPLE) THEN
          KVERS = MUMPS_PARS%VERSION_NUMBER
        ELSE
          KVERS = MUMPS_PARD%VERSION_NUMBER
        ENDIF
        KVERS = TRIM(ADJUSTL(KVERS))
        I = INDEX(KVERS,'.')
        READ(KVERS(1:I-1),*,IOSTAT=IER) MAJOR_VER
        IF (IER.EQ.0) THEN
          J = I + INDEX(KVERS(I+1:),'.')
          READ(KVERS(I+1:J-1),*,IOSTAT=IER) MINOR_VER
        ENDIF
! WARN IF MUMPS VERSION IS UNKNOWN OR BELOW 4.10
        IF (IER.NE.0) THEN
          WRITE(LU,*)'*************************************************'
          WRITE(LU,*)KNOM//' * Warning *, Unknown MUMPS version'
          WRITE(LU,*)'version='//TRIM(ADJUSTL(KVERS))//' !!!'
          WRITE(LU,*)'*************************************************'
        ELSEIF (MAJOR_VER.LT.4.OR.
     &        (MAJOR_VER.EQ.4.AND.MINOR_VER.LT.10)) THEN
          WRITE(LU,*)'*************************************************'
          WRITE(LU,*)KNOM//' * Warning *, MUMPS version too old'
          WRITE(LU,*)'version='//TRIM(ADJUSTL(KVERS))//' !!!'
          WRITE(LU,*)'*************************************************'
        ENDIF
        IF (LSIMPLE) THEN
          MAXI=SIZE(MUMPS_PARS%ICNTL)
          MAXR=SIZE(MUMPS_PARS%CNTL)
        ELSE
          MAXI=SIZE(MUMPS_PARD%ICNTL)
          MAXR=SIZE(MUMPS_PARD%CNTL)
        ENDIF
        ALLOCATE(IMUMPS(MAXI),STAT=ERR)
        CALL CHECK_ALLOCATE(ERR, "MAXI")
        ALLOCATE(RMUMPS(MAXR),STAT=ERR)
        CALL CHECK_ALLOCATE(ERR, "MAXR")
        IF (LSIMPLE) THEN
          DO I=1,MAXI
            IMUMPS(I)=MUMPS_PARS%ICNTL(I)
          ENDDO
          DO I=1,MAXR
            RMUMPS(I)=MUMPS_PARS%CNTL(I)
          ENDDO
        ELSE
          DO I=1,MAXI
            IMUMPS(I)=MUMPS_PARD%ICNTL(I)
          ENDDO
          DO I=1,MAXR
            RMUMPS(I)=MUMPS_PARD%CNTL(I)
          ENDDO
        ENDIF
!-- VERBOSE MODE
        IF (INIV.EQ.1) THEN
          IMUMPS(1)=LU
          IMUMPS(2)=0
          IMUMPS(3)=0
          IMUMPS(4)=1
        ELSE
          IMUMPS(1)=LU
          IMUMPS(2)=LU
          IMUMPS(3)=LU
          IMUMPS(4)=2
        ENDIF
!-- FRAMEWORK OF MUMPS COMPUTATION
        IMUMPS(5)=0  ! Input matrix format
        IMUMPS(9)=1  ! AX=b
        IMUMPS(18)=3 ! Distributed MPI mode of the matrix
!
!-- PRETREATEMENTS
        IF (KPRE(1:4).EQ.'AUTO') THEN
          IMUMPS(6)=7
          IMUMPS(8)=77
          IMUMPS(12)=0
        ELSE IF (KPRE(1:4).EQ.'SANS') THEN
          IMUMPS(6)=0
          IMUMPS(8)=0
          IMUMPS(12)=1
        ELSE
          WRITE(LU,*)'*************************************************'
          WRITE(LU,*)KNOM//' *** Syntax Error ****, Wrong KPRE option !'
          WRITE(LU,*)'*************************************************'
          CALL PLANTE(1)
          STOP
        ENDIF
!
! -- BLR COMPRESSIONS AND ADVANCED PERFORMANCE SETTINGS
        SELECT CASE(KACCE)
        CASE('FR')
          IMUMPS(35)=0
        CASE('FR+')
          IMUMPS(32)=1 ! Forward elimination during factorization
          IMUMPS(35)=0
        CASE('LR','LR+','LR++')
          IMUMPS(35)=2
          IF (EPSBLR>=0.0) THEN           ! compression BLR: UFSC variant
            RMUMPS(7)=EPSBLR
            IMUMPS(36)=0
          ELSE
            RMUMPS(7)=ABS(EPSBLR) ! compression BLR: UCFS variant
            IMUMPS(36)=1
          ENDIF
          IF (KACCE(3:4)=='++') THEN
            IMUMPS(37)=1         ! priority RAM reduction
            IMUMPS(40)=1
          ELSE
            IMUMPS(37)=0         ! priority elapsed time reduction
            IMUMPS(40)=0
          ENDIF       
        CASE DEFAULT
          WRITE(LU,*)'*************************************************'
          WRITE(LU,*)KNOM//' ** Syntax Error ***, Wrong KACCE option !'
          WRITE(LU,*)'*************************************************'
          CALL PLANTE(1)
          STOP
        END SELECT
!
! -- ORDERING
        SELECT CASE(KRENUM)
        CASE('AUTO')
          IMUMPS(7)=7
          IMUMPS(28)=1
          IMUMPS(29)=0
        CASE('AMD')
          IMUMPS(7)=0
          IMUMPS(28)=1
          IMUMPS(29)=0
        CASE('AMF')
          IMUMPS(7)=2
          IMUMPS(28)=1
          IMUMPS(29)=0
        CASE('SCOTCH')
          IMUMPS(7)=3
          IMUMPS(28)=1
          IMUMPS(29)=0
        CASE('PTSCOTCH')
          IMUMPS(7)=3
          IMUMPS(28)=2
          IMUMPS(29)=1
        CASE('PORD')
          IMUMPS(7)=4
          IMUMPS(28)=1
          IMUMPS(29)=0
        CASE('METIS')
          IMUMPS(7)=5
          IMUMPS(28)=1
          IMUMPS(29)=0
        CASE('PARMETIS')
          IMUMPS(7)=5
          IMUMPS(28)=2
          IMUMPS(29)=2
        CASE('QAMD')
          IMUMPS(7)=6
          IMUMPS(28)=1
          IMUMPS(29)=0
        CASE DEFAULT
          WRITE(LU,*)'*************************************************'
          WRITE(LU,*)KNOM//' ** Syntax Error ***, Wrong KRENUM option !'
          WRITE(LU,*)'*************************************************'
          CALL PLANTE(1)
          STOP
        END SELECT
!
! -- PIVOT MANAGEMENT
        IMUMPS(25)=0
        IMUMPS(56)=0
        IF (.NOT.LPIVOTSTAT) THEN
          RMUMPS(1)=-1.D0    ! numerical pivoting
          RMUMPS(4)=-1.D0
          IF (INPREC .GE. 0) THEN
            IMUMPS(13)=1
            IMUMPS(24)=1
            RMUMPS(3)=-10.D0**(-INPREC)
            RMUMPS(5)=1.D+20
          ELSE
            IMUMPS(13)=0
            IMUMPS(24)=0
            RMUMPS(3)=0.D0
            RMUMPS(5)=0.D0
          ENDIF
        ELSE
          RMUMPS(1)=0.D0   ! static pivoting
          RMUMPS(4)=0.D0
        ENDIF
! -- MEMORY MANAGEMENT
        IMUMPS(14)=PCENTPIVOT
        IF (KMEM(1:2).EQ.'IC') THEN
          IMUMPS(22)=0
          IMUMPS(23)=0
        ELSE IF (KMEM(1:3).EQ.'OOC') THEN
          IMUMPS(22)=1
          IMUMPS(23)=0
        ELSE
          WRITE(LU,*)'*************************************************'
          WRITE(LU,*)KNOM//' *** Syntax Error ***, Wrong KMEM option !'
          WRITE(LU,*)'*************************************************'
          CALL PLANTE(1)
          STOP
        ENDIF
! -- RHS
        IF (LRHSDIST) THEN
          IMUMPS(20)=10
        ELSE
          IMUMPS(20)=0
        ENDIF
! -- POSTTREATMENT
        SELECT CASE(KPOST)
        CASE('AUTO')
          RMUMPS(2)=1.D-14
          IMUMPS(10)=4
          IMUMPS(11)=2
        CASE('SANS')
          RMUMPS(2)=0.D0
          IMUMPS(10)=0
          IMUMPS(11)=0
        CASE('MINI')
          RMUMPS(2)=0.D0
          IMUMPS(10)=-2
          IMUMPS(11)=0
        CASE('FORCE')
          RMUMPS(2)=1.D-50
          IMUMPS(10)=10
          IMUMPS(11)=1
        CASE DEFAULT
          WRITE(LU,*)'*************************************************'
          WRITE(LU,*)KNOM//' *** Syntax Error ****, Wrong KPOST option!'
          WRITE(LU,*)'*************************************************'
          CALL PLANTE(1)
          STOP
        END SELECT
        LFIRST=.FALSE.
      ENDIF ! IF (FIRST)
!
! --  GIVE TO MUMPS THE TELEMAC-USER PARAMETERS
! --  AND, SOMETIMES, THE SELF-CORRECTION OF ONE THE
! --  LAST SOLVE (THE SAME FOR ALL SYSTEMS)
      IF (LSIMPLE) THEN
        IF (KACCE(3:3)=='+') THEN
          MUMPS_PARS%KEEP(268)=-2
          MUMPS_PARS%KEEP(370)=1
          MUMPS_PARS%KEEP(371)=1
          !MUMPS_PARS%KEEP(401)=1
        ENDIF
        MUMPS_PARS%ICNTL=IMUMPS
        MUMPS_PARS%CNTL=RMUMPS
      ELSE
        IF (KACCE(3:3)=='+') THEN
          MUMPS_PARD%KEEP(268)=-2
          MUMPS_PARD%KEEP(370)=1
          MUMPS_PARD%KEEP(371)=1
          !MUMPS_PARD%KEEP(401)=1
        ENDIF
        MUMPS_PARD%ICNTL=IMUMPS
        MUMPS_PARD%CNTL=RMUMPS
      ENDIF
!
!------------------------------------------------
!-- MUMPS MATRIX + RHS: PREPARATION
!-- TELEMAC GIVES DATA TO MUMPS
!------------------------------------------------

!
! -- REUSE ANALYSIS OR NOT
      DOANALYSIS=.TRUE.
      IF ((LMANALYSIS).AND.(ANALYSISDONE)) DOANALYSIS=.FALSE.
!
! -- REUSE ONLY ORDERING OR NOT
      DOORDERING=.TRUE.
      IF (DOANALYSIS) THEN
        IF (LMORDERING) THEN
          IF (.NOT.ANALYSISDONE) THEN ! First time
            IF (LSIMPLE) THEN
              ALLOCATE(MUMPS_PARS%PERM_IN(INTN),STAT=ERR)
              CALL CHECK_ALLOCATE(ERR, "MUMPS_PARS%PERM_IN")
            ELSE
              ALLOCATE(MUMPS_PARD%PERM_IN(INTN),STAT=ERR)
              CALL CHECK_ALLOCATE(ERR, "MUMPS_PARD%PERM_IN")
            ENDIF
          ELSE                        ! The other times
            IF (LSIMPLE) THEN
              MUMPS_PARS%ICNTL(7)=1  
              MUMPS_PARS%ICNTL(28)=1
              MUMPS_PARS%PERM_IN=MUMPS_PARS%SYM_PERM
            ELSE
              MUMPS_PARD%ICNTL(7)=1
              MUMPS_PARD%ICNTL(28)=1
              MUMPS_PARD%PERM_IN=MUMPS_PARD%SYM_PERM
            ENDIF
            IMUMPS(7)=1
            IMUMPS(28)=1
          ENDIF ! analysisdone
          DOORDERING=.FALSE.
        ELSE
          ! Nothing to do
        ENDIF ! lmordering
      ELSE
        ! Nothing to do
      ENDIF ! doanalysis
!
!------------------------------------------------
!-- MUMPS MATRIX + RHS
!------------------------------------------------
!
      IF (DOANALYSIS) THEN
        IF (.NOT.ANALYSISDONE) THEN ! New MUMPS occurence
          IF (LSIMPLE) THEN
            ALLOCATE(MUMPS_PARS%IRN_LOC(INTNZL),STAT=ERR)
            CALL CHECK_ALLOCATE(ERR, "MUMPS_PARS%IRN_LOC")
            ALLOCATE(MUMPS_PARS%JCN_LOC(INTNZL),STAT=ERR)
            CALL CHECK_ALLOCATE(ERR, "MUMPS_PARS%JCN_LOC")
            ALLOCATE(MUMPS_PARS%A_LOC(INTNZL),STAT=ERR)
            CALL CHECK_ALLOCATE(ERR, "MUMPS_PARS%A_LOC")
            MUMPS_PARS%IRN_LOC(:)=0.0
            MUMPS_PARS%JCN_LOC(:)=0.0
            MUMPS_PARS%A_LOC(:)=0.0
          ELSE
            ALLOCATE(MUMPS_PARD%IRN_LOC(INTNZL),STAT=ERR)
            CALL CHECK_ALLOCATE(ERR, "MUMPS_PARD%IRN_LOC")
            ALLOCATE(MUMPS_PARD%JCN_LOC(INTNZL),STAT=ERR)
            CALL CHECK_ALLOCATE(ERR, "MUMPS_PARD%JCN_LOC")
            ALLOCATE(MUMPS_PARD%A_LOC(INTNZL),STAT=ERR)
            CALL CHECK_ALLOCATE(ERR, "MUMPS_PARD%A_LOC")
            MUMPS_PARD%IRN_LOC(:)=0.D0
            MUMPS_PARD%JCN_LOC(:)=0.D0
            MUMPS_PARD%A_LOC(:)=0.D0
          ENDIF
        ELSE
          ! Nothing to do
        ENDIF ! analysisdone
      ENDIF ! doanaysis
      IF (LSIMPLE) THEN
        RAM=3*8*INTN+4*NPOIN+3*4*INTNZL
      ELSE
        RAM=3*8*INTN+4*NPOIN+4*4*INTNZL
      ENDIF
! --  RHS : temporary buffers, create/destroy for every linear system
      ALLOCATE(TEMP1(INTN),STAT=ERR)
      CALL CHECK_ALLOCATE(ERR, "TEMP1")
      ALLOCATE(TEMP2(INTN),STAT=ERR)
      CALL CHECK_ALLOCATE(ERR, "TEMP2")
      ALLOCATE(TEMP3(NPOIN),STAT=ERR)
      CALL CHECK_ALLOCATE(ERR, "TEMP3")
      TEMP1(:)=0.D0
      TEMP2(:)=0.D0
      TEMP3(:)=0
      IF (RANGMPI.EQ.0) THEN
        IF (LSIMPLE) THEN
          ALLOCATE(MUMPS_PARS%RHS(INTN),STAT=ERR)
          CALL CHECK_ALLOCATE(ERR, "MUMPS_PARS%RHS")
          MUMPS_PARS%RHS(:)=0.0
        ELSE
          ALLOCATE(MUMPS_PARD%RHS(INTN),STAT=ERR)
          CALL CHECK_ALLOCATE(ERR, "MUMPS_PARD%RHS")
          MUMPS_PARD%RHS(:)=0.D0
        ENDIF
      ENDIF

!
! --  DIAGONAL PART
      IF (SSOLVE.EQ.2) THEN
!artemis
        NPOIN2=NPOIN/2
        N2=INTN/2
      ELSE IF (SSOLVE.EQ.0) THEN
!telemac3d
        NPOIN2=NPOIN+1
        N2=0
      ENDIF
      KTRI=1
      IF (LSIMPLE) THEN ! buffers and matrix + filtering
        DO K = 1,NPOIN
          RAUX = ABS(DA(K))
          IF (K.LE.NPOIN2) THEN
            IAUX = KNOLG(K)
          ELSE
            IAUX = KNOLG(K-NPOIN2) + N2
          ENDIF
          IF (((RAUX.GT.RMIN).AND.(RAUX.LT.RMAX).AND.(IAUX.GT.0))
     &          .OR.(.NOT.LTRI)) THEN
            MUMPS_PARS%IRN_LOC(KTRI) = IAUX
            MUMPS_PARS%JCN_LOC(KTRI) = IAUX
            MUMPS_PARS%A_LOC(KTRI)   = DA(K)
            KTRI=KTRI+1
          END IF
          TEMP1(IAUX)=RHS(K)
          TEMP3(K)=IAUX
        ENDDO
      ELSE
        DO K = 1,NPOIN
          RAUX = ABS(DA(K))
          IF (K.LE.NPOIN2) THEN
            IAUX = KNOLG(K)
          ELSE
            IAUX = KNOLG(K-NPOIN2) + N2
          ENDIF
          IF (((RAUX.GT.RMIN).AND.(RAUX.LT.RMAX).AND.(IAUX.GT.0))
     &          .OR.(.NOT.LTRI)) THEN
            MUMPS_PARD%IRN_LOC(KTRI) = IAUX
            MUMPS_PARD%JCN_LOC(KTRI) = IAUX
            MUMPS_PARD%A_LOC(KTRI)   = DA(K)
            KTRI=KTRI+1
          END IF
          TEMP1(IAUX)=RHS(K)
          TEMP3(K)=IAUX
        ENDDO
      ENDIF
      IF (LTRI.AND.(INIV.GE.2)) THEN
        NBELEM=KTRI
        RAUX=100.D0*KTRI/(NPOIN*1.0)
        WRITE(LU,*)'*************************************************'
        WRITE(LU,*)KNOM//'MATRIX n: ',INTN
        WRITE(LU,*)'      MATRIX filtering 1: ',RAUX,' %'
        WRITE(LU,*)'*************************************************'
      ELSE
        NBELEM = NPOIN
      ENDIF
!
! -- DENSE RHS: DISTRIBUTED OR CENTRALIZED
      IF (LRHSDIST) THEN
        IF (LSIMPLE) THEN
          MUMPS_PARS%Nloc_RHS=NPOIN
          MUMPS_PARS%LRHS_loc=NPOIN
          ALLOCATE(MUMPS_PARS%RHS_loc(NPOIN),STAT=ERR)
          CALL CHECK_ALLOCATE(ERR, "MUMPS_PARS%RHS_loc")
          MUMPS_PARS%RHS_loc=RHS
          ALLOCATE(MUMPS_PARS%IRHS_loc(NPOIN),STAT=ERR)
          CALL CHECK_ALLOCATE(ERR, "MUMPS_PARS%IRHS_loc")
          MUMPS_PARS%IRHS_loc=TEMP3
        ELSE
          MUMPS_PARD%Nloc_RHS=NPOIN
          MUMPS_PARD%LRHS_loc=NPOIN
          ALLOCATE(MUMPS_PARD%RHS_loc(NPOIN),STAT=ERR)
          CALL CHECK_ALLOCATE(ERR, "MUMPS_PARD%RHS_loc")
          MUMPS_PARD%RHS_loc=RHS
          ALLOCATE(MUMPS_PARD%IRHS_loc(NPOIN),STAT=ERR)
          CALL CHECK_ALLOCATE(ERR, "MUMPS_PARD%IRHS_loc")
          MUMPS_PARD%IRHS_loc=TEMP3
        ENDIF
      ELSE
#if defined COMPAD
        WRITE(LU,*) '(AD) COMPAD :: SOLVE_MUMPS_PAR.F: DIRECT CALL OF ',
     &     'MPI_ALLREDUCE NOT AD-READY.'
        WRITE(LU,*) '  PLEASE CONTACT JR @ ADJOINTWARE'
        CALL PLANTE(1)
        STOP
#endif
! -- GLOBAL REDUCTION OF RHS VECTOR
        CALL MPI_ALLREDUCE(TEMP1,TEMP2,INTN,MPI_DOUBLE_PRECISION,
     &     MPI_SUM,COMM,IER)
        IF (IER.LT.0) THEN
          WRITE(LU,*)'**********************************************'
          WRITE(LU,*)KNOM//' ** MPI_ALLREDUCE 2 Error !!!'
          WRITE(LU,*)'**********************************************'
          CALL PLANTE(1)
          STOP
        ENDIF
        IF (RANGMPI.EQ.0) THEN
          IF (LSIMPLE) THEN
            DO K=1,INTN
              MUMPS_PARS%RHS(K)=TEMP2(K)
            ENDDO
          ELSE
            MUMPS_PARD%RHS=TEMP2
          ENDIF
        ENDIF
      ENDIF ! lrhsdist
      
!
! --  NONDIAGONAL PART
      IF(TYPEXT.EQ.'S') THEN ! symmetrical case
        NAUX=0
        IF (LSIMPLE) THEN ! Symmetrical matrix in single precision               
          DO K = 1,NSEGB
            RAUX = ABS(XA(K))
            I = TEMP3(GLOSEG(K,1))
            J = TEMP3(GLOSEG(K,2))
            IF (((RAUX.GT.RMIN).AND.(RAUX.LT.RMAX).AND.(I.GT.0).
     &           AND.(J.GT.0)).OR.(.NOT.LTRI)) THEN
              NBELEM = NBELEM + 1
              IF (I.LT.J) THEN
                MUMPS_PARS%IRN_LOC(NBELEM) = I
                MUMPS_PARS%JCN_LOC(NBELEM) = J
              ELSE
                MUMPS_PARS%IRN_LOC(NBELEM) = J
                MUMPS_PARS%JCN_LOC(NBELEM) = I
              ENDIF
              MUMPS_PARS%A_LOC(NBELEM) = XA(K)
            ELSE
              NAUX=NAUX+1
            ENDIF
          ENDDO
        ELSE ! Symmetrical matrix in double precision
          DO K = 1,NSEGB
            RAUX = ABS(XA(K))
            I = TEMP3(GLOSEG(K,1))
            J = TEMP3(GLOSEG(K,2))
            IF (((RAUX.GT.RMIN).AND.(RAUX.LT.RMAX).AND.(I.GT.0).
     &           AND.(J.GT.0)).OR.(.NOT.LTRI)) THEN
              NBELEM = NBELEM + 1
              IF (I.LT.J) THEN
                MUMPS_PARD%IRN_LOC(NBELEM) = I
                MUMPS_PARD%JCN_LOC(NBELEM) = J
              ELSE
                MUMPS_PARD%IRN_LOC(NBELEM) = J
                MUMPS_PARD%JCN_LOC(NBELEM) = I
              ENDIF
              MUMPS_PARD%A_LOC(NBELEM) = XA(K)
            ELSE
              NAUX=NAUX+1
            ENDIF
          ENDDO
        ENDIF
      ELSE ! Unsymmetrical case
        IF (LSIMPLE) THEN ! Unsymmetrical matrix in single precision
          DO K = 1,NSEGB
            RAUX = ABS(XA(K))
            I = TEMP3(GLOSEG(K,1))
            J = TEMP3(GLOSEG(K,2))
            IF (((RAUX.GT.RMIN).AND.(RAUX.LT.RMAX).AND.(I.GT.0).
     &           AND.(J.GT.0)).OR.(.NOT.LTRI)) THEN
              NBELEM = NBELEM + 1
              MUMPS_PARS%IRN_LOC(NBELEM) = I
              MUMPS_PARS%JCN_LOC(NBELEM) = J
              MUMPS_PARS%A_LOC(NBELEM) = XA(K)
            ELSE
              NAUX=NAUX+1
            ENDIF
          ENDDO
          DO K = 1,NSEGB
            RAUX = ABS(XA(K+NSEGB))
            I = TEMP3(GLOSEG(K,2))
            J = TEMP3(GLOSEG(K,1))
            IF (((RAUX.GT.RMIN).AND.(RAUX.LT.RMAX).AND.(I.GT.0).
     &           AND.(J.GT.0)).OR.(.NOT.LTRI)) THEN
              NBELEM = NBELEM + 1
              MUMPS_PARS%IRN_LOC(NBELEM) = I
              MUMPS_PARS%JCN_LOC(NBELEM) = J
              MUMPS_PARS%A_LOC(NBELEM) = XA(K+NSEGB)
            ELSE
              NAUX=NAUX+1
            ENDIF
          ENDDO
        ELSE ! Unsymmetrical matrix in double precision
          DO K = 1,NSEGB
            RAUX = ABS(XA(K))
            I = TEMP3(GLOSEG(K,1))
            J = TEMP3(GLOSEG(K,2))
            IF (((RAUX.GT.RMIN).AND.(RAUX.LT.RMAX).AND.(I.GT.0).
     &           AND.(J.GT.0)).OR.(.NOT.LTRI)) THEN
              NBELEM = NBELEM + 1
              MUMPS_PARD%IRN_LOC(NBELEM) = I
              MUMPS_PARD%JCN_LOC(NBELEM) = J
              MUMPS_PARD%A_LOC(NBELEM) = XA(K)
            ELSE
              NAUX=NAUX+1
            ENDIF
          ENDDO
          DO K = 1,NSEGB
            RAUX = ABS(XA(K+NSEGB))
            I = TEMP3(GLOSEG(K,2))
            J = TEMP3(GLOSEG(K,1))
            IF (((RAUX.GT.RMIN).AND.(RAUX.LT.RMAX).AND.(I.GT.0).
     &           AND.(J.GT.0)).OR.(.NOT.LTRI)) THEN
              NBELEM = NBELEM + 1
              MUMPS_PARD%IRN_LOC(NBELEM) = I
              MUMPS_PARD%JCN_LOC(NBELEM) = J
              MUMPS_PARD%A_LOC(NBELEM) = XA(K+NSEGB)
            ELSE
              NAUX=NAUX+1
            ENDIF
          ENDDO
        ENDIF
      ENDIF
      IF (LTRI.AND.(INIV.GE.2)) THEN
        RAUX=100.D0*NAUX/(2.D0*NSEGB)
        WRITE(LU,*)'*************************************************'
        WRITE(LU,*)KNOM//'MATRIX nz_loc: ',INTNZL
        WRITE(LU,*)'      MATRIX filtering 2: ',raux,' %'
        WRITE(LU,*)'*************************************************'
      ENDIF
      IF (LMONIT) THEN
        CALL MPI_BARRIER(COMM,IER)
        CALL CPU_TIME(T2)
        TPRE=TPRE+T2-T1
        IPRE=IPRE+1
        CALL CPU_TIME(T1)
      ENDIF
!
!------------------------------------------------
!-- MUMPS ANALYSIS STEP
!------------------------------------------------
!
      FACTODONE=.FALSE.
      DO WHILE (.NOT.FACTODONE)
        LTRY=.FALSE.
        IF (DOANALYSIS) THEN
          IF (LSIMPLE) THEN
            MUMPS_PARS%JOB = 1
            CALL SMUMPS(MUMPS_PARS)
            INFOG1=MUMPS_PARS%INFOG(1)
            INFOG2=MUMPS_PARS%INFOG(2)*4      ! real*4
          ELSE
            MUMPS_PARD%JOB = 1
            CALL DMUMPS(MUMPS_PARD)
            INFOG1=MUMPS_PARD%INFOG(1)
            INFOG2=MUMPS_PARD%INFOG(2)*8      ! real*8
          ENDIF
        ELSE
          INFOG1=0
          INFOG2=0
        ENDIF
        IF (INFOG1.NE.0)
     &     WRITE(LU,*)'************************************************'
        SELECT CASE(INFOG1)
        CASE(0)
          ! OK
        CASE(-1)
          WRITE(KMSG,'(I3)')INFOG2
          WRITE(LU,*)KNOM//' ** Internal analysis step error on MPI'
          WRITE(LU,*)' process '//TRIM(ADJUSTL(KMSG))//' !!!'
        CASE(-5,-7)
          IF (INFOG2.GE.0) THEN
            WRITE(KMSG,'(I6)')INT(INFOG2/RMEGA)
          ELSE
            WRITE(KMSG,'(I6)')ABS(INFOG2)
          ENDIF
          WRITE(LU,*)KNOM//' ** Problem of workspace allocation of'
          WRITE(LU,*)' size '//TRIM(ADJUSTL(KMSG))//' !!!'
          WRITE(LU,*)' ADVICE: increase the RAM of the computation or'
          WRITE(LU,*)' modify MUMPS options KRENUM, KMEM or KACCE'
        CASE(-6)
          WRITE(KMSG,'(I12)')INFOG2
          WRITE(LU,*)KNOM//' ** Matrix singular in structure '
          WRITE(LU,*)' Rank= '//TRIM(ADJUSTL(KMSG))//' !!!'
          WRITE(LU,*)' ADVICE: check your data'
        CASE DEFAULT
          WRITE(KMSG,'(I3)')INFOG1
          IF (INFOG1.LT.0) THEN
            WRITE(LU,*)KNOM//' ** MUMPS Analysis step error='
     &               //TRIM(ADJUSTL(KMSG))//' !!!'
          ELSE
            WRITE(LU,*)KNOM//' ** MUMPS Analysis step warning='
     &               //TRIM(ADJUSTL(KMSG))//' !!!'
          ENDIF
        END SELECT
        IF (INFOG1.NE.0)
     &    WRITE(LU,*)'************************************************'
        IF (INFOG1.LT.0) THEN
          CALL PLANTE(1)
          STOP
        ENDIF
        ANALYSISDONE=.TRUE.
        IF (LMONIT) THEN
          CALL MPI_BARRIER(COMM,IER)
          CALL CPU_TIME(T2)
          TANAL=TANAL+T2-T1
          IF (DOANALYSIS) IANAL=IANAL+1
          CALL CPU_TIME(T1)
        ENDIF      
!
!------------------------------------------------
!-- MUMPS FACTORIZATION STEP
!------------------------------------------------
!
        DO IFACT=1,IFACTM
!
          IF (LSIMPLE) THEN
            MUMPS_PARS%JOB = 2
            CALL SMUMPS(MUMPS_PARS)
            INFOG1=MUMPS_PARS%INFOG(1)
            INFOG2=MUMPS_PARS%INFOG(2)
            INFOG21=MUMPS_PARS%INFOG(21)
          ELSE
            MUMPS_PARD%JOB = 2
            CALL DMUMPS(MUMPS_PARD)
            INFOG1=MUMPS_PARD%INFOG(1)
            INFOG2=MUMPS_PARD%INFOG(2)
            INFOG21=MUMPS_PARD%INFOG(21)
          ENDIF
          IF (LMONIT)
     &      WRITE(LU,*)'MAX RAM AFTER FACTORIZATION STEP (in Mo)=',
     &                  INFOG21
          WRITE(KMSG,'(I3)')INFOG1
          IF (INFOG1.NE.0)
     &      WRITE(LU,*)'**********************************************'
          SELECT CASE(INFOG1)
          CASE(0)
            ! OK
          CASE(-1)
          CASE(-8,-9,-14,-15,-17,-20)       ! Self-correction ICNTL(14)
            IF (IFACT==IFACTM) THEN
              WRITE(LU,*)KNOM//' ** MUMPS Factorization step error='
     &               //TRIM(ADJUSTL(KMSG))//' !!!'
              WRITE(LU,*)' ADVICE: increase PCENTPIVOT parameter'
            ELSE
              WRITE(LU,*)' Self-correction is activated: PCENTPIVOT X2'
              IF (LSIMPLE) THEN
                MUMPS_PARS%ICNTL(14)=MUMPS_PARS%ICNTL(14)*2 !this system
              ELSE
                MUMPS_PARD%ICNTL(14)=MUMPS_PARD%ICNTL(14)*2 !this system
              ENDIF
              IMUMPS(14)=IMUMPS(14)*2                   ! for the others
              INFOG1=ABS(INFOG1)                        ! to retry
              DOANALYSIS=.TRUE.
              IFACTM=MAX(1,IFACTM-1)
              LTRY=.TRUE.
            ENDIF
          CASE(-11,-13,-19)         ! Self-correction ICNTL(22)/ICNTL(23)
            IF (IFACT==IFACTM) THEN
              WRITE(LU,*)KNOM//' ** MUMPS Factorization step error='
     &               //TRIM(ADJUSTL(KMSG))//' !!!'
              WRITE(LU,*)' ADVICE: increase the RAM of the computation'
             WRITE(LU,*)'or modify MUMPS options KRENUM, KMEM or KACCE'
            ELSE
              WRITE(LU,*)' Self-correction is activated: force KMEM=OOC'
              IF (LSIMPLE) THEN
                MUMPS_PARS%ICNTL(22)=1                  ! for this system
                MUMPS_PARS%ICNTL(23)=0
              ELSE
                MUMPS_PARD%ICNTL(22)=1                  ! for this system
                MUMPS_PARD%ICNTL(23)=0
              ENDIF
              IMUMPS(22)=1                              ! for the others
              IMUMPS(23)=0
              INFOG1=ABS(INFOG1)                        ! to retry
              DOANALYSIS=.TRUE.
              IFACTM=MAX(1,IFACTM-1)
              LTRY=.TRUE.
            ENDIF
          CASE(-10)
            IF (IFACT==IFACTM) THEN
              WRITE(KMSG,'(I12)')INFOG2
              WRITE(LU,*)KNOM//' ** Matrix numerically singular '
            WRITE(LU,*)' Eliminated pivot= '//TRIM(ADJUSTL(KMSG))//' !'
              WRITE(LU,*)' ADVICE: check your data or modify MUMPS'
              WRITE(LU,*)' options INPREC, LTRI, KPRE or KACCE'
            ELSE
            WRITE(LU,*)' Self-correction is activated: increase INPREC'
              WRITE(LU,*)' and force numerical pivoting'
              INPREC=INPREC+2                           ! for this system
              IF (LSIMPLE) THEN
                MUMPS_PARS%ICNTL(13)=1
                MUMPS_PARS%ICNTL(24)=1
                MUMPS_PARS%CNTL(1)=-1.D0                     
                MUMPS_PARS%CNTL(3)=-10.D0**(-INPREC)
                MUMPS_PARS%CNTL(4)=-1.D0
                MUMPS_PARS%CNTL(5)=1.D+20
              ELSE
                MUMPS_PARD%ICNTL(13)=1
                MUMPS_PARD%ICNTL(24)=1
                MUMPS_PARD%CNTL(1)=-1.D0                     
                MUMPS_PARD%CNTL(3)=-10.D0**(-INPREC)
                MUMPS_PARD%CNTL(4)=-1.D0
                MUMPS_PARD%CNTL(5)=1.D+20
              ENDIF
              IMUMPS(13)=1                              ! for this others
              IMUMPS(24)=1
              RMUMPS(1)=-1.D0
              RMUMPS(3)=-10.D0**(-INPREC)
              RMUMPS(4)=-1.D0
              RMUMPS(5)=1.D+20
              INFOG1=ABS(INFOG1)                        ! to retry
              DOANALYSIS=.TRUE.
              IFACTM=MAX(1,IFACTM-1)
              LTRY=.TRUE.
            ENDIF
          CASE(-90)
            WRITE(LU,*)KNOM//' ** Error in OOC memory management '
          WRITE(LU,*)' ADVICE: try KMEM=IC ou use a cluster with disk'
          CASE DEFAULT
            IF (INFOG1.LT.0) THEN
              WRITE(LU,*)KNOM//' ** MUMPS Factorization step error='
     &               //TRIM(ADJUSTL(KMSG))//' !!!'
            ELSE
              WRITE(LU,*)KNOM//' ** MUMPS Factorization step warning='
     &               //TRIM(ADJUSTL(KMSG))//' !!!'
            ENDIF
          END SELECT
          IF (INFOG1.NE.0)
     &      WRITE(LU,*)'**********************************************'
          IF (INFOG1.LT.0) THEN
            IF (.NOT.LTRY) THEN
              CALL PLANTE(1)
              STOP
            ENDIF
          ELSE
            FACTODONE=.TRUE.
            EXIT
          ENDIF
!
        ENDDO ! DO IFACT
      ENDDO ! DO WHILE
      IF (LMONIT) THEN
        CALL MPI_BARRIER(COMM,IER)
        CALL CPU_TIME(T2)
        TFACTO=TFACTO+T2-T1
        IFACTO=IFACTO+IFACT
        CALL CPU_TIME(T1)
      ENDIF 
!
!------------------------------------------------
!-- MUMPS SOLVE STEP
!------------------------------------------------
!
      IF (LSIMPLE) THEN
        MUMPS_PARS%JOB = 3
        CALL SMUMPS(MUMPS_PARS)
        INFOG1=MUMPS_PARS%INFOG(1)
        INFOG30=MUMPS_PARS%INFOG(30)
      ELSE
        MUMPS_PARD%JOB = 3
        CALL DMUMPS(MUMPS_PARD)
        INFOG1=MUMPS_PARD%INFOG(1)
        INFOG30=MUMPS_PARD%INFOG(30)
      ENDIF
      IF (LMONIT)
     &  WRITE(LU,*)'MAX RAM AFTER SOLVE STEP (in Mo)=',INFOG30
      WRITE(KMSG,'(I3)')INFOG1
      IF (INFOG1.NE.0)
     &  WRITE(LU,*)'************************************************'
      IF (INFOG1.LT.0) THEN
        WRITE(LU,*)KNOM//' ** MUMPS Solve step error='
     &               //TRIM(ADJUSTL(KMSG))//' !!!'
      ELSE IF (INFOG1.GT.0) THEN
        WRITE(LU,*)KNOM//' ** MUMPS Solve step warning='
     &               //TRIM(ADJUSTL(KMSG))//' !!!'
      ENDIF
      IF (INFOG1.NE.0) THEN
        WRITE(LU,*)'************************************************'
      ENDIF
      IF (INFOG1.LT.0) THEN
        CALL PLANTE(1)
        STOP
      ENDIF
!
!
!------------------------------------------------
!-- MUMPS GIVES SOLUTION VECTOR TO TELEMAC
!------------------------------------------------
!
      TEMP1(:)=0.0
      IF (RANGMPI.EQ.0) THEN
        IF (LSIMPLE) THEN
          DO K=1,INTN
            TEMP1(K)=MUMPS_PARS%RHS(K)
          ENDDO
        ELSE
          TEMP1=MUMPS_PARD%RHS
        ENDIF
      ENDIF
!
!! COMPAD-DCO-MPICHECK  BEGIN  JR2016
#if defined COMPAD
      WRITE(LU,*) '(AD) COMPAD :: SOLVE_MUMPS_PAR.F: DIRECT CALL OF ',
     &     'MPI_ALLREDUCE NOT AD-READY.'
      WRITE(LU,*) '  PLEASE CONTACT JR @ ADJOINTWARE'
      CALL PLANTE(1)
      STOP
#endif
!! COMPAD-DCO-MPICHECK  END  JR2016
!
! -- GET THE SOLUTION VECTOR
      CALL MPI_BCAST(TEMP1,INTN,MPI_DOUBLE_PRECISION,0,COMM,IER)
      IF (IER.LT.0) THEN
        WRITE(LU,*)'**********************************************'
        WRITE(LU,*)KNOM//' ** MPI_BCAST Error !!!'
        WRITE(LU,*)'**********************************************'
        CALL PLANTE(1)
        STOP
      ENDIF
      DO  K = 1,NPOIN
        I=TEMP3(K)
        XINC(K)=TEMP1(I)
      ENDDO
      IF (LMONIT) THEN
        RAUX=0.D0
        DO K=1,INTN
          RAUX=RAUX+TEMP1(K)*TEMP1(K)
        ENDDO
        RAUX=DSQRT(RAUX)
        CALL MPI_BARRIER(COMM,IER)
        CALL CPU_TIME(T2)
        TSOLVE=TSOLVE+T2-T1
        ISOLVE=ISOLVE+1
        RAM=INT((RAM/RMEGA))+MAX(INFOG21,INFOG30)
        RAMMAX=MAX(RAMMAX,RAM)
        WRITE(LU,*)'************************************************'
        WRITE(LU,*)'              MUMPS MONITORING v'//KVERS
        WRITE(LU,*)''
        IF (LSIMPLE) THEN
          WRITE(LU,*)'MUMPS OCCURENCE/LABEL=',INDINS,
     &                SMPS_DIM(INDINS,4),'SIMPLE'
        ELSE
          WRITE(LU,*)'MUMPS OCCURENCE/LABEL=',INDINS,
     &                DMPS_DIM(INDINS,4),'DOUBLE'
        ENDIF
        WRITE(LU,*)'LINEAR SYSTEM SIZES N/NNZ=',
     &              INTN,INTNZ
        WRITE(LU,*)'NORMEL2(X(I))=',RAUX
        WRITE(LU,*)'RAM CONSUMPTION (in Mo)'
        WRITE(LU,'(A,I6,2X,I8)')'MAX RAM PER MPI    =',RAM
        WRITE(LU,'(A,I6,2X,I8)')'MAX SINCE BEGINNING=',RAMMAX
        WRITE(LU,*)'ELAPSED TIME (in s)'
        WRITE(LU,'(A,I6,2X,1PD11.4)')'PREPARATION   =',IPRE,TPRE
        WRITE(LU,'(A,I6,2X,1PD11.4)')'ANALYSIS      =',IANAL,TANAL
        WRITE(LU,'(A,I6,2X,1PD11.4)')'FACTORIZATION =',IFACTO,TFACTO
        WRITE(LU,'(A,I6,2X,1PD11.4)')'SOLVE         =',ISOLVE,TSOLVE
        WRITE(LU,*)'************************************************'
      ENDIF
!
!------------------------------------------------
!-- MUMPS CLEAN STEP
!------------------------------------------------
!
! Could be optimized
      IF (RANGMPI.EQ.0) THEN
        IF (LSIMPLE) THEN
          DEALLOCATE(MUMPS_PARS%RHS)
        ELSE
          DEALLOCATE(MUMPS_PARD%RHS)
        ENDIF
      ENDIF
      IF (LRHSDIST) THEN
        IF (LSIMPLE) THEN
          DEALLOCATE(MUMPS_PARS%RHS_loc)
          DEALLOCATE(MUMPS_PARS%IRHS_loc)
        ELSE
          DEALLOCATE(MUMPS_PARD%RHS_loc)
          DEALLOCATE(MUMPS_PARD%IRHS_loc)
        ENDIF
      ENDIF
      DEALLOCATE(TEMP2)
      DEALLOCATE(TEMP1)
      DEALLOCATE(TEMP3)
      IF (LSIMPLE) THEN
        MUMPS_PARS%JOB = -4
        CALL SMUMPS(MUMPS_PARS)
      ELSE
        MUMPS_PARD%JOB = -4
        CALL DMUMPS(MUMPS_PARD)
      ENDIF
!
      RETURN
2001  FORMAT(1X,'SOLVE_MUMPS: ERROR DURING SOLVE: '
     &     ,/,1X,'ERROR CODE INFO(1): ',1I6)
#else
      WRITE(LU,2019)
2019  FORMAT(1X,'MUMPS NOT INSTALLED IN THIS SYSTEM',/,1X,
     &     'CHOOSE OTHER METHOD ',///)
      CALL PLANTE(1)
      STOP
!
#endif
!
      END
