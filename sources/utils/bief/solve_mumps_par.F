      MODULE SOLVE_MUMPS_PAR

!     PARALLEL SOLVING USING MUMPS
      USE DECLARATIONS_PARALLEL
      USE DECLARATIONS_SPECIAL



      USE BIEF, ONLY : NCSIZE, IPID
      IMPLICIT NONE
!     structures MPI et MUMPS
#if defined HAVE_MUMPS
      INCLUDE 'dmumps_struc.h'
      DOUBLE PRECISION TIME_IN_SECONDS2
      EXTERNAL         TIME_IN_SECONDS2
      TYPE (DMUMPS_STRUC) MUMPS_PAR
!     INDIRECT ARRAYS
      DOUBLE PRECISION ,ALLOCATABLE :: TEMP1(:),TEMP2(:)
      INTEGER, ALLOCATABLE :: TEMP3(:)

! variables chantier logiciel ob
      DOUBLE PRECISION :: RMIN, RMAX, RAUX, RETFIN, RETTOTAL, EPSBLR
      INTEGER :: INIV, INPREC, NAUX, ITEST, NB_TEST, IETDEB, IETRAT,
     &           IETMAX, IETFIN
      CHARACTER(LEN=80) :: KVERS, KSTRATEGY, KNOM, KRENUM, KPRE, KMEM,
     &                     KPOST, KACCE
      LOGICAL :: LAUTOCORREC, LPIVOTNUM, LTRI, LPIVOTSTAT, LDEFAULT
      
! variables for scatter
      TYPE ALLOFALL
        INTEGER, POINTER :: I(:)
      END TYPE
      TYPE(ALLOFALL), ALLOCATABLE, DIMENSION(:) :: ALL_KNOLG

      INTEGER, DIMENSION(:), ALLOCATABLE :: NPOIN_ALL
      INTEGER, DIMENSION(:), ALLOCATABLE :: DISPLS

      PRIVATE
      SAVE
      PUBLIC :: SOLVE_MUMPS_1,SOLVE_MUMPS_4, SOLVE_MUMPS_INIT,
     &   SOLVE_MUMPS_END, KPRE

      LOGICAL :: FIRST_CALL

#endif


      CONTAINS



!***********************************************************************

!                     **************************
                      SUBROUTINE SOLVE_MUMPS_INIT
!                     **************************
!
     &(S,NPOIN,NPOIN_TOT,NSEGB,TYPEXT,KNOLG)
!
!***********************************************************************
!  BIEF VERSION 7.1
!***********************************************************************
!
!brief    PARALLEL DIRECT SYSTEM SOLUTION

!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| NPOIN          |-->| NUMBER OF POINTS IN THE PROCESSOR.
!| ...            |-->| ...
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      INTEGER, INTENT(IN)             :: NPOIN,NSEGB,NPOIN_TOT,S
      CHARACTER(LEN=1), INTENT(IN)    :: TYPEXT
      INTEGER, INTENT(IN), DIMENSION(NPOIN)  :: KNOLG

      INTEGER :: IERR
      LOGICAL :: DO_ALLOCATE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!

#if defined HAVE_MUMPS
!MUMPS INITIALISATION
      FIRST_CALL = .TRUE.
      MUMPS_PAR%COMM = COMM
      MUMPS_PAR%JOB = -1
      MUMPS_PAR%PAR = 1
      CALL DMUMPS(MUMPS_PAR)

!CHECK MUMPS VERSION NUMBER
      KVERS=MUMPS_PAR%VERSION_NUMBER
      KVERS=TRIM(ADJUSTL(KVERS))
      SELECT CASE (KVERS)
      CASE('4.10.0','5.2.1','5.2.1consortium','5.3.5')
      CASE DEFAULT
        WRITE(LU,*)'*************************************************'
        WRITE(LU,*)KNOM//' * Warning *, MUMPS version not validated'
        WRITE(LU,*)'version=',KVERS
        WRITE(LU,*)'*************************************************'
      END SELECT

      IF(TYPEXT.EQ.'S') THEN
        MUMPS_PAR%SYM = 2
      ELSE
        MUMPS_PAR%SYM = 0
      ENDIF
      IF(TYPEXT.EQ.'S') THEN
        MUMPS_PAR%NZ_LOC = NPOIN+NSEGB
      ELSE
        MUMPS_PAR%NZ_LOC = NPOIN+2*NSEGB
      ENDIF

      !block matrix
      IF (S.EQ.4) THEN
!       SIZE OF THE MATRIX
        MUMPS_PAR%N = 2*NPOIN_TOT

        ALLOCATE(TEMP1(MUMPS_PAR%N),STAT=IERR)
        CALL CHECK_ALLOCATE(IERR, "TEMP1")
        ALLOCATE(TEMP2(MUMPS_PAR%N),STAT=IERR)
        CALL CHECK_ALLOCATE(IERR, "TEMP2")
        ALLOCATE(TEMP3(NPOIN),STAT=IERR)
        CALL CHECK_ALLOCATE(IERR, "TEMP3")
        DO_ALLOCATE = .TRUE.    
      ELSEIF (S.EQ.1) THEN
        MUMPS_PAR%N = NPOIN_TOT
        ! for distributed rhs
        ALLOCATE(MUMPS_PAR%IRHS_LOC(NPOIN),STAT=IERR)
        CALL CHECK_ALLOCATE(IERR,'MUMPS_PAR%IRHS_LOC')
        ALLOCATE(MUMPS_PAR%RHS_LOC(NPOIN),STAT=IERR)
        CALL CHECK_ALLOCATE(IERR,'MUMPS_PAR%RHS_LOC')
        DO_ALLOCATE = IPID.EQ.0
      ELSE
         WRITE (LU,*) 'CASE NOT IMPLEMENTED'
         CALL PLANTE(1)
      ENDIF

      ALLOCATE(MUMPS_PAR%IRN_LOC(MUMPS_PAR%NZ_LOC),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR, "MUMPS_PAR%IRN_LOC")
      ALLOCATE(MUMPS_PAR%JCN_LOC(MUMPS_PAR%NZ_LOC),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR, "MUMPS_PAR%JCN_LOC")
      ALLOCATE(MUMPS_PAR%A_LOC(MUMPS_PAR%NZ_LOC),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR, "MUMPS_PAR%A_LOC")
      IF (DO_ALLOCATE) THEN
        ALLOCATE(MUMPS_PAR%RHS(MUMPS_PAR%N),STAT=IERR)
        CALL CHECK_ALLOCATE(IERR, "MUMPS_PAR%RHS")
      ENDIF

      CALL MUMPS_SETTINGS

      !post processing settings (to determine)
      IF (S.EQ.4) THEN
        KPOST='FORCE'
      ELSE
        KPOST='SANS'
      ENDIF

      IF (S.EQ.1) THEN
        CALL SOLVE_MUMPS_PREP_DIST(KNOLG,NPOIN)
      ENDIF

#else
      WRITE(LU,2019)
2019  FORMAT(1X,'MUMPS_PAR NOT INSTALLED IN THIS SYSTEM',/,1X,
     &     'CHOOSE OTHER METHOD ',///)
      CALL PLANTE(1)
      STOP
!
#endif

!ALL ALLOCATIONS
      END SUBROUTINE  SOLVE_MUMPS_INIT

!***********************************************************************


!                     ********************************
                      SUBROUTINE SOLVE_MUMPS_PREP_DIST
!                     ********************************
!
     &(KNOLG,NPOIN)
!
!***********************************************************************
!  BIEF VERSION 7.1
!***********************************************************************
!
!brief    PREPARES DISTRIBUTION OF THE SOLUTION

!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| NPOIN          |-->| NUMBER OF POINTS IN THE PROCESSOR.
!| ...            |-->| ...
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      INTEGER, INTENT(IN) :: NPOIN
      INTEGER, DIMENSION(NPOIN), INTENT(IN) :: KNOLG


!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      INTEGER :: IERR, I,K
      INTEGER, DIMENSION(1) :: SEND_BUF, REQLIST

      INTEGER :: IPROC,ITAG,IREQ

!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!

#if defined HAVE_MUMPS

      !ASK FOR ALL SIZES ON EACH PROCESSOR
      ALLOCATE(NPOIN_ALL(NCSIZE),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'MUMPS::NPOIN_ALL')
      SEND_BUF(1) = NPOIN
      IF (NCSIZE.GT.1) THEN
        CALL MPI_ALLGATHER(SEND_BUF, 1, MPI_INTEGER, NPOIN_ALL, 1,
     &       MPI_INTEGER, COMM, IERR)
      ELSE
        NPOIN_ALL(1) = SEND_BUF(1)
      ENDIF
      CALL MPI_BARRIER(COMM,IERR)

      !TODO: CHECK MEANING IREQ
      IREQ = 0
      ITAG = IPID

      !SEND KNOLG TO THE ROOT
      IF (IPID.GT.0) THEN
        CALL P_IWRITI(KNOLG,NPOIN,
     &      0,ITAG,IREQ)
      ENDIF

      !ALLOCATE MEMORY FOR RECIEVING
      IF (IPID.EQ.0) THEN
        ALLOCATE(ALL_KNOLG(NCSIZE),STAT=IERR)
        CALL CHECK_ALLOCATE(IERR,'ALL_KNOLG')
        ALLOCATE(ALL_KNOLG(1)%I(NPOIN_ALL(1)),STAT=IERR)
        CALL CHECK_ALLOCATE(IERR,'ALL_KNOLG')
        ALL_KNOLG(1)%I = KNOLG
        DO IPROC = 2,NCSIZE
           ALLOCATE(ALL_KNOLG(IPROC)%I(NPOIN_ALL(IPROC)),STAT=IERR)
           CALL CHECK_ALLOCATE(IERR,'ALL_KNOLG')
           !DEFACTO BLOCKING RECEIVE
           CALL  P_IREADI(ALL_KNOLG(IPROC)%I,NPOIN_ALL(IPROC),
     &           IPROC-1,IPROC-1,IREQ)
           CALL P_WAIT_PARACO(IREQ,1)
        ENDDO
      ENDIF

       !MAKE VECTOR WITH DISPLACEMENTS FOR MPI_SCATTERV
      ALLOCATE(DISPLS(NCSIZE),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'DISPLS')

      DISPLS(1) = 0
      DO I=2,NCSIZE
        DISPLS(I) = DISPLS(I-1)+NPOIN_ALL(I-1)
      ENDDO
      !MAKE TEMPORARY ARRAY FOR SENDING DATA
      IF (IPID.EQ.0) THEN
        ALLOCATE(TEMP1(SUM(NPOIN_ALL)),STAT=IERR)
        CALL CHECK_ALLOCATE(IERR,'MUMPS::TEMPS1')
      ENDIF
      CALL MPI_BARRIER(COMM,IERR)

#endif

      END SUBROUTINE SOLVE_MUMPS_PREP_DIST

!***********************************************************************

!                     **************************
                      SUBROUTINE SOLVE_MUMPS_END
!                     **************************
!
     &(S,SCATTER)
!
!***********************************************************************
!  BIEF VERSION 7.1
!***********************************************************************
!
!brief    PARALLEL DIRECT SYSTEM SOLUTION

!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| S               |-->| NUMBER OF BLOCK MATRICES
!| SCATTER         |-->| TRUE IS SCATTER UIS USED INSTEAD OF BROADCASTING
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      INTEGER, INTENT(IN) :: S
      LOGICAL, INTENT(IN) :: SCATTER
      
!-----------------------------------------------------------------------

      INTEGER :: IPROC, IERR
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+

      IF (S.EQ.4) THEN
        DEALLOCATE(TEMP1)
        DEALLOCATE(TEMP2)
        DEALLOCATE(TEMP3)
        DEALLOCATE(MUMPS_PAR%RHS)
      ELSE
        DEALLOCATE(MUMPS_PAR%IRHS_LOC)
        DEALLOCATE(MUMPS_PAR%RHS_LOC)
        DEALLOCATE(MUMPS_PAR%RHS)
      ENDIF

      DEALLOCATE(MUMPS_PAR%IRN_LOC)
      DEALLOCATE(MUMPS_PAR%JCN_LOC)
      DEALLOCATE(MUMPS_PAR%A_LOC)

      CALL MPI_BARRIER(COMM,IERR)
!
!     Killing the current instance
      MUMPS_PAR%JOB = -2
      CALL DMUMPS(MUMPS_PAR)
      RETURN


      !Deallocate scatter variables
      IF (SCATTER) THEN
        DO IPROC = 2,NCSIZE
            DEALLOCATE(ALL_KNOLG)
        ENDDO
        DEALLOCATE(ALL_KNOLG)
        DEALLOCATE(NPOIN_ALL)
        DEALLOCATE(DISPLS)
        IF (IPID.EQ.0) THEN
          DEALLOCATE(TEMP1,STAT=IERR)
         ENDIF
      ENDIF

      END SUBROUTINE SOLVE_MUMPS_END

!***********************************************************************

!                     **************************
                      SUBROUTINE SOLVE_MUMPS_4
!                     **************************
!
     &(NPOIN,NSEGB,GLOSEG,MAXSEG,DA,XA,XINC,RHS,TYPEXT,KNOLG,
     & NPOIN_TOT)
!
!***********************************************************************
!  BIEF VERSION 7.1
!***********************************************************************
!
!brief    PARALLEL DIRECT SYSTEM SOLUTION
!+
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
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)             :: NPOIN,NSEGB,MAXSEG,NPOIN_TOT
      INTEGER, INTENT(IN)             :: GLOSEG(MAXSEG,2)
      DOUBLE PRECISION, INTENT(INOUT) :: XA(*),RHS(NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: XINC(NPOIN),DA(NPOIN)
      CHARACTER(LEN=1), INTENT(IN)    :: TYPEXT
      INTEGER, INTENT(IN)             :: KNOLG(*)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
#if defined HAVE_MUMPS
!
      INTEGER I,J,K,ERR,NBELEM,IERR, IAUX, KTRI, NPOIN2, N2



      TEMP1(:)=0.D0
      TEMP2(:)=0.D0
      TEMP3(:)=0
      MUMPS_PAR%IRN_LOC(:)=0
      MUMPS_PAR%JCN_LOC(:)=0
      MUMPS_PAR%A_LOC(:)=0.0
      MUMPS_PAR%RHS(:)=0.0
!
      NPOIN2=NPOIN/2
      N2=MUMPS_PAR%N/2
      IF (LTRI) THEN
        KTRI=1
        DO K = 1,NPOIN
          RAUX = ABS(DA(K))
          IF (K.LE.NPOIN2) THEN
            IAUX = KNOLG(K)
          ELSE
            IAUX = KNOLG(K-NPOIN2) + N2
          ENDIF
          IF ((RAUX.GT.RMIN).AND.(RAUX.LT.RMAX).AND.(IAUX.GT.0)) THEN
            MUMPS_PAR%IRN_LOC(KTRI) = IAUX
            MUMPS_PAR%JCN_LOC(KTRI) = IAUX
            MUMPS_PAR%A_LOC(KTRI)   = DA(K)
            KTRI=KTRI+1
          END IF
          TEMP1(IAUX)=RHS(K)
          TEMP3(K)=IAUX
        ENDDO
      ELSE
        DO K = 1,NPOIN
          IF (K  .LE.  NPOIN/2) THEN
            MUMPS_PAR%IRN_LOC(K) = KNOLG(K)
            MUMPS_PAR%JCN_LOC(K) = KNOLG(K)
            TEMP1(KNOLG(K))=RHS(K)
            TEMP3(K)=KNOLG(K)
          ELSE
            MUMPS_PAR%IRN_LOC(K) = KNOLG(K-NPOIN/2) + MUMPS_PAR%N/2
            MUMPS_PAR%JCN_LOC(K) = KNOLG(K-NPOIN/2) + MUMPS_PAR%N/2
            TEMP1(KNOLG(K-NPOIN/2)+ MUMPS_PAR%N/2)=RHS(K)
            TEMP3(K)=KNOLG(K-NPOIN/2)+ MUMPS_PAR%N/2
          END IF
          MUMPS_PAR%A_LOC(K) = DA(K)
        ENDDO
      ENDIF
#if defined COMPAD
      WRITE(LU,*) '(AD) COMPAD :: SOLVE_MUMPS_PAR.F: DIRECT CALL OF ',
     &     'MPI_ALLREDUCE NOT AD-READY.'
      WRITE(LU,*) '  PLEASE CONTACT JR @ ADJOINTWARE'
      CALL PLANTE(1)
      STOP
#endif
!     GLOBAL REDUCTION OF RHS VECTOR
      CALL MPI_ALLREDUCE(TEMP1,TEMP2,MUMPS_PAR%N,MPI_DOUBLE_PRECISION,
     &     MPI_SUM,
     &     COMM,IERR)
      DO I=1,MUMPS_PAR%N
        MUMPS_PAR%RHS(I)=TEMP2(I)
      END DO
!
      IF (LTRI) THEN
        NBELEM=KTRI
        RAUX=100.D0*KTRI/(NPOIN*1.0)
        WRITE(LU,*)'*************************************************'
        WRITE(LU,*)KNOM//'MATRIX n: ',MUMPS_PAR%N
        WRITE(LU,*)KNOM//'MATRIX filtering 1: ',RAUX,' %'
        WRITE(LU,*)'*************************************************'
      ELSE
        NBELEM = NPOIN
      ENDIF
      IF(TYPEXT.EQ.'S') THEN
        IF (LTRI) THEN
          NAUX=0
          DO K = 1,NSEGB
            RAUX = ABS(XA(K))
            I = TEMP3(GLOSEG(K,1))
            J = TEMP3(GLOSEG(K,2))
            IF ((RAUX.GT.RMIN).AND.(RAUX.LT.RMAX).AND.(I.GT.0).
     &           AND.(J.GT.0)) THEN
              NBELEM = NBELEM + 1
              IF(I.LT.J) THEN
                MUMPS_PAR%IRN_LOC(NBELEM) = I
                MUMPS_PAR%JCN_LOC(NBELEM) = J
              ELSE
                MUMPS_PAR%IRN_LOC(NBELEM) = J
                MUMPS_PAR%JCN_LOC(NBELEM) = I
              ENDIF
              MUMPS_PAR%A_LOC(NBELEM) = XA(K)
            ELSE
              NAUX=NAUX+1
            ENDIF
          ENDDO
          RAUX=100.D0*NAUX/(1.D0*NSEGB)
          WRITE(LU,*)'*************************************************'
          WRITE(LU,*)KNOM//'MATRIX nz_loc: ',MUMPS_PAR%NZ_LOC
          WRITE(LU,*)KNOM//'MATRIX filtering 2: ',raux,' %'
          WRITE(LU,*)'*************************************************'
        ELSE
          DO K = 1,NSEGB
            I = TEMP3(GLOSEG(K,1))
            J = TEMP3(GLOSEG(K,2))
            NBELEM = NBELEM + 1
            IF(I.LT.J) THEN
              MUMPS_PAR%IRN_LOC(NBELEM) = I
              MUMPS_PAR%JCN_LOC(NBELEM) = J
            ELSE
              MUMPS_PAR%IRN_LOC(NBELEM) = J
              MUMPS_PAR%JCN_LOC(NBELEM) = I
            ENDIF
            MUMPS_PAR%A_LOC(NBELEM) = XA(K)
          ENDDO
        ENDIF
      ELSE
        IF (LTRI) THEN
          NAUX=0
          DO K = 1,NSEGB
            RAUX = ABS(XA(K))
            I = TEMP3(GLOSEG(K,1))
            J = TEMP3(GLOSEG(K,2))
            IF ((RAUX.GT.RMIN).AND.(RAUX.LT.RMAX).AND.(I.GT.0).
     &           AND.(J.GT.0)) THEN
              NBELEM = NBELEM + 1
              MUMPS_PAR%A_LOC(NBELEM) = XA(K)
            ELSE
              NAUX=NAUX+1
            ENDIF
          ENDDO
          DO K = 1,NSEGB
            RAUX = ABS(XA(K+NSEGB))
            I = TEMP3(GLOSEG(K,2))
            J = TEMP3(GLOSEG(K,1))
            IF ((RAUX.GT.RMIN).AND.(RAUX.LT.RMAX).AND.(I.GT.0).
     &           AND.(J.GT.0)) THEN
              NBELEM = NBELEM + 1
              MUMPS_PAR%IRN_LOC(NBELEM) = I
              MUMPS_PAR%JCN_LOC(NBELEM) = J
              MUMPS_PAR%A_LOC(NBELEM) = XA(K+NSEGB)
            ELSE
              NAUX=NAUX+1
            ENDIF
          ENDDO
          RAUX=100.D0*NAUX/(2.D0*NSEGB)
          WRITE(LU,*)'*************************************************'
          WRITE(LU,*)KNOM//'MATRIX nz_loc: ',MUMPS_PAR%NZ_LOC
          WRITE(LU,*)KNOM//'MATRIX filtering 2: ',raux,' %'
          WRITE(LU,*)'*************************************************'
        ELSE
          DO K = 1,NSEGB
            I = TEMP3(GLOSEG(K,1))
            J = TEMP3(GLOSEG(K,2))
            NBELEM = NBELEM + 1
            MUMPS_PAR%IRN_LOC(NBELEM) = I
            MUMPS_PAR%JCN_LOC(NBELEM) = J
            MUMPS_PAR%A_LOC(NBELEM) = XA(K)
          ENDDO
          DO K = 1,NSEGB
            I = TEMP3(GLOSEG(K,2))
            J = TEMP3(GLOSEG(K,1))
            NBELEM = NBELEM + 1
            MUMPS_PAR%IRN_LOC(NBELEM) = I
            MUMPS_PAR%JCN_LOC(NBELEM) = J
            MUMPS_PAR%A_LOC(NBELEM) = XA(K+NSEGB)
          ENDDO
        ENDIF
      ENDIF
!
!     -----------
!     RESOLUTION
!     -----------
!

      MUMPS_PAR%JOB = 1
      CALL DMUMPS(MUMPS_PAR)
      CALL CHECK_MUMPS

      MUMPS_PAR%JOB = 2
      CALL DMUMPS(MUMPS_PAR)
      CALL CHECK_MUMPS

      MUMPS_PAR%JOB = 3
      CALL DMUMPS(MUMPS_PAR)
      CALL CHECK_MUMPS
!
!
      TEMP1(:)=0.0
      IF(MUMPS_PAR%MYID.EQ. 0 ) THEN
        DO K = 1,MUMPS_PAR%N
          TEMP1(K)=MUMPS_PAR%RHS(K)
        END DO
      END IF
      TEMP2(:)=0.0
!
!! COMPAD-DCO-MPICHECK  BEGIN  JR2016
#if defined COMPAD
      WRITE(LU,*) '(AD) COMPAD :: SOLVE_MUMPS_PAR.F: DIRECT CALL OF ',
     &     'MPI_BCAST NOT AD-READY.'
      WRITE(LU,*) '  PLEASE CONTACT JR @ ADJOINTWARE'
      CALL PLANTE(1)
      STOP
#endif
!! COMPAD-DCO-MPICHECK  END  JR2016
      CALL MPI_BCAST(TEMP1,MUMPS_PAR%N,MPI_DOUBLE_PRECISION,
     &               0,COMM,IERR)
      CALL MPI_BARRIER(COMM,IERR)
      DO  K = 1,NPOIN
        I=TEMP3(K)
        XINC(K)=TEMP1(I)
      ENDDO

      CALL MPI_BARRIER(COMM,IERR)
!
!     Killing the current instance


      RETURN
2001  FORMAT(1X,'SOLVE_MUMPS: ERROR DURING SOLVE: '
     &     ,/,1X,'ERROR CODE INFO(1): ',1I6)
#else
      WRITE(LU,2019)
2019  FORMAT(1X,'MUMPS_PAR NOT INSTALLED IN THIS SYSTEM',/,1X,
     &     'CHOOSE OTHER METHOD ',///)
      CALL PLANTE(1)
      STOP
!
#endif
!
      END SUBROUTINE SOLVE_MUMPS_4

!**********************************************************************

!                     **************************
                      SUBROUTINE MUMPS_SETTINGS
!                     **************************
!
     &()

! constantes
      RMIN=1.D-100
      RMAX=1.D+100
! temporary parameters
      INIV=1 ! verbose mode=2, standard mode=1
      INPREC=8 ! 8, 9, 10... or <0
      EPSBLR=1.D-9 ! between d-6 and d-15
!
      KNOM='<solve_mumps_par>'
      KNOM=TRIM(ADJUSTL(KNOM))
      KSTRATEGY='user' ! user, vitesse, memoire, robustesse, precision
!
      KACCE='FR' ! 'FR', 'FR+', 'LR+'
      KPRE='AUTO' ! 'AUTO' ou 'SANS' ou 'ONCE'
      KRENUM='AUTO' ! 'AUTO'/'AMD'/'AMF'/'SCOTCH'/'PTSCOTCH'/'PORD'&
     &             ! 'METIS'/'PARMETIS'/'QAMD'
      KMEM = 'IC' ! 'IC'/'OOC'
      KPOST = 'AUTO' ! 'AUTO' ou 'MINI' ou 'SANS' ou 'FORCE'
!
      LAUTOCORREC=.TRUE.   ! .false. less user-friendly
      LPIVOTSTAT  =.FALSE. ! .true. less robust but quicker
      LTRI=.TRUE.      ! .true. filtering of tiny or huge matrix terms
!
! utils/bief PARAMETRIZATION
      LDEFAULT=.TRUE.
      IF (LDEFAULT) THEN
        INPREC=8
        LPIVOTSTAT=.FALSE.
        LTRI=.FALSE.
        KPRE='ONCE'!'AUTO'
        KRENUM='AUTO'
        KMEM='IC'
        KACCE='FR'
      ENDIF

      
!MUMPS PARAMETRIZATION
!-- VERBOSE MODE
      IF (INIV.EQ.1) THEN
        MUMPS_PAR%ICNTL(1)=LU
        MUMPS_PAR%ICNTL(2)=0
        MUMPS_PAR%ICNTL(3)=0
        MUMPS_PAR%ICNTL(4)=1
      ELSE
        MUMPS_PAR%ICNTL(1)=LU
        MUMPS_PAR%ICNTL(2)=LU
        MUMPS_PAR%ICNTL(3)=LU
        MUMPS_PAR%ICNTL(4)=2
      ENDIF
!-- FRAMEWORK OF MUMPS COMPUTATION
      MUMPS_PAR%ICNTL(5)=0  ! Input matrix format
      MUMPS_PAR%ICNTL(9)=1  ! AX=b
      MUMPS_PAR%ICNTL(18)=3 ! Distributed MPI mode
!-- PRETREATEMENTS
      IF (KPRE(1:4).EQ.'AUTO') THEN
        MUMPS_PAR%ICNTL(6)=7
        MUMPS_PAR%ICNTL(8)=77
        MUMPS_PAR%ICNTL(12)=0
      ELSE IF (KPRE(1:4).EQ.'SANS') THEN
        MUMPS_PAR%ICNTL(6)=0
        MUMPS_PAR%ICNTL(8)=0
        MUMPS_PAR%ICNTL(12)=1
      ELSE IF (KPRE(1:4).EQ.'ONCE') THEN
        MUMPS_PAR%ICNTL(6)=1
        MUMPS_PAR%ICNTL(8)=3 ! option s are 1 3 4 7 8 ; 1 and 3 seemed fastes (test on 32 cpu)
      ELSE
        WRITE(LU,*)'***************************************************'
        WRITE(LU,*)KNOM//' *** Syntax Error ****, Mauvaise option kpre'
        WRITE(LU,*)'***************************************************'
        CALL PLANTE(1)
        STOP
      ENDIF
! -- BLR COMPRESSIONS
      SELECT CASE(KACCE)
      CASE('FR')
        MUMPS_PAR%ICNTL(35)=0
      CASE('FR+')
        MUMPS_PAR%KEEP(370)=1
        MUMPS_PAR%KEEP(371)=1
        MUMPS_PAR%ICNTL(35)=0
      CASE('LR')
        MUMPS_PAR%ICNTL(35)=2
        MUMPS_PAR%ICNTL(36)=0
        MUMPS_PAR%ICNTL(37)=0
        MUMPS_PAR%CNTL(7)=EPSBLR
      CASE('LR+')
        MUMPS_PAR%KEEP(370)=1
        MUMPS_PAR%KEEP(371)=1
        MUMPS_PAR%ICNTL(35)=2
        MUMPS_PAR%ICNTL(36)=0
        MUMPS_PAR%ICNTL(37)=0
        MUMPS_PAR%CNTL(7)=EPSBLR
      CASE DEFAULT
        WRITE(LU,*)'***************************************************'
        WRITE(LU,*)KNOM//' ** Syntax Error ***, Mauvaise option kacce'
        WRITE(LU,*)'***************************************************'
        CALL PLANTE(1)
        STOP
      END SELECT
! -- ORDERING
      SELECT CASE(KRENUM)
      CASE('AUTO')
        MUMPS_PAR%ICNTL(7)=7
        MUMPS_PAR%ICNTL(28)=1
        MUMPS_PAR%ICNTL(29)=0
      CASE('AMD')
        MUMPS_PAR%ICNTL(7)=0
        MUMPS_PAR%ICNTL(28)=1
        MUMPS_PAR%ICNTL(29)=0
      CASE('AMF')
        MUMPS_PAR%ICNTL(7)=2
        MUMPS_PAR%ICNTL(28)=1
        MUMPS_PAR%ICNTL(29)=0
      CASE('SCOTCH')
        MUMPS_PAR%ICNTL(7)=3
        MUMPS_PAR%ICNTL(28)=1
        MUMPS_PAR%ICNTL(29)=0
      CASE('PTSCOTCH')
        MUMPS_PAR%ICNTL(7)=3
        MUMPS_PAR%ICNTL(28)=2
        MUMPS_PAR%ICNTL(29)=1
      CASE('PORD')
        MUMPS_PAR%ICNTL(7)=4
        MUMPS_PAR%ICNTL(28)=1
        MUMPS_PAR%ICNTL(29)=0
      CASE('METIS')
        MUMPS_PAR%ICNTL(7)=5
        MUMPS_PAR%ICNTL(28)=1
        MUMPS_PAR%ICNTL(29)=0
      CASE('PARMETIS')
        MUMPS_PAR%ICNTL(7)=5
        MUMPS_PAR%ICNTL(28)=2
        MUMPS_PAR%ICNTL(29)=2
      CASE('QAMD')
        MUMPS_PAR%ICNTL(7)=6
        MUMPS_PAR%ICNTL(28)=1
        MUMPS_PAR%ICNTL(29)=0
      CASE DEFAULT
        WRITE(LU,*)'***************************************************'
        WRITE(LU,*)KNOM//' ** Syntax Error ***, Mauvaise option krenum'
        WRITE(LU,*)'***************************************************'
        CALL PLANTE(1)
        STOP
      END SELECT
! -- NULL PIVOT DETECTION
      MUMPS_PAR%ICNTL(25)=0
      IF (INPREC .GE. 0) THEN
        MUMPS_PAR%ICNTL(13)=1
        MUMPS_PAR%ICNTL(24)=1
        MUMPS_PAR%CNTL(3)=-10.D0**(-INPREC)
        MUMPS_PAR%CNTL(5)=1.D+6
      ELSE
        MUMPS_PAR%ICNTL(13)=0
        MUMPS_PAR%ICNTL(24)=0
        MUMPS_PAR%CNTL(3)=0.D0
        MUMPS_PAR%CNTL(5)=0.D0
      ENDIF
! -- PIVOT MANAGEMENT
      IF (LPIVOTSTAT) THEN
        MUMPS_PAR%CNTL(1)=-1.D0
      ENDIF
! -- MEMORY MANAGEMENT
      MUMPS_PAR%ICNTL(14)=50
      IF (KMEM(1:2).EQ.'IC') THEN
        MUMPS_PAR%ICNTL(22)=0
        MUMPS_PAR%ICNTL(23)=0
      ELSE IF (KMEM(1:3).EQ.'OOC') THEN
        MUMPS_PAR%ICNTL(22)=1
        MUMPS_PAR%ICNTL(23)=0
        MUMPS_PAR%OOC_TMPDIR='.'
      ELSE
        WRITE(LU,*)'***************************************************'
        WRITE(LU,*)KNOM//' *** Syntax Error ***, Mauvaise option kmem'
        WRITE(LU,*)'***************************************************'
        CALL PLANTE(1)
        STOP
      ENDIF
! -- POSTTREATMENT
      SELECT CASE(KPOST)
      CASE('AUTO')
        MUMPS_PAR%CNTL(2)=1.D-14
        MUMPS_PAR%ICNTL(10)=4
        MUMPS_PAR%ICNTL(11)=2
      CASE('SANS')
        MUMPS_PAR%CNTL(2)=0.D0
        MUMPS_PAR%ICNTL(10)=0
        MUMPS_PAR%ICNTL(11)=0
      CASE('MINI')
        MUMPS_PAR%CNTL(2)=0.D0
        MUMPS_PAR%ICNTL(10)=-2
        MUMPS_PAR%ICNTL(11)=0
      CASE('FORCE')
        MUMPS_PAR%CNTL(2)=1.D-50
        MUMPS_PAR%ICNTL(10)=10
        MUMPS_PAR%ICNTL(11)=1
      CASE DEFAULT
        WRITE(LU,*)'***************************************************'
        WRITE(LU,*)KNOM//' *** Syntax Error ****, Mauvaise option kpost'
        WRITE(LU,*)'***************************************************'
        CALL PLANTE(1)
        STOP
      END SELECT
      
      END SUBROUTINE MUMPS_SETTINGS

!**********************************************************************

!                     **************************
                      SUBROUTINE CHECK_MUMPS
!                     **************************
!
     &()
!
!***********************************************************************
!  BIEF VERSION 7.1
!***********************************************************************
!
!brief    CHECKS RESULTS FROM MUMPS
!+
!
!history
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| NPOIN          |-->| NUMBER OF POINTS IN THE PROCESSOR.
!| ...            |-->| ...
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!

       IF(MUMPS_PAR%MYID.EQ. 0 ) THEN
!       An error occured...
        IF(MUMPS_PAR%INFO(1).LT.0) THEN
          WRITE(LU,2001) MUMPS_PAR%INFO(1)
          CALL PLANTE(1)
          STOP
        ENDIF
       ENDIF
       
2001  FORMAT(1X,'SOLVE_MUMPS: ERROR DURING SOLVE: '
     &     ,/,1X,'ERROR CODE INFO(1): ',1I6)

!
      END SUBROUTINE CHECK_MUMPS

!**********************************************************************

!                     **************************
                      SUBROUTINE SOLVE_MUMPS_1
!                     **************************
!
     &(NPOIN,NSEGB,GLOSEG,MAXSEG,DA,XA,XINC,RHS,TYPEXT,KNOLG,
     & NPOIN_TOT)
!
!***********************************************************************
!  BIEF VERSION 7.1
!***********************************************************************
!
!brief    PARALLEL DIRECT SYSTEM SOLUTION
!+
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
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)             :: NPOIN,NSEGB,MAXSEG,NPOIN_TOT
      INTEGER, INTENT(IN)             :: GLOSEG(MAXSEG,2)
      DOUBLE PRECISION, INTENT(IN)    :: XA(*),RHS(NPOIN),DA(NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: XINC(NPOIN)
      CHARACTER(LEN=1), INTENT(IN)    :: TYPEXT
      INTEGER, INTENT(IN)             :: KNOLG(*)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
#if defined HAVE_MUMPS
!
      INTEGER I,J,K,ERR,NBELEM,IERR, IAUX, KTRI, IPROC

!      CALL MUMPS_TIMING(.TRUE.,'INIT')

      IF(TYPEXT.EQ.'S') THEN
        MUMPS_PAR%SYM = 2
      ELSE
        MUMPS_PAR%SYM = 0
      ENDIF
!
!     SIZE OF THE MATRIX

      IF (LTRI) THEN
         WRITE (LU,*) 'CASE NOT FORESEEN. LTRI ONLY FOR BLOCK MATRIX'
         CALL PLANTE(1)
      ENDIF

      MUMPS_PAR%IRN_LOC(:)=0
      MUMPS_PAR%JCN_LOC(:)=0
      MUMPS_PAR%A_LOC(:)=0.0
      IF (IPID.EQ.0) THEN
          MUMPS_PAR%RHS(:)=0.0
      ENDIF
!
      DO K = 1,NPOIN
          MUMPS_PAR%IRN_LOC(K) = KNOLG(K)
          MUMPS_PAR%JCN_LOC(K) = KNOLG(K)
          MUMPS_PAR%A_LOC(K) = DA(K)
      ENDDO

!RHS (DISTRIBUTED)
        MUMPS_PAR%NRHS=1
        MUMPS_PAR%ICNTL(20)=10
!10 : fill IRHS loc to minimize internal communicatons of right-hand side data during the
!solve phase.
!11 : fill IRHS loc to match the distribution of the solution (imposed by MUMPS), in case of
!distributed solution (ICNTL(21)=1).
        MUMPS_PAR%NLOC_RHS = NPOIN
        MUMPS_PAR%LRHS_LOC = NPOIN
        DO I=1,NPOIN
            MUMPS_PAR%IRHS_LOC(I) = KNOLG(I)
            MUMPS_PAR%RHS_LOC(I)  = RHS(I)
        ENDDO
      !EXTRA DIAGONAL OF THE MATRIX
      NBELEM = NPOIN
      IF (TYPEXT.EQ.'S') THEN
         WRITE (LU,*) 'STILL TODO'
         CALL PLANTE(1)
      ELSE
         DO K = 1,NSEGB
           I = KNOLG(GLOSEG(K,1))
           J = KNOLG(GLOSEG(K,2))
           NBELEM = NBELEM + 1
           MUMPS_PAR%IRN_LOC(NBELEM) = I
           MUMPS_PAR%JCN_LOC(NBELEM) = J
           MUMPS_PAR%A_LOC(NBELEM) = XA(K)
         ENDDO
         DO K = 1,NSEGB
           I = KNOLG(GLOSEG(K,2))
           J = KNOLG(GLOSEG(K,1))
           NBELEM = NBELEM + 1
           MUMPS_PAR%IRN_LOC(NBELEM) = I
           MUMPS_PAR%JCN_LOC(NBELEM) = J
           MUMPS_PAR%A_LOC(NBELEM) = XA(K+NSEGB)
         ENDDO
      ENDIF
      
!
!     -----------
!     RESOLUTION
!     -----------
!

!      CALL MUMPS_TIMING(.FALSE.,'INIT')
      
      IF (FIRST_CALL) THEN
        FIRST_CALL = .FALSE.
  !      CALL MUMPS_TIMING(.TRUE.,'ANALYSIS')
        MUMPS_PAR%JOB = 1
        CALL DMUMPS(MUMPS_PAR)
        CALL CHECK_MUMPS
  !      CALL MUMPS_TIMING(.FALSE.,'ANALYSIS')
      ENDIF

!      CALL MUMPS_TIMING(.TRUE.,'FACTORISATION')
      MUMPS_PAR%JOB = 2
      CALL DMUMPS(MUMPS_PAR)
      CALL CHECK_MUMPS
!      CALL MUMPS_TIMING(.FALSE.,'FACTORISATION')
!      CALL MUMPS_TIMING(.TRUE.,'SOLVE')


      MUMPS_PAR%JOB = 3
      CALL DMUMPS(MUMPS_PAR)
      CALL CHECK_MUMPS
!      CALL MUMPS_TIMING(.FALSE.,'SOLVE')
!      CALL MUMPS_TIMING(.TRUE.,'POST')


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



!REORDER SOLUTION ()SUCH THAT THEY ARE ON THE RIGHT PLACE FOR A SCATTER)
      K = 0
      IF (IPID.EQ.0) THEN
        DO IPROC=1,NCSIZE
           DO I=1,NPOIN_ALL(IPROC)
              K=K+1
              TEMP1(K) = MUMPS_PAR%RHS(ALL_KNOLG(IPROC)%I(I))
           ENDDO
        ENDDO
      ENDIF

      CALL MPI_SCATTERV(
     &           TEMP1,NPOIN_ALL,DISPLS,MPI_DOUBLE_PRECISION,
     &           XINC,NPOIN,MPI_DOUBLE_PRECISION,0,COMM,IERR)
      CALL MPI_BARRIER(COMM,IERR)

!      CALL MUMPS_TIMING(.FALSE.,'POST')


#else
      WRITE(LU,2019)
2019  FORMAT(1X,'MUMPS_PAR NOT INSTALLED IN THIS SYSTEM',/,1X,
     &     'CHOOSE OTHER METHOD ',///)
      CALL PLANTE(1)
      STOP
!
#endif
!
      END SUBROUTINE SOLVE_MUMPS_1

!**********************************************************************

      SUBROUTINE MUMPS_TIMING(START,STEP_NAME)
      ! TIME MUMPS
      ! NOTE: CURRENTLY NOT USED


      CHARACTER(LEN=*), INTENT(IN):: STEP_NAME
      LOGICAL , INTENT(IN) :: START

!----------------------------------------------------------------
      !
      INTEGER , SAVE :: IETDEB,  IETRAT, IETMAX

!----------------------------------------------------------------
      IF (START) THEN
         CALL SYSTEM_CLOCK(IETDEB, IETRAT, IETMAX)
      ELSE
        CALL SYSTEM_CLOCK(IETFIN)
        RETFIN=REAL(IETFIN-IETDEB)/REAL(IETRAT)
        RETTOTAL=RETFIN
        WRITE(LU,*)'ELAPSED TIME MUMPS', STEP_NAME,RETFIN
      ENDIF

      END SUBROUTINE MUMPS_TIMING

!----------------------------------------------------------------



      END MODULE SOLVE_MUMPS_PAR