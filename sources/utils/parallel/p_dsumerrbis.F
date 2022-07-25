!                   ********************************
                    DOUBLE PRECISION FUNCTION P_DSUMERRBIS
!                   ********************************
!
     &(PAIRBIS)
!
!***********************************************************************
! PARALLEL   V7P3                                  24/02/2016
!***********************************************************************
!
!brief    SUM OF VALUES FROM ALL THE PROCESSORS.
!
!history  RAINER JOHANNI (SGI MUNICH)
!+        **/10/1999
!+
!+   ADAPTED FOR MPI
!
!history  R.NHEILI (Univerte de Perpignan, DALI)
!+        24/02/2016
!+        V7P3
!
!history  J-M HERVOUET (LNHE)
!+        23/06/2008
!+        V5P9
!+
!
!history  N.DURAND (HRW), S.E.BOURBAN (HRW)
!+        13/07/2010
!+        V6P0
!+   Translation of French comments within the FORTRAN sources into
!+   English comments
!
!history  N.DURAND (HRW), S.E.BOURBAN (HRW)
!+        21/08/2010
!+        V6P0
!+   Creation of DOXYGEN tags for automated documentation and
!+   cross-referencing of the FORTRAN sources
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| MYPART         |-->| SEND BUFFER
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_PARALLEL
      USE DECLARATIONS_SPECIAL
      USE LIBEFT
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(IN) :: PAIRBIS(2)
      DOUBLE PRECISION             :: RES(2)
      EXTERNAL F_SUMCOMP
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
#if defined HAVE_MPI
      INTEGER IER,NUM_PROCS, MPI_SUMCOMP
!
!-----------------------------------------------------------------------
!
#  ifdef COMPAD
!    N'a pas été traité car apparemment on n'y rentre jamais
      P_DSUM=0.D0
      CALL AMPI_ALLREDUCE(MYPART,P_DSUM,1,AMPI_TYPE,
     &                    AMPI_OP_SUM,COMM,IER)
#  else
      CALL MPI_COMM_SIZE (MPI_COMM_WORLD, NUM_PROCS, IER)

      CALL MPI_OP_CREATE(F_SUMCOMP, .TRUE., MPI_SUMCOMP, IER)
      CALL MPI_ALLREDUCE(PAIRBIS,RES, 2,MPI_DOUBLE_PRECISION, 
     &                   MPI_SUMCOMP, MPI_COMM_WORLD, IER)
      P_DSUMERRBIS = RES(1)+RES(2)

#  endif
!
      IF(IER.NE.0) THEN
        WRITE(LU,*) 'P_DSUM: ERROR IN MPI_ALLREDUCE'
        WRITE(LU,*) 'MPI ERROR: ',IER
        CALL PLANTE(1)
        STOP
      ENDIF
      RETURN
#else
!     On ne rentre pas ici
      WRITE(LU,*) 'CALL OF P_DSUM IN ITS VOID VERSION'
!
      P_DSUMERRBIS=PAIRBIS(1)
!
#endif
!
!-----------------------------------------------------------------------
!
      RETURN
      END

!   Nouvelle opération MPI
      SUBROUTINE F_SUMCOMP(INVEC,INOUTVEC,LEN,TYPE)
            !     Permet d'additionner paire de paires : (value, error)
            !     avec des sommes compensées et de renvoyer : 
            !     (sum_comp_values,errors)
            DOUBLE PRECISION, INTENT(IN)    :: INVEC(LEN)
            DOUBLE PRECISION, INTENT(INOUT) :: INOUTVEC(LEN)
            INTEGER, INTENT(IN)             :: LEN, TYPE
            ! TYPE(MPI_Datatype) :: TYPE
            !
            DOUBLE PRECISION ERR
            !
            ERR = 0.D0
            !
            ! INOUTVEC(1) = INOUTVEC(1) + INVEC(1)
            ! INOUTVEC(2) = (INOUTVEC(2) + INVEC(2))
              CALL twoSum_d(INVEC(1),INOUTVEC(1),INOUTVEC(1),ERR)
              INOUTVEC(2) = ERR + (INOUTVEC(2) + INVEC(2))
            return
      END
