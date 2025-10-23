!> @brief INITIALISES USEFUL ARRAYS.
!!
!! @param[in,out] IBOR1      WORK TABLE
!! @param[in]     IFABOR1    ELEMENTS BEHIND THE EDGES OF A TRIANGLE
!!                           IF NEGATIVE OR ZERO, THE EDGE IS A LIQUID,
!!                           SOLID OR PERIODIC BOUNDARY
!! @param[in]     NELEM2_DIM NUMBER OF ELEMENTS IN 2D
!! @param[in]     PART       FLAG FOR DIRECT COUPLING WITH TELEMAC
      SUBROUTINE INITAB
     &(IBOR1,IFABOR1,NELEM2_DIM,PART)
!
      USE BIEF
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_TOMAWAC
!
      USE INTERFACE_TOMAWAC, EX_INITAB => INITAB
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)    :: PART,NELEM2_DIM
      INTEGER, INTENT(IN)    :: IFABOR1(NELEM2_DIM,3)
      INTEGER, INTENT(INOUT) :: IBOR1(NELEM2_DIM,7)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IDIRE,IPOIN,IELEM2,IFREQ
      DOUBLE PRECISION AUXI
!
!-----------------------------------------------------------------------
!
      DO IDIRE = 1, NDIRE
        COSTET(IDIRE) = COS(TETA(IDIRE))
        SINTET(IDIRE) = SIN(TETA(IDIRE))
      ENDDO
!
      AUXI=(RAISF-1.D0)/2.D0
      DFREQ(1)=AUXI*FREQ(1)
      DFREQ(NF)=AUXI*FREQ(NF-1)
      DO IFREQ = 2,NF-1
        DFREQ(IFREQ) = AUXI*(FREQ(IFREQ)+FREQ(IFREQ-1))
        DO IPOIN=1,NPOIN2
          B(IPOIN+(IFREQ-1)*NPOIN2)=0.D0
        ENDDO
      ENDDO
!
      IF(SPHE) THEN
        DO IPOIN=1,NPOIN2
          COSF(IPOIN)=COS(Y(IPOIN)*DEGRAD)
          TGF(IPOIN)=TAN(Y(IPOIN)*DEGRAD)
        ENDDO
      ENDIF
!
      DO IELEM2=1,NELEM2
        IBOR1(IELEM2,1)=IFABOR1(IELEM2,1)
        IBOR1(IELEM2,2)=IFABOR1(IELEM2,2)
        IBOR1(IELEM2,3)=IFABOR1(IELEM2,3)
        IBOR1(IELEM2,4)=1
        IBOR1(IELEM2,5)=1
        IBOR1(IELEM2,6)=1
        IBOR1(IELEM2,7)=1
      ENDDO
!
!     INITIALISES THE VARIABLE BETABR AND BETAWC
!
      DO IPOIN=1,NPOIN2
        BETABR(IPOIN)=0.D0
        BETAWC(IPOIN)=0.D0
      ENDDO
!
!     INITIALISES THE GRADIENTS OF DEPTH, U AND V
!
!
!     INVERSE OF INTEGRAL OF TEST FUNCTIONS
!
      IF(.NOT.PROINF.OR.COURAN.OR.PART.EQ.WAC_CPL_INIT) THEN
        CALL VECTOR(ST0,'=','MASBAS          ',IELM2,1.D0,MESH%X,
     &              ST1,ST1,ST1,ST1,ST1,MESH,.FALSE.,ST1,
     &              ASSPAR=.TRUE.)
        CALL OV('X=1/Y   ', X=ST0%R, Y=ST0%R, DIM1=NPOIN2)
      ENDIF
!
!     NOW PROJECTED GRADIENTS DIVIDED BY INTEGRALS OF TEST FUNCTIONS
!
      IF(.NOT.PROINF) THEN
        CALL VECTOR(SDZX,'=','GRADF          X',IELM2,1.D0,SDEPTH,
     &              ST0,ST0,ST0,ST0,ST0,MESH,.FALSE.,ST0,
     &              ASSPAR=.TRUE.)
        CALL VECTOR(SDZY,'=','GRADF          Y',IELM2,1.D0,SDEPTH,
     &              ST0,ST0,ST0,ST0,ST0,MESH,.FALSE.,ST0,
     &              ASSPAR=.TRUE.)
        CALL OV('X=XY    ', X=SDZX%R, Y=ST0%R, DIM1=NPOIN2)
        CALL OV('X=XY    ', X=SDZY%R, Y=ST0%R, DIM1=NPOIN2)
      ENDIF
!
      IF(COURAN.OR.PART.EQ.WAC_CPL_INIT) THEN
        CALL VECTOR(SDUX,'=','GRADF          X',IELM2,1.D0,SUC,
     &              ST0,ST0,ST0,ST0,ST0,MESH,.FALSE.,ST0,ASSPAR=.TRUE.)
        CALL VECTOR(SDVX,'=','GRADF          X',IELM2,1.D0,SVC,
     &              ST0,ST0,ST0,ST0,ST0,MESH,.FALSE.,ST0,ASSPAR=.TRUE.)
        CALL VECTOR(SDUY,'=','GRADF          Y',IELM2,1.D0,SUC,
     &              ST0,ST0,ST0,ST0,ST0,MESH,.FALSE.,ST0,ASSPAR=.TRUE.)
        CALL VECTOR(SDVY,'=','GRADF          Y',IELM2,1.D0,SVC,
     &              ST0,ST0,ST0,ST0,ST0,MESH,.FALSE.,ST0,ASSPAR=.TRUE.)
        CALL OV('X=XY    ', X=SDUX%R, Y=ST0%R, DIM1=NPOIN2)
        CALL OV('X=XY    ', X=SDVX%R, Y=ST0%R, DIM1=NPOIN2)
        CALL OV('X=XY    ', X=SDUY%R, Y=ST0%R, DIM1=NPOIN2)
        CALL OV('X=XY    ', X=SDVY%R, Y=ST0%R, DIM1=NPOIN2)
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
