!> @brief FREE-MESH METHOD FOR DIFFRACTION COMPUTATION
!!        CALCULATES FIRST AND SECOND DERIVATIVE OF
!!        VARIABLE FFD
!!
!! @param[in]     NEIGB    NEIGHBOUR POINTS FOR MESHFREE METHOD
!! @param[in]     NB_CLOSE ARRAY USED IN THE MESHFREE TECHNIQUE
!! @param[in]     RX       ARRAY USED IN THE MESHFREE TECHNIQUE
!! @param[in]     RY       ARRAY USED IN THE MESHFREE TECHNIQUE
!! @param[in]     RXX      ARRAY USED IN THE MESHFREE TECHNIQUE
!! @param[in]     RYY      ARRAY USED IN THE MESHFREE TECHNIQUE
!! @param[in]     NPOIN2   NUMBER OF POINTS IN 2D MESH
!! @param[in]     I        POINT INDEX
!! @param[in]     MAXNSP   CONSTANT FOR MESHFREE TECHNIQUE
!! @param[in]     FFD      INPUT FIELD FUNCTION
!! @param[in,out] FIRDIV1
!! @param[in,out] FIRDIV2
!! @param[in,out] SECDIV1
!! @param[in,out] SECDIV2
!! @param[in,out] SECDIV3
!! @param[in]     FRSTDIV  IF TRUE COMPUTES 1ST DERIVATIVE
!! @param[in]     SCNDDIV  IF TRUE COMPUTES 2ND DERIVATIVE
      SUBROUTINE RPI_INTR
     &(NEIGB  , NB_CLOSE, RX  , RY      , RXX     , RYY ,
     & NPOIN2 , I       , MAXNSP  , FFD , FIRDIV1 , FIRDIV2 ,
     & SECDIV1, SECDIV2 , SECDIV3, FRSTDIV , SCNDDIV)
!
      USE DECLARATIONS_TOMAWAC, ONLY : DEJA_RPI_INTR, WU_OM_RPI
      USE INTERFACE_TOMAWAC, EX_RPI_INTR => RPI_INTR
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NPOIN2, MAXNSP,I
      INTEGER, INTENT(IN) :: NEIGB(NPOIN2,MAXNSP),NB_CLOSE(NPOIN2)
!
      DOUBLE PRECISION, INTENT(IN)    :: RX(MAXNSP),RY(MAXNSP)
      DOUBLE PRECISION, INTENT(IN)    :: RXX(MAXNSP),RYY(MAXNSP)
      DOUBLE PRECISION, INTENT(INOUT) :: SECDIV1,SECDIV2,SECDIV3
      DOUBLE PRECISION, INTENT(INOUT) :: FIRDIV1,FIRDIV2
      DOUBLE PRECISION, INTENT(IN)    :: FFD(NPOIN2)
!
      LOGICAL, INTENT(IN)             :: FRSTDIV,SCNDDIV
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IPOIN,IP1

      DOUBLE PRECISION WZX1,WZY1,WZX2,WZY2
!
!-----------------------------------------------------------------------
!
      IF(.NOT.DEJA_RPI_INTR) THEN
        ALLOCATE(WU_OM_RPI(MAXNSP))
        DEJA_RPI_INTR=.TRUE.
      ENDIF
!
!     FFD the field function where data are coming from.
!
      DO IP1 =1,NB_CLOSE(I)
        IPOIN=NEIGB(I,IP1)
        WU_OM_RPI(IP1)=FFD(IPOIN)
      ENDDO
!
!     Calculate derivatives in IPOIN
!     TODO: never used still usefull ?
!
      IF(FRSTDIV) THEN
        WZX1=0.D0
        WZY1=0.D0
        DO IP1 =1,NB_CLOSE(I)
          WZX1=WZX1+RX(IP1)*WU_OM_RPI(IP1)
          WZY1=WZY1+RY(IP1)*WU_OM_RPI(IP1)
        ENDDO
        FIRDIV1=WZX1
        FIRDIV2=WZY1
      ENDIF
!
!     SECOND DERIVATIVES
!
      IF(SCNDDIV) THEN
        WZX2=0.D0
        WZY2=0.D0
        DO IP1 =1,NB_CLOSE(I)
          WZX2=WZX2+RXX(IP1)*WU_OM_RPI(IP1)
          WZY2=WZY2+RYY(IP1)*WU_OM_RPI(IP1)
        ENDDO
        SECDIV1=WZX2
        SECDIV2=WZY2
!       NOTE JMH : The only value really used
        SECDIV3= WZX2+WZY2
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
