!> @brief Writes the boundary information into the mesh file
!!
!! @param[in]     FFORMAT      FORMAT OF THE FILE
!! @param[in]     FID          FILE DESCRIPTOR
!! @param[in]     TYPE_BND_ELT TYPE OF THE BOUNDARY ELEMENTS
!! @param[in]     NELEBD       NUMBER OF BOUNDARY ELEMENTS
!! @param[in]     NDP          NUMBER OF POINTS PER BOUNDARY ELEMENT
!! @param[in]     IKLE         CONNECTIVITY ARRAY FOR THE BOUNDARY ELEMENTS
!! @param[in]     NPTFR        NUMBER OF BOUNDARY POINTS
!! @param[in]     LIHBOR       TYPE OF BOUNDARY CONDITIONS ON DEPTH
!! @param[in]     LIUBOR       TYPE OF BOUNDARY CONDITIONS ON U
!! @param[in]     LIVBOR       TYPE OF BOUNDARY CONDITIONS ON V
!! @param[in]     HBOR         PRESCRIBED BOUNDARY CONDITION ON DEPTH
!! @param[in]     UBOR         PRESCRIBED BOUNDARY CONDITION ON VELOCITY U
!! @param[in]     VBOR         PRESCRIBED BOUNDARY CONDITION ON VELOCITY V
!! @param[in]     CHBORD       FRICTION COEFFICIENT AT BOUNDARY
!! @param[in]     LITBOR       PHYSICAL BOUNDARY CONDITIONS FOR TRACERS
!! @param[in]     TBOR         PRESCRIBED BOUNDARY CONDITION ON TRACER
!! @param[in]     ATBOR        THERMAL EXCHANGE COEFFICIENT
!! @param[in]     BTBOR        THERMAL EXCHANGE COEFFICIENT
!! @param[in]     COLOR        Boundary color of the boundary element
!! @param[out]    IERR         0 IF NO ERROR DURING THE EXECUTION
      SUBROUTINE SET_BND
     &(FFORMAT,FID,TYPE_BND_ELT,NELEBD,NDP,IKLE,NPTFR,LIHBOR,LIUBOR,
     & LIVBOR,HBOR,UBOR,VBOR,CHBORD,
     & LITBOR,TBOR,ATBOR,BTBOR,COLOR,IERR)
!
      USE UTILS_SERAFIN
      USE UTILS_MED
      USE UTILS_CGNS
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      CHARACTER(LEN=8), INTENT(IN)  :: FFORMAT
      INTEGER,          INTENT(IN)  :: FID
      INTEGER,          INTENT(IN)  :: TYPE_BND_ELT
      INTEGER,          INTENT(IN)  :: NELEBD
      INTEGER,          INTENT(IN)  :: NDP
      INTEGER,          INTENT(IN)  :: IKLE(NELEBD*NDP)
      INTEGER,          INTENT(IN)  :: NPTFR
      INTEGER,          INTENT(IN)  :: LIUBOR(NPTFR),LIVBOR(NPTFR)
      INTEGER,          INTENT(IN)  :: LIHBOR(NPTFR),LITBOR(NPTFR)
      DOUBLE PRECISION, INTENT(IN)  :: UBOR(NPTFR),VBOR(NPTFR)
      DOUBLE PRECISION, INTENT(IN)  :: HBOR(NPTFR),CHBORD(NPTFR)
      DOUBLE PRECISION, INTENT(IN)  :: TBOR(NPTFR),ATBOR(NPTFR)
      DOUBLE PRECISION, INTENT(IN)  :: BTBOR(NPTFR)
      INTEGER,          INTENT(IN)  :: COLOR(NPTFR)
      INTEGER,          INTENT(OUT) :: IERR
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      SELECT CASE (FFORMAT(1:7))
        CASE ('SERAFIN')
          CALL SET_BND_SRF(FID,TYPE_BND_ELT,NELEBD,NDP,IKLE,
     &                     LIHBOR,LIUBOR,
     &                     LIVBOR,HBOR,UBOR,VBOR,CHBORD,
     &                     LITBOR,TBOR,ATBOR,BTBOR,COLOR,IERR)
        CASE ('MED    ')
          CALL SET_BND_MED(FID,TYPE_BND_ELT,NELEBD,NDP,IKLE,NPTFR,
     &                     LIHBOR,LIUBOR,LIVBOR,LITBOR,IERR)
        CASE ('CGNS')
          CALL SET_BND_CGNS(FID,TYPE_BND_ELT,NELEBD,NDP,IKLE,
     &                     LIHBOR,LIUBOR,
     &                     LIVBOR,HBOR,UBOR,VBOR,CHBORD,
     &                     LITBOR,TBOR,ATBOR,BTBOR,IERR)
        CASE DEFAULT
          IERR = HERMES_UNKNOWN_FILE_FORMAT_ERR
          WRITE(ERROR_MESSAGE,*)
     &         'GET_SET_BND: BAD FILE FORMAT: ',FFORMAT
          RETURN
      END SELECT
!
!-----------------------------------------------------------------------
!
      RETURN
      END
