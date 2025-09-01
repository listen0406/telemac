!> @brief COMPUTES DETERMINANTS AND SOME OTHER VALUES FOR
!!        ISOPARAMETRIC COORDINATES.
!!
!! @param[out]    SURDET 1.D0/DETERMINANT(TRANSFORMATION)
!! @param[out]    SURFAC AREA OF ELEMENTS
!! @param[in]     XEL    ABSCISSAE OF POINTS IN THE MESH, PER ELEMENT
!! @param[in]     YEL    ORDINATES OF POINTS IN THE MESH, PER ELEMENT
!! @param[in]     NELEM  NUMBER OF ELEMENTS
!! @param[in]     NELMAX MAXIMUM NUMBER OF ELEMENTS
!! @param[in]     IELM   TYPE OF ELEMENT
      SUBROUTINE GEOELT
     &(SURDET,SURFAC,XEL,YEL,NELEM,NELMAX,IELM)
!
      USE BIEF, EX_GEOELT => GEOELT
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)           :: IELM,NELEM,NELMAX
      DOUBLE PRECISION, INTENT(OUT) :: SURDET(NELEM),SURFAC(NELEM)
      DOUBLE PRECISION, INTENT(IN)  :: XEL(NELMAX,*),YEL(NELMAX,*)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IELEM
!
      DOUBLE PRECISION XSOM(4,2)
!
      DOUBLE PRECISION T12,T13,T22,T23,DET
!
!-----------------------------------------------------------------------
!
      CALL SURVOL(SURFAC, XEL,YEL,NELEM,NELMAX,IELM)
!
      IF(IELM.EQ.11) THEN
!
        DO IELEM = 1 , NELEM
!
        XSOM(1,1) = XEL(IELEM,1)
        XSOM(2,1) = XEL(IELEM,2)
        XSOM(3,1) = XEL(IELEM,3)
        XSOM(1,2) = YEL(IELEM,1)
        XSOM(2,2) = YEL(IELEM,2)
        XSOM(3,2) = YEL(IELEM,3)
!
        T12 = - XSOM(1,1) + XSOM(2,1)
        T13 = - XSOM(1,1) + XSOM(3,1)
        T22 = - XSOM(1,2) + XSOM(2,2)
        T23 = - XSOM(1,2) + XSOM(3,2)
!
        DET = T12*T23 - T22*T13
!
        IF(DET.LT.1.D-20) THEN
          WRITE(LU,99) IELEM
99        FORMAT(1X,'GEOELT: ELEMENT ',1I6,' : NEGATIVE DETERMINANT')
          CALL PLANTE(1)
          STOP
        ENDIF
!
        SURDET(IELEM) = 1.D0/DET
!
        ENDDO
!
      ELSE
!
        WRITE(LU,11) IELM
11      FORMAT(1X,'GEOELT: UNKNOWN TYPE OF ELEMENT :',1I6)
        CALL PLANTE(1)
        STOP
!
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
