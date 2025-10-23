!> @brief EXTRUDES THE 2D MASK ON THE VERTICAL FOR LATERAL
!!        BOUNDARIES.
!!
!! @param[in,out] MASKBR 3D MASK ON LATERAL BOUNDARIES
!! @param[in]     MASK   2D MASK
!! @param[in]     NETAGE NUMBER OF PLANES - 1
!! @param[in]     NELEB  NUMBER OF BOUNDARY ELEMENTS
      SUBROUTINE EXTMSK
     &(MASKBR,MASK,NETAGE,NELEB)
!
      USE BIEF
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)           :: NETAGE,NELEB
      DOUBLE PRECISION, INTENT(IN)  :: MASK(*)
      TYPE(BIEF_OBJ), INTENT(INOUT) :: MASKBR
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IETAGE,IELEB
!
!=======================================================================
!
!=======================================================================
!
      IF(MASKBR%ELM.EQ.70) THEN
!
!       QUADRILATERAL ON THE LATERAL BOUNDARIES
!
        DO IELEB = 1,NELEB
          DO IETAGE = 1,NETAGE
            MASKBR%R((IETAGE-1)*NELEB+IELEB)=MASK(IELEB)
          ENDDO
        ENDDO
!
      ELSEIF(MASKBR%ELM.EQ.60) THEN
!
!       TRIANGLES ON THE LATERAL BOUNDARIES
!
        DO IELEB = 1,NELEB
          DO IETAGE = 1,NETAGE
            MASKBR%R((IETAGE-1)*2*NELEB+IELEB      )=MASK(IELEB)
            MASKBR%R((IETAGE-1)*2*NELEB+IELEB+NELEB)=MASK(IELEB)
          ENDDO
        ENDDO
!
      ELSE
!
        WRITE(LU,*) 'UNKNOWN ELEMENT FOR MASKBR IN EXTMSK'
        CALL PLANTE(1)
        STOP
!
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
