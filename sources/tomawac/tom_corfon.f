!> @brief MODIFIES THE BOTTOM TOPOGRAPHY.
      SUBROUTINE TOM_CORFON
!
      USE BIEF
      USE DECLARATIONS_TOMAWAC
!
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_TOMAWAC, EX_TOM_CORFON => TOM_CORFON
      IMPLICIT NONE
!
!-----------------------------------------------------------------------
!
!  SMOOTHING(S) OF THE BOTTOM (OPTIONAL)
!
      IF(LISFON.GT.0) THEN
!
        CALL FILTER(SZF,.TRUE.,ST1,ST2,AM1,'MATMAS          ',
     &          1.D0,ST1,ST1,ST1,ST1,ST1,ST1,MESH,.FALSE.,ST1,LISFON)
!
      ENDIF
!
!-----------------------------------------------------------------------
!
      IF(LISFON.EQ.0) THEN
        WRITE(LU,*)
        WRITE(LU,*) 'TOM_CORFON : NO MODIFICATION OF BOTTOM'
        WRITE(LU,*)
      ELSE
        WRITE(LU,*)
        WRITE(LU,*) 'TOM_CORFON : ',LISFON,' BOTTOM SMOOTHINGS'
        WRITE(LU,*)
      ENDIF
      ! USER FUNCTION
      CALL USER_TOM_CORFON
!
!-----------------------------------------------------------------------
!
      RETURN
      END
