!                   ************************
                    SUBROUTINE FRICTION_GAIA
!                   ************************
!
     &(H,U,V,CF,KFROTGA,FFONGA,CHESTRGA,VCE,GRAV,KARMAN,Temp,MESH,
     &  CODE,CFGA)
!
!***********************************************************************
! TELEMAC2D   V9P0
!***********************************************************************
!
!brief    SETS THE FRICTION COEFFICIENT FOR GAIA.
!code

!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| CF             |<--| ADIMENSIONAL FRICTION COEFFICIENT
!| CFGA           |<--| GAIA ADIMENSIONAL FRICTION COEFFICIENT
!| CHESTRGA       |-->| FRICTION LAW COEFFICIENTS
!| FFONGA         |-->| USER DEFINED INPUT FOR CHESTRGA
!| YAFV           |-->| IF YES FINITE VOLUMES
!| GRAV           |-->| GRAVITY
!| H              |-->| WATER DEPTH
!| KARMAN         |-->| VON KARMAN CONSTANT
!| KFROTGA        |-->| FRICTION LAW ON BOTTOM
!| MESH           |-->| MESH STRUCTURE
!| Temp           |<->| WORK BIEF_OBJ STRUCTURE
!| U              |-->| X-COMPONENT OF VELOCITY
!| V              |-->| Y-COMPONENT OF VELOCITY
!| VCE            |-->| WATER VISCOSITY
!| CODE           |-->| CALLED PROGRAM IN COUPLING
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!
      USE BIEF
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER,           INTENT(INOUT):: KFROTGA
      DOUBLE PRECISION,  INTENT(IN)   :: GRAV,KARMAN,VCE,FFONGA
      TYPE(BIEF_OBJ),    INTENT(INOUT):: Temp,CHESTRGA,CFGA,CF
      TYPE(BIEF_OBJ),    INTENT(IN)   :: H,U,V
      TYPE(BIEF_MESH),   INTENT(INOUT):: MESH
      CHARACTER(LEN=24),  INTENT(IN)  :: CODE
!
!-----------------------------------------------------------------------
!
      CALL OS('X=C     ',X=CHESTRGA,C=FFONGA)
      IF (CODE(1:9).EQ.'TELEMAC2D') THEN
        CALL OS('X=N(Y,Z)',X=Temp,Y=U,Z=V)
        CALL FRICTION_CALC(1, CF%DIM1, KFROTGA, VCE, GRAV,
     &                   KARMAN, CHESTRGA, H, H, Temp, CFGA)
!     
      ELSEIF (CODE(1:9).EQ.'TELEMAC3D') THEN
        CALL COEFRO(CFGA,H,U,V,KARMAN,KFROTGA,CHESTRGA,GRAV,MESH,
     &              Temp,.FALSE.)
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
