!> @brief ADDS TO OR REMOVES FROM SEM3D THE EXPLICIT STRESS
!!        (DEPENDING ON OP).
!!
!! @param[in,out] SEM3D  RIGHT HAND SIDE OF EQUATION
!! @param[in]     OP     8 CHARACTERS STRING : 'X=X+Y   ' OR 'X=X-Y   '
!! @param[in,out] T2     2D WORK BIEF_OBJ STRUCTURES
!! @param[in,out] T3     3D WORK BIEF_OBJ STRUCTURES
!! @param[in]     BFBORL LOGARITHMIC LAW FOR COMPONENT ON THE
!!                       LATERAL BOUNDARIES:
!!                       NU*DF/DN = AFBORL*U + BFBORL
!! @param[in]     BFBORF LOGARITHMIC LAW FOR COMPONENT ON THE BOTTOM:
!!                       NU*DF/DN = AFBORF*U + BFBORF
!! @param[in]     BFBORS LOGARITHMIC LAW FOR COMPONENT AT THE SURFACE:
!!                       NU*DF/DN = AFBORS*U + BFBORS
!! @param[in]     NPOIN2 NUMBER OF POINTS IN 2D
!! @param[in]     NPOIN3 NUMBER OF POINTS IN 3D
!! @param[in,out] MESH2D 2D MESH
!! @param[in,out] MESH3D 3D MESH
!! @param[in]     IELM2H DISCRETISATION TYPE FOR 2D HORIZONTAL MESH
!! @param[in]     IELM2V DISCRETISATION TYPE FOR 2D VERTICAL MESH
!! @param[in]     SV     VOID STRUCTURE
!! @param[in]     MSK    IF YES, THERE IS MASKED ELEMENTS
!! @param[in]     MASKBR 3D MASK ON LATERAL BOUNDARIES
!! @param[in]     MASKEL MASKING OF ELEMENTS
!!                       =1. : NORMAL   =0. : MASKED ELEMENT
!! @param[in]     IPBOT  IPBOT(I)+1 IS THE FIRST FREE PLANE ABOVE
!!                       2D POINT I.
!! @param[in]     SIGMAG IF YES, GENERALISED SIGMA TRANSFORMATION
!!                       IT IS A RISK OF CRUSHED PLANES.
!! @param[in]     OPTBAN OPTION FOR THE TREATMENT OF TIDAL FLATS
!! @param[in]     NPLAN  NUMBER OF PLANES IN THE 3D MESH
      SUBROUTINE T3D_STRESS
     &(SEM3D,OP,T2,T3,BFBORL,BFBORF,BFBORS,NPOIN2,NPOIN3,MESH2D,
     & MESH3D,IELM2H,IELM2V,SV,MSK,MASKBR,MASKEL,IPBOT,SIGMAG,
     & OPTBAN,NPLAN)
!
      USE BIEF
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(BIEF_OBJ), INTENT(IN)      :: BFBORL,BFBORF,BFBORS
      TYPE(BIEF_OBJ), INTENT(IN)      :: MASKBR,MASKEL,SV
      TYPE(BIEF_OBJ), INTENT(INOUT)   :: T3,T2
      TYPE(BIEF_MESH), INTENT(INOUT)  :: MESH2D,MESH3D
      INTEGER, INTENT(IN)             :: NPOIN2,NPOIN3,OPTBAN
      INTEGER, INTENT(IN)             :: IELM2H,IELM2V,NPLAN
      INTEGER, INTENT(IN)             :: IPBOT(NPOIN2)
      TYPE(BIEF_OBJ), INTENT(INOUT)   :: SEM3D
      LOGICAL, INTENT(IN)             :: MSK,SIGMAG
      CHARACTER(LEN=8), INTENT(IN)    :: OP
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I,I3D
!
!-----------------------------------------------------------------------
!
!     BE CAREFUL! BFBOR* HAVE TO BE ADDED IN THE RHS AS THE
!     SAME WAY THAN AFBOR* IN THE MATRIX (E.G. IN  DIFF3D.F)
!     USE OF MASVEC INSTEAD OF MASBAS COULD BE TESTED
!
!     LATERAL BOUNDARIES
!
      IF(BFBORL%TYPR.NE.'0') THEN
        CALL VECTOR(T3,'=','MASBAS          ',IELM2V,1.D0,SV,
     &              SV,SV,SV,SV,SV,MESH3D,MSK,MASKBR)
        CALL OS('X=XY    ',X=T3,Y=BFBORL)
        CALL OSDB(OP,SEM3D,T3,T3,1.D0,MESH3D)
      ENDIF
!
!     BOTTOM
!
      IF(BFBORF%TYPR.NE.'0') THEN
        CALL VECTOR(T2,'=','MASBAS          ',IELM2H,1.D0,
     &              SV,SV,SV,SV,SV,SV,MESH2D,MSK,MASKEL)
        CALL OV('X=XY    ', X=T2%R, Y=BFBORF%R, DIM1=NPOIN2)
        IF(SIGMAG.OR.OPTBAN.EQ.1) THEN
          IF(OP.EQ.'X=X+Y   ') THEN
            DO I=1,NPOIN2
!             THE TERM IS PUT ON FIRST FREE POINT, AND NOT PUT IN CASE
!             OF TIDAL FLAT
              IF(IPBOT(I).NE.NPLAN-1) THEN
                I3D=IPBOT(I)*NPOIN2+I
                SEM3D%R(I3D)=SEM3D%R(I3D)+T2%R(I)
              ENDIF
            ENDDO
          ELSEIF(OP.EQ.'X=X-Y   ') THEN
            DO I=1,NPOIN2
!             THE TERM IS PUT ON FIRST FREE POINT, AND NOT PUT IN CASE
!             OF TIDAL FLAT
              IF(IPBOT(I).NE.NPLAN-1) THEN
                I3D=IPBOT(I)*NPOIN2+I
                SEM3D%R(I3D)=SEM3D%R(I3D)-T2%R(I)
              ENDIF
            ENDDO
          ELSE
            WRITE(LU,*) 'UNEXPECTED OPERATION : ',OP
            WRITE(LU,*) 'IN T3D_STRESS'
            CALL PLANTE(1)
            STOP
          ENDIF
        ELSE
          CALL OV(OP, X=SEM3D%R(1:NPOIN2) ,Y=T2%R, DIM1=NPOIN2)
        ENDIF
      ENDIF
!
!     FREE SURFACE
!
      IF(BFBORS%TYPR.NE.'0') THEN
        CALL VECTOR(T2,'=','MASBAS          ',IELM2H,1.D0,SV,
     &              SV,SV,SV,SV,SV,MESH2D,MSK,MASKEL)
        CALL OS('X=XY    ',X=T2,Y=BFBORS)
        CALL OV(OP, X=SEM3D%R(NPOIN3-NPOIN2+1:NPOIN3),
     &          Y=T2%R, Z=T2%R, DIM1=NPOIN2)
      ENDIF
!
!=======================================================================
!
      RETURN
      END

