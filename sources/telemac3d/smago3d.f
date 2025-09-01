!> @brief COMPUTES TURBULENT VISCOSITY USING
!!        3D SMAGORINSKI MODEL:
!!
!! @verbatim
!!                                            (1/2)
!!    NUSMAGO    =   CS2 * ( 2.0 * SIJ * SIJ )      * (MESH SIZE)**2
!! @endverbatim
!!
!! @param[in]     U      COMPONENT OF VELOCITY
!! @param[in]     V      COMPONENT OF VELOCITY
!! @param[in]     W      COMPONENT OF VELOCITY
!! @param[in,out] TRAV1  WORK ARRAY
!! @param[in,out] TRAV2  WORK ARRAY
!! @param[in,out] TRAV3  WORK ARRAY
!! @param[in,out] TRAV4  WORK ARRAY
!! @param[in,out] TRAV5  WORK ARRAY
!! @param[in,out] TRAV6  WORK ARRAY
!! @param[in,out] SVIDE  VOID STRUCTURE
!! @param[in]     MESH3  3D MESH
!! @param[in]     IELM3  TYPE OF ELEMENT
!! @param[in]     MSK    IF YES, THERE IS MASKED ELEMENTS
!! @param[in]     MASKEL MASKING OF ELEMENTS
!!                       =1. : NORMAL   =0. : MASKED ELEMENT
      SUBROUTINE SMAGO3D
     &(U,V,W,TRAV1,TRAV2,TRAV3,TRAV4,TRAV5,TRAV6,
     & SVIDE,MESH3,IELM3,MSK,MASKEL)
!
      USE BIEF
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_TELEMAC3D, ONLY : UNSV3D
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)            :: IELM3
      LOGICAL, INTENT(IN)            :: MSK
      TYPE (BIEF_OBJ), INTENT(IN)    :: U, V, W
      TYPE (BIEF_OBJ), INTENT(INOUT) :: TRAV1, TRAV2, TRAV3, TRAV4,TRAV6
      TYPE (BIEF_OBJ), INTENT(INOUT) :: TRAV5
      TYPE (BIEF_OBJ), INTENT(IN)    :: MASKEL
      TYPE (BIEF_OBJ), INTENT(INOUT) :: SVIDE
      TYPE (BIEF_MESH)               :: MESH3
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION CS,CS2,TIERS
      INTEGER I
!
      INTRINSIC SQRT
!
!-----------------------------------------------------------------------
!
      CS = 0.1D0
      CS2 = CS**2
      TIERS=1.D0/3.D0
!
!-----------------------------------------------------------------------
!
!     COMPUTES GRADIENTS (IN FACT AVERAGED GRADIENT MULTIPLIED BY
!     A VOLUME WHICH IS THE INTEGRAL OF TEST FUNCTIONS ON THE DOMAIN,
!     THIS VOLUME IS CONSIDERED TO BE (MESH SIZE)**3), HENCE THE
!     FACTOR UNSV3D**(1/3) TO GET (MESH SIZE)**2 )
!
      CALL VECTOR(TRAV1,'=','GRADF          X',IELM3,
     &            1.D0,U,SVIDE,SVIDE,SVIDE,SVIDE,SVIDE,
     &            MESH3,MSK,MASKEL)
      CALL VECTOR(TRAV2,'=','GRADF          Y',IELM3,
     &            1.D0,U,SVIDE,SVIDE,SVIDE,SVIDE,SVIDE,
     &            MESH3,MSK,MASKEL)
      CALL VECTOR(TRAV3,'=','GRADF          Z',IELM3,
     &            1.D0,U,SVIDE,SVIDE,SVIDE,SVIDE,SVIDE,
     &            MESH3,MSK,MASKEL)
!
      CALL VECTOR(TRAV2,'+','GRADF          X',IELM3,
     &            1.D0,V,SVIDE,SVIDE,SVIDE,SVIDE,SVIDE,
     &            MESH3,MSK,MASKEL)
      CALL VECTOR(TRAV5,'=','GRADF          Y',IELM3,
     &            1.D0,V,SVIDE,SVIDE,SVIDE,SVIDE,SVIDE,
     &            MESH3,MSK,MASKEL)
      CALL VECTOR(TRAV6,'=','GRADF          Z',IELM3,
     &            1.D0,V,SVIDE,SVIDE,SVIDE,SVIDE,SVIDE,
     &            MESH3,MSK,MASKEL)
!
      CALL VECTOR(TRAV3,'+','GRADF          X',IELM3,
     &            1.D0,W,SVIDE,SVIDE,SVIDE,SVIDE,SVIDE,
     &            MESH3,MSK,MASKEL)
      CALL VECTOR(TRAV6,'+','GRADF          Y',IELM3,
     &            1.D0,W,SVIDE,SVIDE,SVIDE,SVIDE,SVIDE,
     &            MESH3,MSK,MASKEL)
      CALL VECTOR(TRAV4,'=','GRADF          Z',IELM3,
     &            1.D0,W,SVIDE,SVIDE,SVIDE,SVIDE,SVIDE,
     &            MESH3,MSK,MASKEL)
!
      IF(NCSIZE.GT.1) THEN
        CALL PARCOM(TRAV1,2,MESH3)
        CALL PARCOM(TRAV2,2,MESH3)
        CALL PARCOM(TRAV3,2,MESH3)
        CALL PARCOM(TRAV4,2,MESH3)
        CALL PARCOM(TRAV5,2,MESH3)
        CALL PARCOM(TRAV6,2,MESH3)
      ENDIF
!
      DO I=1,U%DIM1
!
      TRAV5%R(I)=CS2*SQRT( 2.D0*(TRAV1%R(I)**2
     &                          +TRAV5%R(I)**2
     &                          +TRAV4%R(I)**2)
     &                          +TRAV2%R(I)**2
     &                          +TRAV3%R(I)**2
     &                          +TRAV6%R(I)**2  ) * UNSV3D%R(I)**TIERS
!
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END

