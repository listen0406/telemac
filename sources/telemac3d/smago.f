!> @brief COMPUTES VISCOSITIES USING THE SMAGORINSKY MODEL:
!!
!! @verbatim
!!                                           (1/2)
!!     NUSMAG    =  CS2 * ( 2.0 * SIJ * SIJ )      * (MESH SIZE)**2
!!                         2        2           2
!!                     (DU)     (DV)   (DU   DV)
!!     2*SIJ*SIJ = ( 2*(--) + 2*(--) + (-- + --)
!!                     (DX)     (DY)   (DY   DX)
!! @endverbatim
!!
!! @param[in]     U      COMPONENT OF VELOCITY
!! @param[in]     V      COMPONENT OF VELOCITY
!! @param[in,out] T1     WORK ARRAY
!! @param[in,out] T2     WORK ARRAY
!! @param[in,out] T3     WORK ARRAY
!! @param[in,out] T4     WORK ARRAY
!! @param[in,out] NUSMAG VISCOSITY COEFFICIENT FOR SMAGORINSKY MODEL
!! @param[in,out] MESH3  3D MESH
!! @param[in]     IELM3  TYPE OF ELEMENT
!! @param[in]     MSK    IF YES, THERE IS MASKED ELEMENTS
!! @param[in]     MASKEL MASKING OF ELEMENTS
!!                       =1. : NORMAL   =0. : MASKED ELEMENT
      SUBROUTINE SMAGO
     &(U,V,T1,T2,T3,T4,NUSMAG,MESH3,IELM3,MSK,MASKEL)
!
      USE BIEF
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_TELEMAC3D, ONLY : UNSV3D,FASTMODE
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)             :: IELM3
      LOGICAL, INTENT(IN)             :: MSK
      TYPE (BIEF_OBJ), INTENT(IN)     :: U,V
      TYPE (BIEF_OBJ), INTENT(INOUT)  :: T1,T2,T3,T4
      TYPE (BIEF_OBJ), INTENT(INOUT)  :: NUSMAG
      TYPE (BIEF_OBJ), INTENT(IN)     :: MASKEL
      TYPE (BIEF_MESH), INTENT(INOUT) :: MESH3
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION CS,CS2,TIERS
      INTEGER I
      CHARACTER(LEN=16) GRADX,GRADY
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


      IF (FASTMODE.EQ.2 .OR. FASTMODE.EQ.4 .OR. FASTMODE.EQ.5) THEN
        GRADX = 'GRADF  FAST    X'
        GRADY = 'GRADF  FAST    Y'
      ELSE  
        GRADX = 'GRADF          X'
        GRADY = 'GRADF          Y'
      ENDIF
      

      CALL VECTOR(T1,'=',GRADX,IELM3,
     &            1.D0,U,U,U,U,U,U,MESH3,MSK,MASKEL)
      CALL VECTOR(T2,'=',GRADY,IELM3,
     &            1.D0,U,U,U,U,U,U,MESH3,MSK,MASKEL)
      CALL VECTOR(T3,'=',GRADX,IELM3,
     &            1.D0,V,V,V,V,V,V,MESH3,MSK,MASKEL)
      CALL VECTOR(T4,'=',GRADY,IELM3,
     &            1.D0,V,V,V,V,V,V,MESH3,MSK,MASKEL)
!
!     FOR PARALLEL CASES
!
      IF(NCSIZE.GT.1)THEN
        CALL PARCOM(T1,2,MESH3)
        CALL PARCOM(T2,2,MESH3)
        CALL PARCOM(T3,2,MESH3)
        CALL PARCOM(T4,2,MESH3)
      ENDIF
!
      DO I=1,NUSMAG%DIM1
        NUSMAG%R(I)=CS2*
     &  SQRT(2.D0*(T1%R(I)**2+T4%R(I)**2)+(T2%R(I)+T3%R(I))**2)
     &  *UNSV3D%R(I)**TIERS
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END

