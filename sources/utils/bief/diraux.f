!> @brief HELPS PREPARE A LINEAR SYSTEM WITH DIRICHLET CONDITIONS.
!!
!! @verbatim
!!             X, Y AND Z MUST BE STRUCTURES.
!!             HERE X IS A VECTOR DEFINED ON THE DOMAIN
!!                  Y IS A VECTOR DEFINED ON THE DOMAIN
!!                  Z IS A VECTOR DEFINED ON THE DOMAIN OR BOUNDARY
!!             INDIC IS AN ARRAY, NOT A STRUCTURE ||||||||||
!!  |||||||| : THE OPERATION IS ONLY PERFORMED IF INDIC(K)=CRITER
!!             FOR A GLOBAL OR BOUNDARY NUMBER K.
!!  OPERATIONS :
!!             W SET TO 0.D0 FOR POINTS WHERE INDIC(K) = CRITER
!!                   TO 1.D0 OTHERWISE
!!             X = Y MULTIPLIED BY Z IF INDIC(K) = CRITER
!!             F = Z IF INDIC(K) = CRITER
!!  THESE OPERATIONS ARE USED TO TREAT THE POINTS OF TYPE DIRICHLET.
!!             X IS THE SECOND MEMBER (WILL BE EQUAL TO THE DIAGONAL
!!             MULTIPLIED BY THE DIRICHLET VALUE Z)
!!             F IS THE UNKNOWN (SET TO ITS DIRICHLET VALUE)
!!             W IS A WORKING ARRAY USED TO CANCEL THE MATRICES
!!             TERMS TOUCHING DIRICHLET POINTS
!! @endverbatim
!!
!! @param[in,out] X      Y MULTIPLIED BY Z IF INDIC(K) = CRITER
!! @param[in]     Y      VECTOR, A DATA
!! @param[in]     Z      DIRICHLET VALUES
!! @param[in,out] W      WORK ARRAY
!! @param[in,out] F      VARIABLE THAT WILL BE GIVEN ITS DIRICHLET VALUE
!!                       TAKEN IN Z
!! @param[in]     INDIC  BOUNDARY CONDITIONS AT VALUE CRITER OR NOT
!! @param[in]     CRITER INTEGER, CONVENTION FOR DIRICHLET
!! @param[in]     MESH   MESH STRUCTURE
      SUBROUTINE DIRAUX
     & ( X , Y , Z , W , F , INDIC , CRITER , MESH )
!
      USE BIEF, EX_DIRAUX => DIRAUX
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(BIEF_OBJ) , INTENT(INOUT) :: X,W,F
      TYPE(BIEF_OBJ) , INTENT(IN)    :: Y,Z
      INTEGER        , INTENT(IN)    :: INDIC(*),CRITER
      TYPE(BIEF_MESH), INTENT(IN)    :: MESH
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER K,NPOIN,IELMX,IELMZ,N
!
!-----------------------------------------------------------------------
!
      NPOIN = Z%DIM1
!
!-----------------------------------------------------------------------
!
!  W SET TO 1
!
      CALL OS( 'X=C     ' , X=W , C=1.D0 )
!
!-----------------------------------------------------------------------
!
      IELMX=X%ELM
      IELMZ=Z%ELM
!
      IF(IELMX.NE.IELMZ) THEN
!
        DO K=1,NPOIN
          IF(INDIC(K).EQ.CRITER) THEN
            N = MESH%NBOR%I(K)
            X%R(N) = Y%R(N) * Z%R(K)
            W%R(N) = 0.D0
            F%R(N) = Z%R(K)
          ENDIF
        ENDDO
!
      ELSE
!
        DO K=1,NPOIN
          IF(INDIC(K).EQ.CRITER) THEN
            X%R(K) = Y%R(K) * Z%R(K)
            W%R(K) = 0.D0
            F%R(K) = Z%R(K)
          ENDIF
        ENDDO
!
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
