!> @brief MODIFIES THE LATITUDE OF THE POINTS IN THE MESH.
!!        CASE.
      SUBROUTINE USER_CORLAT
!
      USE BIEF, EX_USER_CORLAT => USER_CORLAT
!     USE DECLARATIONS_TELEMAC2D
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     THIS SUBROUTINE MUST BE MODIFIED ACCORDING TO
!     THE CALLING PROGRAM AND THE NEEDED MODIFICATION
!     BY ADDING USE DECLARATIONS_"NAME OF CALLING CODE"
!     ALL THE DATA STRUCTURE OF THIS CODE IS AVAILABLE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     INTEGER I
!
!-----------------------------------------------------------------------
!
!  EXAMPLE : MULTIPLIES BY A CONSTANT
!
!     DO I = 1 , NPOIN
!       X(I) = X(I) * 1.D0
!       Y(I) = Y(I) * 1.D0
!     ENDDO
!
!-----------------------------------------------------------------------
!
      WRITE(LU,*) 'CORLAT :NO MODIFICATION OF LATITUDE'
!
!-----------------------------------------------------------------------
!
      RETURN
      END
