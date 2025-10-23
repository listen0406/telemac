!> @brief COPIES A VECTOR STRUCTURE ONTO ANOTHER.
!!
!! @param[in]     X STRUCTURE TO BE COPIED
!! @param[in,out] Y STRUCTURE THAT RECEIVES X ATTRIBUTES
      SUBROUTINE CPSTVC
     &( X , Y )
!
      USE BIEF, EX_CPSTVC => CPSTVC
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(BIEF_OBJ), INTENT(IN)    :: X
      TYPE(BIEF_OBJ), INTENT(INOUT) :: Y
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER SIZEX,SIZEY
!
!-----------------------------------------------------------------------
!  TREATS ONLY VECTORS HERE :
!-----------------------------------------------------------------------
!
      IF(Y%TYPE.NE.2.OR.X%TYPE.NE.2) THEN
        WRITE(LU,201) X%NAME,X%TYPE,Y%NAME,Y%TYPE
 201    FORMAT(1X,'CPSTVC : FORBIDDEN CASE FOR X AND Y:',/,1X,
     &            'X=',A6,' TYPE :',1I6                 ,/,1X,
     &            'Y=',A6,' TYPE :',1I6)
        CALL PLANTE(1)
        STOP
      ENDIF
!
      SIZEX = X%DIM1*X%DIM2
      SIZEY = Y%MAXDIM1*Y%MAXDIM2
!
      IF(SIZEX.GT.SIZEY) THEN
        WRITE(LU,301) X%NAME,SIZEX,Y%NAME,SIZEY
 301    FORMAT(1X,'CPSTVC : FORBIDDEN CASE FOR X AND Y:',/,1X,
     &            'X=',A6,' SIZE        :',1I8,/,1X,
     &            'Y=',A6,' MAXIMUM SIZE:',1I8)
        CALL PLANTE(1)
        STOP
      ENDIF
!
!     DISCRETISATION
      IF(Y%ELM.NE.X%ELM.AND.Y%STATUS.EQ.1) THEN
        WRITE(LU,401) X%NAME,Y%NAME
401     FORMAT(1X,'CPSTVC : COPY OF ',A6,' FORBIDDEN ON ',A6,
     &  ' BECAUSE ITS STATUS IS 1')
        CALL PLANTE(1)
        STOP
      ELSE
        Y%ELM = X%ELM
      ENDIF
!     FIRST VECTOR DIMENSION
      Y%DIM1 = X%DIM1
!     SECOND VECTOR DIMENSION
      Y%DIM2 = X%DIM2
!     CASE OF DISCONTINUOUS VECTORS
      Y%DIMDISC = X%DIMDISC
!
!     A VECTOR WITH PREVIOUS STATUS 0 NOW DEFINED ON A MESH
!     IT IS DECLARED AS STATUS 2 (DISCRETISATION THAT CAN BE CHANGED)
!
      IF(Y%STATUS.EQ.0.AND.(X%STATUS.EQ.1.OR.X%STATUS.EQ.2)) THEN
        Y%STATUS=2
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END

