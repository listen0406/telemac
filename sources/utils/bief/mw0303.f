!> @brief FRONTAL MATRIX VECTOR PRODUCT FOR P1 TRIANGLES.
!!
!! @verbatim
!!   OP IS A STRING OF 8 CHARACTERS, WHICH INDICATES THE OPERATION TO BE
!!   PERFORMED ON VECTORS X,Y AND MATRIX M.
!!   THE RESULT IS VECTOR X.
!!   THESE OPERATIONS ARE DIFFERENT DEPENDING ON THE DIAGONAL TYPE
!!   AND THE TYPE OF EXTRADIAGONAL TERMS.
!!   IMPLEMENTED OPERATIONS:
!!      OP = 'X=AY    '  : X = AY
!!      OP = 'X=-AY   '  : X = -AY
!!      OP = 'X=X+AY  '  : X = X + AY
!!      OP = 'X=X-AY  '  : X = X - AY
!!      OP = 'X=X+CAY '  : X = X + C AY
!!      OP = 'X=TAY   '  : X = TA Y (TRANSPOSE OF A)
!!      OP = 'X=-TAY  '  : X = - TA Y (- TRANSPOSE OF A)
!!      OP = 'X=X+TAY '  : X = X + TA Y
!!      OP = 'X=X-TAY '  : X = X - TA Y
!!      OP = 'X=X+CTAY'  : X = X + C TA Y
!! @endverbatim
!!
!! @param[in]     OP     OPERATION TO BE DONE (SEE ABOVE)
!! @param[in,out] X      RESULT IN ASSEMBLED FORM
!! @param[in]     DA     MATRIX DIAGONAL
!! @param[in]     TYPDIA TYPE OF DIAGONAL:
!!                       TYPDIA = 'Q' : ANY VALUE
!!                       TYPDIA = 'I' : IDENTITY
!!                       TYPDIA = '0' : ZERO
!! @param[in]     XAS    OFF-DIAGONAL TERMS OF MATRIX
!! @param[in]     TYPEXT TYPE OF OFF-DIAGONAL TERMS
!!                       TYPEXT = 'Q' : ANY VALUE
!!                       TYPEXT = 'S' : SYMMETRIC
!!                       TYPEXT = '0' : ZERO
!! @param[in]     Y      VECTOR USED IN THE OPERATION
!! @param[in]     C      A GIVEN CONSTANT
!! @param[in]     IKLEM1 DATA STRUCTURE FOR MATRIX-VECTOR PRODUCT
!!                       GIVES THE ADRESSES OF OFF-DIAGONAL TERMS
!!                       IN XAS AND NEIGHBOUR POINTS IN Y.
!!                       IKLEM1(*,*,1) : NON SYMMETRIC MATRIX
!!                       IKLEM1(*,*,2) : SYMMETRIC MATRIX
!!                       FIRST DIMENSION: NPMAX
!!                       2ND DIM.: 1 : DIRECT PRODUCT, ADDRESS IN XAS
!!                       2 : DIRECT PRODUCT, ADDRESS IN Y
!!                       3 : TRANSPOSED PRODUCT, ADDRESS IN XAS
!!                       4 : TRANSPOSED PRODUCT, ADDRESS IN Y
!! @param[in]     DIMIKM FIRST DIMENSION OF IKLEM1
!! @param[in]     LIMVOI
!! @param[in]     MXPTVS MAXIMUM NUMBER OF NEIGHBOURS OF A POINT
!! @param[in]     NPMAX  MAXIMUM NUMBER OF POINTS
!! @param[in]     NPOIN  NUMBER OF POINTS
!! @param[in,out] TRAV   WORK ARRAY
      SUBROUTINE MW0303
     &(OP, X , DA,TYPDIA,XAS,TYPEXT, Y,C,
     & IKLEM1,DIMIKM,LIMVOI,MXPTVS,NPMAX,NPOIN,TRAV)
!
      USE BIEF, EX_MW0303 => MW0303
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: DIMIKM,MXPTVS,NPMAX,NPOIN
!                                                      11: SEE ALMESH
!                                                          AND OPTASS
      INTEGER, INTENT(IN) :: IKLEM1(DIMIKM,4,2),LIMVOI(11,2)
!
      DOUBLE PRECISION, INTENT(INOUT) :: X(*),TRAV(*)
      DOUBLE PRECISION, INTENT(IN)    :: DA(*),Y(*)
      DOUBLE PRECISION, INTENT(IN)    :: XAS(*),C
!
      CHARACTER(LEN=8), INTENT(IN)    :: OP
      CHARACTER(LEN=1), INTENT(IN)    :: TYPDIA,TYPEXT
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I
      DOUBLE PRECISION Z(1)
!
!-----------------------------------------------------------------------
!
!   TREATMENT SPECIFIC TO THE TRANSPOSITION:
!
      I = 1
      IF(OP(3:3).EQ.'T'.OR.OP(4:4).EQ.'T'.OR.
     &   OP(5:5).EQ.'T'.OR.OP(6:6).EQ.'T') I = 3
!
!-----------------------------------------------------------------------
!
!   MATRIX VECTOR PRODUCT, SIMPLE FUNCTION OF THE SHAPE OF THE MATRIX:
!
      IF(TYPEXT(1:1).EQ.'S'.OR.TYPEXT(1:1).EQ.'Q') THEN
!
        IF(TYPEXT(1:1).EQ.'Q') THEN
        CALL OPASS('X=WY    ',TRAV,XAS,IKLEM1(1,I,1),
     &             Y,IKLEM1(1,I+1,1),LIMVOI,MXPTVS,NPMAX)
        ELSEIF(TYPEXT(1:1).EQ.'S') THEN
        CALL OPASS('X=WY    ',TRAV,XAS,IKLEM1(1,I,2),
     &             Y,IKLEM1(1,I+1,2),LIMVOI,MXPTVS,NPMAX)
        ENDIF
!
        IF(TYPDIA(1:1).EQ.'Q') THEN
          CALL OV ('X=X+YZ  ', TRAV , Y , DA , C , NPOIN )
        ELSEIF(TYPDIA(1:1).EQ.'I') THEN
          CALL OV ('X=X+Y   ', TRAV , Y , Z , C , NPOIN )
        ELSEIF(TYPDIA(1:1).NE.'0') THEN
          WRITE(LU,2001) TYPDIA
          CALL PLANTE(1)
          STOP
        ENDIF
!
      ELSEIF(TYPEXT(1:1).EQ.'0') THEN
!
        IF(TYPDIA(1:1).EQ.'Q') THEN
          CALL OV ('X=YZ    ', TRAV , Y , DA , C , NPOIN )
        ELSEIF(TYPDIA(1:1).EQ.'I') THEN
          CALL OV ('X=Y     ', TRAV , Y , Z , C , NPOIN )
        ELSEIF(TYPDIA(1:1).EQ.'0') THEN
          CALL OV ('X=C     ', TRAV , Y , Z , 0.D0 , NPOIN )
        ELSE
          WRITE(LU,2001) TYPDIA
          CALL PLANTE(1)
          STOP
        ENDIF
!
      ELSE
!
        WRITE(LU,1001) TYPEXT
        CALL PLANTE(1)
        STOP
!
      ENDIF
!
!-----------------------------------------------------------------------
!
!   IMPLEMENTED OPERATIONS:
!
      IF(OP(1:8).EQ.'X=AY    '.OR.OP(1:8).EQ.'X=TAY   ') THEN
        CALL OV ('X=Y     ', X , TRAV , Z , C , NPOIN )
      ELSEIF(OP(1:8).EQ.'X=-AY   '.OR.OP(1:8).EQ.'X=-TAY  ') THEN
        CALL OV ('X=-Y    ', X , TRAV , Z , C , NPOIN )
      ELSEIF(OP(1:8).EQ.'X=X+AY  '.OR.OP(1:8).EQ.'X=X+TAY ') THEN
        CALL OV ('X=X+Y   ', X , TRAV , Z , C , NPOIN )
      ELSEIF(OP(1:8).EQ.'X=X-AY  '.OR.OP(1:8).EQ.'X=X-TAY ') THEN
        CALL OV ('X=X-Y   ', X , TRAV , Z , C , NPOIN )
      ELSEIF(OP(1:8).EQ.'X=X+CAY '.OR.OP(1:8).EQ.'X=X+CTAY') THEN
        CALL OV ('X=X+CY  ', X , TRAV , Z , C , NPOIN )
      ELSEIF(OP(1:8).EQ.'X=CAY   ') THEN
        CALL OV ('X=CY    ', X , TRAV , Z , C , NPOIN )
      ELSE
        WRITE(LU,3001) OP
        CALL PLANTE(1)
        STOP
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
!
1001  FORMAT(1X,'MW0303 (BIEF) : EXTRADIAG. TERMS  UNKNOWN TYPE : ',A1)
2001  FORMAT(1X,'MW0303 (BIEF) : DIAGONAL : UNKNOWN TYPE : ',A1)
3001  FORMAT(1X,'MW0303 (BIEF) : UNKNOWN OPERATION : ',A8)
!
!-----------------------------------------------------------------------
!
      END
