!> @brief OPERATIONS BETWEEN A MATRIX WITH EDGE-BASED STORAGE
!!        AND A BOUNDARY MATRIX.
!!
!! @verbatim
!!   D: DIAGONAL MATRIX
!!   C: CONSTANT
!!   OP IS A STRING OF 8 CHARACTERS, WHICH INDICATES THE OPERATION TO BE
!!   PERFORMED ON MATRICES M AND N, D AND C.
!!   THE RESULT IS MATRIX M.
!!      OP = 'M=M+N   '  : ADDS N TO M
!!      OP = 'M=M+TN  '  : ADDS TRANSPOSE(N) TO M
!! @endverbatim
!!
!! @note IF BOTH MATRICES ARE QUADRATIC, THE NUMBER OF OFF-DIAGONAL TERMS
!!       IS MULTIPLIED BY 3 (THERE ARE 3 QUADRATIC SEGMENTS PER BOUNDARY
!!       SEGMENT), HENCE THE TERMS 3*NPTFR, WHICH ORIGINATES FROM THE FACT
!!       THAT SEGMENTS IN THE QUADRATIC TRIANGLE AND QUADRATIC SEGMENTS IN
!!       THE BOUNDARY SEGMENT ARE NUMBERED IN THE SAME ORDER.
!!
!! @param[in]     OP     OPERATION TO BE DONE (SEE ABOVE)
!! @param[in,out] DM     DIAGONAL OF M
!! @param[in,out] TYPDIM TYPE OF DIAGONAL OF M:
!!                       TYPDIM = 'Q' : ANY VALUE
!!                       TYPDIM = 'I' : IDENTITY
!!                       TYPDIM = '0' : ZERO
!! @param[in,out] XM     OFF-DIAGONAL TERMS OF M
!! @param[in,out] TYPEXM TYPE OF OFF-DIAGONAL TERMS OF M:
!!                       TYPEXM = 'Q' : ANY VALUE
!!                       TYPEXM = 'S' : SYMMETRIC
!!                       TYPEXM = '0' : ZERO
!! @param[in]     DN     DIAGONAL OF N
!! @param[in,out] TYPDIN TYPE OF DIAGONAL OF N:
!!                       TYPDIN = 'Q' : ANY VALUE
!!                       TYPDIN = 'I' : IDENTITY
!!                       TYPDIN = '0' : ZERO
!! @param[in]     XN     OFF-DIAGONAL TERMS OF N
!! @param[in,out] TYPEXN TYPE OF OFF-DIAGONAL TERMS OF N:
!!                       TYPEXN = 'Q' : ANY VALUE
!!                       TYPEXN = 'S' : SYMMETRIC
!!                       TYPEXN = '0' : ZERO
!! @param[in]     C      A GIVEN CONSTANT USED IN OPERATION OP
!! @param[in]     NDIAG  NUMBER OF TERMS IN THE DIAGONAL
!! @param[in]     NSEG1  NUMBER OF SEGMENTS CONSIDERED IN M
!! @param[in]     NBOR   GLOBAL NUMBER OF BOUNDARY POINTS
!! @param[in]     NPTFR  NUMBER OF BOUNDARY POINTS
!! @param[in]     IELM1  TYPE OF ELEMENT OF M
!! @param[in]     IELN1  TYPE OF ELEMENT OF N
!! @param[in]     NSEG11 NUMBER OF LINEAR SEGMENTS
!! @param[in]     IKLBOR
!! @param[in]     NELEBX
!! @param[in]     NELEB
      SUBROUTINE OMSEGBOR
     &(OP ,  DM,TYPDIM,XM,TYPEXM,   DN,TYPDIN,XN,TYPEXN,C,
     & NDIAG,NSEG1,NBOR,NPTFR,IELM1,IELN1,NSEG11,
     & IKLBOR,NELEBX,NELEB)
!
      USE BIEF, EX_OMSEGBOR => OMSEGBOR
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NDIAG,NSEG1,NPTFR,IELM1,IELN1,NSEG11
      INTEGER, INTENT(IN) :: NELEBX,NELEB
      INTEGER, INTENT(IN) :: NBOR(*),IKLBOR(NELEBX,*)
      CHARACTER(LEN=8), INTENT(IN)    :: OP
      DOUBLE PRECISION, INTENT(IN)    :: DN(*),XN(NELEBX,*)
      DOUBLE PRECISION, INTENT(INOUT) :: DM(*),XM(NSEG1,*)
      CHARACTER(LEN=1), INTENT(INOUT) :: TYPDIM,TYPEXM,TYPDIN,TYPEXN
      DOUBLE PRECISION, INTENT(IN)    :: C
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IELEB,K
      DOUBLE PRECISION Z(1)
!
!-----------------------------------------------------------------------
!
      IF(OP(1:8).EQ.'M=M+N   ') THEN
!
        IF(TYPDIM.EQ.'Q'.AND.TYPDIM.EQ.'Q'.AND.NDIAG.GE.NPTFR) THEN
          CALL OVDB( 'X=X+Y   ' , DM , DN , Z , C , NBOR , NPTFR )
!         QUADRATIC POINTS IN THE MIDDLE OF SEGMENTS
          IF(IELM1.EQ.13.AND.IELN1.EQ.2) THEN
            DO IELEB=1,NELEB
              K=IKLBOR(IELEB,3)
              DM(NBOR(K))=DM(NBOR(K))+DN(K)
            ENDDO
          ENDIF
        ELSE
          WRITE(LU,199) TYPDIM(1:1),OP(1:8),TYPDIN(1:1)
199       FORMAT(1X,'OMSEGBOR (BIEF) : TYPDIM = ',A1,' NOT IMPLEMENTED',
     &      /,1X,'FOR THE OPERATION : ',A8,' WITH TYPDIN = ',A1)
          CALL PLANTE(1)
          STOP
        ENDIF
!
!       THE BOUNDARY SEGMENTS ARE NUMBERED LIKE THE BOUNDARY NUMBERING
!       OF THEIR FIRST POINT (SEE STOSEG). HENCE THE (RELATIVELY SIMPLE)
!       IMPLEMENTATION BELOW. FURTHERMORE, ORISEG IS ALWAYS 1 FOR
!       BOUNDARY SEGMENTS, WHICH ALLOWS THE SHIFT OF NSEG11 AND 2*NSEG11
!       TO GET THE FIRST THEN THE SECOND HALF SEGMENT (SEE COMP_SEG).
!
        IF(TYPEXM(1:1).EQ.'Q'.AND.TYPEXN(1:1).EQ.'Q') THEN
!
!         CASE WHERE BOTH MATRICES ARE NON SYMMETRICAL
          IF(IELM1.EQ.13.AND.IELN1.EQ.2) THEN
!           HERE XN(NELEBX,6) IN SEGMENTS POINT 3 IS THE MIDDLE
!           STORING IN XN  :  1-2  1-3  2-3  2-1  3-1  2-3
            CALL OV('X=X+Y   ', X=XM(         1,1), Y=XN(1,1),
     &              DIM1=NELEB)
            CALL OV('X=X+Y   ', X=XM(         1,2), Y=XN(1,4),
     &              DIM1=NELEB)
            CALL OV('X=X+Y   ', X=XM(  NSEG11+1,1), Y=XN(1,2),
     &              DIM1=NELEB)
            CALL OV('X=X+Y   ', X=XM(  NSEG11+1,2), Y=XN(1,5),
     &              DIM1=NELEB)
            CALL OV('X=X+Y   ', X=XM(2*NSEG11+1,1), Y=XN(1,3),
     &              DIM1=NELEB)
            CALL OV('X=X+Y   ', X=XM(2*NSEG11+1,2), Y=XN(1,6),
     &              DIM1=NELEB)
          ELSE
!           HERE XN(NELEBX,2)
            CALL OV('X=X+Y   ', X=XM(1,1), Y=XN(1,1), DIM1=NELEB)
            CALL OV('X=X+Y   ', X=XM(1,2), Y=XN(1,2), DIM1=NELEB)
          ENDIF
!
        ELSEIF(TYPEXM(1:1).EQ.'Q'.AND.TYPEXN(1:1).EQ.'S') THEN
!
!         CASE WHERE M CAN BE ANYTHING AND N IS SYMMETRICAL
          IF(IELM1.EQ.13.AND.IELN1.EQ.2) THEN
!           HERE XN(NELEBX,3)
            CALL OV('X=X+Y   ', X=XM(         1,1), Y=XN(1,1),
     &              DIM1=NELEB)
            CALL OV('X=X+Y   ', X=XM(         1,2), Y=XN(1,1),
     &              DIM1=NELEB)
            CALL OV('X=X+Y   ', X=XM(  NSEG11+1,1), Y=XN(1,2),
     &              DIM1=NELEB)
            CALL OV('X=X+Y   ', X=XM(  NSEG11+1,2), Y=XN(1,2),
     &              DIM1=NELEB)
            CALL OV('X=X+Y   ', X=XM(2*NSEG11+1,1), Y=XN(1,3),
     &              DIM1=NELEB)
            CALL OV('X=X+Y   ', X=XM(2*NSEG11+1,2), Y=XN(1,3),
     &              DIM1=NELEB)
          ELSE
!           HERE XN(NPTFR,1)
            CALL OV('X=X+Y   ', X=XM(1,1), Y=XN(1,1), DIM1=NELEB)
            CALL OV('X=X+Y   ', X=XM(1,2), Y=XN(1,1), DIM1=NELEB)
          ENDIF
!
        ELSEIF(TYPEXM(1:1).EQ.'S'.AND.TYPEXN(1:1).EQ.'S') THEN
!
!         CASE WHERE BOTH MATRICES ARE SYMMETRICAL
          IF(IELM1.EQ.13.AND.IELN1.EQ.2) THEN
!           HERE XN(NELEBX,3)
            CALL OV('X=X+Y   ', X=XM(         1,1), Y=XN(1,1),
     &              DIM1=NELEB)
            CALL OV('X=X+Y   ', X=XM(  NSEG11+1,1), Y=XN(1,2),
     &              DIM1=NELEB)
            CALL OV('X=X+Y   ', X=XM(2*NSEG11+1,1), Y=XN(1,3),
     &              DIM1=NELEB)
          ELSE
!           HERE XN(NELEBX,1)
            CALL OV('X=X+Y   ', X=XM(1,1), Y=XN(1,1), DIM1=NELEB)
          ENDIF
!
        ELSE
!
          WRITE(LU,99) TYPEXM(1:1),OP(1:8),TYPEXN(1:1)
99        FORMAT(1X,'OMSEGBOR (BIEF) : TYPEXM = ',A1,' DOES NOT GO',
     &      /,1X,'FOR THE OPERATION : ',A8,' WITH TYPEXN = ',A1)
          CALL PLANTE(1)
          STOP
!
        ENDIF
!
!-----------------------------------------------------------------------
!
      ELSEIF(OP(1:8).EQ.'M=M+TN  ') THEN
!
        IF(TYPDIM.EQ.'Q'.AND.TYPDIM.EQ.'Q'.AND.NDIAG.GE.NPTFR) THEN
          CALL OVDB( 'X=X+Y   ' , DM , DN , Z , C , NBOR , NPTFR )
!         QUADRATIC POINTS IN THE MIDDLE OF SEGMENTS
          IF(IELM1.EQ.13.AND.IELN1.EQ.2) THEN
            DO IELEB=1,NELEB
              K=IKLBOR(IELEB,3)
              DM(NBOR(K))=DM(NBOR(K))+DN(K)
            ENDDO
          ENDIF
        ELSE
          WRITE(LU,199) TYPDIM(1:1),OP(1:8),TYPDIN(1:1)
          CALL PLANTE(1)
          STOP
        ENDIF
!
        IF(TYPEXM(1:1).EQ.'Q'.AND.TYPEXN(1:1).EQ.'Q') THEN
!
!         CASE WHERE BOTH MATRICES ARE NONSYMMETRICAL
          IF(IELM1.EQ.13.AND.IELN1.EQ.2) THEN
!           HERE XN(NELEBX,6)
            CALL OV('X=X+Y   ', X=XM(         1,1), Y=XN(1,4),
     &              DIM1=NELEB)
            CALL OV('X=X+Y   ', X=XM(         1,2), Y=XN(1,1),
     &              DIM1=NELEB)
            CALL OV('X=X+Y   ', X=XM(  NSEG11+1,1), Y=XN(1,5),
     &              DIM1=NELEB)
            CALL OV('X=X+Y   ', X=XM(  NSEG11+1,2), Y=XN(1,2),
     &              DIM1=NELEB)
            CALL OV('X=X+Y   ', X=XM(2*NSEG11+1,1), Y=XN(1,6),
     &              DIM1=NELEB)
            CALL OV('X=X+Y   ', X=XM(2*NSEG11+1,2), Y=XN(1,3),
     &              DIM1=NELEB)
          ELSE
            CALL OV('X=X+Y   ', X=XM(1,1), Y=XN(1,2), DIM1=NELEB)
            CALL OV('X=X+Y   ', X=XM(1,2), Y=XN(1,1), DIM1=NELEB)
          ENDIF
!
        ELSEIF(TYPEXM(1:1).EQ.'Q'.AND.TYPEXN(1:1).EQ.'S') THEN
!
!         CASE WHERE M CAN BE ANYTHING AND N IS SYMMETRICAL
          IF(IELM1.EQ.13.AND.IELN1.EQ.2) THEN
!           HERE XN(NELEBX,3)
            CALL OV('X=X+Y   ', X=XM(         1,1), Y=XN(1,1),
     &              DIM1=NELEB)
            CALL OV('X=X+Y   ', X=XM(         1,2), Y=XN(1,1),
     &              DIM1=NELEB)
            CALL OV('X=X+Y   ', X=XM(  NSEG11+1,1), Y=XN(1,2),
     &              DIM1=NELEB)
            CALL OV('X=X+Y   ', X=XM(  NSEG11+1,2), Y=XN(1,2),
     &              DIM1=NELEB)
            CALL OV('X=X+Y   ', X=XM(2*NSEG11+1,1), Y=XN(1,3),
     &              DIM1=NELEB)
            CALL OV('X=X+Y   ', X=XM(2*NSEG11+1,2), Y=XN(1,3),
     &              DIM1=NELEB)
          ELSE
            CALL OV('X=X+Y   ', X=XM(1,1), Y=XN(1,1), DIM1=NELEB)
            CALL OV('X=X+Y   ', X=XM(1,2), Y=XN(1,1), DIM1=NELEB)
          ENDIF
!
        ELSEIF(TYPEXM(1:1).EQ.'S'.AND.TYPEXN(1:1).EQ.'S') THEN
!
!         CASE WHERE BOTH MATRICES ARE SYMMETRICAL
          IF(IELM1.EQ.13.AND.IELN1.EQ.2) THEN
!           HERE XN(NELEBX,3)
            CALL OV('X=X+Y   ', X=XM(         1,1), Y=XN(1,1),
     &              DIM1=NELEB)
            CALL OV('X=X+Y   ', X=XM(  NSEG11+1,1), Y=XN(1,2),
     &              DIM1=NELEB)
            CALL OV('X=X+Y   ', X=XM(2*NSEG11+1,1), Y=XN(1,3),
     &              DIM1=NELEB)
          ELSE
            CALL OV('X=X+Y   ', X=XM(1,1), Y=XN(1,1), DIM1=NELEB)
          ENDIF
!
        ELSE
!
          WRITE(LU,99) TYPEXM(1:1),OP(1:8),TYPEXN(1:1)
          CALL PLANTE(1)
          STOP
!
        ENDIF
!
!-----------------------------------------------------------------------
!
      ELSE
!
        WRITE(LU,71) OP
71      FORMAT(1X,'OMSEGBOR (BIEF) : UNKNOWN OPERATION : ',A8)
        CALL PLANTE(1)
        STOP
!
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
