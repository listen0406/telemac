!                   *******************
                    SUBROUTINE SET_HALO
!                   *******************
!
     &(FC,MESH2D,NPOIN2,NPOIN3,NPLAN)
!
!***********************************************************************
! BIEF
!***********************************************************************
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_HALO
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NPOIN2,NPOIN3,NPLAN
!
      DOUBLE PRECISION, INTENT(INOUT) :: FC(NPOIN3)
!
      TYPE(BIEF_MESH), INTENT(IN) :: MESH2D
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IL,IKA1,IPA1,PARACO_MSG_TAG1
      INTEGER NUM_NEIGH,NUM_BYTE,IPAIR,K
      INTEGER ELNO,IPLAN,ICOUNT
      INTEGER I1,I2,I3,I1_3D,I2_3D,I3_3D,I
!
!-----------------------------------------------------------------------
!
      DATA PARACO_MSG_TAG1 /5000/
!
!----------------------------------------------------------------------
!
      SAVE
!
      NUM_NEIGH = MESH2D%NB_NEIGHB
!
!     MESSAGE TAG UPDATE
!
      IF (PARACO_MSG_TAG1.LT.1000000) THEN
        PARACO_MSG_TAG1 = PARACO_MSG_TAG1 + 1
      ELSE
        PARACO_MSG_TAG1 = 5000
      ENDIF
!
!     RECEIVE STEP
!
      IKA1 = EL_LIST2_MAX
      NUM_BYTE = IKA1*NPLAN*3
      DO IL = 1,NUM_NEIGH
        IPA1 = MESH2D%LIST_SEND%I(IL)
        CALL P_IREAD(VECTOR_RECEIVE(1,IL),NUM_BYTE,8,
     $               IPA1,PARACO_MSG_TAG1,RECV_REQ1(IL))            
      END DO
!
!     SEND STEP
!
      DO IL = 1,NUM_NEIGH
        IPA1 = MESH2D%LIST_SEND%I(IL)
        IPAIR = PAIRS(IPID+1,IPA1+1)
        K = 1
        DO I = 1,IKA1
          IF (IPID.LT.IPA1) THEN
            ELNO = EL_LIST2(I,IPAIR)
          ELSE
            ELNO = EL_LIST3(I,IPAIR)
          ENDIF
          IF (ELNO.GT.0) THEN
            I1 = MESH2D%IKLE%I(ELNO)
            I2 = MESH2D%IKLE%I(ELNO+MESH2D%NELEM)
            I3 = MESH2D%IKLE%I(ELNO+MESH2D%NELEM*2)
            DO IPLAN = 1,NPLAN
              I1_3D = (IPLAN-1)*NPOIN2 + I1
              I2_3D = (IPLAN-1)*NPOIN2 + I2
              I3_3D = (IPLAN-1)*NPOIN2 + I3
              VECTOR_SEND(K,IL) = FC(I1_3D)
              VECTOR_SEND(K+1,IL) = FC(I2_3D)
              VECTOR_SEND(K+2,IL) = FC(I3_3D)
              K = K + 3
            END DO
          ELSE
            DO IPLAN = 1,NPLAN
              VECTOR_SEND(K,IL) = 0.D0
              VECTOR_SEND(K+1,IL) = 0.D0
              VECTOR_SEND(K+2,IL) = 0.D0
              K = K + 3
            END DO
          ENDIF
        END DO
        CALL P_IWRIT(VECTOR_SEND(1,IL),NUM_BYTE,8,
     $               IPA1,PARACO_MSG_TAG1,SEND_REQ1(IL))
      END DO
!
!     WAIT RECEIVED MESSAGES
!
      DO IL = 1,NUM_NEIGH
        CALL P_WAIT_PARACO(RECV_REQ1(IL),1)
        IPA1 = MESH2D%LIST_SEND%I(IL)
        IPAIR = PAIRS(IPID+1,IPA1+1)
        K = 1
        DO I = 1,IKA1
          IF (IPID.LT.IPA1) THEN
            ICOUNT = COUNT_LIST3(I,IPAIR)
          ELSE
            ICOUNT = COUNT_LIST2(I,IPAIR)
          ENDIF
          IF (ICOUNT.GT.0) THEN
            DO IPLAN = 1,NPLAN
              FC1_LIST(ICOUNT,IPLAN) = VECTOR_RECEIVE(K,IL)
              FC2_LIST(ICOUNT,IPLAN) = VECTOR_RECEIVE(K+1,IL)
              FC3_LIST(ICOUNT,IPLAN) = VECTOR_RECEIVE(K+2,IL)
              K = K + 3
            END DO
          ENDIF
        END DO
      END DO
!
      CALL P_WAIT_PARACO(SEND_REQ1,NUM_NEIGH)
!
!-----------------------------------------------------------------------
!
      END
