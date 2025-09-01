!> @brief EXTRUDES THE 2D ARRAY NUMLIQ TO 3D, FOR POINTS AND ELEMENTS
!!
!! @param[in,out] NUMLIQ
!! @param[in,out] NUMLIQ_ELM
!! @param[in]     NPLAN
!! @param[in]     NPTFR2
!! @param[in]     IKLBOR     CONNECTIVITY OF BOUNDARY SEGMENTS IN 2D
!! @param[in]     NELEB      NUMBER OF BOUNDARY ELEMENTS
!! @param[in]     NELEBX     MAXIMUM NUMBER OF BOUNDARY ELEMENTS
      SUBROUTINE NUMLIQ_3D
     &(NUMLIQ,NUMLIQ_ELM,NPLAN,NPTFR2,IKLBOR,NELEB,NELEBX)
!
      USE BIEF
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)           :: NPTFR2,NPLAN,NELEB,NELEBX
      INTEGER, INTENT(IN)           :: IKLBOR(NELEBX,2)
      INTEGER, INTENT(INOUT)        :: NUMLIQ(NPTFR2*NPLAN)
      TYPE(BIEF_OBJ), INTENT(INOUT) :: NUMLIQ_ELM
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I,K,KP1,IETAGE,IELEB
!
!-----------------------------------------------------------------------
!
!     EXTENDING NUMLIQ ON THE VERTICAL
!
      DO I=2,NPLAN
        DO K=1,NPTFR2
          NUMLIQ((I-1)*NPTFR2+K)=NUMLIQ(K)
        ENDDO
      ENDDO
!
!-----------------------------------------------------------------------
!
!     BUILDING NUMLIQ_ELM
!
      IF(NUMLIQ_ELM%ELM.EQ.70) THEN
!
!       QUADRILATERAL ON THE LATERAL BOUNDARIES
!
        DO IELEB = 1,NELEB
          K  =IKLBOR(IELEB,1)
          KP1=IKLBOR(IELEB,2)
          IF(NUMLIQ(K).EQ.NUMLIQ(KP1)) THEN
!           ELEMENTS BETWEEN TWO POINTS OF THE SAME BOUNDARY
            DO IETAGE = 1,NPLAN-1
              NUMLIQ_ELM%I((IETAGE-1)*NELEB+IELEB)=NUMLIQ(K)
            ENDDO
          ELSE
!           OTHER CASES, 0
            DO IETAGE = 1,NPLAN-1
              NUMLIQ_ELM%I((IETAGE-1)*NELEB+IELEB)=0
            ENDDO
          ENDIF
        ENDDO
!
      ELSEIF(NUMLIQ_ELM%ELM.EQ.60) THEN
!
!       TRIANGLES ON THE LATERAL BOUNDARIES
!
        DO IELEB = 1,NELEB
          K  =IKLBOR(IELEB,1)
          KP1=IKLBOR(IELEB,2)
          IF(NUMLIQ(K).EQ.NUMLIQ(KP1)) THEN
!           ELEMENTS BETWEEN TWO POINTS OF THE SAME BOUNDARY
            DO IETAGE = 1,NPLAN-1
              NUMLIQ_ELM%I((IETAGE-1)*2*NELEB+IELEB      )=NUMLIQ(K)
              NUMLIQ_ELM%I((IETAGE-1)*2*NELEB+IELEB+NELEB)=NUMLIQ(K)
            ENDDO
          ELSE
!           OTHER CASES, 0
            DO IETAGE = 1,NPLAN-1
              NUMLIQ_ELM%I((IETAGE-1)*2*NELEB+IELEB      )=0
              NUMLIQ_ELM%I((IETAGE-1)*2*NELEB+IELEB+NELEB)=0
            ENDDO
          ENDIF
        ENDDO
!
      ELSE
        WRITE(LU,*) 'NUMLIQ_3D: UNKNOWN ELEMENT FOR NUMLIQ_ELM'
        CALL PLANTE(1)
        STOP
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
