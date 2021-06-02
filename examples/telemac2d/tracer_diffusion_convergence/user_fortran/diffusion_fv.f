!                   ***********************
                    SUBROUTINE DIFFUSION_FV
!                   ***********************
!
     &(CE,DT,LEO,GPRDTIME,FLUXT,IVIS,FLBOR)
!
!***********************************************************************
! TELEMAC2D   V6P1                                   21/08/2010
!***********************************************************************
!
!brief    PARSER TO CALL THE DIFFUSION ROUTINE.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!>@param  [in,out]  CE         FLUX AT TIME N
!>@param  [in,out]  DT         TIME STEP
!>@param  [in,out]  LEO        LOGICAL FOR GRAPHICAL OUTPUT
!>@param  [in,out]  GPRDTIME   TEST TIME STEP BIGGER THAN GRAPHIC OUTPUT
!>@param  [in,out]  FLUXT      FLUX FOR TRACER AT TIME N
!>@param  [in]      IVIS       OPTION FOR THE DIFFUSION OF VELOCITIES
!>@param  [in]      FLBOR      BOUNDARY MASS FLUXES
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_TELEMAC, ONLY: KDIR,KNEU,KDDL,KLOG,KSORT,
     &                                KENT,KENTU
      USE DECLARATIONS_TELEMAC2D, ONLY:MESH,IKLE,U,V,TN,NPOIN,NPTFR,
     &                                 PROPNU,MVISUV,MVIST,NTRAC,DIFNU,
     &                                 DIFT,LIMTRA,LITBOR,LIUBOR,
     &                                 TBOR,UBOR,VBOR,VISC
      USE INTERFACE_TELEMAC2D, EX_DIFF_FV => DIFFUSION_FV
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      LOGICAL, INTENT(INOUT)          :: LEO
      INTEGER, INTENT(IN)             :: IVIS
      DOUBLE PRECISION, INTENT(INOUT) :: CE(NPOIN,3)
      DOUBLE PRECISION, INTENT(INOUT) :: DT
      DOUBLE PRECISION, INTENT(INOUT) :: GPRDTIME
      TYPE(BIEF_OBJ), INTENT(INOUT)   :: FLUXT
      TYPE(BIEF_OBJ), INTENT(IN)      :: FLBOR
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I,ITRAC,K,IS
      INTEGER CLT(NPTFR),LIDU(NPTFR),LIDV(NPTFR)
      DOUBLE PRECISION FLUX(NPOIN)
      DOUBLE PRECISION TDBOR(NPTFR),DIFNUT(NPOIN)
!
!     ********************
!     DIFFUSION ON U AND V
!     ********************
      IF(IVIS.NE.0.AND.PROPNU.NE.0.D0) THEN
!
!       SET BOUNDARY CONDITION FOR THE DIFFUSION OF VELOCITY
        DO K=1,NPTFR
          LIDU(K) = KNEU
          LIDV(K) = KNEU
!
!         IMPOSED VELOCITY AND INLET
          IF((LIUBOR%I(K).EQ.KENT).OR.(LIUBOR%I(K).EQ.KENTU)) THEN
            IF(FLBOR%R(K).LT.0.D0) THEN
              LIDU(K) = KDIR
              LIDV(K) = KDIR
            ENDIF
          ENDIF
        ENDDO
!
!       COMPUTE DIFFUSION FLUX ON U
        CALL DIFFUSION_FLUX_FV(IKLE%I,U%R,MESH%DPX%R,MESH%DPY%R,FLUX,
     &                         MESH%VNOIN%R,MESH%ELTSEG%I,MESH%NUBO%I,
     &                         MESH%IFABOR%I,DT,LEO,GPRDTIME,MVISUV,
     &                         VISC%R,MESH%COORDG%R,MESH%COORDS%R,
     &                         LIDU,UBOR%R)
        DO I=1,NPOIN
          CE(I,2) = CE(I,2) + FLUX(I)
        ENDDO
!       COMPUTE DIFFUSION FLUX ON V
        CALL DIFFUSION_FLUX_FV(IKLE%I,V%R,MESH%DPX%R,MESH%DPY%R,FLUX,
     &                         MESH%VNOIN%R,MESH%ELTSEG%I,MESH%NUBO%I,
     &                         MESH%IFABOR%I,DT,LEO,GPRDTIME,MVISUV,
     &                         VISC%R,MESH%COORDG%R,MESH%COORDS%R,
     &                         LIDV,VBOR%R)
        DO I=1,NPOIN
          CE(I,3) = CE(I,3) + FLUX(I)
        ENDDO
      ENDIF
!
!     **************
!     DIFFUSION ON T
!     **************
      IF(NTRAC.GT.0.AND.DIFT) THEN
        DO ITRAC=1,NTRAC
!
          DO I=1,NPOIN
            DIFNUT(I) = DIFNU(ITRAC)
          ENDDO

!         SET BOUNDARY CONDITION FOR THE DIFFUSION OF TRACERS
          DO K=1,NPTFR
            IS = MESH%NBOR%I(K)
            CLT(K) = LITBOR%ADR(ITRAC)%P%I(K)
            TDBOR(K) = TBOR%ADR(ITRAC)%P%R(K)
!
! TODO
!!           IMPOSED TRACER VALUE
!            IF(CLT(K).EQ.KENT) THEN
!             IF OUTLET, TRACER IMPOSED AT THE LAST VALUE
!              IF(FLBOR%R(K).GT.0.D0) THEN
!                TDBOR(K) = TN%ADR(ITRAC)%P%R(IS)
!                CLT(K) = KENT
!              ENDIF
!!
!!           FREE TRACER VALUE
!            ELSEIF(CLT(K).EQ.KSORT) THEN
!!             IF INLET, TRACER IMPOSED AT THE LAST VALUE
!              IF(FLBOR%R(K).LT.0.D0) THEN
!                TDBOR(K) = TN%ADR(ITRAC)%P%R(IS)
!                CLT(K) = KENT
!              ENDIF
!            ENDIF
! TODO
!
!           FROM PHYSICAL TO TECHNICAL CONDITIONS
            IF(CLT(K).EQ.KENT ) THEN
              LIMTRA%I(K) = KDIR
!
            ELSEIF(CLT(K).EQ.KSORT) THEN
! TODO
              LIMTRA%I(K) = KDIR !KDDL
! TODO
!
            ELSEIF(CLT(K).EQ.KLOG ) THEN
              LIMTRA%I(K) = KNEU
            ELSE
!             ERROR, UNKNOWN VALUE OF LITBOR
              WRITE(LU,12) K, CLT(K)
12            FORMAT(1X,'DIFFIN: POINT ',1I6,' LITBOR= ',1I6,' ?????')
              CALL PLANTE(1)
              STOP
            ENDIF

          ENDDO
!
!         COMPUTE DIFFUSION FLUX ON TRACER
          CALL DIFFUSION_FLUX_FV(IKLE%I,TN%ADR(ITRAC)%P%R,MESH%DPX%R,
     &                           MESH%DPY%R,FLUX,MESH%VNOIN%R,
     &                           MESH%ELTSEG%I,MESH%NUBO%I,
     &                           MESH%IFABOR%I,DT,LEO,GPRDTIME,
     &                           MVIST(ITRAC),DIFNUT,
     &                           MESH%COORDG%R,MESH%COORDS%R,
     &                           LIMTRA%I,TDBOR)
          DO I=1,NPOIN
            FLUXT%ADR(ITRAC)%P%R(I) = FLUXT%ADR(ITRAC)%P%R(I) + FLUX(I)
          ENDDO
        ENDDO
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
