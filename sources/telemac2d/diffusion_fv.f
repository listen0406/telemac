!                   ***********************
                    SUBROUTINE DIFFUSION_FV
!                   ***********************
!
     &(CE,DT,LEO,GPRDTIME,FLUXT,IVIS)
!
!***********************************************************************
! TELEMAC2D   V6P1                                   21/08/2010
!***********************************************************************
!
!brief    PARSER TO CALL THE DIFFUSION ROUTINE.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| CE             |<--| DIFFUSION TERM
!| DT             |<->| TIME STEP
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_TELEMAC2D, ONLY:MESH,IKLE,U,V,TN,NPOIN,
     &                                 PROPNU,MVISUV,MVIST,NTRAC,DIFNU,
     &                                 DIFT,LIMTRA,LIUBOR,LIVBOR,
     &                                 TBOR,UBOR,VBOR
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
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
      INTEGER I,ITRAC
      DOUBLE PRECISION FLUX(NPOIN)
!
      IF(IVIS.NE.0.AND.PROPNU.NE.0.D0) THEN
!
!     DIFFUSION ON U
!
        CALL DIFFUSION_FLUX_FV(IKLE%I,U%R,MESH%DPX%R,MESH%DPY%R,FLUX,
     &                         MESH%VNOIN%R,MESH%ELTSEG%I,MESH%NUBO%I,
     &                         MESH%IFABOR%I,DT,LEO,GPRDTIME,MVISUV,
     &                         PROPNU,MESH%COORDG%R,MESH%COORDS%R,
     &                         LIUBOR%I,UBOR%R)
        DO I=1,NPOIN
          CE(I,2) = CE(I,2) + FLUX(I)
        ENDDO
!
!     DIFFUSION ON V
!
        CALL DIFFUSION_FLUX_FV(IKLE%I,V%R,MESH%DPX%R,MESH%DPY%R,FLUX,
     &                         MESH%VNOIN%R,MESH%ELTSEG%I,MESH%NUBO%I,
     &                         MESH%IFABOR%I,DT,LEO,GPRDTIME,MVISUV,
     &                         PROPNU,MESH%COORDG%R,MESH%COORDS%R,
     &                         LIVBOR%I,VBOR%R)
        DO I=1,NPOIN
          CE(I,3) = CE(I,3) + FLUX(I)
        ENDDO
      ENDIF
!
!     DIFFUSION ON T
!
      IF(NTRAC.GT.0.AND.DIFT) THEN
        DO ITRAC=1,NTRAC
          CALL DIFFUSION_FLUX_FV(IKLE%I,TN%ADR(ITRAC)%P%R,MESH%DPX%R,
     &                           MESH%DPY%R,FLUX,MESH%VNOIN%R,
     &                           MESH%ELTSEG%I,MESH%NUBO%I,
     &                           MESH%IFABOR%I,DT,LEO,GPRDTIME,
     &                           MVIST(ITRAC),DIFNU(ITRAC),
     &                           MESH%COORDG%R,MESH%COORDS%R,
     &                           LIMTRA%I,TBOR%ADR(ITRAC)%P%R)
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
