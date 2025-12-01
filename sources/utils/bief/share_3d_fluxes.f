!> @brief Shares assembled fluxes between sub-domains.
!!        Only one sub-domain will receive the whole flux to be treated.
!!
!! @warning MUST NOT BE CALLED WHEN NCSIZE = 0
!!
!! @param[in,out] FLUX  FLUXES TO BE SHARED
!! @param[in]     NPLAN NUMBER OF PLANES
!! @param[in,out] MESH2 2D MESH
!! @param[in,out] MESH3 3D MESH
!! @param[in]     OPT   1 : HORIZONTAL AND VERTICAL SEGMENTS ONLY
!!                      2 : ALL SEGMENTS
      SUBROUTINE SHARE_3D_FLUXES
     &(FLUX,NPLAN,MESH2,MESH3,OPT)
!
      USE BIEF, EX_SHARE_3D_FLUXES => SHARE_3D_FLUXES
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NPLAN,OPT
!
      TYPE(BIEF_MESH) , INTENT(INOUT) :: MESH2,MESH3
!
      DOUBLE PRECISION, INTENT(INOUT) :: FLUX(*)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IPLAN,NSEG,NSEGH,NSEGV,NPOIN2,I,I3D,I2D,IAD
!
!-----------------------------------------------------------------------
!
      NSEG=MESH2%NSEG
      NPOIN2=MESH2%NPOIN
      NSEGH=NSEG*NPLAN
      NSEGV=NPOIN2*(NPLAN-1)
!
!     HORIZONTAL FLUXES
!
      DO IPLAN=1,NPLAN
        CALL MULT_INTERFACE_SEG(FLUX(1+(IPLAN-1)*NSEG:IPLAN*NSEG),
     &                          MESH2%NH_COM_SEG%I,
     &                          MESH2%NH_COM_SEG%DIM1,
     &                          MESH2%NB_NEIGHB_SEG,
     &                          MESH2%NB_NEIGHB_PT_SEG%I,
     &                          MESH2%LIST_SEND_SEG%I,MESH2%NSEG)
      ENDDO
!
!     VERTICAL FLUXES (SAME NUMBERING AS POINTS, SO FAC%R(I))
!
      IAD=1
      DO I=1,NPTIR
!       I2D=NACHB(1,I) WITH NACHB OF SIZE NACHB(NBMAXNSHARE,NPTIR)
!       IAD IS (I-1)*NBMAXNSHARE+1
        I2D=MESH2%NACHB%I(IAD)
        DO IPLAN=1,NPLAN-1
          I3D=(IPLAN-1)*NPOIN2+I2D
          FLUX(NSEGH+I3D)=FLUX(NSEGH+I3D)*MESH3%IFAC%I(I3D)
        ENDDO
        IAD=IAD+NBMAXNSHARE
      ENDDO
!
!     CROSSED FLUXES (SEE STOSEG41 FOR STORAGE). THERE ARE 2*NESG
!     PER LAYER AND NPLAN-1 LAYER. HERE ORISEG=1 AND ORISEG=2 SEGMENTS
!     ARE MULTIPLIED BY THE SAME NUMBER, SO GIVEN HOW THE NUMBERING
!     IS BUILT IT IS AS IF WE HAVE 2*NPLAN-2 LAYERS OF HORIZONTAL SEGMENTS
!
      IF(OPT.EQ.2) THEN
        DO IPLAN=1,2*(NPLAN-1)
          CALL MULT_INTERFACE_SEG(FLUX(1+NSEGH+NSEGV+(IPLAN-1)*NSEG:
     &                                   NSEGH+NSEGV+ IPLAN   *NSEG),
     &                            MESH2%NH_COM_SEG%I,
     &                            MESH2%NH_COM_SEG%DIM1,
     &                            MESH2%NB_NEIGHB_SEG,
     &                            MESH2%NB_NEIGHB_PT_SEG%I,
     &                            MESH2%LIST_SEND_SEG%I,MESH2%NSEG)
        ENDDO
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END

