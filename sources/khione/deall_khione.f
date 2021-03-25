!                   ***********************
                    SUBROUTINE DEALL_KHIONE
!                   ***********************
!
!***********************************************************************
! KHIONE   V7P3
!***********************************************************************
!
!brief    Memory deallocation of structures, aliases, blocks...
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_KHIONE
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      CALL BIEF_DEALLOBJ(VARSOR)
!     THERMAL BUDGET
      CALL BIEF_DEALLOBJ(PHCL)
      CALL BIEF_DEALLOBJ(PHRI)
      CALL BIEF_DEALLOBJ(PHPS)
      CALL BIEF_DEALLOBJ(PHIB)
      CALL BIEF_DEALLOBJ(PHIE)
      CALL BIEF_DEALLOBJ(PHIH)
      CALL BIEF_DEALLOBJ(PHIP)
      CALL BIEF_DEALLOBJ(PHIW)
      CALL BIEF_DEALLOBJ(SUMPH)
      CALL BIEF_DEALLOBJ(SUMPH_ICE)
!
!     FRAZIL ICE
      CALL BIEF_DEALLOBJ(SEED)
      CALL BIEF_DEALLOBJ(TMELT)
      CALL BIEF_DEALLOBJ(KGM)
      CALL BIEF_DEALLOBJ(EPSGM)
      CALL BIEF_DEALLOBJ(ALPGM)
      CALL BIEF_DEALLOBJ(NUTGM)
      IF(THERMAL_BUDGET) THEN
        CALL BIEF_DEALLOBJ(FRZL)
        CALL BIEF_DEALLOBJ(NBP)
        CALL BIEF_DEALLOBJ(NTOT)
        CALL BIEF_DEALLOBJ(CTOT)
        CALL BIEF_DEALLOBJ(TEMP)
        CALL BIEF_DEALLOBJ(SAL)
      ENDIF
!
      CALL BIEF_DEALLOBJ(ANFEM)
!
      CALL BIEF_DEALLOBJ(THETA0)
      CALL BIEF_DEALLOBJ(THETA1)
      CALL BIEF_DEALLOBJ(BETA1)
      CALL BIEF_DEALLOBJ(VBB)
      CALL BIEF_DEALLOBJ(THIFEM)
      CALL BIEF_DEALLOBJ(THIFEMS)
      CALL BIEF_DEALLOBJ(THIFEMF)
      CALL BIEF_DEALLOBJ(HUN)
      CALL BIEF_DEALLOBJ(ICESTR)
      CALL BIEF_DEALLOBJ(VZ)
      CALL BIEF_DEALLOBJ(TCR)
!
      CALL BIEF_DEALLOBJ(ICETYPE)
      CALL BIEF_DEALLOBJ(ICETYPEP)
      CALL BIEF_DEALLOBJ(ICELOC)
      CALL BIEF_DEALLOBJ(IT1)
      CALL BIEF_DEALLOBJ(IT2)
!
      CALL BIEF_DEALLOBJ(MSKSEC)
!
!-----------------------------------------------------------------------
!
      CALL BIEF_DEALLOBJ(TB)
!
      CALL BIEF_DEALLOBJ(BM1)
      CALL BIEF_DEALLOBJ(BM2)
      CALL BIEF_DEALLOBJ(CV1)
      CALL BIEF_DEALLOBJ(CV2)
      CALL BIEF_DEALLOBJ(CV3)
      CALL BIEF_DEALLOBJ(CV4)
!
!-----------------------------------------------------------------------
!

      !lecdon_khione
      IF(NTOTCLOG.GT.0) THEN
        DEALLOCATE(LINES%CELLS)
        IF(NFRCLOG.GT.0) DEALLOCATE(NUMCLOG)
        IF(NSECLOG.GT.0) DEALLOCATE(SECLOG)
        IF(NSECLOG.GT.0) DEALLOCATE(UN1)
        IF(NSECLOG.GT.0) DEALLOCATE(UN2)
        DEALLOCATE(CLOG_TLGTH)
        DEALLOCATE(CLOG_TWDTH)
        DEALLOCATE(CLOG_VLGTH)
        DEALLOCATE(CLOG_VWDTH)
        DEALLOCATE(CLOG_VOLUM)
      ENDIF

      DEALLOCATE(RK_FRZL)
      DEALLOCATE(EK_FRZL)
      DEALLOCATE(VK_FRZL)
      DEALLOCATE(NUSST)
      DEALLOCATE(VBK)

      ! section_khione
      IF(ALLOCATED(LISTE_FS)) THEN
        DEALLOCATE(LISTE_FS)
      ENDIF
      IF(ALLOCATED(NSEG_FS)) THEN
        DEALLOCATE(NSEG_FS)
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
