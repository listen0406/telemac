!                   *******************
                    SUBROUTINE SETPARAM
!                   *******************
!***********************************************************************
! TOMAWAC   V8P4
!***********************************************************************
!
!brief    SET PARAMETERS ACCORDING TO CHOSEN PARAMETRISATION
      USE DECLARATIONS_TOMAWAC
      USE INTERFACE_TOMAWAC, EX_SETPARAM => SETPARAM
      IMPLICIT NONE
      IF (PARAM.EQ.1) THEN
        ! PARAMETRISATIOIN WAM4
        SVENT=1
        SMOUT=1
        STRIF=1
      ELSEIF (PARAM.EQ.2) THEN
        ! PARAMETRISATIOIN BAJ
        CBAJ=1
        LIMIT=3
        SVENT=1
        SMOUT=1
        STRIF=1
        CMOUT1=2.1D0
        CMOUT2=0.4D0
        ALPHA=0.0095D0
      ELSEIF (PARAM.EQ.3) THEN
        ! PARAMETRISATION T471F (WW3)
        SVENT=1
        SMOUT=3
        BETAM=1.33D0
        ALPHA=0.0095D0
        DECAL=0.006D0
      ENDIF
      RETURN
      END
