!                    ***************
                     SUBROUTINE BORH
!                    ***************
!
!
!***********************************************************************
! ARTEMIS   V7P2                                     Nov 2016
!***********************************************************************
!
!brief    TAKES INTO ACCOUNT USER-SPECIFIED BOUNDARY CONDITIONS.
!+              THEY ARE GIVEN BY SEGMENT.
!
!history  J-M HERVOUET (LNH)
!+
!+
!+   LINKED TO BIEF 5.0
!
!history  D. AELBRECHT (LNH)
!+        21/08/2000
!+        V5P1
!+
!
!history  C. DENIS (SINETICS)
!+        18/03/2010
!+        V6P0
!+
!
!history  N.DURAND (HRW), S.E.BOURBAN (HRW)
!+        13/07/2010
!+        V6P0
!+   Translation of French comments within the FORTRAN sources into
!+   English comments
!
!history  N.DURAND (HRW), S.E.BOURBAN (HRW)
!+        21/08/2010
!+        V6P0
!+   Creation of DOXYGEN tags for automated documentation and
!+   cross-referencing of the FORTRAN sources
!
!history  N.DURAND (HRW)
!+        November 2016
!+        V7P2
!+   BORH void for general use now that wave / boundary parameters
!+   can be read from cli file, and that TETAB is assigned before
!+   call to BORH for all cases (uni or multidirectional waves)
!+   The subroutine can still be used for advanced definition of
!+   boundaries or if the user chooses not to use the cli file, but
!+   does nothing by default
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!    This progrma is linked to the mesh
!        borme_3_cl (et geo)
!        distance de 3 m entre points de calcul
!
!    Les frontieres houle incidente et sortie libre correspondent
!    au cas de houles venant de l'Est (90degree)
!
!    Les coef de reflexion sont pris egaux a:
!         0.15   (talus d'enrochements)
!         1     (bassins du port - mur verticaux)
!         0.05    (plage et cote basse)
      USE BIEF
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_ARTEMIS
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
      DOUBLE PRECISION PI
!
      INTRINSIC COS,SIN,ATAN
      INTEGER I,JB
!
!-----------------------------------------------------------------------
!
      PI = 4.D0 * ATAN( 1.D0 )
!
!-----------------------------------------------------------------------
!
! ALL ANGLES ARE IN  DEGREES
!                    -------
! ---------------------------------------
! EXAMPLE
! ---------------------------------------
!
!      DO I=1,NPTFR
!        JB=BOUNDARY_COLOUR%I(I)
!!       SOLID BOUNDARY
!        IF(JB.GE.2.AND.JB.LE.139)THEN
!          RP%R(I) = 1.D0
!          TETAP%R(I) = 90.D0
!          ALFAP%R(I) = 0.D0
!        ENDIF
!      ENDDO
!
! RP     COEFFICIENTS DE REFLEXION DES PAROIS
!
! TETAP  ANGLE D'ATTAQUE DE LA HOULE SUR LES LIMITES
!        PAS SEULEMENT LES PAROIS, MAIS AUSSI LES
!        LES FRONTIERES LIQUIDES
!        (COMPTE PAR RAPPORT A LA NORMALE EXTERIEURE
!         DANS LE SENS DIRECT)
!
! ALFAP  DEPHASAGE INDUIT PAR LA PAROI ENTRE L'ONDE
!        REFLECHIE ET L'ONDE INCIDENTE (SI ALFAP EST
!        POSITIF, L'ONDE REFLECHIE EST EN RETARD)
!
! HB     HAUTEUR DE LA HOULE AUX FRONTIERES OUVERTES
!
! TETAB  ANGLE D'ATTAQUE DE LA HOULE (FRONT. OUV.)
!        (COMPTE PAR RAPPORT A L'AXE DES X DANS LE
!         SENS DIRECT)
!
! TETAH  ANGLE DE PROPAGATION DE LA HOULE
!
! NPTFR  NOMBRE DE POINTS FRONTIERE.
! INITIALIZATION OF VARIABLES TO DEFAULT VALUE
! ---------------------------------------
      TETAB%R(:) = TETAH
      HB%R(:)    = 0.D0
      TETAP%R(:) = 0.D0
      ALFAP%R(:) = 0.D0
      RP%R(:)    = 0.D0
!
      DO I=1,NPTFR
        JB=BOUNDARY_COLOUR%I(I)
!
!**************************************************
! Boundary conditions on solid boundaries
!**************************************************
! limite Nord du modele (h<5m): paroi absorbante
        IF(JB.GE.570.AND.JB.LE.641)THEN
          RP%R(I) = 0.0D0
          TETAP%R(I) = 0.D0
          ALFAP%R(I) = 0.D0
        ENDIF
!
!   plage au Nord Ouest
        IF(JB.GE.642.AND.JB.LE.703)THEN
          RP%R(I)     = 0.05D0
          TETAP%R(I)  = 0.D0
          ALFAP%R(I)  = 0.D0
        ENDIF
!
!   enrochements perpendiculaires a la plage
        IF(JB.GE.704.AND.JB.LE.784)THEN
          RP%R(I) = 0.15D0
          TETAP%R(I) = 45.D0
          ALFAP%R(I) = 0.D0
        ENDIF
!
!   plage et cote basse
        IF(JB.GE.785.AND.JB.LE.947)THEN
          RP%R(I) = 0.05D0
          TETAP%R(I) = 0.D0
          ALFAP%R(I) = 0.D0
        ENDIF
!
! bassins du port de Borme et capitainerie (ile)
        IF(JB.GE.948.AND.JB.LE.1029)THEN
          RP%R(I) = 1.D0
          TETAP%R(I) = 0.D0
          ALFAP%R(I) = 0.D0
        ENDIF
        IF(JB.GE.1.AND.JB.LE.267)THEN
          RP%R(I) = 1.D0
          TETAP%R(I) = 0.D0
          ALFAP%R(I) = 0.D0
        ENDIF
!
!   musoir et digue du port en enrochements
        IF(JB.GE.268.AND.JB.LE.331)THEN
          RP%R(I) = 0.15D0
          TETAP%R(I) = 0.D0
          ALFAP%R(I) = 0.D0
        ENDIF
!
!**************************************************
! Boundary condition on liquid boundaries
!**************************************************
! limite sud: Onde Incidente
        IF(JB.GE.332.AND.JB.LE.406)THEN
          HB%R(I) = 2.D0
          TETAB%R(I) = 180.D0
          TETAP%R(I) = 63.D0
        ENDIF
!
! limite Est : Onde Incidente
        IF(JB.GE.407.AND.JB.LE.497)THEN
          HB%R(I) = 2.D0
          TETAB%R(I) = 180.D0
          TETAP%R(I) = 0.D0
        ENDIF
!
! limite nord: Onde incidente tant que Prof>5m
        IF(JB.GE.498.AND.JB.LE.569)THEN
          HB%R(I) = 2.D0
          TETAB%R(I) = 180.D0
          TETAP%R(I) = 73.D0
        ENDIF

      ENDDO !I=1,NPTFR

      RETURN
      END
