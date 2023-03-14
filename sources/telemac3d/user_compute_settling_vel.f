!                   *******************************
                    SUBROUTINE USER_COMPUTE_SETTLING_VEL
!                   *******************************
!
     &(WCHU,U,V,TRAV1,TRAV2,TRAV3,S,MESH3D, IELM3,
     & NPOIN2,NPOIN3,NPLAN,MSK,MASKEL,UETCAR,TA,HN)
!
!***********************************************************************
! TELEMAC3D   V8P3                                  14/03/2023
!***********************************************************************
!
!brief    COMPUTES THE SETTLING VELOCITY AS A FUNCTION
!+        OF TEMPERATURE, SALINITY AND CONCENTRATION OF
!+        SUSPENDED SEDIMENT.
!+        CREATED FROM ALREADY EXISTING SUBROUTINE : VITCHU
!
!history  C LE NORMANT (LNH)
!+        01/08/91
!+        V5P1
!+
!
!history  JACEK A. JANKOWSKI PINXIT
!+        **/03/99
!+
!+   FORTRAN95 VERSION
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
!history  C. VILLARET & T. BENSON & D. KELLY (HR-WALLINGFORD)
!+        27/02/2014
!+        V7P0
!+   New developments in sediment merged on 25/02/2014.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| IELM3          |-->| DISCRETISATION TYPE FOR 3D
!| HN             |-->| WATER DEPTH AT TIME N
!| MASKEL         |-->| MASKING OF ELEMENTS
!|                |   | =1. : NORMAL   =0. : MASKED ELEMENT
!| MESH3D         |<->| 3D MESH
!| MSK            |-->| IF YES, THERE IS MASKED ELEMENTS.
!| NPOIN2         |-->| NUMBER OF POINTS IN 2D
!| NPOIN3         |-->| NUMBER OF POINTS IN 3D
!| NPLAN          |-->| NUMBER OF PLANES IN THE 3D MESH OF PRISMS
!| S              |-->| VOID STRUCTURE
!| SOULSBYWC      |-->| SWITCH FOR SOULSBY FLOCCULATION FORMULA
!| TA             |-->| TRACER CONCENTRATION (LAST ONE, NTRAC, IS SED)
!| TOB            |-->| BED SHEAR STRESS (INCLUDES TURBULENCE DAMPING)
!| TRAV1          |<->| WORK ARRAY
!| TRAV2          |<->| WORK ARRAY
!| TRAV3          |<->| WORK ARRAY
!| TURBA          |-->| FLOCCULATION COEFFICIENT
!| TURBB          |-->| COEFFICIENT RELATIVE TO FLOC DESTRUCTION
!| U,V            |-->| VELOCITY COMPONENTS
!| UETCAR         |-->| SQUARE OF THE FRICTION VELOCITY
!| WCHU           |<--| SEDIMENT SETTLING VELOCITY (M/S)
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
!
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_TELEMAC3D, ONLY: IND_SED
      USE DECLARATIONS_GAIA, ONLY:NSUSP_TEL,NUM_ISUSP_ICLA,
     &     FLOC,FLOC_TYPE,HINDER,HIND_TYPE,CGEL,CINI,TURBA,TURBB,
     &     XWC0,TYPE_SED
      USE INTERFACE_TELEMAC3D, EX_USER_COMPUTE_SETTLING_VEL =>
     &                         USER_COMPUTE_SETTLING_VEL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(BIEF_MESH),INTENT(INOUT) :: MESH3D
      TYPE(BIEF_OBJ), INTENT(INOUT) :: WCHU,TRAV1,TRAV2,TRAV3
      TYPE(BIEF_OBJ), INTENT(IN)    :: MASKEL,S,HN,U,V
      TYPE(BIEF_OBJ), INTENT(IN)    :: TA,UETCAR
      LOGICAL, INTENT(IN)           :: MSK
      INTEGER, INTENT(IN)           :: NPOIN2,NPOIN3,NPLAN,IELM3
!
      INTEGER ITRAC,ISUSP,IPLAN,IPOIN,IPOIN3
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
! 1. EXAMPLE OF FLOCCULATION FORMULA
!
!     DO ITRAC=IND_SED,IND_SED+NSUSP_TEL-1
!        ISUSP=ITRAC-IND_SED+1
!        IF(TYPE_SED(NUM_ISUSP_ICLA(ISUSP)).EQ.'CO') THEN
!
!         APPLY REDUCTION DUE TO TURBULENT BREAKUP OF FLOCS
!
!              CALL WCTURB(WCHU%ADR(ITRAC)%P,
!     &              XWC0(NUM_ISUSP_ICLA(ISUSP)),U,V,
!     &              TRAV1,TRAV2,TRAV3, S,MESH3D,IELM3,
!     &              NPOIN2,NPLAN,TURBA,TURBB,MSK,MASKEL,UETCAR)
!
!
!        ENDIF

!      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
