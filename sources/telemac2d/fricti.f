!> @brief COMPUTES THE FRICTION TERMS IN THEIR IMPLICIT FORM.
!!        THEY WILL BE ADDED TO MATRICES AM2 AND AM3 IN PROCU3.
!!
!! @param[in,out] FU_IMP IMPLICIT SOURCE TERM DUE TO FRICTION, ALONG X
!! @param[in,out] FV_IMP IMPLICIT SOURCE TERM DUE TO FRICTION, ALONG Y
!! @param[in,out] FUDRAG DRAG FORCE ALONG X
!! @param[in,out] FVDRAG DRAG FORCE ALONG Y
!! @param[in]     UN
!! @param[in]     VN
!! @param[in]     HN     WATER DEPTH AT TIME TN
!! @param[in]     CF     COEFFICIENT DE FROTTEMENT VARIABLE EN ESPACE
!! @param[in,out] MESH   MESH STRUCTURE
!! @param[in,out] T1     WORK BIEF_OBJ STRUCTURE
!! @param[in,out] T2     WORK BIEF_OBJ STRUCTURE
!! @param[in]     VERTIC IF YES TAKE INTO ACCOUNT VERTICAL STRUCTURES
!! @param[in]     UNSV2D INVERSE OF INTEGRALS OF TEST FUNCTIONS
!! @param[in]     MSK    IF YES, THERE IS MASKED ELEMENTS
!! @param[in]     MASKEL MASKING OF ELEMENTS
!!                       =1. : NORMAL   =0. : MASKED ELEMENT
!! @param[in]     HFROT  KEY-WORD 'DEPTH IN FRICTION TERMS'
      SUBROUTINE FRICTI
     &(FU_IMP,FV_IMP,FUDRAG,FVDRAG,UN,VN,HN,CF,MESH,T1,T2,VERTIC,
     & UNSV2D,MSK,MASKEL,HFROT)
!
      USE BIEF
      USE INTERFACE_TELEMAC2D, EX_FRICTI => FRICTI
!
      USE DECLARATIONS_SPECIAL
      
      USE DECLARATIONS_TELEMAC2D, ONLY: NGRID, DEBUG
      
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      LOGICAL, INTENT(IN)                 :: VERTIC,MSK
      INTEGER, INTENT(IN)                 :: HFROT
      TYPE(BIEF_OBJ),  INTENT(IN)         :: UN,VN,CF,UNSV2D,MASKEL
      TYPE(BIEF_OBJ),  INTENT(IN), TARGET :: HN
      TYPE(BIEF_OBJ),  INTENT(INOUT)      :: FU_IMP,FV_IMP,FUDRAG,FVDRAG
      TYPE(BIEF_OBJ),  INTENT(INOUT), TARGET :: T1,T2
      TYPE(BIEF_MESH), INTENT(INOUT)      :: MESH
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER N,IELMU,IELMH,IELMS
!
      DOUBLE PRECISION UNORM,H,HO
!
      INTRINSIC SQRT,MAX
!
      TYPE(BIEF_OBJ), POINTER :: HHN
!
!-----------------------------------------------------------------------
!
      IELMU=UN%ELM
      IELMH=HN%ELM
      IELMS=CF%ELM
!
!     SETUP THE WATE DEPTH WITH THE SAME DISCRETIZATION
!
      IF(IELMH.NE.IELMU) THEN
        CALL OS( 'X=Y     ' , X=T1 , Y=HN )
        CALL CHGDIS( T1 , IELMH , IELMU , MESH )
        HHN=>T1
      ELSE
        HHN=>HN
      ENDIF
!
      IF(IELMS.NE.IELMU) THEN
        WRITE(LU,201) IELMS,IELMU
201     FORMAT(1X,'FRICTI: DISCRETIZATION OF FRICTION:',1I6,/,
     &         1X,'DIFFERENT FROM U: ',1I6)
        CALL PLANTE(1)
        STOP
      ENDIF
!
!-----------------------------------------------------------------------
!
!     FU_IMP AND FV_IMP ARE WORKING ARRAYS
!
      CALL CPSTVC(UN,FU_IMP)
      CALL CPSTVC(VN,FV_IMP)
!
!-----------------------------------------------------------------------
!
!     BEWARE: HO HIDDEN PARAMETER
!
      HO = 3.D-2
!
      IF(HFROT.EQ.1) THEN
        DO N=1,UN%DIM1
          UNORM = SQRT(UN%R(N)**2+VN%R(N)**2)
          H = MAX(HHN%R(N),1.D-9)
!         FOLLOWING LINE TO KEEP A FRICTION ON TIDAL FLATS, IF UNORM=0
!         IDEA : IF TOO SMALL, UNORM PROGRESSIVELY REPLACED BY SQRT(G*H)
!         WHEN H TENDS TO 0. LITTLE CHANGE, BUT BIG EFFECT ON UNORM/H
          IF(H.LT.HO) UNORM=MAX(UNORM,SQRT(9.81D0*(HO-H)*H/HO))
          FU_IMP%R(N) = - 0.5D0 * CF%R(N) * UNORM / H
          FV_IMP%R(N) = FU_IMP%R(N)
        ENDDO
      ELSEIF(HFROT.EQ.2) THEN
        CALL VECTOR(T2,'=','MASVEC          ',IELMH,
     &              1.D0,HN,HN,HN,HN,HN,HN,MESH,MSK,MASKEL)
        IF(NCSIZE.GT.1) CALL PARCOM(T2,2,MESH)
        CALL OS('X=XY    ',X=T2,Y=UNSV2D)
        IF(IELMH.NE.IELMU) THEN
          CALL CHGDIS( T2 , IELMH , IELMU , MESH )
        ENDIF
        DO N=1,UN%DIM1
          UNORM = SQRT(UN%R(N)**2+VN%R(N)**2)
!         SMOOTHED OR AVERAGE DEPTH
          H = MAX(T2%R(N),1.D-9)
          IF(H.LT.HO) UNORM=MAX(UNORM,SQRT(9.81D0*(HO-H)*H/HO))
          FU_IMP%R(N) = - 0.5D0 * CF%R(N) * UNORM / H
          FV_IMP%R(N) = FU_IMP%R(N)
        ENDDO
      ELSE
        WRITE(LU,*) 'FRICTI : PARAMETRE HFROT INCONNU : ',HFROT
        WRITE(LU,*) 'FRICTI: UNKNOWN PARAMETER HFROT:',HFROT
        CALL PLANTE(1)
        STOP
      ENDIF
!
!-----------------------------------------------------------------------
!
      ! FIRST CALCULATION OF FU_DRAG FV_DRAG USING USER_DRAGFO
      IF(VERTIC) THEN
        CALL CPSTVC(UN,FUDRAG)
        CALL CPSTVC(VN,FVDRAG)
        CALL DRAGFO(FUDRAG,FVDRAG)
      ENDIF
      ! CALCULATION OF FINE GRIDS DRAGFORCE AND ADDING TO FU, FV
      IF(NGRID.GT.0)THEN
        IF(.NOT.VERTIC)THEN
          CALL CPSTVC(UN,FUDRAG)
          CALL CPSTVC(VN,FVDRAG)
        ENDIF
        IF(DEBUG.GT.0) WRITE(LU,*) 'CALLING GRID_HEADLOSSES'
        CALL GRID_HEADLOSSES(FUDRAG, FVDRAG)          
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
