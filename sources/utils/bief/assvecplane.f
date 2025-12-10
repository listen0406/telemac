!                   **********************
                    SUBROUTINE ASSVECPLANE
!                   **********************
!
     &(X,IKLE,NELEM3,NPOIN3,NPLAN,NELMAX,W,INIT,LV,MSK,MASKEL,NDP)
!
!***********************************************************************
! BIEF   V6P1                                   21/08/2010
!***********************************************************************
!
!brief    VECTOR ASSEMBLY.
!
!warning  THIS VECTOR IS ONLY INITIALISED TO 0 IF INIT = .TRUE.
!

!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| IKLE           |-->| CONNECTIVITY TABLE
!| INIT           |-->| LOGICAL : IF TRUE X IS INITIALISED TO 0.
!| LV             |-->| VECTOR LENGTH OF THE COMPUTER
!| MASKEL         |-->| MASKING OF ELEMENTS
!|                |   | =1. : NORMAL   =0. : MASKED ELEMENT
!| MSK            |-->| IF YES, THERE IS MASKED ELEMENTS.
!| NDP            |-->| NUMBER OF POINTS PER ELEMENT
!| NPOIN          |-->| NUMBER OF POINTS IN THE 3D MESH
!| NELEM          |-->| NUMBER OF ELEMENTS IN THE MESH
!| NELMAX         |-->| FIRST DIMENSION OF IKLE AND W.
!| W              |-->| WORK ARRAY WITH A NON ASSEMBLED FORM OF THE
!|                |   | RESULT
!|                |   | W HAS DIMENSION NELMAX * NDP
!|                |   | NDP IS THE NUMBER OF POINTS IN THE ELEMENT
!| X              |<->| ASSEMBLED VECTOR
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF, EX_ASSVECPLANE => ASSVECPLANE
      USE DECLARATIONS_TELEMAC, ONLY : MODASS
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(INOUT) :: X(*)
      INTEGER         , INTENT(IN)    :: NELEM3,NELMAX,LV,NDP,NPLAN,
     &                                   NPOIN3
      INTEGER         , INTENT(IN)    :: IKLE(NELMAX,NDP)
      DOUBLE PRECISION, INTENT(IN)    :: W(NELEM3,3),MASKEL(*)
      LOGICAL         , INTENT(IN)    :: INIT,MSK

!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IDP,NELEM2,IPLAN,NPOIN2
!
!-----------------------------------------------------------------------
!   INITIALISES VECTOR X TO 0 IF(INIT)
!-----------------------------------------------------------------------
!
      IF(INIT) THEN
        CALL OV('X=C     ', X=X, C=0.D0, DIM1=NPOIN3)
      ENDIF
!
!-----------------------------------------------------------------------
!   ASSEMBLES, CONTRIBUTION OF LOCAL POINTS 1,... TO NDP
!-----------------------------------------------------------------------
!
!     FpSum
      IF(MODASS.EQ.1) THEN
        NPOIN2 = NPOIN3/NPLAN
        NELEM2 = NELEM3/NPLAN
        !It is assumed that the mask of the bottom plane is used for all
        !vertical nodes.
        !Todo, make special mask for this
        DO IPLAN = 1,NPLAN
          DO IDP = 1 , 3
            !note that every time the same x can be used, 
            !because the vertical layer that is used depends is in IKLE          
            CALL ASSVE1(X,IKLE(1,IDP),W(1+(IPLAN-1)*NELEM2,IDP)
     &       ,NELEM2,NELMAX,LV,MSK,MASKEL,NPOIN2*(IPLAN-1))
          ENDDO
        ENDDO  
      ELSE
        WRITE (LU,*) 'MODASS MUST BE 1 IN ASSVECPLANE'
        CALL PLANTE(1)
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
