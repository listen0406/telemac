
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!!!!!!!!!!! Experimental Cost Functions
!!!!!!!!!!!! 
!!!!!!!!!!!! COSTFUNCTION_QUAD_DIFFERENCE	 Quadratic Difference of maskes elements of a Bief Object
!!!!!!!!!!!! COSTFUNCTION			 ST DEV	for |Velocity| of masked points
!!!!!!!!!!!! 
!!!!!!!!!!!! COSTFUNCTION_Tracer		 ST DEV	for |Tracer1| of masked points
!!!!!!!!!!!! COSTFUNCTION_Tracer2		 Comparing Mean Tracer concentration in left and right part of a flume
!!!!!!!!!!!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

      
 
      
      
      
      
      
!***********************************************************************      
!***********************************************************************      
      SUBROUTINE COSTFUNCTION_QUAD_DIFFERENCE(REF_TSTEP,REF_VNAME,COST)
!***********************************************************************
! TELEMAC2D_AD   V6P2                                   28/01/2016
!***********************************************************************
!
!brief    User DEFINED COST FUNCTION FOR ADJOINT MODE
!+
!+            ADJO = .TRUE.  : DIRECT MODE
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| COST           |<->| Some Value
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!      
      
      
	USE DECLARATIONS_TELEMAC2D
        USE BIEF	
        IMPLICIT NONE
	
 	double precision, intent(out) :: COST
 	integer, intent(in)           :: REF_TSTEP
 	character*16, intent(in)      :: REF_VNAME        
        DOUBLE PRECISION   EQUAD
        INTEGER     CNT, I
        LOGICAL	    OK
        DOUBLE PRECISION :: timedum

        
        WRITE(*,*) 'COSTFUNCTION Quadratic Difference:'
        WRITE(*,*) '-> sum((h-h_ref)**2); for MASKED Points only!'

        !Load a Dataset from a Reference File -> into HD
        CALL BIEF_ALLVEC(1,HD      ,'HD    ',IELMH,1,1,MESH)  
        CALL FIND_IN_SEL(HD,REF_VNAME,T2D_FILES(T2DREF)%LU,
     &                   W,OK,RECORD=REF_TSTEP,TIME=timedum)          
!        CALL FIND_IN_SEL(HD,TEXTE(4)(1:16),T2D_FILES(T2DREF)%LU,
!     &                   W,OK,RECORD=1,TIME=timedum)   
        WRITE(*,*) '-> from RefFile:Ok?,Time?',OK,timedum,TEXTE(4)(1:16)

        !SUM of Quadratic Diffrences
	!Difference WaterDepth - WaterDepth_ReferenceFile
             EQUAD = 0.D0
  	DO I=1,NPOIN
  	  IF (PRIVE%ADR(4)%P%R(I).gt.0.D0) THEN
             EQUAD = EQUAD + (H%R(I)-HD%R(I))**2
             WRITE(*,*) i, (H%R(I)-HD%R(I))**2, H%R(I), HD%R(I)
  	  ENDIF  
  	ENDDO
  
  	COST = EQUAD
 	
        WRITE(*,*) '-> COSTFUNCTION_QUAD_DIFFERENCE Value: ', COST	

      END SUBROUTINE COSTFUNCTION_QUAD_DIFFERENCE      
      
      
!***********************************************************************      
!***********************************************************************      
      SUBROUTINE COSTFUNCTION( COST )
!***********************************************************************
! TELEMAC2D_AD   V6P2                                   28/01/2016
!***********************************************************************
!
!brief    User DEFINED COST FUNCTION FOR ADJOINT MODE
!+
!+            ADJO = .TRUE.  : DIRECT MODE
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| COST           |<->| Some Value
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!      
      
      
	USE DECLARATIONS_TELEMAC2D
        IMPLICIT NONE
	
	double precision, intent(inout) :: COST
        
        INTEGER     LNG,LU
        COMMON/INFO/LNG,LU
        
        DOUBLE PRECISION   MEAN, STV
        INTEGER     CNT, COMPAD_I
        
        WRITE(LU,*) 'User CostFunction:'
        WRITE(LU,*) '-> STDDEV((U²+V²)**0.5); for MASKED Points only!'

	!MEAN VALUES FOR MASKED POINTS  
        MEAN = 0.D0
        CNT = 0
	DO COMPAD_I=1,NPOIN
	  IF (PRIVE%ADR(4)%P%R(COMPAD_I).gt.0.D0) THEN
           MEAN = MEAN + SQRT(U%R(COMPAD_I)**2+V%R(COMPAD_I)**2)
           CNT = CNT+1
	  ENDIF  
	ENDDO
	   MEAN = MEAN / CNT 

	!STANDARD DEV FOR MASKED POINTS	   
        STV = 0.D0
        CNT = 0
	DO COMPAD_I=1,NPOIN
	  IF (PRIVE%ADR(4)%P%R(COMPAD_I).gt.0.D0) THEN
           STV = STV + 
     &        ABS((MEAN - SQRT( U%R(COMPAD_I)**2 + V%R(COMPAD_I)**2 )))
           CNT = CNT+1
	  ENDIF  
	ENDDO
	   STV = STV / CNT 	

	COST = STV

        WRITE(LU,*) '-> Cost Function Value: ', COST	
	
      END SUBROUTINE COSTFUNCTION
      
      
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

!***********************************************************************      
!***********************************************************************      
      SUBROUTINE COSTFUNCTION_Tracer( COST )
!***********************************************************************
! TELEMAC2D_AD   V6P2                                   28/01/2016
!***********************************************************************
!
!brief    User DEFINED COST FUNCTION FOR ADJOINT MODE
!+
!+            ADJO = .TRUE.  : DIRECT MODE
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| COST           |<->| Some Value
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!      
      
      
	USE DECLARATIONS_TELEMAC2D
        IMPLICIT NONE
	
	double precision, intent(inout) :: COST
        
        INTEGER     LNG,LU
        COMMON/INFO/LNG,LU
        
        DOUBLE PRECISION   MEAN, STV
        INTEGER     CNT, COMPAD_I
        
        WRITE(LU,*) 'User CostFunction:'
        WRITE(LU,*) '-> STDDEV(Tracer1)**0.5); for MASKED Points only!'

	!MEAN VALUES FOR MASKED POINTS  
        MEAN = 0.D0
        CNT = 0
	DO COMPAD_I=1,NPOIN
	  IF (PRIVE%ADR(4)%P%R(COMPAD_I).gt.0.D0) THEN
           MEAN = MEAN + T%ADR(1)%P%R(COMPAD_I)
           CNT = CNT+1
	  ENDIF  
	ENDDO
	   MEAN = MEAN / CNT 

	!STANDARD DEV FOR MASKED POINTS	   
        STV = 0.D0
        CNT = 0
	DO COMPAD_I=1,NPOIN
	  IF (PRIVE%ADR(4)%P%R(COMPAD_I).gt.0.D0) THEN
           STV = STV + 
     &        ABS(MEAN - T%ADR(1)%P%R(COMPAD_I))
           CNT = CNT+1
	  ENDIF  
	ENDDO
	   STV = STV / CNT 	

	COST = STV

        WRITE(LU,*) '-> Cost Function Value: ', COST	
	
      END SUBROUTINE COSTFUNCTION_Tracer
      
      
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

      
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

!***********************************************************************      
!***********************************************************************      
      SUBROUTINE COSTFUNCTION_Tracer2( COST )
!***********************************************************************
! TELEMAC2D_AD   V6P2                                   28/01/2016
!***********************************************************************
!
!brief    User DEFINED COST FUNCTION FOR ADJOINT MODE
!+
!+            ADJO = .TRUE.  : DIRECT MODE
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| COST           |<->| Some Value
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!      
      
      
	USE DECLARATIONS_TELEMAC2D
        IMPLICIT NONE
	
	double precision, intent(inout) :: COST
        
        INTEGER     LNG,LU
        COMMON/INFO/LNG,LU
        
        DOUBLE PRECISION MEAN1, STV1, MEAN2, STV2
        INTEGER     CNT, COMPAD_I
        
        WRITE(LU,*) 'COSTFUNCTION_Tracer2:'
        WRITE(LU,*) '-> ??? for MASKED Points only!'

	!MEAN VALUES FOR MASKED POINTS  
        MEAN1 = 0.D0
        CNT = 0
	DO COMPAD_I=1,NPOIN
	  IF (PRIVE%ADR(4)%P%R(COMPAD_I).gt.0.D0
     &       .and.MESH%Y%R(COMPAD_I).lt.5.0D0) THEN
           MEAN1 = MEAN1 + T%ADR(1)%P%R(COMPAD_I)
           CNT = CNT+1
	  ENDIF  
	ENDDO
	   MEAN1 = MEAN1 / CNT 

	!STANDARD DEV FOR MASKED POINTS	   
        STV1 = 0.D0
        CNT = 0
	DO COMPAD_I=1,NPOIN
	  IF (PRIVE%ADR(4)%P%R(COMPAD_I).gt.0.D0
     &       .and.MESH%Y%R(COMPAD_I).lt.5.0D0) THEN
           STV1 = STV1 + 
     &        ABS(MEAN1 - T%ADR(1)%P%R(COMPAD_I))
           CNT = CNT+1
	  ENDIF  
	ENDDO
	   STV1 = STV1 / CNT 	

	   
        MEAN2 = 0.D0
        CNT = 0
	DO COMPAD_I=1,NPOIN
	  IF (PRIVE%ADR(4)%P%R(COMPAD_I).gt.0.D0
     &       .and.MESH%Y%R(COMPAD_I).ge.5.0D0) THEN
           MEAN2 = MEAN2 + T%ADR(1)%P%R(COMPAD_I)
           CNT = CNT+1
	  ENDIF  
	ENDDO
	   MEAN2 = MEAN2 / CNT 

	!STANDARD DEV FOR MASKED POINTS	   
        STV2 = 0.D0
        CNT = 0
	DO COMPAD_I=1,NPOIN
	  IF (PRIVE%ADR(4)%P%R(COMPAD_I).gt.0.D0
     &       .and.MESH%Y%R(COMPAD_I).ge.5.0D0) THEN
           STV2 = STV2 + 
     &        ABS(MEAN2 - T%ADR(1)%P%R(COMPAD_I))
           CNT = CNT+1
	  ENDIF  
	ENDDO
	   STV2 = STV2 / CNT 	
   
	WRITE(LU,*) '-> Mean1 ,  Mean2: ', Mean1, Mean2
	COST = abs(Mean1-Mean2) 
	!/abs(Mean1)+abs(stv1+stv2)/2.D0

        WRITE(LU,*) '-> COSTFUNCTION_Tracer2 Value: ', COST	
	
      END SUBROUTINE COSTFUNCTION_Tracer2
      
      
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~