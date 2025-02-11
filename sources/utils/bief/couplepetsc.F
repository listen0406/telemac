      MODULE COUPLEPETSC
    
!----------------------------------------------------------------------    
    
#ifdef HAVE_PETSC
#include "petsc/finclude/petsc.h"
#include "petsc/finclude/petscvec.h" 
#include "petsc/finclude/petscksp.h"       
#include "petsc/finclude/petscmat.h"
#include "petsc/finclude/petscpc.h"

      USE petsc
      USE petscvec
      USE petscmat
      USE petscksp
      USE petscpc      
#endif
    
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_PARALLEL
      USE BIEF_DEF
      
      IMPLICIT NONE
          
      PRIVATE
      SAVE
      PUBLIC :: COUPLE_PETSC_INIT, COUPLE_PETSC_SOLVE, COUPLE_PETSC_END
      
      LOGICAL :: IS_INIT = .FALSE.
      
      !petsc data structures
#ifdef HAVE_PETSC      
      TYPE(TVEC) :: XX,BB,UU
      TYPE(TMAT) :: AA,PP
      TYPE(TKSP) :: MYKSP
      TYPE(TPC)  :: MYPC 
#endif
       
       !todo think how to use multiple in a single run
      
!----------------------------------------------------------------------    
    
      CONTAINS

!----------------------------------------------------------------------    
      
      SUBROUTINE COUPLE_PETSC_INIT
     &(PETSCFILE,MESH,NPOINGLB)
      
!
!***********************************************************************
! bief
!***********************************************************************
!
!>@brief Initializes a PETSc calculation
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

!>@param[in,out] 

!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     USE STATEMENTS
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     INPUT VARIABLES
      CHARACTER(*), INTENT(IN)    :: PETSCFILE
      TYPE(BIEF_MESH), INTENT(IN) :: MESH
      INTEGER, INTENT(IN) :: NPOINGLB

!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     LOCAL VARIABLES

#ifdef HAVE_PETSC
      PetscErrorCode   IERR   
      INTEGER :: NPOIN      

!
!======================================================================!
      
      
      
      
      !initialize petsc
      CALL PetscInitialize(PETSCFILE,IERR)
      CALL COUPLE_PETSC_CHECK(IERR,'PetscInitialize')
      !initialize matrices and vectors
                 
      NPOIN = MESH%NPOIN
      
      !make vector structure
      CALL VecCreate(COMM,BB,IERR)
      CALL COUPLE_PETSC_CHECK(IERR,'VecCreate BB')
      CALL VecSetSizes(XX,NPOINGLB,NPOIN,IERR)      
      CALL COUPLE_PETSC_CHECK(IERR,'VecSetSizes BB')      
      CALL VecSetFromOptions(BB,IERR)
      CALL COUPLE_PETSC_CHECK(IERR,'VecSetFromOptions BB')

      CALL VecDuplicate(bb,XX,IERR)
      CALL COUPLE_PETSC_CHECK(IERR,'VecDuplicate XX')
            
      !make matrix structure
      CALL MatCreate(COMM,AA,IERR)
      CALL COUPLE_PETSC_CHECK(IERR,'PetscInitialize')
      CALL MatSetSizes(AA,NPOINGLB,NPOINGLB,NPOIN,NPOIN,IERR)
      CALL COUPLE_PETSC_CHECK(IERR,'MatSetSizes AA')
      !CALL MatSetType(AA, MatType matype,IERR)
      CALL MatSetFromOptions(AA,IERR)        
      CALL COUPLE_PETSC_CHECK(IERR,'MatSetFromOptions AA')
      
      CALL MatCreate(COMM,PP,IERR)
      CALL COUPLE_PETSC_CHECK(IERR,'PetscInitialize')
      CALL MatSetSizes(PP,NPOINGLB,NPOINGLB,NPOIN,NPOIN,IERR)
      CALL COUPLE_PETSC_CHECK(IERR,'MatSetSizes AA')
      !CALL MatSetType(PP, MatType matype,IERR)
      CALL MatSetFromOptions(PP,IERR)        
      CALL COUPLE_PETSC_CHECK(IERR,'MatSetFromOptions AA')
            
      
      !make linear solver
      CALL KSPCreate(COMM,MYKSP,IERR)
      CALL COUPLE_PETSC_CHECK(IERR,'KSPCreate')      
      CALL KSPSetOperators(MYKSP,AA,AA,IERR)
      !todo. try different preprocessor matrix PP
      CALL COUPLE_PETSC_CHECK(IERR,'KSPSetOperators')      
      CALL KSPSetFromOptions(MYKSP,IERR)
      CALL COUPLE_PETSC_CHECK(IERR,'KSPSetFromOptions')      
      
      

      
#else
        WRITE(LU,*) 'TRYING TO USE PETSC, WHILE NOT COMPILED WITH PETSC'
        WRITE(LU,*) 'RECOMPILE USING -DPETSC'
        CALL PLANTE(1)
#endif
      
      IS_INIT = .TRUE.
      
      END SUBROUTINE
      
!----------------------------------------------------------------------          
      
#ifdef HAVE_PETSC
!     *******************************************            
      SUBROUTINE COUPLE_PETSC_CHECK(IERR,MESSAGE)
!     *******************************************



!***********************************************************************
! bief
!***********************************************************************
!
!>@brief Checks a call to PETSc
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 
!>@param[in,out] 

!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     USE STATEMENTS
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     INPUT VARIABLES
      PetscErrorCode, INTENT(IN) :: IERR
      CHARACTER(LEN=*), INTENT(IN) :: MESSAGE!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     LOCAL VARIABLES

!
!======================================================================!        
        
        IF (IERR.NE.0) THEN
          WRITE (LU) 'ERROR ',IERR, ' WHEN CALLING ', MESSAGE,
     &     'IN COUPLEPETSC'
          CALL PLANTE(1)
        ENDIF
      END SUBROUTINE
#endif
      
!----------------------------------------------------------------------          
      
!     *****************************            
      SUBROUTINE COUPLE_PETSC_SOLVE
!     *****************************                  
     & (A,B,X,INFOGR) 
     
     
!***********************************************************************
! bief
!***********************************************************************
!
!>@brief Solves a matrix using petsc
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 
!>@param[in,out] 

!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     USE STATEMENTS
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     INPUT VARIABLES
      TYPE(BIEF_OBJ), INTENT(IN)    :: A,B
      TYPE(BIEF_OBJ), INTENT(INOUT) :: X
      LOGICAL, INTENT(IN)           :: INFOGR
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     LOCAL VARIABLES
#ifdef HAVE_PETSC
      PetscErrorCode   IERR
      PetscInt         ITER    
      PetscReal        NORM

!
!======================================================================!     
      
      IF (.NOT.IS_INIT) THEN
        WRITE (LU,*) 'COUPLE_PETSC IS NOT INITIALIZED'
        CALL PLANTE(1)
      ENDIF
      
      !add data to matrices and vectors
      
      
      
      !solve the matrix
      CALL KSPSolve(MYKSP,BB,XX,IERR)
      CALL COUPLE_PETSC_CHECK(IERR,'KSPSolve')
      
      !copy data back
      IF (INFOGR) THEN
        !CALL VecAXPY(xx,neg_one,u,ierr)
        CALL VecNorm(XX,NORM_2,NORM,IERR)
        CALL KSPGetIterationNumber(MYKSP,ITER,IERR)
        CALL COUPLE_PETSC_CHECK(IERR,'KSPGetIterationNumber')     
        WRITE (LU,*) 'PETSC: ',ITER, ' iterations;  res = ',NORM        
      ENDIF
      
#else
      WRITE(LU,*) 'TRYING TO USE PETSC, WHILE NOT COMPILED WITH PETSC'
      WRITE(LU,*) 'RECOMPILE USING -DPETSC'
      CALL PLANTE(1)
#endif    
      
      END SUBROUTINE
      
!----------------------------------------------------------------------          
      
!     ***************************      
      SUBROUTINE COUPLE_PETSC_END
!     ***************************            
      
      
!***********************************************************************
! bief
!***********************************************************************
!
!>@brief finalizes a calculation with PETSc
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 
!>@param[in,out] 

!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     USE STATEMENTS
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     INPUT VARIABLES
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     LOCAL VARIABLES
#ifdef HAVE_PETSC
      PetscErrorCode   ierr   

!
!======================================================================!

      IF (IS_INIT) THEN
        !deallocate petsc data structures
        CALL KSPDestroy(MYKSP,IERR)      
        CALL COUPLE_PETSC_CHECK(IERR,'KSPDestroy')
        CALL VecDestroy(BB,IERR)
        CALL COUPLE_PETSC_CHECK(IERR,'VecDestroy BB')
        CALL VecDestroy(XX,IERR)
        CALL COUPLE_PETSC_CHECK(IERR,'VecDestroy XX')
        CALL MatDestroy(AA,IERR)
        CALL COUPLE_PETSC_CHECK(IERR,'MatDestroy AA')      
        CALL MatDestroy(PP,IERR)
        CALL COUPLE_PETSC_CHECK(IERR,'MatDestroy AA')      
        
        !finalize PETSC
        CALL PETSCFinalize(IERR)
        CALL COUPLE_PETSC_CHECK(IERR,'PETSCFINALIZE')
        IS_INIT = .FALSE.
      ENDIF
      
#else
        WRITE(LU,*) 'TRYING TO USE PETSC, WHILE NOT COMPILED WITH PETSC'
        WRITE(LU,*) 'RECOMPILE USING -DPETSC'
        CALL PLANTE(1)
#endif    
      
      END SUBROUTINE
      
!----------------------------------------------------------------------          
      
      END MODULE
      