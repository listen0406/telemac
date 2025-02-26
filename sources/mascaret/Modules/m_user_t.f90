!== Copyright (C) 2000-2022 EDF-CEREMA ==
!
!   This file is part of MASCARET.
!
!   MASCARET is free software: you can redistribute it and/or modify
!   it under the terms of the GNU General Public License as published by
!   the Free Software Foundation, either version 3 of the License, or
!   (at your option) any later version.
!
!   MASCARET is distributed in the hope that it will be useful,
!   but WITHOUT ANY WARRANTY; without even the implied warranty of
!   MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
!   GNU General Public License for more details.
!
!   You should have received a copy of the GNU General Public License
!   along with MASCARET.  If not, see <http://www.gnu.org/licenses/>

MODULE M_USER_T
!***********************************************************************
! PROGICIEL : MASCARET      
!
! VERSION : V9P1              EDF-CEREMA
! *********************************************************************
!
!  FONCTION : CREATION D UN OBJET POUR CONTENIR LES INFORMATIONS
!             D UNE SINGULARITE USER
!
!----------------------------------------------------------------------------
!
!   COMMENTAIRES :
!   ------------
!
!   DOCUMENTATION EXTERNE :
!   ---------------------
!
!***********************************************************************

   !=========================== Declarations ==============================
    use M_PRECISION
    implicit none

    ! Definition of possible data types
    INTEGER, PARAMETER :: TYPE_REAL       = 1
    INTEGER, PARAMETER :: TYPE_INTEGER    = 2
    INTEGER, PARAMETER :: TYPE_LOGICAL    = 3
    INTEGER, PARAMETER :: TYPE_STRING     = 4
    INTEGER, PARAMETER :: TYPE_REAL_ARRAY = 5
    INTEGER, PARAMETER :: TYPE_INT_ARRAY  = 6

    ! Structure to store a variable
    TYPE VAR_T
        sequence
        CHARACTER(len=30) :: Name                   ! Variable name
        INTEGER           :: VarType                ! Variable type

        ! User values
        REAL(DOUBLE)                              :: RValue
        INTEGER                                   :: IValue 
        LOGICAL                                   :: LValue 
        CHARACTER(len=100)                        :: SValue 
        REAL(DOUBLE)      , dimension(:), pointer :: RArray(:)
        INTEGER           , dimension(:), pointer :: IArray(:)


        !------------------------------------------------------------------
        ! Allocate the variable based on its type
        !------------------------------------------------------------------
        
    END TYPE VAR_T

    ! Structure to store a set of user-defined variables
    TYPE  USER_T
        sequence
        INTEGER :: NbVars = 0
        TYPE(VAR_T), ALLOCATABLE :: Vars(:)
    END TYPE USER_T

CONTAINS

    !------------------------------------------------------------------ 
    ! ADD A VARIABLE
    !------------------------------------------------------------------
    SUBROUTINE AddUserVar(UserData, Name, VarType, &
               RValue, IValue, LValue, SValue, RArray, IArray)
        TYPE(USER_T)    , INTENT(INOUT) :: UserData
        CHARACTER(len=*), INTENT(IN   ) :: Name
        INTEGER         , INTENT(IN   ) :: VarType
        REAL(DOUBLE)      ,               INTENT(IN   ), optional :: RValue
        INTEGER           ,               INTENT(IN   ), optional :: IValue 
        LOGICAL           ,               INTENT(IN   ), optional :: LValue
        CHARACTER(len=100),               INTENT(IN   ), optional :: SValue
        REAL(DOUBLE)      , dimension(:), INTENT(IN   ), optional :: RArray
        INTEGER           , dimension(:), INTENT(IN   ), optional :: IArray
        INTEGER                            :: foundIndex, i
        TYPE(VAR_T), ALLOCATABLE          :: temp(:)

        ! Check if the variable already exists
        foundIndex = -1
        DO i = 1, UserData%NbVars
            IF (TRIM(UserData%Vars(i)%Name) == TRIM(Name)) THEN
                foundIndex = i
                EXIT  ! Exit the loop once found
            END IF
        END DO

        IF (foundIndex > 0) THEN ! Modify the variable
            SELECT CASE (VarType)
                CASE (TYPE_REAL)
                    CALL SetUserVar(UserData, Name, RValue=Rvalue)
                CASE (TYPE_INTEGER)
                    CALL SetUserVar(UserData, Name, IValue=IValue)
                CASE (TYPE_LOGICAL)
                    CALL SetUserVar(UserData, Name, LValue=LValue)
                CASE (TYPE_STRING)
                    CALL SetUserVar(UserData, Name, SValue=SValue)
                CASE (TYPE_REAL_ARRAY)
                    CALL SetUserVar(UserData, Name, RArray=RArray)
                CASE (TYPE_INT_ARRAY) 
                    CALL SetUserVar(UserData, Name, IArray=IArray)
             END SELECT
        ELSE ! Add a new variable
            UserData%NbVars = UserData%NbVars + 1
            foundIndex = UserData%NbVars 

            IF (.NOT. ALLOCATED(UserData%Vars)) THEN
                ALLOCATE(UserData%Vars(UserData%NbVars))
            ELSE
                ! Create a temporary array to store existing data
                ALLOCATE(temp(UserData%NbVars-1))
                temp = UserData%Vars
                DEALLOCATE(UserData%Vars)
                ALLOCATE(UserData%Vars(UserData%NbVars))
                UserData%Vars(1:UserData%NbVars - 1) = temp
                DEALLOCATE(temp)
            END IF

            UserData%Vars(foundIndex)%Name = Name
            UserData%Vars(foundIndex)%VarType = VarType

            SELECT CASE (VarType)
                CASE (TYPE_REAL)
                    UserData%Vars(foundIndex)%RValue = RValue
                CASE (TYPE_INTEGER)
                    UserData%Vars(foundIndex)%IValue = IValue
                CASE (TYPE_LOGICAL)
                    UserData%Vars(foundIndex)%LValue = LValue
                CASE (TYPE_STRING)
                    UserData%Vars(foundIndex)%SValue = SValue
                CASE (TYPE_REAL_ARRAY)
                    ALLOCATE(UserData%Vars(foundIndex)%RArray(SIZE(RArray)))
                    UserData%Vars(foundIndex)%RArray = RArray
                CASE (TYPE_INT_ARRAY)
                    ALLOCATE(UserData%Vars(foundIndex)%IArray(SIZE(IArray)))
                    UserData%Vars(foundIndex)%IArray = IArray
             END SELECT
        END IF
    END SUBROUTINE AddUserVar


    !------------------------------------------------------------------ 
    ! GET A VARIABLE
    !------------------------------------------------------------------
    SUBROUTINE GetUserVar(UserData, Name, &
        RValue, IValue, LValue, SValue, RArray, IArray)
        TYPE(USER_T)    , INTENT(IN   ) :: UserData
        CHARACTER(len=*), INTENT(IN   ) :: Name
        REAL(DOUBLE)      ,               INTENT(  OUT), optional :: RValue 
        INTEGER           ,               INTENT(  OUT), optional :: IValue 
        LOGICAL           ,               INTENT(  OUT), optional :: LValue
        CHARACTER(len=100),               INTENT(  OUT), optional :: SValue
        REAL(DOUBLE), allocatable, dimension(:), INTENT(  OUT), optional :: RArray
        INTEGER, allocatable           , dimension(:), INTENT(  OUT), optional :: IArray
        INTEGER                         :: foundIndex, i

        ! Find the index of the variable with the matching name
        foundIndex = -1
        DO i = 1, UserData%NbVars
            IF (TRIM(UserData%Vars(i)%Name) == TRIM(Name)) THEN
                foundIndex = i
                EXIT  ! Exit the loop once found
            END IF
        END DO
        ! If found, update the variable
        IF (foundIndex > 0) THEN
            SELECT CASE (UserData%Vars(foundIndex)%VarType)
                CASE (TYPE_REAL)
                    RValue = UserData%Vars(foundIndex)%RValue
                CASE (TYPE_INTEGER)
                    IValue = UserData%Vars(foundIndex)%IValue
                CASE (TYPE_LOGICAL)
                    LValue = UserData%Vars(foundIndex)%LValue
                CASE (TYPE_STRING)
                    SValue = UserData%Vars(foundIndex)%SValue
                CASE (TYPE_REAL_ARRAY)
                    IF (ASSOCIATED(UserData%Vars(foundIndex)%RArray)) THEN
                        IF (ALLOCATED(RArray)) DEALLOCATE(RArray)
                        ALLOCATE(RArray(SIZE(UserData%Vars(foundIndex)%RArray)))
                        RArray=UserData%Vars(foundIndex)%RArray
                    END IF
                CASE (TYPE_INT_ARRAY)
                    IF (ASSOCIATED(UserData%Vars(foundIndex)%IArray)) THEN
                        IF (ALLOCATED(IArray)) DEALLOCATE(IArray)
                        ALLOCATE(IArray(SIZE(UserData%Vars(foundIndex)%IArray)))
                        IArray = UserData%Vars(foundIndex)%IArray
                    END IF
            END SELECT
        ELSE
            PRINT *, "Error: Variable '", Name, "' not found." ! TODO CHANGE THIS TO A RETURN CODE
        END IF
    END SUBROUTINE GetUserVar

    !------------------------------------------------------------------ 
    ! SET A VARIABLE
    !------------------------------------------------------------------
    SUBROUTINE SetUserVar(UserData, Name,  &
     RValue, IValue, LValue, SValue, RArray, IArray)
        TYPE(USER_T)    , INTENT(INOUT) :: UserData
        CHARACTER(len=*), INTENT(IN   ) :: Name
        REAL(DOUBLE)      ,               INTENT(IN   ), optional :: RValue 
        INTEGER           ,               INTENT(IN   ), optional :: IValue 
        LOGICAL           ,               INTENT(IN   ), optional :: LValue
        CHARACTER(len=100),               INTENT(IN   ), optional :: SValue
        REAL(DOUBLE)      , dimension(:), INTENT(IN   ), optional :: RArray
        INTEGER           , dimension(:), INTENT(IN   ), optional :: IArray
        INTEGER                         :: foundIndex, i

        ! Find the index of the variable with the matching name
        foundIndex = -1
        DO i = 1, UserData%NbVars
            IF (TRIM(UserData%Vars(i)%Name) == TRIM(Name)) THEN
                foundIndex = i
                EXIT  ! Exit the loop once found
            END IF
        END DO

        ! If found, update the variable
        IF (foundIndex > 0) THEN
            SELECT CASE (UserData%Vars(foundIndex)%VarType)
                CASE (TYPE_REAL)
                    UserData%Vars(foundIndex)%RValue = RValue
                CASE (TYPE_INTEGER)
                    UserData%Vars(foundIndex)%IValue = IValue
                CASE (TYPE_LOGICAL)
                    UserData%Vars(foundIndex)%LValue = LValue
                CASE (TYPE_STRING)
                    UserData%Vars(foundIndex)%SValue = SValue
                CASE (TYPE_REAL_ARRAY)
                    IF (ASSOCIATED(UserData%Vars(foundIndex)%RArray)) THEN
                        DEALLOCATE(UserData%Vars(foundIndex)%RArray)
                        NULLIFY(UserData%Vars(foundIndex)%RArray)
                    ENDIF
                    ALLOCATE(UserData%Vars(foundIndex)%RArray(SIZE(RArray)))
                    UserData%Vars(foundIndex)%RArray = RArray
                CASE (TYPE_INT_ARRAY)
                    IF (ASSOCIATED(UserData%Vars(foundIndex)%IArray)) THEN
                        DEALLOCATE(UserData%Vars(foundIndex)%IArray)
                        NULLIFY(UserData%Vars(foundIndex)%IArray)
                    ENDIF
                    ALLOCATE(UserData%Vars(foundIndex)%IArray(SIZE(IArray)))
                    UserData%Vars(foundIndex)%IArray = IArray
            END SELECT
        ELSE
            PRINT *, "Error: Variable '", Name, "' not found."
        END IF
    END SUBROUTINE SetUserVar

END MODULE M_USER_T