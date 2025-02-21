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
        LOGICAL           :: IsAllocated = .FALSE.  ! Indicates whether an array is allocated

        ! User values
        REAL(DOUBLE)                      , pointer :: RValue => NULL()
        INTEGER                           , pointer :: IValue => NULL()
        LOGICAL                           , pointer :: LValue => NULL()
        CHARACTER(len=100)                , pointer :: SValue => NULL()
        REAL(DOUBLE)      , dimension(:,:), pointer :: RArray(:,:)
        INTEGER           , dimension(:,:), pointer :: IArray(:,:)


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
    ! Add a user variable (real)
    SUBROUTINE AddUserVar_Real(UserData, index,  Value)
        TYPE(USER_T)    , INTENT(INOUT) :: UserData
        INTEGER         , INTENT(IN   ) :: index
        REAL(DOUBLE)    , INTENT(IN   ) :: Value
        UserData%Vars(index)%RValue = Value
    END SUBROUTINE AddUserVar_Real

    ! Add a user variable (integer)
    SUBROUTINE AddUserVar_Int(UserData, index,  Value)
        TYPE(USER_T)    , INTENT(INOUT) :: UserData
        INTEGER         , INTENT(IN   ) :: index
        INTEGER         , INTENT(IN   ) :: Value
        UserData%Vars(index)%IValue = Value
    END SUBROUTINE AddUserVar_Int

    ! Add a user variable (logical)
    SUBROUTINE AddUserVar_Log(UserData, index,  Value)
        TYPE(USER_T)    , INTENT(INOUT) :: UserData
        INTEGER         , INTENT(IN   ) :: index
        LOGICAL         , INTENT(IN   ) :: Value
        UserData%Vars(index)%LValue = Value
    END SUBROUTINE AddUserVar_Log

    ! Add a user variable (string)
    SUBROUTINE AddUserVar_Str(UserData, index,  Value)
        TYPE(USER_T)      , INTENT(INOUT) :: UserData
        INTEGER           , INTENT(IN   ) :: index
        CHARACTER(len=100), INTENT(IN   ) :: Value
        UserData%Vars(index)%SValue = Value
    END SUBROUTINE AddUserVar_Str

    ! Add a user variable (real table)
    SUBROUTINE AddUserVar_TableReal(UserData, index,  Value)
        TYPE(USER_T)    ,              INTENT(INOUT) :: UserData
        INTEGER         ,              INTENT(IN   ) :: index
        REAL(DOUBLE)    , dimension(:,:), INTENT(IN   ) :: Value
        ALLOCATE(UserData%Vars(index)%RArray(SIZE(Value,1), SIZE(Value,2)))
        UserData%Vars(index)%RArray = Value
    END SUBROUTINE AddUserVar_TableReal

    ! Add a user variable (integer table)
    SUBROUTINE AddUserVar_TableInteger(UserData, index, Value)
        TYPE(USER_T)    ,              INTENT(INOUT) :: UserData
        INTEGER         ,              INTENT(IN   ) :: index
        INTEGER         , dimension(:,:), INTENT(IN   ) :: Value
        ALLOCATE(UserData%Vars(index)%IArray(SIZE(Value,1), SIZE(Value,2)))
        UserData%Vars(index)%IArray = Value
    END SUBROUTINE AddUserVar_TableInteger

    ! Add a variable
    SUBROUTINE AddUserVar(UserData, Name, VarType, &
     RValue, IValue, LValue, SValue, RArray, IArray)
        TYPE(USER_T)    , INTENT(INOUT) :: UserData
        CHARACTER(len=*), INTENT(IN   ) :: Name
        INTEGER         , INTENT(IN   ) :: VarType
        REAL(DOUBLE)      ,                 INTENT(IN   ), optional :: RValue
        INTEGER           ,                 INTENT(IN   ), optional :: IValue 
        LOGICAL           ,                 INTENT(IN   ), optional :: LValue
        CHARACTER(len=100),                 INTENT(IN   ), optional :: SValue
        REAL(DOUBLE)      , dimension(:,:), INTENT(IN   ), optional :: RArray
        INTEGER           , dimension(:,:), INTENT(IN   ), optional :: IArray
        INTEGER                            :: foundIndex, i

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
                    CALL AddUserVar_Real(UserData, foundIndex, RValue)
                CASE (TYPE_INTEGER)
                    CALL AddUserVar_Int(UserData, foundIndex, IValue)
                CASE (TYPE_LOGICAL)
                    CALL AddUserVar_Log(UserData, foundIndex, LValue)
                CASE (TYPE_STRING)
                    CALL AddUserVar_Str(UserData, foundIndex, SValue)
                CASE (TYPE_REAL_ARRAY)
                    CALL AddUserVar_TableReal(UserData, foundIndex, RArray)
                CASE (TYPE_INT_ARRAY)
                    CALL AddUserVar_TableInteger(UserData, foundIndex, IArray)
             END SELECT
        ELSE ! Add a new variable
            UserData%NbVars = UserData%NbVars + 1
            IF (.NOT. ALLOCATED(UserData%Vars)) THEN
                ALLOCATE(UserData%Vars(UserData%NbVars))
            ELSE
                ALLOCATE(UserData%Vars(1:UserData%NbVars))
            END IF
            UserData%Vars(UserData%NbVars)%Name = Name
            UserData%Vars(UserData%NbVars)%VarType = VarType
            UserData%Vars(UserData%NbVars)%IsAllocated = .TRUE.

            SELECT CASE (VarType)
                CASE (TYPE_REAL)
                    CALL AddUserVar_Real(UserData, UserData%NbVars, RValue)
                CASE (TYPE_INTEGER)
                    CALL AddUserVar_Int(UserData, UserData%NbVars, IValue)
                CASE (TYPE_LOGICAL)
                    CALL AddUserVar_Log(UserData, UserData%NbVars, LValue)
                CASE (TYPE_STRING)
                    CALL AddUserVar_Str(UserData, UserData%NbVars, SValue)
                CASE (TYPE_REAL_ARRAY)
                    CALL AddUserVar_TableReal(UserData, UserData%NbVars, RArray)
                CASE (TYPE_INT_ARRAY)
                    CALL AddUserVar_TableInteger(UserData, UserData%NbVars, IArray)
             END SELECT
        END IF
    END SUBROUTINE AddUserVar


    !------------------------------------------------------------------ 
    ! GET A VARIABLE
    !------------------------------------------------------------------
    SUBROUTINE GetUserVar(UserData, Name, VarType, &
        RValue, IValue, LValue, SValue, RArray, IArray)
        TYPE(USER_T)    , INTENT(IN   ) :: UserData
        CHARACTER(len=*), INTENT(IN   ) :: Name
        INTEGER         , INTENT(IN   ) :: VarType
        REAL(DOUBLE)      ,                 INTENT(  OUT), optional :: RValue 
        INTEGER           ,                 INTENT(  OUT), optional :: IValue 
        LOGICAL           ,                 INTENT(  OUT), optional :: LValue
        CHARACTER(len=100),                 INTENT(  OUT), optional :: SValue
        REAL(DOUBLE)      , dimension(:,:), INTENT(  OUT), optional :: RArray
        INTEGER           , dimension(:,:), INTENT(  OUT), optional :: IArray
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
        RValue = -999.0_DOUBLE
        IValue = -999
        LValue = .FALSE.
        SValue = "-999.0"
        RArray = -999.0_DOUBLE
        IArray = -999
        IF (foundIndex > 0) THEN
            SELECT CASE (VarType)
                CASE (TYPE_REAL)
                    RValue = UserData%Vars(foundIndex)%RValue
                CASE (TYPE_INTEGER)
                    IValue = UserData%Vars(foundIndex)%IValue
                CASE (TYPE_LOGICAL)
                    LValue = UserData%Vars(foundIndex)%LValue
                CASE (TYPE_STRING)
                    SValue = UserData%Vars(foundIndex)%SValue
                CASE (TYPE_REAL_ARRAY)
                    RArray = UserData%Vars(foundIndex)%RArray
                CASE (TYPE_INT_ARRAY)
                    IArray = UserData%Vars(foundIndex)%IArray
            END SELECT
        ELSE
            PRINT *, "Error: Variable '", Name, "' not found."
        END IF
    END SUBROUTINE GetUserVar


    !------------------------------------------------------------------ 
    ! SET A VARIABLE
    !------------------------------------------------------------------
    SUBROUTINE SetUserVar(UserData, Name, VarType, &
     RValue, IValue, LValue, SValue, RArray, IArray)
        TYPE(USER_T)    , INTENT(INOUT) :: UserData
        CHARACTER(len=*), INTENT(IN   ) :: Name
        INTEGER         , INTENT(IN   ) :: VarType
        REAL(DOUBLE)      ,                 INTENT(IN   ), optional :: RValue 
        INTEGER           ,                 INTENT(IN   ), optional :: IValue 
        LOGICAL           ,                 INTENT(IN   ), optional :: LValue
        CHARACTER(len=100),                 INTENT(IN   ), optional :: SValue
        REAL(DOUBLE)      , dimension(:,:), INTENT(IN   ), optional :: RArray
        INTEGER           , dimension(:,:), INTENT(IN   ), optional :: IArray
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
                    ALLOCATE(UserData%Vars(foundIndex)%RArray(SIZE(RArray,1), SIZE(RArray,2)))
                    UserData%Vars(foundIndex)%RArray = RArray
                CASE (TYPE_INT_ARRAY)
                    ALLOCATE(UserData%Vars(foundIndex)%IArray(SIZE(IArray,1), SIZE(IArray,2)))
                    UserData%Vars(foundIndex)%IArray = IArray
            END SELECT
        ELSE
            PRINT *, "Error: Variable '", Name, "' not found."
        END IF
    END SUBROUTINE SetUserVar

END MODULE M_USER_T