!*********************************************************************************************
!*********************************************************************************************
!***                                              ********************************************
!***                                              ********************************************
      SUBROUTINE  Backfill_to_level              !********************************************
!***                                              ********************************************
!***                                              ********************************************
     &(   A, F, dt_ts, z_sis, dzCL_sis
     &  , time, m     )
!
!
!
      USE m_TypeDefs_InterFace
      USE m_TypeDefs_Nestor
      USE m_Nestor , ONLY :  ParallelComputing, nGrainClass, ipid
!
      USE INTERFACE_PARALLEL, ONLY : P_ISUM
!
!
!
#ifndef NESTOR_INTERFACES
      USE m_Interfaces_Nestor, ONLY :  InfoMessage
     &                               , ErrMsgAndStop
     &                               , Dealloc_Dump_Field
     &                               , Set_RefLevel_by_Profiles
#endif
!
      IMPLICIT NONE
!
      TYPE(t_Action),INTENT(INOUT)   :: A
      TYPE(t_Field) ,INTENT(INOUT)   :: F
      REAL (KIND=R8),INTENT(IN)      :: dt_ts        ! time-step-duration  [ s ]
      REAL (KIND=R8),INTENT(IN)      :: z_sis(:)     ! bottom [m+NN] at time (assumed-shape array)
      TYPE( t_PointerToArrayOfReals )
     &              ,INTENT(INOUT)   :: dzCL_sis(:)
      REAL (KIND=R8),INTENT(IN)      :: time         !  time [s]
      INTEGER       ,INTENT(IN)      :: m            ! number of Action
!
!
!
!
!
#ifndef NESTOR_INTERFACES
!
      !------- local variables ---------------
!
      !EXTERNAL         ::  P_ISUM
      !INTEGER          ::  P_ISUM
!
!
      TYPE(t_String_Length) :: SRname ! name of current Subroutine
!
      INTEGER            :: i, iCL, iMesh, status
!      INTEGER            :: nLessNodesToFill
!      INTEGER            :: TotalNumNodeToDig
      REAL (KIND=R8)     :: dz_ts, dzFill, remainingHightToFill
!
!      dbug WRITE(6,*)'?>-------  SR Backfill_to_level ------------'
      SRname%s = "Backfill_to_level"   !> subroutine name
!
!
      !__________________________________________________________
      !                                                         /
      !                                                        /
      IF( A%FirstTimeActive )  THEN  !________________________/
!
        A%State = 1     !> 1 = Action currently active
        CALL InfoMessage( A, m, time )
!
!
        IF(  A%ReferenceLevel(1:8) == 'WATERLVL') THEN
          ALLOCATE( F%refZ( F%nNodes ), stat=status)
          F%refZ = 9999.9D0
          CALL Set_RefLevel_by_Waterlevel( F, A, m )   ! the result is F%refZ(:)
        ELSE IF(  A%ReferenceLevel(1:8) == 'SECTIONS') THEN
          ALLOCATE( F%refZ( F%nNodes ), stat=status)
          ALLOCATE( F%km(   F%nNodes ), stat=status)
          F%refZ = 9999.9D0
          F%km   = 9999.9D0
          CALL Set_RefLevel_by_Profiles( F )   ! the result is F%refZ(:)
        ENDIF
!
        ALLOCATE( F%NodeToDump( F%nNodes ), stat=status)
        F%NodeToDump(:) = .FALSE. ! initialisation
!
        F%nNodeToDump   = 0
        DO i=1, F%nNodes         ! mark nodes to dig
          iMesh = F%Node(i)      ! mesh index of field node
          IF( z_sis(iMesh) < (F%refZ(i) - A%CritDepth) ) THEN
            F%NodeToDump(i) = .TRUE.
            F%nNodeToDump   = F%nNodeToDump + 1
          ENDIF
        ENDDO
!
!
        A%FirstTimeActive = .FALSE. 
!                               ______________________________
      ENDIF  !(FirstTimeActive )                              \
      !                                                        \
      !_________________________________________________________\
!
!
!
!      nLessNodesToFill = 0
!
      IF( F%nNodeToDump > 0 ) THEN
        dz_ts  = dt_ts * A%DumpRate         !> Hight to fill during one time step
        DO i=1, F%nNodes
!
          IF( .NOT. F%NodeToDump(i) ) CYCLE
!
          iMesh = F%Node(i)
!
          dzFill = dz_ts
          remainingHightToFill = F%refZ(i)-A%CritDepth - z_sis(iMesh)
!
          IF( remainingHightToFill < dzFill ) THEN
!
            dzFill = remainingHightToFill
!
            F%NodeToDump(i) = .FALSE.               !> No more digging for this node.
!            nLessNodesToFill = nLessNodesToFill + 1 !> count nodes that are no longer supposed to be dug.
            F%nNodeToDump   = F%nNodeToDump - 1
          ENDIF
!
          A%dzCL_ts(:) = dzFill * A%GrainClass(:)    !> Change of z per time step per class
!
          DO iCL=1, nGrainClass                      !> Dump it
            dzCL_sis(iCL)%R(iMesh) =   dzCL_sis(iCL)%R(iMesh)
     &                               + A%dzCL_ts(iCL)
          ENDDO
!
        ENDDO  ! i=1, nNodes
!
      ENDIF  ! IF F%nNodeToDump > 0
!
!
!
!      F%nNodeToDump = F%nNodeToDump - nLessNodesToFill
!
      !> finalise action
!
      A%nNodeToDump = F%nNodeToDump
!
      IF( ParallelComputing ) A%nNodeToDump = P_ISUM( A%nNodeToDump )
!
!
!      IF( ParallelComputing ) THEN
!        TotalNumNodeToDig = P_ISUM( F%nNodeToDump )
!      ELSE
!        TotalNumNodeToDig = F%nNodeToDump
!      ENDIF
!
      IF(      time >= A%TimeEnd
!     &   .AND. TotalNumNodeToDig > 0  ) Call ErrMsgAndStop(
     &   .AND. A%nNodeToDump > 0  ) Call ErrMsgAndStop(
     &   "reason:  The period specified is too short."
     &  ,"repair:  Increase the priod or the DumpRate!" ," "
     &  ,"occured in Action number : ", m, SRname, ipid       )
!
!
!
!
!      IF( TotalNumNodeToDig  <=  0  ) THEN !> backfilling is accomplished
      IF( A%nNodeToDump  <=  0  ) THEN !> backfilling is accomplished
        A%State = 9                    !  9 = for ever inactive
        CALL Dealloc_Dump_Field( A )
        CALL InfoMessage( A, m, time )
      ENDIF
!
!
!
!
!
!      dbug WRITE(6,*)'?>-------  SR Backfill_to_level END --------'
!
      RETURN
!***                                              ********************************************
!***                                              ********************************************
#endif
      END SUBROUTINE Backfill_to_level           !********************************************
!***                                              ********************************************
!***                                              ********************************************
!*********************************************************************************************
!*********************************************************************************************
