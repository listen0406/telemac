!                       ********************************
                        SUBROUTINE NESTOR_INTERFACE_GAIA
!                       ********************************
!
     &(OPTION)
!
!***********************************************************************
! GAIA
!***********************************************************************
!
!>@brief This is the interface to nestor, containing all
!!           dependencies to nestor libraries
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!>@param[in] OPTION  1 : Initialisation (called in gaia)
!!                   2 : called every time step (from
!!                   bedload_posttreatment)
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!***********************************************************************
!
      USE BIEF
      USE DECLARATIONS_GAIA, ONLY : NESTOR,NPOIN,NSICLA,
     &                              ZFCL_C,AVAIL,MESH,GAI_FILES,
     &                              ZF, MSK, MASKEL,
     &                              MESH,T13,T14,IELMH_GAI,
     &                              ZR,HN,
     &                              LT,DT,MARDAT,MARTIM,
     &                              MOFAC,DT,NSOUS,AT0,ELAY0,
     &                              GAI_FILES,SINACT,SINPOL,
     &                                        SINREF,SINRST
!
      IMPLICIT NONE
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: OPTION
      DOUBLE PRECISION    :: DTS
      LOGICAL             :: CALLEDBY_T2D
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!

!-----------------------------------------------------------------------
!

      IF(OPTION.EQ.1) THEN
!
!     INITIALISATION
!
      CALLEDBY_T2D = .FALSE.

!      _____________________________________________________________________
!     /________ calculation of Node-areas for all nodes of grid ___________/
      ! calculation of Node-areas in T13      !  for parallel: here the interface-nodes
      !                                          node-area is allready reduced
      CALL VECTOR(T13,'=','MASBAS          '
     &      ,IELMH_GAI,1.D0,T14,T14,T14,T14,T14,T14,MESH,MSK,MASKEL)
!RK warum ist das hier auskommentiert?!?
!         IF(NCSIZE.GT.1) CALL PARCOM(T13,2,MESH)
!
!
      CALL INTERFACEINITNESTOR(  NCSIZE, IPID, NPOIN
     &                         , NSICLA
     &                         , MARDAT, MARTIM ! Sis start: date , time
     &                         , MOFAC    ! morphological factor
     &                         , MESH%X%R
     &                         , MESH%Y%R
     &                         , T13%R
     &                         , MAXVAL( MESH%KNOLG%I(:) )
     &                         , ZF%R       !  bottom at time 0 [m+NN]    Itera
     &                         , GAI_FILES(SINACT)%LU     ! logical unit to NESTOR ACTION FILE
     &                         , GAI_FILES(SINPOL)%LU     ! logical unit to NESTOR POLYGON FILE
     &                         , GAI_FILES(SINREF)%LU     ! logical unit to NESTOR SURFACE REFERENCE FILE
     &                         , GAI_FILES(SINRST)%LU     ! logical unit to NESTOR RESTART FILE
     &                         , CALLEDBY_T2D
     &                        )


! LEOPRD aus T2D, GRAFCOUNT in gaia.f
! LEOPR = GRAFCOUNT in gaia.F
!
      WRITE(6,*)' --------  end nestor ----------'


! NO QUASI BUBBLE SUPPORTED
        IF(IELMH_GAI.NE.11) THEN
          WRITE(*,*)'ONLY LINEAR 2D ELEMENTS ARE SUPPORTED'
          WRITE(*,*)'NESTOR -STOP, PLEASE START WITHOUT'
          WRITE(*,*)'NESTOR OR USE ANOTHER ELEMENT TYPE'
          WRITE(*,*)'ACTUAL ELEMENT TYPE OF ZF: ',IELMH_GAI
          CALL PLANTE(1)
          STOP
        ENDIF

!
      !#########################################
      !
      ! Run Nestor
      !
      !#########################################
      ELSEIF(OPTION.EQ.2) THEN
!
!     CALL FROM WITHIN BEDLOAD_MAIN_GAIA
!
        IF (NESTOR.EQV..TRUE.) THEN
          DTS = DT/NSOUS
          CALL INTERFACERUNNESTOR(  NPOIN      !  NUMBER OF POINTS (NODES)
     &                            , NSICLA     !  number of SIze CLAsses
     &                            , LT         !  Telemac time step
     &                            , DTS        !  duration of Sisyphe time step
     &                            , AT0        !  time
     &                            , ELAY0      !  active layer thickness [m]
     &                            , ZF%R       !  bottom [m+NN]
     &                            , ZFCL_C     !  evolution per class per time step [m]
     &                            , AVAIL(1:NPOIN,1,1:NSICLA)    !
     &                            , MESH%KNOLG%I    ! index list: Local to Global node index
     &                            , HN%R       !  water depth [m]                               ! Itera
     &                           )
        ENDIF

!
!
      ELSE
!
!     ERROR
!
        IF(LNG.EQ.1) WRITE(LU,*) 'MAUVAISE OPTION POUR NESTOR'
        IF(LNG.EQ.2) WRITE(LU,*) 'BAD OPTION FOR NESTOR'
        CALL PLANTE(1)
        STOP
!
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END

