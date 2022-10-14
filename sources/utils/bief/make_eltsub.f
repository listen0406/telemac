!                    **********************
                     SUBROUTINE MAKE_ELTSUB
!                    **********************
!
     &(OPOSUB,OPOPRO,NSEG,MAXSEG,NELEM,NELMAX,IELM,IKLE,NPOIN,NPLAN,
     & NPTFR,NBOR,GLOSEG,ELTSEG,KP1BOR,NELBOR,NULONE,MESHX,MESHY,
     & IADR,NVOIS,MESH2D)
!
!***********************************************************************
! BIEF   V6P2                                   10/11/2012
!***********************************************************************
!
!brief    .
!
!history  S.E.BOURBAN (HRW)
!+        10/11/2012
!+        V6P2
!+        Original implementation of the BCT scheme
!
!history  S.E. BOURBAN (EDF R&D), M.S. TURNBULL (HRW)
!+        10/08/2022
!+        V9P0
!+   Bringing this subroutine up-to-speed with V9P0
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| IADR           |<->| WORK ARRAY
!| IELM           |-->| 11: TRIANGLES
!|                |   | 21: QUADRILATERALS
!| IFABOR         |-->| ELEMENTS BEHIND THE EDGES OF A TRIANGLE
!|                |   | IF NEGATIVE OR ZERO, THE EDGE IS A LIQUID
!|                |   | BOUNDARY
!| IKLE           |-->| CONNECTIVITY TABLE.
!| NACHB          |-->| SUB-DOMAINS NEIGHBOURS OF INTERFACE POINTS IN PARALLEL
!| NBOR           |-->| GLOBAL NUMBER OF BOUNDARY POINTS
!| NELEM          |-->| NUMBER OF ELEMENTS
!| NELMAX         |-->| MAXIMUM NUMBER OF ELEMENTS
!| NPOIN          |-->| NUMBER OF POINTS
!| NPTFR          |-->| NUMBER OF BOUNDARY POINTS
!| NVOIS          |<--| NUMBER OF NEIGHBOURS OF POINTS
!| SIZIKL         |-->| FIRST DIMENSION OF IKLE
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!      USE BIEF !, EX_MAKE_ELTSUG => MAKE_ELTSUG
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_HALO
      USE INTERFACE_PARALLEL, ONLY : P_SUM
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)    :: NSEG,MAXSEG,NELEM,IELM,NELMAX
      INTEGER, INTENT(IN)    :: NPTFR,NPOIN,NPLAN
      INTEGER, INTENT(IN)    :: NBOR(NPTFR),KP1BOR(NPTFR)
      INTEGER, INTENT(IN)    :: IKLE(NELMAX,*)
      INTEGER, INTENT(IN)    :: ELTSEG(NELMAX,*),GLOSEG(MAXSEG,2)
      INTEGER, INTENT(IN)    :: NELBOR(NPTFR),NULONE(NPTFR)
      INTEGER, INTENT(INOUT) :: OPOSUB(NELMAX,*),OPOPRO(NELMAX,*)
      INTEGER, INTENT(INOUT) :: NVOIS(NPOIN),IADR(NPOIN)
      DOUBLE PRECISION, INTENT(IN)  :: MESHX(NPOIN),MESHY(NPOIN)
      TYPE(BIEF_MESH), INTENT(INOUT) :: MESH2D
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IMAX,NDP
      INTEGER IPOIN,JPOIN,IELEM,JELEM,IDP,KPOIN,KELEM
      INTEGER IPTFR,JPTFR
      INTEGER P0,PR,PL
!
      INTEGER I_GLOBAL,NPOIN2,NPOIN2_ALL,ERRALL
      INTEGER I,J,K,NJ,I_LOCAL,IVAL1,ISUM,MAXNUMEL
      INTEGER IPRO,IVAL2,IMAX1,IMAX2
      INTEGER ICOUNT,NUM_PAIRS,NCOUNT
      INTEGER I_NEIGH1,MAX_COUNT,EL_LIST0_MAX
      INTEGER ROW,NUM_BYTE
      INTEGER ROWMAX,COL,EL_LIST_NO
      INTEGER I1,I2,I3,ILIST,N1,NUM_NEIGH,ELNO,NLIST
      INTEGER ELE_L,ELE_R,IPID_L,IPID_R
!
      INTEGER IL,IKA1,IPA1
      INTEGER PARACO_MSG_TAG_A,PARACO_MSG_TAG_B
!
      INTEGER, DIMENSION(:), ALLOCATABLE :: NUMEL
      INTEGER, DIMENSION(:,:), ALLOCATABLE :: NODEELT
      INTEGER, DIMENSION(:), ALLOCATABLE :: IVAL
      INTEGER, DIMENSION(:), ALLOCATABLE :: ICOUNT0
      INTEGER, DIMENSION(:), ALLOCATABLE :: I_NEIGH
      INTEGER, DIMENSION(:), ALLOCATABLE :: ICOUNT2
      INTEGER, DIMENSION(:), ALLOCATABLE :: ICOUNT3
      INTEGER, DIMENSION(:,:), ALLOCATABLE :: NODEPRO
      INTEGER, DIMENSION(:,:), ALLOCATABLE :: EL_LIST_01
      INTEGER, DIMENSION(:,:), ALLOCATABLE :: EL_LIST_02
!
      INTEGER, DIMENSION(:), ALLOCATABLE :: RECV_REQ_A
      INTEGER, DIMENSION(:), ALLOCATABLE :: SEND_REQ_A
      INTEGER, DIMENSION(:), ALLOCATABLE :: RECV_REQ_B
      INTEGER, DIMENSION(:), ALLOCATABLE :: SEND_REQ_B
!
      DOUBLE PRECISION X0,Y0,XR,YR,XL,YL,XPTR,YPTR,XPTL,YPTL
      DOUBLE PRECISION XPT1,YPT1,XPT2,YPT2,XPT3,YPT3
      DOUBLE PRECISION DET1,DET2,DET3,DXR,DYR,DXL,DYL
      DOUBLE PRECISION DIST_L_MIN,DIST_R_MIN,XC,YC,DIST_L,DIST_R 
      DOUBLE PRECISION XDIF,YDIF,XELE,YELE
!
      DOUBLE PRECISION, DIMENSION(:,:), ALLOCATABLE :: X1_LIST0
      DOUBLE PRECISION, DIMENSION(:,:), ALLOCATABLE :: X2_LIST0
      DOUBLE PRECISION, DIMENSION(:,:), ALLOCATABLE :: X3_LIST0
      DOUBLE PRECISION, DIMENSION(:,:), ALLOCATABLE :: Y1_LIST0
      DOUBLE PRECISION, DIMENSION(:,:), ALLOCATABLE :: Y2_LIST0
      DOUBLE PRECISION, DIMENSION(:,:), ALLOCATABLE :: Y3_LIST0
!
      DOUBLE PRECISION, DIMENSION(:,:), ALLOCATABLE :: EL_LIST_RECEIVE
      DOUBLE PRECISION, DIMENSION(:,:), ALLOCATABLE :: EL_LIST_SEND
      DOUBLE PRECISION, DIMENSION(:,:), ALLOCATABLE :: VECTOR_RECEIVE0
      DOUBLE PRECISION, DIMENSION(:,:), ALLOCATABLE :: VECTOR_SEND0
!
      INTEGER P_IMAX
      EXTERNAL P_IMAX
      DOUBLE PRECISION P_DMAX
      EXTERNAL P_DMAX
!
      SAVE NCOUNT, NUM_NEIGH
!
!-----------------------------------------------------------------------
!
      DATA PARACO_MSG_TAG_A /6000/
      DATA PARACO_MSG_TAG_B /7000/
!
!-----------------------------------------------------------------------
!
!     ONLY DEFINE ARRAYS FOR 2D
!
      IF (NPLAN.EQ.1) THEN

      NPOIN2 = NPOIN / NPLAN
      NDP = 3
!
!     CALCULATE TOTAL NODE NUMBER
!
      IF (NCSIZE.GT.1) THEN
        IMAX = 0
        DO I = 1,NPOIN2
          I_GLOBAL = MESH2D%KNOLG%I(I)
          IF (I_GLOBAL.GT.IMAX) THEN
            IMAX = I_GLOBAL
          ENDIF
        END DO
        NPOIN2_ALL = P_IMAX(IMAX)
      ELSE
        NPOIN2_ALL = NPOIN2
      ENDIF
!
!     CONSTRUCT ARRAY OF NODE NEIGHBOURS
!     NUMEL IS THE NUMBER OF ELEMENTS AROUND EACH NODE
!
      ALLOCATE(NUMEL(NPOIN2),STAT=ERRALL)
      IF (ERRALL.NE.0) THEN
        WRITE(LU,*) 'ERROR ALLOCATING'
      ENDIF
!
      DO I = 1,NPOIN2
        NUMEL(I) = 0
      END DO
!
      DO I = 1,MESH2D%NELEM
        DO J = 1,3
          NJ = IKLE(I,J)
          NUMEL(NJ) = NUMEL(NJ) + 1
        END DO
      END DO
!
!     MAXNUMEL IS THE MAXIMUM NUMBER OF ELEMENTS AROUND A NODE
      MAXNUMEL = 1
      DO I = 1,NPOIN2_ALL
        IF (NCSIZE.GT.1) THEN
          I_LOCAL = GLOBAL_TO_LOCAL_POINT(I,MESH2D)
          IF (I_LOCAL.GT.0) THEN
            IVAL1 = NUMEL(I_LOCAL)
          ELSE
            IVAL1 = 0
          ENDIF
          ISUM = P_SUM(IVAL1)
        ELSE
          ISUM = NUMEL(I)
        ENDIF
        IF (ISUM.GT.MAXNUMEL) THEN
          MAXNUMEL = ISUM
        ENDIF
      END DO
!
!     SET NUMEL TO BE THE ARRAY LOCATION FOR NODEELT AND NODEPRO
!     FOR THIS PROCESSOR
!
      IF (NCSIZE.GT.1) THEN
        ALLOCATE(IVAL(NCSIZE))
        DO I = 1,NPOIN2_ALL
          I_LOCAL = GLOBAL_TO_LOCAL_POINT(I,MESH2D)
          DO IPRO = 1,NCSIZE
            IVAL(IPRO) = 0
          END DO
          IF (I_LOCAL.GT.0) THEN
            IVAL1 = NUMEL(I_LOCAL)
          ELSE
            IVAL1 = 0
          ENDIF
          IVAL(IPID+1) = IVAL1
          DO IPRO = 1,NCSIZE
            IMAX = P_IMAX(IVAL(IPRO))
            IVAL(IPRO) = IMAX
          END DO
          IF (I_LOCAL.GT.0) THEN
            DO IPRO = 2,NCSIZE
              IVAL(IPRO) = IVAL(IPRO) + IVAL(IPRO-1)
            END DO
            IF (IPID.EQ.0) THEN
              NUMEL(I_LOCAL) = 0
            ELSE
              NUMEL(I_LOCAL) = IVAL(IPID)
            ENDIF
          ENDIF
        END DO
      ELSE
        DO I = 1,NPOIN2
          NUMEL(I) = 0     
        END DO
      ENDIF
!
!     NODEELT IS THE LIST OF ELEMENTS AROUND EACH NODE
!     NODEPRO IS THE CORRESPONDING LIST OF PROCESSORS
!
      ALLOCATE(NODEELT(NPOIN2,MAXNUMEL), STAT=ERRALL)
      IF (ERRALL.NE.0) THEN
        WRITE(*,*) 'ERROR ALLOCATING'
      ENDIF
!
      IF (NCSIZE.GT.1) THEN
!       THIS ARRAY RECORDS WHICH PROCESSOR THE ELEMENT IS IN        
        ALLOCATE(NODEPRO(NPOIN2,MAXNUMEL), STAT=ERRALL)
        DO I = 1,NPOIN2
          DO J = 1,MAXNUMEL
            NODEPRO(I,J) = -1
          END DO
        END DO
      ENDIF
!
      DO I = 1,NPOIN2
        DO J = 1,MAXNUMEL
          NODEELT(I,J) = 0
        END DO
      END DO
!
      DO I = 1,MESH2D%NELEM
        DO J = 1,3
          NJ = IKLE(I,J)
          NUMEL(NJ) = NUMEL(NJ) + 1
          NODEELT(NJ,NUMEL(NJ)) = I
          IF (NCSIZE.GT.1) THEN
            NODEPRO(NJ,NUMEL(NJ)) = IPID
          ENDIF
        END DO
      END DO
!
      IF (NCSIZE.GT.1) THEN

!     UPDATE NODEELT AND NODEPRO TO INCLUDE ELEMENTS IN
!     ADJACENT DOMAINS

        DO I = 1,NPOIN2_ALL
          I_LOCAL = GLOBAL_TO_LOCAL_POINT(I,MESH2D)
          IF (I_LOCAL.GT.0) THEN
            IVAL1 = NUMEL(I_LOCAL)
          ELSE
            IVAL1 = 0
          ENDIF
          IMAX = P_IMAX(IVAL1)
          IF (I_LOCAL.GT.0) THEN
            NUMEL(I_LOCAL) = IMAX
          ENDIF
          DO J = 1,MAXNUMEL
            IF (I_LOCAL.GT.0) THEN
              IVAL1 = NODEELT(I_LOCAL,J)
              IVAL2 = NODEPRO(I_LOCAL,J)
            ELSE
              IVAL1 = 0
              IVAL2 = -1
            ENDIF
            IMAX1 = P_IMAX(IVAL1)
            IMAX2 = P_IMAX(IVAL2)
            IF (I_LOCAL.GT.0) THEN
              NODEELT(I_LOCAL,J) = IMAX1
              NODEPRO(I_LOCAL,J) = IMAX2
            ENDIF
          END DO
        END DO
!
!       CALCULATE NUMBER OF PAIRS OF ADJACENT DOMAINS
!
        NUM_NEIGH = MESH2D%NB_NEIGHB
!
        ALLOCATE(RECV_REQ_A(NUM_NEIGH))
        ALLOCATE(SEND_REQ_A(NUM_NEIGH))
!
        ALLOCATE(RECV_REQ_B(NUM_NEIGH))
        ALLOCATE(SEND_REQ_B(NUM_NEIGH))
!
        ALLOCATE(RECV_REQ1(NUM_NEIGH))
        ALLOCATE(SEND_REQ1(NUM_NEIGH))
!
        DO I = 1,NUM_NEIGH
          RECV_REQ_A(I) = 0
          SEND_REQ_A(I) = 0
          RECV_REQ_B(I) = 0
          SEND_REQ_B(I) = 0
          RECV_REQ1(I) = 0
          SEND_REQ1(I) = 0
        END DO
!
        ALLOCATE(PAIRS(NCSIZE,NCSIZE))
!
        DO I = 1,NCSIZE
          DO J = 1,NCSIZE
            PAIRS(I,J) = 0
          END DO
        END DO
!
        DO I = 1,NUM_NEIGH
          J = MESH2D%LIST_SEND%I(I) + 1
          PAIRS(IPID+1,J) = 1
        END DO
!
        DO I = 1,NCSIZE
          DO J = 1,NCSIZE
            IMAX = P_IMAX(PAIRS(I,J))
            PAIRS(I,J) = IMAX
          END DO
        END DO
!
        ICOUNT = 0
        DO I = 1,NCSIZE-1
          DO J = I+1,NCSIZE
            IF (PAIRS(I,J).GT.0) THEN
              ICOUNT = ICOUNT + 1
            ENDIF
          END DO
        END DO
        NUM_PAIRS = ICOUNT
!
        ICOUNT = 0
        DO I = 1,NCSIZE-1
          DO J = I+1,NCSIZE
            IF (PAIRS(I,J).GT.0) THEN
              ICOUNT = ICOUNT + 1
              PAIRS(I,J) = ICOUNT
              PAIRS(J,I) = ICOUNT
            ENDIF
          END DO
        END DO
!
!       MAKE LIST OF ELEMENTS OUTSIDE DOMAIN
!
!       ICOUNT0 IS THE NUMBER OF ELEMENTS OUTSIDE THE DOMAIN
!         FOR EACH NEIGHBOURING DOMAIN
!       I_NEIGH IS THE NEIGHBOUR NUMBER FOR A PROCESSOR NUMBER
!       EL_LIST_01 IS THE LIST OF ELEMENTS OUTSIDE THE DOMAIN
!         FOR EACH NEIGHBOURING DOMAIN
!       EL_LIST_02 IS THE LIST OF ELEMENTS INSIDE THE DOMAIN
!         THAT ARE REQUIRED BY THE NEIGHBOURING DOMAIN
!
        ALLOCATE(ICOUNT0(NUM_NEIGH))
        ALLOCATE(I_NEIGH(NCSIZE))
!
        DO I = 1,NCSIZE
          I_NEIGH(I) = 0
        END DO
!
        DO I = 1,NUM_NEIGH
          IPRO = MESH2D%LIST_SEND%I(I)
          I_NEIGH(IPRO+1) = I
          ICOUNT0(I) = 0
        END DO
!
        DO I = 1,NPOIN2
          DO J = 1,MAXNUMEL
            IPRO = NODEPRO(I,J)
            IF ((IPRO.NE.IPID).AND.(IPRO.NE.-1)) THEN
              I_NEIGH1 = I_NEIGH(IPRO+1)
              ICOUNT0(I_NEIGH1) = ICOUNT0(I_NEIGH1) + 1
            ENDIF
          END DO
        END DO
!
        MAX_COUNT = 0
        DO I = 1,NUM_NEIGH
          IF (ICOUNT0(I).GT.MAX_COUNT) THEN
            MAX_COUNT = ICOUNT0(I)
          ENDIF
          ICOUNT0(I) = 0
        END DO
!
        EL_LIST0_MAX = P_IMAX(MAX_COUNT)
!
        ALLOCATE(EL_LIST_01(EL_LIST0_MAX,NUM_NEIGH))
        ALLOCATE(EL_LIST_02(EL_LIST0_MAX,NUM_NEIGH))
!
        ALLOCATE(EL_LIST_RECEIVE(EL_LIST0_MAX,NUM_NEIGH))
        ALLOCATE(EL_LIST_SEND(EL_LIST0_MAX,NUM_NEIGH))
!
        DO I = 1,EL_LIST0_MAX
          DO J = 1,NUM_NEIGH
            EL_LIST_01(I,J) = 0
            EL_LIST_02(I,J) = 0
          END DO
        END DO
!
        DO I = 1,NPOIN2
          DO J = 1,MAXNUMEL
            IPRO = NODEPRO(I,J)
            IF ((IPRO.NE.IPID).AND.(IPRO.NE.-1)) THEN
              I_NEIGH1 = I_NEIGH(IPRO+1)
              ICOUNT0(I_NEIGH1) = ICOUNT0(I_NEIGH1) + 1
              ROW = ICOUNT0(I_NEIGH1)
              EL_LIST_01(ROW,I_NEIGH1) = NODEELT(I,J)
              NODEELT(I,J) = ROW
            ENDIF
          END DO
        END DO
!
!       TELL NEIGHBOURING DOMAINS WHICH ELEMENTS ARE REQUIRED
!
!       MESSAGE TAG UPDATE
!
        IF (PARACO_MSG_TAG_A.LT.1000000) THEN
          PARACO_MSG_TAG_A = PARACO_MSG_TAG_A + 1
        ELSE
          PARACO_MSG_TAG_A = 6000
        ENDIF
!
!       RECEIVE STEP
!
        IKA1 = EL_LIST0_MAX
        NUM_BYTE = IKA1
        DO IL = 1,NUM_NEIGH
          IPA1 = MESH2D%LIST_SEND%I(IL)
          CALL P_IREAD(EL_LIST_RECEIVE(1,IL),NUM_BYTE,8,
     $                 IPA1,PARACO_MSG_TAG_A,RECV_REQ_A(IL))            
        END DO
!
!       SEND STEP
!
        DO IL = 1,NUM_NEIGH
          IPA1 = MESH2D%LIST_SEND%I(IL)
          DO I = 1,IKA1
            EL_LIST_SEND(I,IL) = FLOAT(EL_LIST_01(I,IL))
          END DO
          CALL P_IWRIT(EL_LIST_SEND(1,IL),NUM_BYTE,8,
     $                 IPA1,PARACO_MSG_TAG_A,SEND_REQ_A(IL))
        END DO
!
!       WAIT RECEIVED MESSAGES
!
        DO IL = 1,NUM_NEIGH
          CALL P_WAIT_PARACO(RECV_REQ_A(IL),1)
          DO I = 1,IKA1
            EL_LIST_02(I,IL) = INT(EL_LIST_RECEIVE(I,IL))
          END DO
        END DO
!
        CALL P_WAIT_PARACO(SEND_REQ_A,NUM_NEIGH)
!
        DEALLOCATE(EL_LIST_RECEIVE)
        DEALLOCATE(EL_LIST_SEND)
!
!       CONSTRUCT LIST OF X AND Y FOR EACH ELEMENT OUTSIDE DOMAIN
!
        ALLOCATE(X1_LIST0(MAX_COUNT,NUM_NEIGH))
        ALLOCATE(X2_LIST0(MAX_COUNT,NUM_NEIGH))
        ALLOCATE(X3_LIST0(MAX_COUNT,NUM_NEIGH))
        ALLOCATE(Y1_LIST0(MAX_COUNT,NUM_NEIGH))
        ALLOCATE(Y2_LIST0(MAX_COUNT,NUM_NEIGH))
        ALLOCATE(Y3_LIST0(MAX_COUNT,NUM_NEIGH))
        ALLOCATE(VECTOR_RECEIVE0(EL_LIST0_MAX*6,NUM_NEIGH))
        ALLOCATE(VECTOR_SEND0(EL_LIST0_MAX*6,NUM_NEIGH))
!
!       MESSAGE TAG UPDATE
!
        IF (PARACO_MSG_TAG_B.LT.1000000) THEN
          PARACO_MSG_TAG_B = PARACO_MSG_TAG_B + 1
        ELSE
          PARACO_MSG_TAG_B = 7000
        ENDIF
!
!       RECEIVE STEP
!
        IKA1 = EL_LIST0_MAX
        NUM_BYTE = IKA1*6
        DO IL = 1,NUM_NEIGH
          IPA1 = MESH2D%LIST_SEND%I(IL)
          CALL P_IREAD(VECTOR_RECEIVE0(1,IL),NUM_BYTE,8,
     $                 IPA1,PARACO_MSG_TAG_B,RECV_REQ_B(IL))            
        END DO
!
!       SEND STEP
!
        DO IL = 1,NUM_NEIGH
          IPA1 = MESH2D%LIST_SEND%I(IL)
          K = 1
          DO I = 1,IKA1
            ELNO = EL_LIST_02(I,IL)
            IF (ELNO.GT.0) THEN
              I1 = IKLE(ELNO,1)
              I2 = IKLE(ELNO,2)
              I3 = IKLE(ELNO,3)
              VECTOR_SEND0(K,IL)   = MESH2D%X%R(I1)
              VECTOR_SEND0(K+1,IL) = MESH2D%X%R(I2)
              VECTOR_SEND0(K+2,IL) = MESH2D%X%R(I3)
              VECTOR_SEND0(K+3,IL) = MESH2D%Y%R(I1)
              VECTOR_SEND0(K+4,IL) = MESH2D%Y%R(I2)
              VECTOR_SEND0(K+5,IL) = MESH2D%Y%R(I3)
              K = K + 6
            ELSE
              VECTOR_SEND0(K,IL)   = 0.D0
              VECTOR_SEND0(K+1,IL) = 0.D0
              VECTOR_SEND0(K+2,IL) = 0.D0
              VECTOR_SEND0(K+3,IL) = 0.D0
              VECTOR_SEND0(K+4,IL) = 0.D0
              VECTOR_SEND0(K+5,IL) = 0.D0
              K = K + 6
            ENDIF
          END DO
!
          CALL P_IWRIT(VECTOR_SEND0(1,IL),NUM_BYTE,8,
     $                 IPA1,PARACO_MSG_TAG_B,SEND_REQ_B(IL))
        END DO
!
!       WAIT RECEIVED MESSAGES
!
        DO IL = 1,NUM_NEIGH
          CALL P_WAIT_PARACO(RECV_REQ_B(IL),1)
          K = 1
          IKA1 = ICOUNT0(IL)
          DO I = 1,IKA1
            X1_LIST0(I,IL) = VECTOR_RECEIVE0(K,IL)
            X2_LIST0(I,IL) = VECTOR_RECEIVE0(K+1,IL)
            X3_LIST0(I,IL) = VECTOR_RECEIVE0(K+2,IL)
            Y1_LIST0(I,IL) = VECTOR_RECEIVE0(K+3,IL)
            Y2_LIST0(I,IL) = VECTOR_RECEIVE0(K+4,IL)
            Y3_LIST0(I,IL) = VECTOR_RECEIVE0(K+5,IL)
            K = K + 6
          END DO
        END DO
!
        CALL P_WAIT_PARACO(SEND_REQ_B,NUM_NEIGH)
!
        DEALLOCATE(VECTOR_RECEIVE0)
        DEALLOCATE(VECTOR_SEND0)
!
      ENDIF ! NCSIZE
!
!     DEFINE OPOSUB AND OPOPRO
!
!     OPOSUB CONTAINS 6 ELEMENT NUMBERS FOR EACH ELEMENT
!       (2 ELEMENTS PER ELEMENT NODE)
!     OPOPRO CONTAINS THE 6 CORRESPONDING PROCESSORS
!
      DO IDP = 1,6        ! 6 SUB-SEGMENT WITHIN EACH TRIANGLE
         DO IELEM = 1,NELEM
            OPOSUB(IELEM,IDP) = 0
            OPOPRO(IELEM,IDP) = IPID
         ENDDO
      ENDDO
!
!-----------------------------------------------------------------------
!
!     ALL ELEMENTS ON LOCAL MESH
!
      DO IDP = 1,NDP
         DO IELEM = 1,NELEM
!
!     THE FIRST NODE DEFINES THE TWO SEGMENTS TO CONSIDER
            P0 = IKLE(IELEM,IDP)
            PR = IKLE(IELEM,MOD(IDP,3)+1)   ! RIGHT SIDE
            PL = IKLE(IELEM,MOD(IDP+1,3)+1) ! LEFT SIDE
            X0 = MESHX(P0)
            Y0 = MESHY(P0)
            XR = ( 5*X0+5*MESHX(PR)+2*MESHX(PL) )/12.D0
            YR = ( 5*Y0+5*MESHY(PR)+2*MESHY(PL) )/12.D0
            XL = ( 5*X0+2*MESHX(PR)+5*MESHX(PL) )/12.D0
            YL = ( 5*Y0+2*MESHY(PR)+5*MESHY(PL) )/12.D0
!
!     ATTEMPT FOR THE DARK SIDE    /!\ 10% OF THE DARK MESH EDGE LENGTH
            DXR = XR-X0
            DYR = YR-Y0
            XPTR = X0 - DXR/5.D0
            YPTR = Y0 - DYR/5.D0
            DXL = XL-X0
            DYL = YL-Y0
            XPTL = X0 - DXL/5.D0
            YPTL = Y0 - DYL/5.D0
!
!     LOOP ON ALL KNOWN NEIGHBOURING ELEMENTS WITHIN LOCAL MESH
!
            NLIST = NUMEL(P0)
            DIST_L_MIN = 1.D20
            DIST_R_MIN = 1.D20
!
            DO ILIST = 1,NLIST
               IPRO = IPID
               IF (NCSIZE.GT.1) THEN
                 IPRO = NODEPRO(P0,ILIST)
               ENDIF
               IF ((NCSIZE.GT.1).AND.(IPRO.NE.IPID)) THEN
                 JELEM = NODEELT(P0,ILIST)
                 I_NEIGH1 = I_NEIGH(IPRO+1)
                 ROW = JELEM
                 XPT1 = X1_LIST0(ROW,I_NEIGH1)
                 YPT1 = Y1_LIST0(ROW,I_NEIGH1)
                 XPT2 = X2_LIST0(ROW,I_NEIGH1)
                 YPT2 = Y2_LIST0(ROW,I_NEIGH1)
                 XPT3 = X3_LIST0(ROW,I_NEIGH1)
                 YPT3 = Y3_LIST0(ROW,I_NEIGH1)
               ELSE
                 JELEM = NODEELT(P0,ILIST)
                 XPT1 = MESHX(IKLE(JELEM,1))
                 YPT1 = MESHY(IKLE(JELEM,1))
                 XPT2 = MESHX(IKLE(JELEM,2))
                 YPT2 = MESHY(IKLE(JELEM,2))
                 XPT3 = MESHX(IKLE(JELEM,3))
                 YPT3 = MESHY(IKLE(JELEM,3))
               ENDIF
!     FIND NEAREST ELEMENTS FOR BOUNDARY
               XC = (XPT1 + XPT2 + XPT3) / 3.D0
               YC = (YPT1 + YPT2 + YPT3) / 3.D0
               XDIF = XC-X0
               YDIF = YC-Y0
               XELE = X0 + 0.2D0*XDIF
               YELE = Y0 + 0.2D0*YDIF
               DIST_R = (XPTR-XELE)**2 + (YPTR-YELE)**2
               DIST_L = (XPTL-XELE)**2 + (YPTL-YELE)**2
               IF ((DIST_R.LT.DIST_R_MIN).AND.(JELEM.NE.IELEM)) THEN
                 DIST_R_MIN = DIST_R
                 ELE_R = JELEM
                 IPID_R = IPRO
               ENDIF
               IF ((DIST_L.LT.DIST_L_MIN).AND.(JELEM.NE.IELEM)) THEN
                 DIST_L_MIN = DIST_L
                 ELE_L = JELEM
                 IPID_L = IPRO
               ENDIF
!     TEST IF (XPTR,YPTR) IS IN TRIANGLE
               DET1 = (XPT2-XPT1)*(YPTR-YPT1) - (YPT2-YPT1)*(XPTR-XPT1)
               DET2 = (XPT3-XPT2)*(YPTR-YPT2) - (YPT3-YPT2)*(XPTR-XPT2)
               DET3 = (XPT1-XPT3)*(YPTR-YPT3) - (YPT1-YPT3)*(XPTR-XPT3)
               IF( DET1.GE.0.D0 .AND.
     &               DET2.GE.0.D0 .AND.
     &                 DET3.GE.0.D0 ) THEN
                         OPOSUB(IELEM,2*IDP-1) = JELEM
                 IF (NCSIZE.GT.1) THEN
                   OPOPRO(IELEM,2*IDP-1) = IPRO
                 ENDIF
               ENDIF
!     TEST IF (XPTL,YPTL) IS IN TRIANGLE
               DET1 = (XPT2-XPT1)*(YPTL-YPT1) - (YPT2-YPT1)*(XPTL-XPT1)
               DET2 = (XPT3-XPT2)*(YPTL-YPT2) - (YPT3-YPT2)*(XPTL-XPT2)
               DET3 = (XPT1-XPT3)*(YPTL-YPT3) - (YPT1-YPT3)*(XPTL-XPT3)
               IF( DET1.GE.0.D0 .AND.
     &               DET2.GE.0.D0 .AND.
     &                 DET3.GE.0.D0 ) THEN
                         OPOSUB(IELEM,2*IDP) = JELEM
                 IF (NCSIZE.GT.1) THEN
                   OPOPRO(IELEM,2*IDP) = IPRO
                 ENDIF
               ENDIF
!     LEAVE VALUE UNCHANGED TO 0 ELSE
            ENDDO ! ILIST
!     USE NEAREST ELEMENTS FOR BOUNDARY
            IF (OPOSUB(IELEM,2*IDP-1).EQ.0) THEN
              OPOSUB(IELEM,2*IDP-1) = ELE_R
              IF (NCSIZE.GT.1) THEN
                OPOPRO(IELEM,2*IDP-1) = IPID_R
              ENDIF
            ENDIF
            IF (OPOSUB(IELEM,2*IDP).EQ.0) THEN
              OPOSUB(IELEM,2*IDP) = ELE_L
              IF (NCSIZE.GT.1) THEN
                OPOPRO(IELEM,2*IDP) = IPID_L
              ENDIF
            ENDIF
         ENDDO ! IELEM = 1,NELEM
      ENDDO ! IDP = 1,NDP
!
!-----------------------------------------------------------------------
!
!       MAKE A LIST OF ELEMENTS THAT ARE LINKED TO A SEGMENT IN THIS
!       SUB-DOMAIN BUT ARE NOT IN THIS SUB-DOMAIN
!
!       MAKE 2 ARRAYS OF ELEMENTS.
!       ONE ARRAY CORRESPONDS TO THE LIST OF ELEMENTS AT A SHARED
!         INTERFACE FOR THE HIGHER NUMBERED PROCESSOR
!       THE OTHER ARRAY CORRESPONDS TO THE LIST OF ELEMENTS AT A SHARED
!         INTERFACE FOR THE LOWER NUMBERED PROCESSOR
!       ICOUNT2 IS THE NUMBER OF ELEMENTS
!         FOR THE HIGHER NUMBERED PROCESSOR
!       ICOUNT3 IS THE NUMBER OF ELEMENTS
!         FOR THE LOWER NUMBERED PROCESSOR
!       COUNT_LIST2 GIVES THE LIST INDEX FOR THE OTHER PROCESSOR
!         FOR THE HIGHER NUMBERED PROCESSOR
!       COUNT_LIST3 GIVES THE LIST INDEX FOR THE OTHER PROCESSOR
!         FOR THE LOWER NUMBERED PROCESSOR
!       EL_LIST2 IS THE LIST OF ELEMENTS FOR A GIVEN PAIR
!         FOR THE HIGHER NUMBERED PROCESSOR
!       EL_LIST3 IS THE LIST OF ELEMENTS FOR A GIVEN PAIR
!         FOR THE LOWER NUMBERED PROCESSOR
!
        IF (NCSIZE.GT.1) THEN
!
          ALLOCATE(ICOUNT2(NUM_PAIRS))
          ALLOCATE(ICOUNT3(NUM_PAIRS))
!
          DO I = 1,NUM_PAIRS
            ICOUNT2(I) = 0
            ICOUNT3(I) = 0
          END DO
!
          ICOUNT = 0
          ROWMAX = 0
          DO IDP = 1,NDP
            DO IELEM = 1,NELEM
              DO K = 1,2
                IPRO = OPOPRO(IELEM,2*IDP-2+K)
                IF (IPID.NE.IPRO) THEN
                  ICOUNT = ICOUNT + 1
                  COL = PAIRS(IPID+1,IPRO+1)
                  IF (IPID.GT.IPRO) THEN
                    ICOUNT2(COL) = ICOUNT2(COL) + 1
                    ROW = ICOUNT2(COL)
                  ELSE
                    ICOUNT3(COL) = ICOUNT3(COL) + 1
                    ROW = ICOUNT3(COL)
                  ENDIF
                  IF (ROW.GT.ROWMAX) THEN
                    ROWMAX = ROW
                  ENDIF
                ENDIF
              END DO ! K
            END DO ! IELEM
          END DO ! IDP
!
          EL_LIST2_MAX = P_IMAX(ROWMAX)
!
          NCOUNT = ICOUNT
          ALLOCATE(X1_LIST(NCOUNT))
          ALLOCATE(X2_LIST(NCOUNT))
          ALLOCATE(X3_LIST(NCOUNT))
          ALLOCATE(Y1_LIST(NCOUNT))
          ALLOCATE(Y2_LIST(NCOUNT))
          ALLOCATE(Y3_LIST(NCOUNT))
!
          ALLOCATE(EL_LIST2(EL_LIST2_MAX,NUM_PAIRS))
          ALLOCATE(EL_LIST3(EL_LIST2_MAX,NUM_PAIRS))
          ALLOCATE(COUNT_LIST2(EL_LIST2_MAX,NUM_PAIRS))
          ALLOCATE(COUNT_LIST3(EL_LIST2_MAX,NUM_PAIRS))
!
          DO I = 1,EL_LIST2_MAX
            DO J = 1,NUM_PAIRS
              EL_LIST2(I,J) = 0
              EL_LIST3(I,J) = 0
              COUNT_LIST2(I,J) = 0
              COUNT_LIST3(I,J) = 0
            END DO
          END DO
!
          DO I = 1,NUM_PAIRS
            ICOUNT2(I) = 0
            ICOUNT3(I) = 0
          END DO
!
          ICOUNT = 0
          DO IDP = 1,NDP
            DO IELEM = 1,NELEM
              DO K = 1,2
                IPRO = OPOPRO(IELEM,2*IDP-2+K)
                IF (IPID.NE.IPRO) THEN
                  ROW = OPOSUB(IELEM,2*IDP-2+K)
                  I_NEIGH1 = I_NEIGH(IPRO+1)
                  ICOUNT = ICOUNT + 1
                  X1_LIST(ICOUNT) = X1_LIST0(ROW,I_NEIGH1)
                  X2_LIST(ICOUNT) = X2_LIST0(ROW,I_NEIGH1)
                  X3_LIST(ICOUNT) = X3_LIST0(ROW,I_NEIGH1)
                  Y1_LIST(ICOUNT) = Y1_LIST0(ROW,I_NEIGH1)
                  Y2_LIST(ICOUNT) = Y2_LIST0(ROW,I_NEIGH1)
                  Y3_LIST(ICOUNT) = Y3_LIST0(ROW,I_NEIGH1)
                  ELNO = EL_LIST_01(ROW,I_NEIGH1)
                  COL = PAIRS(IPID+1,IPRO+1)
                  IF (IPID.GT.IPRO) THEN
                    ICOUNT2(COL) = ICOUNT2(COL) + 1
                    ROW = ICOUNT2(COL)
                    EL_LIST2(ROW,COL) = ELNO
                    COUNT_LIST2(ROW,COL) = ICOUNT
                  ELSE
                    ICOUNT3(COL) = ICOUNT3(COL) + 1
                    ROW = ICOUNT3(COL)
                    EL_LIST3(ROW,COL) = ELNO
                    COUNT_LIST3(ROW,COL) = ICOUNT
                  ENDIF
                  OPOSUB(IELEM,2*IDP-2+K) = ICOUNT      
                ENDIF
              END DO ! K
            END DO ! IELEM
          END DO ! IDP
!
          EL_LIST_NO = ICOUNT
!
          DO I = 1,EL_LIST2_MAX
            DO J = 1,NUM_PAIRS
              IMAX = P_IMAX(EL_LIST2(I,J))
              EL_LIST2(I,J) = IMAX
              IMAX = P_IMAX(EL_LIST3(I,J))
              EL_LIST3(I,J) = IMAX
              IMAX = P_IMAX(COUNT_LIST2(I,J))
              COUNT_LIST2(I,J) = IMAX
              IMAX = P_IMAX(COUNT_LIST3(I,J))
              COUNT_LIST3(I,J) = IMAX
            END DO
          END DO
!
          DEALLOCATE(NODEPRO)
          DEALLOCATE(IVAL)
          DEALLOCATE(EL_LIST_01,EL_LIST_02)
          DEALLOCATE(X1_LIST0,X2_LIST0,X3_LIST0)
          DEALLOCATE(Y1_LIST0,Y2_LIST0,Y3_LIST0)
          DEALLOCATE(ICOUNT2,ICOUNT3)
!
        ENDIF ! NCSIZE
!
        DEALLOCATE(NUMEL)
        DEALLOCATE(NODEELT)
!
        ENDIF ! NPLAN.EQ.1
!
!       ALLOCATION OF THESE ARRAYS IS NEEDED FOR 2D AND 3D
!
        IF (NPLAN.GT.1) THEN
!         ALREADY ALLOCATED IN 2D STEP, SO DEALLOCATE
          DEALLOCATE(FC1_LIST,FC2_LIST,FC3_LIST)
          DEALLOCATE(VECTOR_RECEIVE,VECTOR_SEND)
        ENDIF
!
        ALLOCATE(FC1_LIST(NCOUNT,NPLAN))
        ALLOCATE(FC2_LIST(NCOUNT,NPLAN))
        ALLOCATE(FC3_LIST(NCOUNT,NPLAN))
        ALLOCATE(VECTOR_RECEIVE(EL_LIST2_MAX*NPLAN*3,NUM_NEIGH))
        ALLOCATE(VECTOR_SEND(EL_LIST2_MAX*NPLAN*3,NUM_NEIGH))
!
!-----------------------------------------------------------------------
!
      RETURN
      END
