!                    **********************
                     SUBROUTINE MAKE_ELTSUB
!                    **********************
!
     &(OPOSUB,NSEG,MAXSEG,NELEM,NELMAX,IELM,IKLE,NPOIN,NPLAN,NPTFR,
     & NBOR,GLOSEG,ELTSEG,KP1BOR,NELBOR,NULONE,MESHX,MESHY,IADR,NVOIS)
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
      IMPLICIT NONE
      INTEGER LNG,LU
      COMMON/INFO/LNG,LU
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)    :: NSEG,MAXSEG,NELEM,IELM,NELMAX
      INTEGER, INTENT(IN)    :: NPTFR,NPOIN,NPLAN
      INTEGER, INTENT(IN)    :: NBOR(NPTFR),KP1BOR(NPTFR)
      INTEGER, INTENT(IN)    :: IKLE(NELMAX,*)
      INTEGER, INTENT(IN)    :: ELTSEG(NELMAX,*),GLOSEG(MAXSEG,2)
      INTEGER, INTENT(IN)    :: NELBOR(NPTFR),NULONE(NPTFR)
      INTEGER, INTENT(INOUT) :: OPOSUB(NELMAX,*)
      INTEGER, INTENT(INOUT) :: NVOIS(NPOIN),IADR(NPOIN)
      DOUBLE PRECISION, INTENT(IN)  :: MESHX(NPOIN),MESHY(NPOIN)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IMAX,NFACE,NDP,KEL
      INTEGER IPOIN,JPOIN,IELEM,JELEM,IFACE,IDP,KPOIN,KELEM
      INTEGER IPT1,IPT2,IPT3,JVOIS,IV,IPTFR,JPTFR,INODE
      INTEGER ERR
      LOGICAL FOUND
      INTEGER P0,PR,PL
      DOUBLE PRECISION X0,Y0,XR,YR,XL,YL,XPTR,YPTR,XPTL,YPTL
      DOUBLE PRECISION XPT0,YPT0,XPT1,YPT1,XPT2,YPT2,XPT3,YPT3
      DOUBLE PRECISION DX12,DY12,DET1,DET2,DET3,DXR,DYR,DXL,DYL
!
!     DYNAMICALLY ALLOCATES THE WORKING ARRAY
!
      INTEGER, DIMENSION(:), ALLOCATABLE :: MAT1,EVOIS
!
      INTEGER NEXT(3)
      DATA NEXT / 2,3,1 /
!
      INTEGER SOMFAC(2,4,2)
      DATA SOMFAC / 1,2 , 2,3 , 3,1 , 0,0   ,  1,2 , 2,3 , 3,4 , 4,1 /
!
!-----------------------------------------------------------------------
!
      IF(IELM.EQ.21) THEN
!       QUADRILATERALS
        NFACE = 4
!       NUMBER OF POINTS PER ELEMENT
        NDP = 4
!       ADDRESS IN SOMFAC
        KEL = 2
      ELSEIF(IELM.EQ.11.OR.IELM.EQ.41.OR.IELM.EQ.51) THEN
!       TRIANGLES
        NFACE = 3
!       NUMBER OF POINTS PER ELEMENT
        NDP = 3
!       ADDRESS IN SOMFAC
        KEL = 1
      ELSE
        IF(LNG.EQ.1) WRITE(LU,98) IELM
        IF(LNG.EQ.2) WRITE(LU,99) IELM
98      FORMAT(1X,'MAKE_ELTSUB: IELM=',1I6,
     &            ' TYPE D''ELEMENT NON PREVU')
99      FORMAT(1X,'MAKE_ELTSUB: IELM=',1I6,
     &            ' TYPE OF ELEMENT NOT AVAILABLE')
        CALL PLANTE(1)
        STOP
      ENDIF
!
! /!\ DEJA-VU: SHOULD BE COMBINED WITH PREVIOUS CODE AT A HIGHER LEVEL
!-----------------------------------------------------------------------
!
!  ARRAY NVOIS FOR EACH POINT
!  BEWARE : NVOIS IS BIGGER THAN THE ACTUAL NUMBER OF NEIGHBOURS
!           THE SUM OF NVOIS WILL GIVE IDIMAT
!
      DO IPOIN = 1,NPOIN
        NVOIS(IPOIN) = 0
      ENDDO
!
      DO IFACE = 1,NFACE
        DO IELEM = 1,NELEM
          IPT1 = IKLE( IELEM , SOMFAC(1,IFACE,KEL) )
          IPT2 = IKLE( IELEM , SOMFAC(2,IFACE,KEL) )
          NVOIS(IPT1) = NVOIS(IPT1) + 1
          NVOIS(IPT2) = NVOIS(IPT2) + 1
        ENDDO
      ENDDO
!
! /!\ DEJA-VU: SHOULD BE COMBINED WITH PREVIOUS CODE AT A HIGHER LEVEL
!-----------------------------------------------------------------------
!
!  ADDRESSES OF EACH POINT IN A STRUCTURE OF TYPE COMPACT MATRIX
!
!
      IADR(1) = 1
      DO 50 IPOIN = 2,NPOIN
        IADR(IPOIN) = IADR(IPOIN-1) + NVOIS(IPOIN-1)
50    CONTINUE
!
!-----------------------------------------------------------------------
!
!     MAT1 IS SIMILAR TO ITS EQUIVALENT IN VOISIN
!        BUT FOR THE NEIGHBOURING ELEMENTS
!     NOTE: NVOIS WILL ALWAYS BE BIGGER THAN EVOIS
!
      IMAX = IADR(NPOIN) + NVOIS(NPOIN) - 1
!
1000  FORMAT(1X,'MAKE_ELTSUG : ERREUR A L''ALLOCATION DE MEMOIRE : ',
     &            /,1X,'CODE D''ERREUR : ',1I6)
2000  FORMAT(1X,'MAKE_ELTSUG: ERROR DURING ALLOCATION OF MEMORY: ',
     &            /,1X,'ERROR CODE: ',1I6)
!
!     EVOIS: NUMBER OF ELEMENT VOISIN (NEIGHBOURING ELEMENTS) TO A NODE
      ALLOCATE(EVOIS(NPOIN),STAT=ERR)
      IF( ERR.NE.0 ) THEN
        IF(LNG.EQ.1) WRITE(LU,1000) ERR
        IF(LNG.EQ.2) WRITE(LU,2000) ERR
        CALL PLANTE(1)
        STOP
      ENDIF
!
!     MAT1: INIDEX OF ELEMENT VOISIN (NEIGHBOURING ELEMENTS) TO A NODE
      ALLOCATE(MAT1(IMAX),STAT=ERR)
      IF( ERR.NE.0 ) THEN
        IF(LNG.EQ.1) WRITE(LU,1000) ERR
        IF(LNG.EQ.2) WRITE(LU,2000) ERR
        CALL PLANTE(1)
        STOP
      ENDIF
!
!     EVOIS WILL BE INCREMENTED HAS MAT1 IS FILLED
      DO IPOIN = 1,NPOIN
         EVOIS(IPOIN) = 0
      ENDDO
      DO IV = 1,IMAX
         MAT1(IV) = 0
      ENDDO
!
      DO IDP = 1,NDP      ! LIST ELEMENTS AROUND A POINT
         DO IELEM = 1,NELEM
            IPOIN = IKLE(IELEM,IDP)
            MAT1(IADR(IPOIN)+EVOIS(IPOIN)) = IELEM
            EVOIS(IPOIN) = EVOIS(IPOIN) + 1
         ENDDO
      ENDDO
!
      DO IDP = 1,6        ! 6 SUB-SEGMENT WITHIN EACH TRIANGLE
         DO IELEM = 1,NELEM
            OPOSUB(IELEM,IDP) = 0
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
            DO IV = 1,EVOIS(P0)
               JELEM = MAT1(IADR(P0)+IV-1)
               XPT1 = MESHX(IKLE(JELEM,1))
               YPT1 = MESHY(IKLE(JELEM,1))
               XPT2 = MESHX(IKLE(JELEM,2))
               YPT2 = MESHY(IKLE(JELEM,2))
               XPT3 = MESHX(IKLE(JELEM,3))
               YPT3 = MESHY(IKLE(JELEM,3))
!     TEST IF (XPTR,YPTR) IS IN TRIANGLE
               DET1 = (XPT2-XPT1)*(YPTR-YPT1) - (YPT2-YPT1)*(XPTR-XPT1)
               DET2 = (XPT3-XPT2)*(YPTR-YPT2) - (YPT3-YPT2)*(XPTR-XPT2)
               DET3 = (XPT1-XPT3)*(YPTR-YPT3) - (YPT1-YPT3)*(XPTR-XPT3)
               IF( DET1.GE.0.D0 .AND.
     &               DET2.GE.0.D0 .AND.
     &                 DET3.GE.0.D0 ) THEN
                         OPOSUB(IELEM,2*IDP-1) = JELEM
               ENDIF
!     TEST IF (XPTL,YPTL) IS IN TRIANGLE
               DET1 = (XPT2-XPT1)*(YPTL-YPT1) - (YPT2-YPT1)*(XPTL-XPT1)
               DET2 = (XPT3-XPT2)*(YPTL-YPT2) - (YPT3-YPT2)*(XPTL-XPT2)
               DET3 = (XPT1-XPT3)*(YPTL-YPT3) - (YPT1-YPT3)*(XPTL-XPT3)
               IF( DET1.GE.0.D0 .AND.
     &               DET2.GE.0.D0 .AND.
     &                 DET3.GE.0.D0 ) THEN
                         OPOSUB(IELEM,2*IDP) = JELEM
               ENDIF
!     LEAVE VALUE UNCHANGED TO 0 ELSE
            ENDDO ! IV = 1,EVOIS(IPOIN)
!
         ENDDO ! IELEM = 1,NELEM
      ENDDO ! IDP = 1,NDP
!
!-----------------------------------------------------------------------
!
!     SPECIAL TREATMENT FOR BOUNDARY TANGENTS, ASSUMED ORIENTED
!
1001  FORMAT(1X,'MAKE_ELTSUB : MAUVAISE ORIENTATION DES SEGMENTS ',
     &            /,1X,'DE BORD AUTOUR DU NOEUD : ',1I6)
2001  FORMAT(1X,'MAKE_ELTSUB: WRONG ORIENTATION FOR THE BOUNDARY ',
     &            /,1X,'SEGMENTS AROUND NODE: ',1I6)
!
!     LOOP ON ALL BOUNDARY SEGMENTS WITHIN LOCAL 2D MESH
      DO IPTFR = 1,NPTFR/NPLAN
         IF( KP1BOR(IPTFR).NE.IPTFR ) THEN
!
!     GET OPPOSING IELEM AND JELEM
            IPOIN = NBOR(IPTFR)       ! REFERENCE TO THE POINT IPTFR
            IELEM = NELBOR(IPTFR)     ! REFERENCE TO THE SEGMENT IPTFR
            JPTFR = KP1BOR(IPTFR)     ! REFERENCE TO THE NEXT POINT ON THE BOUNDARY
            JPOIN = NBOR(JPTFR)       ! REFERENCE TO THE POINT JPTFR
            JELEM = NELBOR(JPTFR)     ! REFERENCE TO THE SEGMENT JPTFR
            KPOIN = GLOSEG(JPTFR,1)
            IF( KPOIN.EQ.JPOIN ) KPOIN = GLOSEG(JPTFR,2)
!
!     IDENTIFYING SUB-SEGMENTS WITHIN BOUNDARY ELEMENTS
            IF( IKLE(JELEM,NULONE(JPTFR)).NE.JPOIN .OR.
     &          IKLE(IELEM,MOD(NULONE(IPTFR),3)+1).NE.JPOIN ) THEN
               IF(LNG.EQ.1) WRITE(LU,1001) JPOIN
               IF(LNG.EQ.2) WRITE(LU,2001) JPOIN
               CALL PLANTE(1)
               STOP
            ENDIF
!
!     TESTING WHETHER THE ELEMENTS ARE INDEED OPPOSITE AROUND JPOIN
            ! /!\ TO BE IMPLEMENTED
!
!     SETTING SUB-SEGMENT ALONG BOUNDARY IN IELEM AS OPPOSITE OF
!        SUB-SEGMENT ALONG BOUNDARY EDGE IN JELEM AND VICE-VERSA
!     BUT ONLY IF OPOSUB HAS NOT BEEN SET ALREADY (OBTU-ANGLE)
            IF( OPOSUB(IELEM,2*MOD(NULONE(IPTFR),3)+2).LE.0 ) THEN
               OPOSUB(IELEM,2*MOD(NULONE(IPTFR),3)+2) = JELEM
            ENDIF
            IF( OPOSUB(IELEM,2*MOD(NULONE(IPTFR),3)+1).LE.0 ) THEN
               OPOSUB(IELEM,2*MOD(NULONE(IPTFR),3)+1) = JELEM
            ENDIF
            IF( OPOSUB(JELEM,2*NULONE(JPTFR)).LE.0 ) THEN
               OPOSUB(JELEM,2*NULONE(JPTFR)) = IELEM
            ENDIF
            IF( OPOSUB(JELEM,2*NULONE(JPTFR)-1).LE.0 ) THEN
               OPOSUB(JELEM,2*NULONE(JPTFR)-1) = IELEM
            ENDIF
!
!     LOOP ON ALL KNOWN NEIGHBOURING ELEMENTS WITHIN LOCAL MESH
!
            DO IV = 1,EVOIS(JPOIN)
               KELEM = MAT1(IADR(JPOIN)+IV-1)
               IF( KELEM.NE.IELEM .AND. KELEM.NE.JELEM ) THEN
                  IDP = 0
                  IF( IKLE(KELEM,1).EQ.JPOIN ) IDP = 1
                  IF( IKLE(KELEM,2).EQ.JPOIN ) IDP = 2
                  IF( IKLE(KELEM,3).EQ.JPOIN ) IDP = 3
                  IF( IDP.EQ.0 ) THEN
                     IF(LNG.EQ.1) WRITE(LU,1001) KELEM
                     IF(LNG.EQ.2) WRITE(LU,2001) KELEM
                     CALL PLANTE(1)
                     STOP
                  ENDIF
                  IF( OPOSUB(KELEM,2*IDP-1).EQ.0 ) THEN
                     X0 = MESHX(IKLE(KELEM,IDP))
                     Y0 = MESHY(IKLE(KELEM,IDP))
                     XR = ( 5*X0 +
     &                  5*MESHX(IKLE(KELEM,MOD(IDP,3)+1)) +
     &                  2*MESHX(IKLE(KELEM,MOD(IDP+1,3)+1)) )/12.D0
                     YR = ( 5*Y0 +
     &                  5*MESHY(IKLE(KELEM,MOD(IDP,3)+1)) +
     &                  2*MESHY(IKLE(KELEM,MOD(IDP+1,3)+1)) )/12.D0
                     DXR = (X0-XR)*(X0-MESHX(IPOIN))
     &                   + (Y0-YR)*(Y0-MESHY(IPOIN))
                     DXL = (X0-XR)*(X0-MESHX(KPOIN))
     &                   + (Y0-YR)*(Y0-MESHY(KPOIN))
                     IF( DXR.GT.DXL ) THEN
                        OPOSUB(KELEM,2*IDP-1) = JELEM
                     ELSE
                        OPOSUB(KELEM,2*IDP-1) = IELEM
                     ENDIF
                  ENDIF
                  IF( OPOSUB(KELEM,2*IDP).EQ.0 ) THEN
                     X0 = MESHX(IKLE(KELEM,IDP))
                     Y0 = MESHY(IKLE(KELEM,IDP))
                     XL = ( 5*X0 +
     &                  2*MESHX(IKLE(KELEM,MOD(IDP,3)+1)) +
     &                  5*MESHX(IKLE(KELEM,MOD(IDP+1,3)+1)) )/12.D0
                     YL = ( 5*Y0 +
     &                  2*MESHY(IKLE(KELEM,MOD(IDP,3)+1)) +
     &                  5*MESHY(IKLE(KELEM,MOD(IDP+1,3)+1)) )/12.D0
                     DXR = (X0-XL)*(X0-MESHX(IPOIN))
     &                   + (Y0-YL)*(Y0-MESHY(IPOIN))
                     DXL = (X0-XL)*(X0-MESHX(KPOIN))
     &                   + (Y0-YL)*(Y0-MESHY(KPOIN))
                     IF( DXR.GT.DXL ) THEN
                        OPOSUB(KELEM,2*IDP) = JELEM
                     ELSE
                        OPOSUB(KELEM,2*IDP) = IELEM
                     ENDIF
                  ENDIF
               ENDIF
            ENDDO ! IV = 1,EVOIS(IPOIN)
!
         ENDIF
      ENDDO
!
!-----------------------------------------------------------------------
!
      DEALLOCATE(EVOIS)
      DEALLOCATE(MAT1)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
