!                    *****************
                  SUBROUTINE BORDERICEBOUNDARY_ICE2D
!                    *****************
!
     & (NPOIN,NELEM,ALAFAN,NECODE,NCBDY,NODE1,NODE2,NODE3,JAMFEM,
     &  NEND,NSTAR,ALAFAE,ELMHT,XFEM,YFEM,IKLE,LINKED,MAXLNK,MAXNOD,
     &  ISBORDER)

       IMPLICIT NONE

       INTEGER, INTENT(IN) :: NPOIN,NELEM,IKLE(NELEM,3),JAMFEM(NPOIN),
     &                        NCBDY(NELEM),NODE1(NELEM),NODE2(NELEM),
     &                        NODE3(NELEM),ISBORDER(NPOIN),
     &                        LINKED(MAXLNK,MAXNOD),MAXLNK,MAXNOD
       INTEGER, INTENT(INOUT) :: NECODE(NELEM),NSTAR(NELEM),NEND(NELEM)
       DOUBLE PRECISION, INTENT(IN) :: XFEM(NPOIN),YFEM(NPOIN)
       DOUBLE PRECISION, INTENT(INOUT) :: ALAFAE(NELEM),ELMHT(NELEM),
     &                                    ALAFAN(NPOIN)
       INTEGER :: J,I,K,NECD,NI,NK,IE,N1,N2,N3,IE1,IE2,NELTEMP(10),
     &            NSUM,NNAL
       DOUBLE PRECISION :: PI,X1,X2,X3,Y1,Y2,Y3,COST,SINT,BETA,TEMP(10),
     &                     TALAFA,HTEMP,TALAFAN

      PI  = 4.D0*ATAN(1.D0)
      DO 10 I = 1, NELEM
         IF (NECODE(I).GE.9) THEN
            NECD = 0
            NECODE(I) = 9
            ALAFAE(I) = -9999.0
            N1 = ISBORDER(NODE1(I))
            N2 = ISBORDER(NODE2(I))
            N3 = ISBORDER(NODE3(I))
            NSUM = N1 + N2 + N3
            IF (ISBORDER(NODE1(I)).EQ.1.AND.NSUM.LT.3) THEN
               NECD = NECD + 1
               NSTAR(I) = 1
            ENDIF
            IF (ISBORDER(NODE2(I)).EQ.1.AND.NSUM.LT.3) THEN
               NECD = NECD + 1
               IF (NSTAR(I).EQ.1) THEN
                  NEND(I) = 2
               ELSE
                  NSTAR(I) = 2
               ENDIF
            ENDIF
            IF (ISBORDER(NODE3(I)).EQ.1.AND.NSUM.LT.3) THEN
               NECD = NECD + 1
               IF (NSTAR(I).EQ.1) THEN
                  NEND(I) = 1
                  NSTAR(I) = 3
               ELSEIF (NSTAR(I).EQ.2) THEN
                  NEND(I) = 3
               ELSE
                  NSTAR(I) = 3
               ENDIF
            ENDIF
            IF (NECD.EQ.1) THEN
               NECODE(I) = 11
            ELSEIF (NECD.EQ.2) THEN
               NECODE(I) = 12
            ENDIF
         ENDIF

!C ... CALCULATE THE HEIGHT, NORMAL OF THE ELEMENT WHICH IS ALONG THE STATIC BORDER ICE BOUNDARY
!C ... NECODE = 11
!C
         IF (NECODE(I).EQ.11) THEN
            N1 = NSTAR(I)
            IF (N1.LT.3) THEN
               N2 = N1 + 1
            ELSE
               N2 = 1
            ENDIF
            IF (N2.LT.3) THEN
               N3 = N2 + 1
            ELSE
               N3 = 1
            ENDIF

            X1 = XFEM(IKLE(I,N1))
            Y1 = YFEM(IKLE(I,N1))
            X2 = XFEM(IKLE(I,N2))
            Y2 = YFEM(IKLE(I,N2))
            X3 = XFEM(IKLE(I,N3))
            Y3 = YFEM(IKLE(I,N3))

            CALL HEIGHT_ICE2D(X1,X2,X3,Y1,Y2,Y3,HTEMP)
            ELMHT(I) = HTEMP
            CALL BELNORM_ICE2D(X2,X3,Y2,Y3,COST,SINT,BETA)
            ALAFAE(I)=BETA
!C
!C...NECODE = 12
!C
         ELSEIF (NECODE(I).EQ.12) THEN
            N1 = NSTAR(I)
            N2 = NEND(I)
            IF (N2.LT.3) THEN
               N3=N2+1
            ELSE
               N3=1
            ENDIF

            X1 = XFEM(IKLE(I,N3))
            Y1 = YFEM(IKLE(I,N3))
            X2 = XFEM(IKLE(I,N1))
            Y2 = YFEM(IKLE(I,N1))
            X3 = XFEM(IKLE(I,N2))
            Y3 = YFEM(IKLE(I,N2))

            CALL HEIGHT_ICE2D(X1,X2,X3,Y1,Y2,Y3,HTEMP)
            ELMHT(I)=HTEMP
            CALL BELNORM_ICE2D(X3,X2,Y3,Y2,COST,SINT,BETA)
            ALAFAE(I)=BETA
         ENDIF
 10   CONTINUE

!C..ESTIMATE DIRECTION ANGLES FOR ELEMENTS ONLY ONE NODE ON STATIC BORDER ICE BOUNDARY
      DO 30 I = 1, NELEM
         IF (NECODE(I).NE.11) GOTO 30
         NI = 0
         TALAFA = 0.0
         IF (ISBORDER(NODE1(I)).EQ.1) NK=NODE1(I)
         IF (ISBORDER(NODE2(I)).EQ.1) NK=NODE2(I)
         IF (ISBORDER(NODE3(I)).EQ.1) NK=NODE3(I)
         DO 20 J = 1, NELEM
            IF (NECODE(J).NE.12) GOTO 20
            IF (NODE1(J).EQ.NK.OR.NODE2(J).EQ.NK.OR.NODE3(J).EQ.NK) THEN
               TALAFA = TALAFA + ALAFAE(J)
               NI = NI + 1
               TEMP(NI) = ALAFAE(J)
            ENDIF
 20      CONTINUE
         IF (NI.EQ.0) GOTO 30
         IF (NI.EQ.1) THEN
            ALAFAE(I) = TALAFA
         ELSE
            ALAFAE(I) = (TEMP(1) + TEMP(2)) * 0.5
            IF (ABS(TEMP(1)-TEMP(2)).GT.PI)
     &         ALAFAE(I) = (TEMP(1) + TEMP(2) - 2 * PI) * 0.5
         ENDIF
         ALAFAN(NODE1(I)) = ALAFAE(I)
         ALAFAN(NODE2(I)) = ALAFAE(I)
         ALAFAN(NODE3(I)) = ALAFAE(I)
 30   CONTINUE

      DO 50 I = 1, NPOIN
         IF (ISBORDER(I).NE.1) GOTO 50
         TALAFAN = 0.0
         NNAL = 0
         DO 40 J = 1, NELEM
            IF (NECODE(J).EQ.12) THEN
               IF (NODE1(J).EQ.I.OR.NODE2(J).EQ.I.OR.NODE3(J).EQ.I) THEN
                   NNAL = NNAL + 1
                   TALAFAN = TALAFAN + ALAFAE(J)
                   TEMP(NNAL) = ALAFAE(J)
                END IF
             END IF
 40      CONTINUE
         IF (NNAL.EQ.0) GOTO 50
         IF (NNAL.EQ.1) THEN
           ALAFAN(I) = TALAFAN
         ELSE
           ALAFAN(I) = TALAFAN / NNAL
           IF (ABS(TEMP(1)-TEMP(2)).GT.PI)
     &        ALAFAN(I) = (TEMP(1) + TEMP(2) - 2.0 * PI) * 0.5
         ENDIF
 50   CONTINUE

      DO 97 J=1,NPOIN
         IF (NCBDY(J).EQ.1.OR.NCBDY(J).EQ.2.OR.JAMFEM(J).EQ.-1) THEN
              NI=0
              DO 92 K = 1, 10
                  IE = LINKED(K,J)
                  IF(IE.GT.0) THEN
                      IF ((NECODE(IE).EQ.12)) THEN
                        TALAFA=TALAFA+ALAFAE(IE)
                        NI=NI+1
                        TEMP(NI)=ALAFAE(IE)
                        NELTEMP(NI) = IE
                      ENDIF
                ENDIF
   92        CONTINUE
             IF (NI.EQ.2) THEN
                IE1=NELTEMP(1)
                IE2=NELTEMP(2)
                ALAFAE(IE1)=(TEMP(1)+TEMP(2))*0.5
                IF (ABS(TEMP(1)-TEMP(2)).GT.PI)
     &             ALAFAE(IE1)=(TEMP(1)+TEMP(2)-2*PI)*0.5
                ALAFAE(IE2) = ALAFAE(IE1)
          END IF
         ENDIF
   97	CONTINUE

       RETURN
       END SUBROUTINE BORDERICEBOUNDARY_ICE2D