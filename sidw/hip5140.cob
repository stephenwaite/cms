       IDENTIFICATION DIVISION.
       PROGRAM-ID. hip5140.
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT FILEIN ASSIGN TO "S30" ORGANIZATION LINE SEQUENTIAL.
           
           SELECT FILEOUT ASSIGN TO "S35".
           
           SELECT PARMFILE ASSIGN TO "S40" ORGANIZATION LINE SEQUENTIAL.
           
       DATA DIVISION.

       FILE SECTION.

       FD  PARMFILE.
       01  PARMFILE01 PIC X(40).

       FD  FILEIN.
       01  FILEIN01.
           02.
             03 FI-1 PIC XXX.
             03 FI-2 PIC X(4).
           02 FI-3 PIC X(253).

       FD  FILEOUT.
       01  FILEOUT01 PIC X.

       WORKING-STORAGE SECTION.
       01  ALF1 PIC X.
       01  A PIC 999.
       01  X PIC 999.
       01  Y PIC 999.
       01  Z PIC 999.
       01  REF-1 PIC XXX.
       01  REF-2 PIC XX.
       01  REF-3 PIC X(6).
       01  SAVE-TAB01.
           02 SAVE-TAB PIC X(260) OCCURS 40 TIMES.
       01  TEST-TAB01.
           02 TEST-TAB PIC X OCCURS 261 TIMES.
       01  REMIT-TAB01.
           02 REMIT-TAB PIC X OCCURS 106 TIMES.
       01  PROV-1 PIC X(10).
       01  PROV-2 PIC X(10).
       01  PROV-FED PIC X(9).
       01  PROV-LEG PIC X(6).

       01  IN-NPI PIC X(10).
       01  IN-FEDID PIC X(9).
       01  IN-LEG PIC X(6).
       01  PEREF01.
           02 PEREF-0 PIC XXX.
           02 PEREF-1 PIC XX.
           02 PEREF-2 PIC X(30).
       01  N101.
           02 N1-0 PIC XX.
           02 N1-1 PIC XX.
           02 N1-2 PIC X(20).
           02 N1-3 PIC XX.
           02 N1-4 PIC X(10).
       01  GS01.
           02 GS-0 PIC XX.
           02 GS-1 PIC XX.
           02 GS-2 PIC X(20).
           02 GS-3 PIC X(10).
           02 GS-4 PIC X(8).
           02 GS-5 PIC X(10).
           02 GS-6 PIC X(9). 
           
       01  ISA01.
           02 ISA-0 PIC XX.
           02 ISA-1 PIC XX.
           02 ISA-2 PIC X(9).
           02 ISA-3 PIC XX.
           02 ISA-4 PIC X(9).
           02 ISA-5 PIC XX.
           02 ISA-6 PIC X(15).   
           02 ISA-7 PIC XX.
           02 ISA-8 PIC X(15).
           02 ISA-9 PIC X(6). 
           02 ISA-10 PIC X(4).
           02 ISA-11 PIC X.
           02 ISA-12 PIC X(5).
           02 ISA-13 PIC X(9).
           02 ISA-14 PIC X.
           02 ISA-15 PIC X.       

       01  ANS PIC X.

       PROCEDURE DIVISION.

       0005-START.
           OPEN INPUT FILEIN PARMFILE OUTPUT FILEOUT. 

           READ PARMFILE AT END GO TO P99.
           READ PARMFILE AT END GO TO P99.
           MOVE SPACE TO PROV-1 PROV-2
           UNSTRING PARMFILE01 DELIMITED BY " " INTO PROV-1 PROV-2
           READ PARMFILE AT END GO TO P99.
           MOVE PARMFILE01 TO PROV-FED.
           READ PARMFILE AT END GO TO P99.
           MOVE PARMFILE01 TO PROV-LEG.
       P0.
            PERFORM P-READ.
            IF FI-1 = "ISA"
            MOVE SPACE TO ISA01
            UNSTRING FILEIN01 DELIMITED BY "*" INTO
                        ISA-0 ISA-1 ISA-2 ISA-3 ISA-4 ISA-5 ISA-6 ISA-7
                        ISA-8 ISA-9 ISA-10 ISA-11 ISA-12 ISA-13
            MOVE FILEIN01 TO SAVE-TAB(1)
            GO TO P0
            END-IF.
            IF FI-1 = "GS*"
            MOVE SPACE TO GS01
            UNSTRING FILEIN01 DELIMITED BY "*" INTO
                        GS-0 GS-1 GS-2 GS-3 GS-4 GS-5 GS-6
            MOVE FILEIN01 TO SAVE-TAB(2)
            GO TO P0
            END-IF.
            IF FI-1 NOT = "ST*" GO TO P0.
            MOVE FILEIN01 TO SAVE-TAB(3).
            MOVE 3 TO X.
       
       P1-2.
           perform p-read.
           IF FI-1 = "SE*" GO TO P0.
           PERFORM SAVE-LINE.
           IF X = 0 GO TO P0.

           IF FILEIN01(1:6) NOT = "N1*PE*"
             GO TO P1-2
           END-IF

      * keep the transaction when the payee npi is on parm line 2 or
      * its tax id (n1*pe ...*fi or the ref*tj after it) is on line 3:
      * payers pay rri to a radiologist's own npi, or by tax id with
      * no npi or a 9999999999 one. the payee loop runs to the first
      * lx or clp, as in iedidetl.
           MOVE SPACE TO N101 IN-NPI IN-FEDID
           UNSTRING FILEIN01 DELIMITED BY "*" INTO
           N1-0 N1-1 N1-2 N1-3 N1-4
           IF N1-3 = "XX" MOVE N1-4 TO IN-NPI.
           IF N1-3 = "FI" MOVE N1-4 TO IN-FEDID.

       P1-3.
           perform p-read.
           IF FI-1 = "LX*" OR "CLP" OR "SE*" GO TO P1-4.
           IF FI-1 = "REF"
             MOVE SPACE TO PEREF01
             UNSTRING FILEIN01 DELIMITED BY "*" INTO
             PEREF-0 PEREF-1 PEREF-2
             IF PEREF-1 = "TJ" MOVE PEREF-2 TO IN-FEDID END-IF
           END-IF
           PERFORM SAVE-LINE.
           IF X = 0 GO TO P0.
           GO TO P1-3.

       P1-4.
           IF NOT ((IN-NPI NOT = SPACE AND
                    (IN-NPI = PROV-1 OR IN-NPI = PROV-2))
                OR (IN-FEDID NOT = SPACE AND IN-FEDID = PROV-FED))
             GO TO P0
           END-IF

           PERFORM WRITE-THE-TOP
             VARYING A FROM 1 BY 1 UNTIL A > X

           PERFORM WRITE-THE-BODY.

           IF FI-1 = "SE*"
             PERFORM WRITE-THE-END
             GO TO P0
           END-IF.

       P2. 
           perform P-READ
           
           PERFORM WRITE-THE-BODY
           
           IF FI-1 NOT = "SE*" GO TO P2.
           
           PERFORM WRITE-THE-END
           
           GO TO P0.

      * header line for the transaction; one too many for save-tab
      * drops the transaction with a message (x back to 0)
       SAVE-LINE.
           IF X NOT < 40
             DISPLAY "hip5140: over 40 header lines, "
               SAVE-TAB(3)(1:30) " skipped"
             MOVE 0 TO X
           ELSE
             ADD 1 TO X
             MOVE FILEIN01 TO SAVE-TAB(X)
           END-IF.

       WRITE-THE-TOP.
           MOVE SPACE TO TEST-TAB01
           MOVE SAVE-TAB(A) TO TEST-TAB01
           PERFORM TEST-1.

       WRITE-THE-BODY.
           MOVE SPACE TO TEST-TAB01
           MOVE FILEIN01 TO TEST-TAB01
           PERFORM TEST-1.

       WRITE-THE-END.
           MOVE SPACE TO TEST-TAB01.
           STRING "GE*15*" GS-6 DELIMITED BY SIZE
             INTO TEST-TAB01
           PERFORM TEST-1
           MOVE SPACE TO TEST-TAB01.
           STRING "IEA*1*" ISA-13 DELIMITED BY SIZE
             INTO TEST-TAB01
           PERFORM TEST-1.

       TEST-1.
           PERFORM VARYING Y FROM 261 BY -1 UNTIL Y < 1
             IF TEST-TAB(Y) NOT = SPACE
               ADD 1 TO Y
               MOVE "~" TO TEST-TAB(Y)
               PERFORM VARYING Z FROM 1 BY 1 UNTIL Z > Y
                 WRITE FILEOUT01 FROM TEST-TAB(Z)                 
               END-PERFORM
               MOVE 1 TO Y
             END-IF
           END-PERFORM.

       P99. CLOSE FILEIN PARMFILE FILEOUT.
            STOP RUN.

       P-READ.
           MOVE SPACE TO FILEIN01
           READ FILEIN
             AT END 
      *         DISPLAY "END OR BAD?" 
               GO TO P99.         
                   
