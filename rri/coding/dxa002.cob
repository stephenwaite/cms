      * @package cms
      * @link    http://www.cmsvt.com
      * @author  s waite <cmswest@sover.net>
      * @copyright Copyright (c) 2026 cms <cmswest@sover.net>
      * @license https://github.com/openemr/openemr/blob/master/LICENSE
      *          GNU General Public License 3
      *
      *  dxa002: put the diagnoses read from the reports
      *  (dx_charnew.php) on their charnew charges and mark each
      *  one as coded from the report (CD-AUTO "A "), so xxx003c
      *  passes over it and dxa003 shows it to a coder for review.
      *
      *  A charge is left alone when it is gone from charnew, has
      *  been coded or marked since the extract, is not read, or is
      *  flagged for a measure now. A code that is not in the ICD10
      *  file, or is inactivated there, leaves the whole charge to
      *  the coder: the same test xxx003c makes of a keyed code.
      *  Each record changed is first written whole to the backup
      *  file.
      *
      *  in:  key(11) dx1(7) dx2(7)   the codes as charnew keeps
      *       them, no dot; dx2 spaces when there is one code
      *----------------------------------------------------------------
       IDENTIFICATION DIVISION.
       PROGRAM-ID. dxa002.
       AUTHOR. s WAITE.
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.

           SELECT FILEIN ASSIGN TO "S30" ORGANIZATION
               LINE SEQUENTIAL.

           SELECT CHARNEW ASSIGN TO "S35" ORGANIZATION IS INDEXED
               ACCESS MODE IS DYNAMIC RECORD KEY IS CHARNEW-KEY
               LOCK MODE MANUAL.

           SELECT FILEOUT ASSIGN TO "S40" ORGANIZATION
               LINE SEQUENTIAL.

           SELECT BAKFILE ASSIGN TO "S45" ORGANIZATION
               LINE SEQUENTIAL.

           SELECT DIAGFILE ASSIGN TO "S50"
               ORGANIZATION IS INDEXED
               ACCESS IS DYNAMIC
               RECORD KEY IS DIAG-KEY
               ALTERNATE RECORD KEY IS DIAG-TITLE WITH DUPLICATES.

       DATA DIVISION.

       FILE SECTION.

       FD  FILEIN.
       01  FILEIN01.
           02 FI-KEY  PIC X(11).
           02 FI-DX1  PIC X(7).
           02 FI-DX2  PIC X(7).

       FD  CHARNEW.
           COPY charnew.CPY.

       FD  FILEOUT.
       01  FILEOUT01 PIC X(120).

       FD  BAKFILE.
       01  BAKFILE01 PIC X(300).

       FD  DIAGFILE
           BLOCK CONTAINS 8 RECORDS
           DATA RECORD IS DIAG01.
       01  DIAG01.
           02 DIAG-KEY       PIC X(7).
           02 DIAG-TITLE.
               03 DIAG-T1    PIC XXX.
               03 DIAG-T2    PIC X(58).
           02 DIAG-MEDB      PIC X(5).

       WORKING-STORAGE SECTION.

       01  REC-CNT PIC 9(6) VALUE 0.
       01  UPD-CNT PIC 9(6) VALUE 0.
       01  LEFT-CNT PIC 9(6) VALUE 0.
       01  BAD-CNT PIC 9(6) VALUE 0.
       01  WHY PIC X(40).
       PROCEDURE DIVISION.
       P0.
           OPEN INPUT FILEIN DIAGFILE
           OPEN I-O CHARNEW
           OPEN OUTPUT FILEOUT BAKFILE.

       P1.
           MOVE SPACE TO FILEIN01
           READ FILEIN
             AT END
               GO TO P4
           END-READ

           IF FILEIN01 = SPACE
               GO TO P1
           END-IF

           ADD 1 TO REC-CNT

           MOVE FI-KEY TO CHARNEW-KEY
           READ CHARNEW
             INVALID
               MOVE "NOT IN CHARNEW ANY MORE" TO WHY
               GO TO P1-LEFT
           END-READ

           IF CD-DIAG NOT = "0000000" OR CD-AUTO NOT = SPACE
               MOVE "CODED SINCE, LEFT ALONE" TO WHY
               GO TO P1-LEFT
           END-IF

           IF CD-DOCP = "00" OR "02"
               MOVE "NOT READ NOW, LEFT ALONE" TO WHY
               GO TO P1-LEFT
           END-IF

           IF CD-PAYCODE = "009" OR "010" OR "012" OR "013"
               OR "014" OR "015" OR "016" OR "017"
               MOVE "FLAGGED FOR A MEASURE NOW, LEFT ALONE" TO WHY
               GO TO P1-LEFT
           END-IF

           IF FI-DX1 = SPACE OR FI-DX1 = "0000000"
               MOVE "NO CODE GIVEN" TO WHY
               GO TO P1-BAD
           END-IF

           MOVE FI-DX1 TO DIAG-KEY
           READ DIAGFILE
             INVALID
               MOVE "FIRST CODE NOT IN THE ICD10 FILE" TO WHY
               GO TO P1-BAD
           END-READ
           IF DIAG-TITLE(1:1) = "?"
               MOVE "FIRST CODE INACTIVATED" TO WHY
               GO TO P1-BAD
           END-IF

           IF FI-DX2 = FI-DX1
               MOVE SPACE TO FI-DX2
           END-IF
           IF FI-DX2 NOT = SPACE
               MOVE FI-DX2 TO DIAG-KEY
               READ DIAGFILE
                 INVALID
                   MOVE "SECOND CODE NOT IN THE ICD10 FILE" TO WHY
                   GO TO P1-BAD
               END-READ
               IF DIAG-TITLE(1:1) = "?"
                   MOVE "SECOND CODE INACTIVATED" TO WHY
                   GO TO P1-BAD
               END-IF
           END-IF

           MOVE SPACE TO BAKFILE01
           MOVE CHARNEW01 TO BAKFILE01
           WRITE BAKFILE01

           MOVE FI-DX1 TO CD-DIAG
           IF FI-DX2 = SPACE
               MOVE "0000000" TO CD-DX2
           ELSE
               MOVE FI-DX2 TO CD-DX2
           END-IF
           MOVE "A " TO CD-AUTO
           REWRITE CHARNEW01
             INVALID
               MOVE "CANT REWRITE" TO WHY
               GO TO P1-LEFT
           END-REWRITE

           ADD 1 TO UPD-CNT
           MOVE SPACE TO FILEOUT01
           STRING FI-KEY " " CD-PAYCODE " CPT " CD-CPT
               " DOS " CD-DATE-T " CODED FROM THE REPORT " CD-DIAG
               " " CD-DX2
               DELIMITED BY SIZE INTO FILEOUT01
           WRITE FILEOUT01
           GO TO P1.

       P1-LEFT.
           ADD 1 TO LEFT-CNT
           MOVE SPACE TO FILEOUT01
           STRING FI-KEY " " WHY
               DELIMITED BY SIZE INTO FILEOUT01
           WRITE FILEOUT01
           GO TO P1.

       P1-BAD.
           ADD 1 TO BAD-CNT
           MOVE SPACE TO FILEOUT01
           STRING FI-KEY " " FI-DX1 " " FI-DX2
               " LEFT TO THE CODER: " WHY
               DELIMITED BY SIZE INTO FILEOUT01
           WRITE FILEOUT01
           GO TO P1.

       P4.
           MOVE SPACE TO FILEOUT01
           STRING "DXA002 READ " REC-CNT " CODED " UPD-CNT
               " CODE NOT USABLE " BAD-CNT " LEFT ALONE " LEFT-CNT
               DELIMITED BY SIZE INTO FILEOUT01
           WRITE FILEOUT01
           DISPLAY FILEOUT01
           CLOSE FILEIN CHARNEW FILEOUT BAKFILE DIAGFILE.
           STOP RUN.
