      * @package cms
      * @link    http://www.cmsvt.com
      * @author  s waite <cmswest@sover.net>
      * @copyright Copyright (c) 2026 cms <cmswest@sover.net>
      * @license https://github.com/openemr/openemr/blob/master/LICENSE
      *          GNU General Public License 3
      *
      *  dxa001: list the charnew charges whose diagnosis can be
      *  read from the report, for dx_charnew.php (rri-dx-autocode).
      *
      *  A charge is listed when it is not coded (CD-DIAG 0000000),
      *  was never coded from the report or sent back by a reviewer
      *  (CD-AUTO blank), and a radiologist has read it (CD-DOCP not
      *  00 and not 02). These stay with the coder in xxx003c and
      *  are not listed:
      *    - a charge mea003 flagged (paycode 009, 010, 012-017):
      *      xxx003c asks the measure questions with the diagnosis
      *    - a charge with an accident date
      *    - the exams xxx003c codes, or changes the modifier or
      *      amount of, by its own rules (the paragraph RULE-EXAM
      *      has the list: a rule added to xxx003c goes there too)
      *
      *  out: key(11) acct(8) visitno(7) dos(8) cpt(5) paycode(3)
      *       dob(8) clinical(40) admit diag(23) docr(3)
      *
      *  It also writes visitno(7) dos(8) cpt(5) of every charnew
      *  charge, listed or not. The report is found by the visit,
      *  the date and the CPT (the charge has no accession), so
      *  when two charges share those three a report cannot be
      *  told to be the one or the other's: dx_charnew.php leaves
      *  such charges to the coder.
      *----------------------------------------------------------------
       IDENTIFICATION DIVISION.
       PROGRAM-ID. dxa001.
       AUTHOR. s WAITE.
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.

           SELECT CHARNEW ASSIGN TO "S30" ORGANIZATION IS INDEXED
               ACCESS MODE IS SEQUENTIAL RECORD KEY IS CHARNEW-KEY.

           SELECT GARFILE ASSIGN TO "S35" ORGANIZATION IS INDEXED
               ACCESS MODE IS DYNAMIC RECORD KEY IS G-GARNO
               ALTERNATE RECORD KEY IS G-ACCT WITH DUPLICATES
               LOCK MODE MANUAL.

           SELECT FILEOUT ASSIGN TO "S40" ORGANIZATION
               LINE SEQUENTIAL.

           SELECT ALLOUT ASSIGN TO "S45" ORGANIZATION
               LINE SEQUENTIAL.

       DATA DIVISION.

       FILE SECTION.

       FD  CHARNEW.
           COPY charnew.CPY.

       FD  GARFILE.
           COPY garfile.CPY.

       FD  FILEOUT.
       01  FILEOUT01 PIC X(116).

       FD  ALLOUT.
       01  ALLOUT01 PIC X(20).

       WORKING-STORAGE SECTION.

       01  REC-CNT PIC 9(6) VALUE 0.
       01  OUT-CNT PIC 9(6) VALUE 0.
       01  CODED-CNT PIC 9(6) VALUE 0.
       01  UNREAD-CNT PIC 9(6) VALUE 0.
       01  FLAG-CNT PIC 9(6) VALUE 0.
       01  ACC-CNT PIC 9(6) VALUE 0.
       01  RULE-CNT PIC 9(6) VALUE 0.
       01  NOGAR-CNT PIC 9(6) VALUE 0.
       01  RULE-FLAG PIC 9 VALUE 0.
       PROCEDURE DIVISION.
       P0.
           OPEN INPUT CHARNEW GARFILE
           OPEN OUTPUT FILEOUT ALLOUT.

       P1.
           READ CHARNEW
             AT END
               GO TO P4
           END-READ

           ADD 1 TO REC-CNT

           MOVE SPACE TO ALLOUT01
           STRING CD-VISITNO CD-DATE-T CD-CPT
               DELIMITED BY SIZE INTO ALLOUT01
           WRITE ALLOUT01

           IF CD-DIAG NOT = "0000000" OR CD-AUTO NOT = SPACE
               ADD 1 TO CODED-CNT
               GO TO P1
           END-IF

           IF CD-DOCP = "00" OR "02"
               ADD 1 TO UNREAD-CNT
               GO TO P1
           END-IF

           IF CD-PAYCODE = "009" OR "010" OR "012" OR "013"
               OR "014" OR "015" OR "016" OR "017"
               ADD 1 TO FLAG-CNT
               GO TO P1
           END-IF

           IF CD-DAT1 NOT = "00000000" AND CD-DAT1 NOT = SPACE
               ADD 1 TO ACC-CNT
               GO TO P1
           END-IF

           PERFORM RULE-EXAM THRU RULE-EXAM-EXIT
           IF RULE-FLAG = 1
               ADD 1 TO RULE-CNT
               GO TO P1
           END-IF

           MOVE CD-KEY8 TO G-GARNO
           READ GARFILE
             INVALID
               DISPLAY CHARNEW-KEY " NO GARFILE RECORD, SKIPPED"
               ADD 1 TO NOGAR-CNT
               GO TO P1
           END-READ

           MOVE SPACE TO FILEOUT01
           STRING CHARNEW-KEY G-ACCT CD-VISITNO CD-DATE-T CD-CPT
               CD-PAYCODE G-DOB CD-CLINICAL CD-ADMIT-DIAG CD-DOCR
               DELIMITED BY SIZE INTO FILEOUT01
           WRITE FILEOUT01
           ADD 1 TO OUT-CNT
           GO TO P1.

      *----------------------------------------------------------------
      *  RULE-EXAM: RULE-FLAG is 1 when xxx003c has a rule of its
      *  own for the exam (P1-0 and P2-000 there): the mammograms,
      *  tomosynthesis and call backs, 76882 (modifier asked), the
      *  bilateral studies sent with 50, the call back ultrasounds,
      *  the calcium screen, the low dose lung screen, the screening
      *  mammogram 77067 and G1004.
       RULE-EXAM.
           MOVE 0 TO RULE-FLAG
           IF CD-PROC0 = "1091" OR "1092" OR "1093" OR "1094"
               OR "1095" OR "1097" OR "1098" OR "1099" OR "1441"
               OR "1442" OR "1446" OR "1447" OR "1448" OR "1449"
               OR "1450" OR "1456" OR "2098" OR "2190" OR "2191"
               OR "2192" OR "5232" OR "5233" OR "5270"
               MOVE 1 TO RULE-FLAG
               GO TO RULE-EXAM-EXIT
           END-IF
           IF (CD-PROC0 = "1204" OR "1284" OR "1285" OR "3082")
               AND CD-MOD2 = "50"
               MOVE 1 TO RULE-FLAG
               GO TO RULE-EXAM-EXIT
           END-IF
           IF CD-PROC1 = "7706726" OR "G1004  "
               MOVE 1 TO RULE-FLAG
           END-IF.

       RULE-EXAM-EXIT.
           EXIT.

       P4.
           DISPLAY "DXA001 READ " REC-CNT " LISTED " OUT-CNT
           DISPLAY "  CODED " CODED-CNT " UNREAD " UNREAD-CNT
               " MEASURE " FLAG-CNT
           DISPLAY "  ACCIDENT " ACC-CNT " XXX003C RULE " RULE-CNT
               " NO GARFILE " NOGAR-CNT
           CLOSE CHARNEW GARFILE FILEOUT ALLOUT.
           STOP RUN.
