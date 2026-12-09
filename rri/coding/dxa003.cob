      * @package cms
      * @link    http://www.cmsvt.com
      * @author  s waite <cmswest@sover.net>
      * @copyright Copyright (c) 2026 cms <cmswest@sover.net>
      * @license https://github.com/openemr/openemr/blob/master/LICENSE
      *          GNU General Public License 3
      *
      *  dxa003: a coder reviews the charnew charges whose
      *  diagnosis was read from the report without a coder
      *  (rri-dx-autocode, CD-AUTO "A "). xxx003c passes over
      *  those charges; this is where they are looked at.
      *
      *  For each one it shows the charge as xxx003c does and the
      *  codes on it with their titles, and takes:
      *    <Enter>  keep the codes (marked K, reviewed)
      *    C        change them: one or two codes keyed, checked
      *             against the ICD10 file as xxx003c checks (C).
      *             at either DIAG? prompt, F searches the ICD10
      *             file by title or code and S lists the codes
      *             allowed for the exam, as at xxx003c's DIAG?
      *    U       uncode it: the diagnosis is cleared and the
      *             charge comes up in xxx003c like any other (U).
      *             it is not coded from the report again
      *    G        grab the read (emr-4, as in xxx003c)
      *    B        leave it for later, not reviewed
      *    END      stop
      *  Every change is written to the log file.
      *----------------------------------------------------------------
       IDENTIFICATION DIVISION.
       PROGRAM-ID. dxa003.
       AUTHOR. s WAITE.
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.

           SELECT CHARNEW ASSIGN TO "S30"
               ORGANIZATION IS INDEXED
               ACCESS MODE IS DYNAMIC
               RECORD KEY IS CHARNEW-KEY
               LOCK MODE MANUAL STATUS IS CHARNEW-STAT.

           SELECT GARFILE ASSIGN TO "S35"
               ORGANIZATION IS INDEXED
               ACCESS MODE IS DYNAMIC
               RECORD KEY IS G-GARNO
               ALTERNATE RECORD KEY IS G-ACCT WITH DUPLICATES
               LOCK MODE MANUAL.

           SELECT DIAGFILE ASSIGN TO "S40"
               ORGANIZATION IS INDEXED
               ACCESS IS DYNAMIC
               RECORD KEY IS DIAG-KEY
               ALTERNATE RECORD KEY IS DIAG-TITLE WITH DUPLICATES.

           SELECT PROCFILE ASSIGN TO "S45"
               ORGANIZATION IS INDEXED
               ACCESS IS DYNAMIC
               RECORD KEY IS PROC-KEY.

           SELECT OPTIONAL OUTFILE ASSIGN TO "S50"
               ORGANIZATION IS LINE SEQUENTIAL.

           SELECT OPTIONAL ALLOWFILE ASSIGN TO "S55"
               ORGANIZATION IS INDEXED
               ACCESS MODE IS DYNAMIC
               RECORD KEY IS ALW-KEY.

           SELECT FILEOUT2 ASSIGN TO "S70"
               ORGANIZATION LINE SEQUENTIAL.

       DATA DIVISION.

       FILE SECTION.

       FD  CHARNEW.
           COPY charnew.CPY.

       FD  GARFILE.
           COPY garfile.CPY.

       FD  DIAGFILE
           BLOCK CONTAINS 8 RECORDS
           DATA RECORD IS DIAG01.
       01  DIAG01.
           02 DIAG-KEY       PIC X(7).
           02 DIAG-TITLE.
               03 DIAG-T1    PIC XXX.
               03 DIAG-T2    PIC X(58).
           02 DIAG-MEDB      PIC X(5).

       FD  PROCFILE.
           COPY procfile.CPY.

       FD  OUTFILE.
       01  OUTFILE01         PIC X(132).

       FD  ALLOWFILE.
       01  ALLOWFILE01.
           02 ALW-KEY.
               03 ALW-PROC   PIC X(7).
               03 ALW-DIAG   PIC X(7).
           02 ALW-FLAG       PIC X.

       FD  FILEOUT2.
       01  FILEOUT201        PIC X(40).

       WORKING-STORAGE SECTION.

       01  ALF1              PIC X.
       01  ANS               PIC X(3).
       01  HOLD-KEY          PIC X(11) VALUE SPACE.
       01  IN-DX             PIC X(7).
       01  NEW-DX1           PIC X(7).
       01  NEW-DX2           PIC X(7).
       01  NEW-AUTO          PIC XX.
       01  OLD-DX1           PIC X(7).
       01  OLD-DX2           PIC X(7).
       01  DX-OK             PIC 9.
       01  DX-TITLE          PIC X(61).
       01  WAIT-CNT          PIC 9(6) VALUE 0.
       01  DONE-CNT          PIC 9(6) VALUE 0.
       01  KEPT-CNT          PIC 9(6) VALUE 0.
       01  CHG-CNT           PIC 9(6) VALUE 0.
       01  UNC-CNT           PIC 9(6) VALUE 0.
       01  NEF6              PIC ZZZZZ9.
       01  NEF6B             PIC ZZZZZ9.
       01  WS-STATE          PIC X(40).
      *    F and S at a DIAG? prompt: the codes listed, 20 at a time
       01  SRCH-KEY          PIC X(61).
       01  LIST-CNT          PIC 99.
       01  LIST-END          PIC 9.
       01  NEF2              PIC Z9.
       01  ALF-2             PIC XX.
       01  RIGHT-2           PIC XX JUST RIGHT.
       01  NUM-2             PIC 99.
       01  ALF6              PIC X(6).
       01  TAGTAB01.
           02 TAGTAB         PIC X(7) OCCURS 20 TIMES.
       01  LOWERS            PIC X(26)
           VALUE "abcdefghijklmnopqrstuvwxyz".
       01  UPPERS            PIC X(26)
           VALUE "ABCDEFGHIJKLMNOPQRSTUVWXYZ".
       01  CHARNEW-STAT.
           02 CHARNEW-STAT1  PIC X.
           02 CHARNEW-STAT2  PIC X.

       PROCEDURE DIVISION.

      *----------------------------------------------------------------
       P0.
           OPEN INPUT DIAGFILE PROCFILE GARFILE ALLOWFILE
           OPEN EXTEND OUTFILE
           OPEN INPUT CHARNEW
           OPEN OUTPUT FILEOUT2.

      *    how many there are, before anything is asked
       P0-COUNT.
           READ CHARNEW NEXT
             AT END
               GO TO P0-ASK
           END-READ
           IF CD-AUTO(1:1) = "A"
               ADD 1 TO WAIT-CNT
           END-IF
           IF CD-AUTO(1:1) = "K" OR "C"
               ADD 1 TO DONE-CNT
           END-IF
           GO TO P0-COUNT.

       P0-ASK.
           MOVE WAIT-CNT TO NEF6
           MOVE DONE-CNT TO NEF6B
           DISPLAY "Charges coded from the report: " NEF6
                   " to review, " NEF6B " reviewed already"
           IF WAIT-CNT = 0 AND DONE-CNT = 0
               GO TO P99
           END-IF
           DISPLAY "0 = the ones to review, 1 = all of them"
           ACCEPT ALF1.

      *----------------------------------------------------------------
      *  the next charge after HOLD-KEY. the file is positioned
      *  again each time: a rewrite closes and reopens it.
       P1.
           MOVE HOLD-KEY TO CHARNEW-KEY
           START CHARNEW KEY IS GREATER THAN CHARNEW-KEY
             INVALID
               GO TO P99
           END-START
           READ CHARNEW NEXT
             AT END
               GO TO P99
           END-READ
           MOVE CHARNEW-KEY TO HOLD-KEY

           IF NOT (CD-AUTO(1:1) = "A" OR "K" OR "C")
               GO TO P1
           END-IF
           IF ALF1 NOT = "1" AND CD-AUTO(1:1) NOT = "A"
               GO TO P1
           END-IF.

      *----------------------------------------------------------------
       P2.
           MOVE CD-KEY8 TO G-GARNO
           READ GARFILE
             INVALID
               DISPLAY "GARNO NOT AVAILABLE FOR SOME UNKNOWN REASON"
               DISPLAY "PLEASE RECORD THIS FACT " CD-KEY8
           END-READ
           MOVE CD-PROC TO PROC-KEY
           MOVE SPACE TO PROC-TITLE
           READ PROCFILE
             INVALID
               DISPLAY "bad " CD-PROC
           END-READ

           DISPLAY " "
           DISPLAY CD-DATE-T(5:2) "-" CD-DATE-T(7:2) "-"
                   CD-DATE-T(1:4)
                   " " CD-PROC1 " " CD-MOD2 " " CD-MOD3
                   " " CD-PAYCODE " " CD-PLACE
                   " " G-DOB(5:2) "-" G-DOB(7:2) "-" G-DOB(1:4)
                   " " G-ACCT " " CD-NAME
           DISPLAY PROC-TITLE
           IF CD-DAT1 NOT = "00000000"
               DISPLAY "accident!"
           END-IF
           DISPLAY CD-CLINICAL
           DISPLAY CD-ADMIT-DIAG
           DISPLAY " "

           MOVE "coded from the report, not reviewed" TO WS-STATE
           IF CD-AUTO(1:1) = "K"
               MOVE "coded from the report, kept on review"
                 TO WS-STATE
           END-IF
           IF CD-AUTO(1:1) = "C"
               MOVE "changed on review" TO WS-STATE
           END-IF
           DISPLAY WS-STATE

           MOVE CD-DIAG TO IN-DX
           PERFORM DX-LOOK THRU DX-LOOK-EXIT
           DISPLAY " DIAG  " CD-DIAG " " DX-TITLE
           IF CD-DX2 NOT = "0000000" AND CD-DX2 NOT = SPACE
               MOVE CD-DX2 TO IN-DX
               PERFORM DX-LOOK THRU DX-LOOK-EXIT
               DISPLAY " 2ND   " CD-DX2 " " DX-TITLE
           END-IF.

       P2-ASK.
           DISPLAY " <Enter> keep, C change, U uncode for xxx003c,"
                   " G grab read, B later, END"
           MOVE SPACE TO ANS
           ACCEPT ANS
           INSPECT ANS CONVERTING LOWERS TO UPPERS

           IF ANS = "END"
               GO TO P99
           END-IF

           IF ANS = "B"
               GO TO P1
           END-IF

           IF ANS = "G"
               PERFORM 10-GR
               GO TO P2
           END-IF

           IF ANS = SPACE
               IF CD-AUTO(1:1) NOT = "A"
                   GO TO P1
               END-IF
               MOVE CD-DIAG TO NEW-DX1
               MOVE CD-DX2 TO NEW-DX2
               MOVE "K " TO NEW-AUTO
               PERFORM RE-WRITE-CHARNEW THRU RE-WRITE-CHARNEW-EXIT
               GO TO P1
           END-IF

           IF ANS = "U"
               DISPLAY " Clear the diagnosis and send this charge"
                       " to xxx003c? Y = yes"
               MOVE SPACE TO ANS
               ACCEPT ANS
               INSPECT ANS CONVERTING LOWERS TO UPPERS
               IF ANS NOT = "Y"
                   GO TO P2-ASK
               END-IF
               MOVE "0000000" TO NEW-DX1 NEW-DX2
               MOVE "U " TO NEW-AUTO
               PERFORM RE-WRITE-CHARNEW THRU RE-WRITE-CHARNEW-EXIT
               GO TO P1
           END-IF

           IF ANS NOT = "C"
               GO TO P2-ASK
           END-IF.

      *----------------------------------------------------------------
      *  C: the code or two codes that belong on the charge
       P3.
           DISPLAY " DIAG? (F search, S allowed list, X no change)"
           MOVE SPACE TO IN-DX
           ACCEPT IN-DX
           INSPECT IN-DX CONVERTING LOWERS TO UPPERS
           IF IN-DX = "X" OR IN-DX = SPACE
               GO TO P2-ASK
           END-IF
           IF IN-DX = "?"
               PERFORM DX-HELP
               GO TO P3
           END-IF
           IF IN-DX = "F"
               PERFORM DX-SEARCH THRU DX-SEARCH-EXIT
               IF IN-DX = SPACE
                   GO TO P3
               END-IF
           END-IF
           IF IN-DX = "S"
               PERFORM DX-ALLOW THRU DX-ALLOW-EXIT
               IF IN-DX = SPACE
                   GO TO P3
               END-IF
           END-IF
           PERFORM DX-LOOK THRU DX-LOOK-EXIT
           IF DX-OK = 0
               DISPLAY IN-DX " " DX-TITLE
               GO TO P3
           END-IF
           DISPLAY IN-DX " " DX-TITLE
           MOVE IN-DX TO NEW-DX1.

       P3-2.
           DISPLAY " 2nd diag? the code, F search, S allowed list,"
                   " or <Enter> for none"
           MOVE SPACE TO IN-DX
           ACCEPT IN-DX
           INSPECT IN-DX CONVERTING LOWERS TO UPPERS
           IF IN-DX = "?"
               PERFORM DX-HELP
               GO TO P3-2
           END-IF
           IF IN-DX = "F"
               PERFORM DX-SEARCH THRU DX-SEARCH-EXIT
               IF IN-DX = SPACE
                   GO TO P3-2
               END-IF
           END-IF
           IF IN-DX = "S"
               PERFORM DX-ALLOW THRU DX-ALLOW-EXIT
               IF IN-DX = SPACE
                   GO TO P3-2
               END-IF
           END-IF
           MOVE "0000000" TO NEW-DX2
           IF IN-DX NOT = SPACE AND IN-DX NOT = NEW-DX1
               PERFORM DX-LOOK THRU DX-LOOK-EXIT
               IF DX-OK = 0
                   DISPLAY IN-DX " " DX-TITLE
                   GO TO P3-2
               END-IF
               DISPLAY IN-DX " " DX-TITLE
               MOVE IN-DX TO NEW-DX2
           END-IF
           MOVE "C " TO NEW-AUTO
           PERFORM RE-WRITE-CHARNEW THRU RE-WRITE-CHARNEW-EXIT
           GO TO P1.

      *----------------------------------------------------------------
       DX-HELP.
           DISPLAY " type the code, or"
           DISPLAY " F = search the ICD10 file by title or by code"
           DISPLAY " S = the codes allowed for this exam".

      *----------------------------------------------------------------
      *  DX-SEARCH: F at a DIAG? prompt, as xxx003c's F. the ICD10
      *  file by title, or by code when the key is a letter then a
      *  digit. the code picked is left in IN-DX; IN-DX is space
      *  when none is.
       DX-SEARCH.
           MOVE SPACE TO IN-DX.

       DX-SEARCH-KEY.
           DISPLAY "SEARCH KEY ?"
           MOVE SPACE TO SRCH-KEY
           ACCEPT SRCH-KEY
           IF SRCH-KEY = "?"
               DISPLAY "ICD10 BY TITLE, TYPE AT LEAST ONE LETTER"
               DISPLAY "ICD10 BY CODE, TYPE A LETTER THEN AT LEAST 1 #"
               GO TO DX-SEARCH-KEY
           END-IF
           IF SRCH-KEY = SPACE
               GO TO DX-SEARCH-EXIT
           END-IF
           IF (SRCH-KEY(1:1) ALPHABETIC) AND (SRCH-KEY(2:1) NUMERIC)
               INSPECT SRCH-KEY CONVERTING LOWERS TO UPPERS
               MOVE SRCH-KEY(1:7) TO DIAG-KEY
               START DIAGFILE KEY NOT < DIAG-KEY
                 INVALID
                   DISPLAY "END OF FILE"
                   GO TO DX-SEARCH-KEY
               END-START
           ELSE
               MOVE SRCH-KEY TO DIAG-TITLE
               START DIAGFILE KEY NOT < DIAG-TITLE
                 INVALID
                   DISPLAY "END OF FILE"
                   GO TO DX-SEARCH-KEY
               END-START
           END-IF
           MOVE 0 TO LIST-CNT LIST-END.

       DX-SEARCH-NEXT.
           READ DIAGFILE NEXT
             AT END
               DISPLAY "END OF FILE"
               MOVE 1 TO LIST-END
               GO TO DX-SEARCH-PICK
           END-READ
           IF DIAG-TITLE(1:1) = "?" OR DIAG-KEY(6:2) = "??"
               GO TO DX-SEARCH-NEXT
           END-IF
           ADD 1 TO LIST-CNT
           MOVE LIST-CNT TO NEF2
           DISPLAY NEF2 " " DIAG-KEY " " DIAG-MEDB " " DIAG-TITLE
           MOVE DIAG-KEY TO TAGTAB(LIST-CNT)
           IF LIST-CNT < 20
               GO TO DX-SEARCH-NEXT
           END-IF.

       DX-SEARCH-PICK.
           DISPLAY "SELECT ?"
           MOVE SPACE TO ANS
           ACCEPT ANS
           INSPECT ANS CONVERTING LOWERS TO UPPERS
           IF ANS = "?"
               DISPLAY "PICK A NUMBER, X TO QUIT, ENTER FOR MORE,"
                       " ANYTHING ELSE TO SEARCH AGAIN"
               GO TO DX-SEARCH-PICK
           END-IF
           IF ANS = SPACE
               IF LIST-END = 1
                   GO TO DX-SEARCH-KEY
               END-IF
               MOVE 0 TO LIST-CNT
               GO TO DX-SEARCH-NEXT
           END-IF
           IF ANS = "X"
               GO TO DX-SEARCH-EXIT
           END-IF
           PERFORM PICK-NUM
           IF NUM-2 > 0
               MOVE TAGTAB(NUM-2) TO IN-DX
               GO TO DX-SEARCH-EXIT
           END-IF
           GO TO DX-SEARCH-KEY.

       DX-SEARCH-EXIT.
           EXIT.

      *----------------------------------------------------------------
      *  DX-ALLOW: S at a DIAG? prompt, as xxx003c's S. the codes in
      *  the allow file for the exam (CD-PROC1), POLICY beside the
      *  ones the policy names. the code picked is left in IN-DX;
      *  IN-DX is space when none is.
       DX-ALLOW.
           MOVE SPACE TO IN-DX
           MOVE 0 TO LIST-END
           MOVE CD-PROC1 TO ALW-PROC
           MOVE SPACE TO ALW-DIAG
           START ALLOWFILE KEY NOT < ALW-KEY
             INVALID
               DISPLAY "NO DIAGS YET"
               GO TO DX-ALLOW-EXIT
           END-START
           MOVE 0 TO LIST-CNT.

       DX-ALLOW-NEXT.
           READ ALLOWFILE NEXT
             AT END
               GO TO DX-ALLOW-END
           END-READ
           IF ALW-PROC NOT = CD-PROC1
               GO TO DX-ALLOW-END
           END-IF
           IF ALW-DIAG(6:2) = "??"
               GO TO DX-ALLOW-NEXT
           END-IF
           MOVE ALW-DIAG TO DIAG-KEY
           READ DIAGFILE
             INVALID
               GO TO DX-ALLOW-NEXT
           END-READ
           IF DIAG-TITLE(1:1) = "?"
               GO TO DX-ALLOW-NEXT
           END-IF
           MOVE SPACE TO ALF6
           IF ALW-FLAG = "1"
               MOVE "POLICY" TO ALF6
           END-IF
           ADD 1 TO LIST-CNT
           MOVE LIST-CNT TO NEF2
           DISPLAY NEF2 " " ALW-DIAG " " ALF6 " " DIAG-TITLE
           MOVE ALW-DIAG TO TAGTAB(LIST-CNT)
           IF LIST-CNT < 20
               GO TO DX-ALLOW-NEXT
           END-IF
           GO TO DX-ALLOW-PICK.

       DX-ALLOW-END.
           MOVE 1 TO LIST-END
           IF LIST-CNT = 0
               DISPLAY "NO DIAGS YET"
               GO TO DX-ALLOW-EXIT
           END-IF
           DISPLAY "END OF THE LIST".

       DX-ALLOW-PICK.
           DISPLAY "SELECT FROM THE LIST"
           MOVE SPACE TO ANS
           ACCEPT ANS
           INSPECT ANS CONVERTING LOWERS TO UPPERS
           IF ANS = "?"
               DISPLAY "PICK A NUMBER FROM THE LIST"
               DISPLAY "X TO QUIT, ENTER TO CONTINUE LISTING"
               GO TO DX-ALLOW-PICK
           END-IF
           IF ANS = "X"
               GO TO DX-ALLOW-EXIT
           END-IF
           IF ANS = SPACE
               IF LIST-END = 1
                   GO TO DX-ALLOW
               END-IF
               MOVE 0 TO LIST-CNT
               GO TO DX-ALLOW-NEXT
           END-IF
           PERFORM PICK-NUM
           IF NUM-2 > 0
               MOVE TAGTAB(NUM-2) TO IN-DX
               GO TO DX-ALLOW-EXIT
           END-IF
           GO TO DX-ALLOW-PICK.

       DX-ALLOW-EXIT.
           EXIT.

      *----------------------------------------------------------------
      *  PICK-NUM: the number keyed in ANS, as xxx003c reads it.
      *  NUM-2 is that number when it is on the list shown
      *  (1 to LIST-CNT), else 0.
       PICK-NUM.
           MOVE 0 TO NUM-2
           MOVE ANS(1:2) TO ALF-2
           MOVE SPACE TO RIGHT-2
           UNSTRING ALF-2 DELIMITED BY " " INTO RIGHT-2
           INSPECT RIGHT-2 REPLACING LEADING " " BY "0"
           MOVE RIGHT-2 TO ALF-2
           IF ALF-2 NUMERIC
               MOVE ALF-2 TO NUM-2
               IF NUM-2 > LIST-CNT
                   MOVE 0 TO NUM-2
               END-IF
           END-IF.

      *----------------------------------------------------------------
      *  DX-LOOK: IN-DX in the ICD10 file. DX-OK is 1 and DX-TITLE
      *  its title when it can go on a charge; else DX-OK is 0 and
      *  DX-TITLE says why not.
       DX-LOOK.
           MOVE 0 TO DX-OK
           MOVE IN-DX TO DIAG-KEY
           READ DIAGFILE
             INVALID
               MOVE "NOT ON FILE" TO DX-TITLE
               GO TO DX-LOOK-EXIT
           END-READ
           IF DIAG-TITLE(1:1) = "?"
               MOVE "WAS INACTIVATED" TO DX-TITLE
               GO TO DX-LOOK-EXIT
           END-IF
           MOVE DIAG-TITLE TO DX-TITLE
           MOVE 1 TO DX-OK.

       DX-LOOK-EXIT.
           EXIT.

      *----------------------------------------------------------------
      *  RE-WRITE-CHARNEW: NEW-DX1, NEW-DX2 and NEW-AUTO onto the
      *  charge HOLD-KEY. charnew is open for update only for the
      *  rewrite, as in xxx003c, and the record is read again
      *  first: a charge someone has changed since it was shown is
      *  left as it is.
       RE-WRITE-CHARNEW.
           MOVE CD-DIAG TO OLD-DX1
           MOVE CD-DX2 TO OLD-DX2
           CLOSE CHARNEW
           OPEN I-O CHARNEW
           MOVE HOLD-KEY TO CHARNEW-KEY
           READ CHARNEW
             INVALID
               DISPLAY "THAT'S ODD. CHARGE NOT THERE ANY MORE."
               ACCEPT OMITTED
               GO TO RE-WRITE-CHARNEW-DONE
           END-READ
           IF CD-DIAG NOT = OLD-DX1 OR CD-DX2 NOT = OLD-DX2
               OR NOT (CD-AUTO(1:1) = "A" OR "K" OR "C")
               DISPLAY "CHANGED BY SOMEONE ELSE SINCE, LEFT AS IT IS."
               ACCEPT OMITTED
               GO TO RE-WRITE-CHARNEW-DONE
           END-IF
           MOVE NEW-DX1 TO CD-DIAG
           MOVE NEW-DX2 TO CD-DX2
           MOVE NEW-AUTO TO CD-AUTO
           REWRITE CHARNEW01
             INVALID
               DISPLAY "THAT'S ODD. RECORD NOT MODIFIED AT THIS TIME."
               DISPLAY CHARNEW-STAT
               ACCEPT OMITTED
               GO TO RE-WRITE-CHARNEW-DONE
           END-REWRITE

           MOVE SPACE TO OUTFILE01
           IF NEW-AUTO = "K "
               ADD 1 TO KEPT-CNT
               STRING HOLD-KEY " DOS " CD-DATE-T " CPT " CD-CPT
                      " KEPT " CD-DIAG " " CD-DX2
                      DELIMITED BY SIZE INTO OUTFILE01
           END-IF
           IF NEW-AUTO = "C "
               ADD 1 TO CHG-CNT
               STRING HOLD-KEY " DOS " CD-DATE-T " CPT " CD-CPT
                      " CHANGED " OLD-DX1 " " OLD-DX2 " TO "
                      CD-DIAG " " CD-DX2
                      DELIMITED BY SIZE INTO OUTFILE01
           END-IF
           IF NEW-AUTO = "U "
               ADD 1 TO UNC-CNT
               STRING HOLD-KEY " DOS " CD-DATE-T " CPT " CD-CPT
                      " UNCODED, WAS " OLD-DX1 " " OLD-DX2
                      DELIMITED BY SIZE INTO OUTFILE01
           END-IF
           WRITE OUTFILE01.

       RE-WRITE-CHARNEW-DONE.
           CLOSE CHARNEW
           OPEN INPUT CHARNEW.

       RE-WRITE-CHARNEW-EXIT.
           EXIT.

      *----------------------------------------------------------------
       10-GR.
           MOVE SPACE TO FILEOUT201
           STRING G-ACCT CD-VISITNO CHARNEW-KEY CD-DATE-T CD-CPT
                  DELIMITED BY SIZE INTO FILEOUT201
           WRITE FILEOUT201.
           CLOSE FILEOUT2
           CALL "SYSTEM" USING "emr-4"
           OPEN OUTPUT FILEOUT2.

      *----------------------------------------------------------------
       P99.
           MOVE KEPT-CNT TO NEF6
           DISPLAY "kept " NEF6
           MOVE CHG-CNT TO NEF6
           DISPLAY "changed " NEF6
           MOVE UNC-CNT TO NEF6
           DISPLAY "uncoded " NEF6
           CLOSE CHARNEW PROCFILE GARFILE DIAGFILE OUTFILE FILEOUT2
                 ALLOWFILE.
           STOP RUN.
