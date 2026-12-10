      * @package cms
      * @link    http://www.cmsvt.com
      * @author  s waite <cmswest@sover.net>
      * @copyright Copyright (c) 2026 cms <cmswest@sover.net>
      * @license https://github.com/openemr/openemr/blob/master/LICENSE GNU General Public License 3
      *
      *    LIST THE GUARANTORS RRMC SENDS IN THE DAILY FILE (## RECORD,
      *    COL 145, LAST,FIRST) BESIDE THE PATIENT AND EACH POLICY'S
      *    SUBSCRIBER, RELATE CODE AND SUBSCRIBER DOB (COL 469 FOR THE
      *    PRIMARY), TO SEE WHETHER THE GUARANTOR IS THE SUBSCRIBER
      *    RRMC006 LACKS WHEN RRMC SENDS SELF OR NO SUBSCRIBER NAME.
      *    READS THE RRMC FILE ONLY, NO BILLING FILE IS OPENED.
      *      S60 THE RRMC FILE AS RRMC006 READS IT
      *      S65 THE LIST, PATIENT DATA: THE VISITS WHOSE GUARANTOR IS
      *          NOT THE PATIENT AND THE VISITS WITH A POLICY TO LOOK AT
      *      S70 THE COUNTS, NO PATIENT DATA
      *    NEED SUB NAME IS RRMC006'S SUB-CHECK TEST: THE SUBSCRIBER
      *    NAME IS SELF OR BLANK AND THE RELATE CODE ISN'T 18, OR THE
      *    RELATE CODE IS BLANK AND THE DOB IS NOT THE PATIENT'S.
      *    NAMES ARE COMPARED ON LAST NAME AND THE FIRST WORD OF THE
      *    FIRST NAME, UPPER CASE.
       IDENTIFICATION DIVISION.
       PROGRAM-ID. rrmcguar.
       AUTHOR. s WAITE.
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.

           SELECT FILEIN ASSIGN TO "S60" ORGANIZATION
               LINE SEQUENTIAL.

           SELECT FILEOUT ASSIGN TO "S65" ORGANIZATION
               LINE SEQUENTIAL.

           SELECT CNTOUT ASSIGN TO "S70" ORGANIZATION
               LINE SEQUENTIAL.

       DATA DIVISION.

       FILE SECTION.

       FD  FILEIN.
       01  FILEIN01.
           02 FI-1 PIC XX.
           02 FI-2 PIC X(1068).

       FD  FILEOUT.
       01  FILEOUT01 PIC X(132).

       FD  CNTOUT.
       01  CNTOUT01 PIC X(80).

       WORKING-STORAGE SECTION.

       COPY "rec101.cpy".

       COPY "rec201.cpy".

       01  X-MEDREC.
           02 X-MEDREC0 PIC XX VALUE "00".
           02 X-MEDREC1 PIC XX.
           02 X-MEDREC2 PIC XX.
           02 X-MEDREC3 PIC XX.

      *    THE FOUR POLICIES OF A VISIT, 1 AND 2 FROM THE ## RECORD,
      *    3 AND 4 FROM THE ++ RECORD
       01  SLOT-TABLE.
           02 SLOT OCCURS 4 TIMES.
             03 SL-IP PIC X(5).
             03 SL-NAME PIC X(35).
             03 SL-REL PIC XX.
             03 SL-DOB PIC X(10).
      *      S SELF OR BLANK, P THE PATIENT, G THE GUARANTOR, O OTHER
             03 SL-NAME-KIND PIC X.
      *      B BLANK, P THE PATIENT'S, D SOMEONE ELSE'S
             03 SL-DOB-KIND PIC X.
      *      S 18, B BLANK, O ANY OTHER CODE
             03 SL-REL-KIND PIC X.
             03 SL-NOTE PIC X(42).
       01  SX PIC 9.

      *    B BLANK, P THE PATIENT, D SOMEONE ELSE
       01  GAR-KIND PIC X.
       01  GAR-NOTE PIC X(12).
       01  LIST-FLAG PIC 9.

       01  NM-IN PIC X(35).
       01  NM-WORK PIC X(35).
       01  NM-REST PIC X(35).
       01  NM-L PIC X(35).
       01  NM-F PIC X(35).
       01  NM-X PIC 99.
       01  PAT-L PIC X(35).
       01  PAT-F PIC X(35).
       01  GAR-L PIC X(35).
       01  GAR-F PIC X(35).

      *    ONE LINE PER RELATE CODE SEEN, A BLANK CODE PRINTS AS --
       01  REL-TABLE.
           02 REL-ROW OCCURS 40 TIMES.
             03 RT-CODE PIC XX.
             03 RT-CNT PIC 9(6).
             03 RT-SELF PIC 9(6).
             03 RT-DOB PIC 9(6).
             03 RT-GAR PIC 9(6).
       01  RX PIC 99.
       01  REL-USED PIC 99 VALUE 0.
       01  REL-OVER-CNT PIC 9(6) VALUE 0.

       01  VISIT-CNT PIC 9(6) VALUE 0.
       01  BAD-CNT PIC 9(6) VALUE 0.
       01  LIST-CNT PIC 9(6) VALUE 0.
       01  GAR-BLANK-CNT PIC 9(6) VALUE 0.
       01  GAR-PAT-CNT PIC 9(6) VALUE 0.
       01  GAR-DIFF-CNT PIC 9(6) VALUE 0.
       01  SLOT-CNT PIC 9(6) VALUE 0.
       01  SELF-CNT PIC 9(6) VALUE 0.
       01  FLAG-GAR-CNT PIC 9(6) VALUE 0.
       01  FLAG-NOGAR-CNT PIC 9(6) VALUE 0.
       01  SELF-DOB-CNT PIC 9(6) VALUE 0.
       01  SELF-GAR-CNT PIC 9(6) VALUE 0.
       01  SELF-OK-CNT PIC 9(6) VALUE 0.
       01  NAMED-CNT PIC 9(6) VALUE 0.
       01  NAMED-PAT-CNT PIC 9(6) VALUE 0.
       01  NAMED-GAR-CNT PIC 9(6) VALUE 0.
       01  NAMED-OTHER-CNT PIC 9(6) VALUE 0.
       01  NAMED-REL18-CNT PIC 9(6) VALUE 0.

       01  CL-TEXT PIC X(48).
       01  CL-N PIC 9(6).
       01  CNT-ED PIC ZZZ,ZZ9.
       01  CNT-ED2 PIC ZZZ,ZZ9.
       01  CNT-ED3 PIC ZZZ,ZZ9.
       01  CNT-ED4 PIC ZZZ,ZZ9.
      *
       PROCEDURE DIVISION.
       P0.
           OPEN INPUT FILEIN
           OPEN OUTPUT FILEOUT CNTOUT
           MOVE SPACE TO REL-TABLE
           PERFORM REL-CLEAR VARYING RX FROM 1 BY 1 UNTIL RX > 40.

       P1.
           MOVE SPACE TO FILEIN01
           READ FILEIN
             AT END
               GO TO P9
           END-READ.

       P1-1.
           IF FI-1 NOT = "##"
               GO TO P1
           END-IF

           MOVE FILEIN01 TO REC101

      *    THE ++ RECORD FOLLOWS, AS RRMC006 EXPECTS IT
           MOVE SPACE TO FILEIN01
           READ FILEIN
             AT END
               ADD 1 TO BAD-CNT
               GO TO P9
           END-READ

           IF FI-1 = "##"
               ADD 1 TO BAD-CNT
               GO TO P1-1
           END-IF

           IF FI-1 = "$$"
               ADD 1 TO BAD-CNT
               GO TO P1
           END-IF

           MOVE FILEIN01 TO REC201
           ADD 1 TO VISIT-CNT

           MOVE R2-MEDREC1 TO X-MEDREC1
           MOVE R2-MEDREC2 TO X-MEDREC2
           MOVE R2-MEDREC3 TO X-MEDREC3

           MOVE R1-PATNAME TO NM-IN
           PERFORM NM-SPLIT THRU NM-SPLIT-EXIT
           MOVE NM-L TO PAT-L
           MOVE NM-F TO PAT-F

           MOVE R1-GARNAME TO NM-IN
           PERFORM NM-SPLIT THRU NM-SPLIT-EXIT
           MOVE NM-L TO GAR-L
           MOVE NM-F TO GAR-F

           MOVE 0 TO LIST-FLAG

           IF R1-GARNAME = SPACE
               MOVE "B" TO GAR-KIND
               MOVE "BLANK" TO GAR-NOTE
               ADD 1 TO GAR-BLANK-CNT
           ELSE
             IF GAR-L = PAT-L AND GAR-F = PAT-F
               MOVE "P" TO GAR-KIND
               MOVE "THE PATIENT" TO GAR-NOTE
               ADD 1 TO GAR-PAT-CNT
             ELSE
               MOVE "D" TO GAR-KIND
               MOVE "SOMEONE ELSE" TO GAR-NOTE
               ADD 1 TO GAR-DIFF-CNT
               MOVE 1 TO LIST-FLAG
             END-IF
           END-IF

           MOVE SPACE TO SLOT-TABLE
           MOVE R1-IP1 TO SL-IP(1)
           MOVE R1-SUBNAME11 TO SL-NAME(1)
           MOVE R1-RELATE1 TO SL-REL(1)
           MOVE R1-DOB11 TO SL-DOB(1)
           MOVE R1-IP2 TO SL-IP(2)
           MOVE R1-SUBNAME22 TO SL-NAME(2)
           MOVE R1-RELATE2 TO SL-REL(2)
           MOVE R1-DOB22 TO SL-DOB(2)
           MOVE R2-IP3 TO SL-IP(3)
           MOVE R2-SUBNAME33 TO SL-NAME(3)
           MOVE R2-RELATE3 TO SL-REL(3)
           MOVE R2-DOB33 TO SL-DOB(3)
           MOVE R2-IP4 TO SL-IP(4)
           MOVE R2-SUBNAME44 TO SL-NAME(4)
           MOVE R2-RELATE4 TO SL-REL(4)
           MOVE R2-DOB44 TO SL-DOB(4)

           PERFORM SLOT-1 THRU SLOT-1-EXIT
               VARYING SX FROM 1 BY 1 UNTIL SX > 4

           IF LIST-FLAG = 1
               PERFORM LIST-1 THRU LIST-1-EXIT
           END-IF

           GO TO P1.

      *    ONE POLICY: WHAT THE SUBSCRIBER NAME, THE RELATE CODE AND THE
      *    DOB SAY, THE NOTE FOR THE LIST AND THE COUNTS
       SLOT-1.
           IF SL-IP(SX) = SPACE
               GO TO SLOT-1-EXIT
           END-IF

           ADD 1 TO SLOT-CNT

           IF SL-REL(SX) = "18"
               MOVE "S" TO SL-REL-KIND(SX)
           ELSE
             IF SL-REL(SX) = SPACE
               MOVE "B" TO SL-REL-KIND(SX)
             ELSE
               MOVE "O" TO SL-REL-KIND(SX)
             END-IF
           END-IF

      *    SUBSCRIBER MM/DD/YYYY, PATIENT MMDDYY
           IF SL-DOB(SX) = SPACE
               MOVE "B" TO SL-DOB-KIND(SX)
           ELSE
             IF SL-DOB(SX)(1:2) = R2-DOBMM
               AND SL-DOB(SX)(4:2) = R2-DOBDD
               AND SL-DOB(SX)(9:2) = R2-DOBYY
               MOVE "P" TO SL-DOB-KIND(SX)
             ELSE
               MOVE "D" TO SL-DOB-KIND(SX)
             END-IF
           END-IF

      *    RRMC006'S LIST OF NAMES THAT MEAN THE PATIENT
           IF SL-NAME(SX) = "SELF" OR "UNK" OR SPACE OR "X" OR "XX"
               OR "UNKNOWN"
               MOVE "S" TO SL-NAME-KIND(SX)
           ELSE
               MOVE SL-NAME(SX) TO NM-IN
               PERFORM NM-SPLIT THRU NM-SPLIT-EXIT
               IF NM-L = PAT-L AND NM-F = PAT-F
                   MOVE "P" TO SL-NAME-KIND(SX)
               ELSE
                 IF GAR-KIND = "D" AND NM-L = GAR-L AND NM-F = GAR-F
                   MOVE "G" TO SL-NAME-KIND(SX)
                 ELSE
                   MOVE "O" TO SL-NAME-KIND(SX)
                 END-IF
               END-IF
           END-IF

           PERFORM REL-ADD THRU REL-ADD-EXIT

           IF SL-NAME-KIND(SX) = "S"
               GO TO SLOT-SELF
           END-IF

           ADD 1 TO NAMED-CNT

           IF SL-NAME-KIND(SX) = "P"
               ADD 1 TO NAMED-PAT-CNT
               MOVE "SUB IS THE PATIENT" TO SL-NOTE(SX)
               IF SL-REL-KIND(SX) = "O"
                   MOVE "SUB IS THE PATIENT BUT REL IS NOT 18"
                       TO SL-NOTE(SX)
                   MOVE 1 TO LIST-FLAG
               ELSE
                 IF SL-DOB-KIND(SX) = "D"
                   MOVE "SUB IS THE PATIENT BUT THE DOB IS NOT"
                       TO SL-NOTE(SX)
                   MOVE 1 TO LIST-FLAG
                 END-IF
               END-IF
               GO TO SLOT-1-EXIT
           END-IF

           MOVE 1 TO LIST-FLAG

           IF SL-NAME-KIND(SX) = "G"
               ADD 1 TO NAMED-GAR-CNT
               MOVE "SUB IS THE GUARANTOR" TO SL-NOTE(SX)
           ELSE
               ADD 1 TO NAMED-OTHER-CNT
               MOVE "SUB IS A THIRD NAME" TO SL-NOTE(SX)
           END-IF

           IF SL-REL-KIND(SX) = "S"
               ADD 1 TO NAMED-REL18-CNT
               IF SL-NAME-KIND(SX) = "G"
                   MOVE "SUB IS THE GUARANTOR BUT REL IS 18"
                       TO SL-NOTE(SX)
               ELSE
                   MOVE "SUB IS A THIRD NAME BUT REL IS 18"
                       TO SL-NOTE(SX)
               END-IF
           END-IF

           GO TO SLOT-1-EXIT.

       SLOT-SELF.
           ADD 1 TO SELF-CNT

      *    RRMC006 SUB-CHECK-1
           IF SL-REL-KIND(SX) = "O"
               OR (SL-REL-KIND(SX) = "B" AND SL-DOB-KIND(SX) = "D")
               MOVE 1 TO LIST-FLAG
               IF GAR-KIND = "D"
                   ADD 1 TO FLAG-GAR-CNT
                   MOVE "NEED SUB NAME, GUARANTOR IS SOMEONE ELSE"
                       TO SL-NOTE(SX)
               ELSE
                   ADD 1 TO FLAG-NOGAR-CNT
                   MOVE "NEED SUB NAME, NO OTHER NAME IN THE FILE"
                       TO SL-NOTE(SX)
               END-IF
               GO TO SLOT-1-EXIT
           END-IF

      *    SUB-CHECK-1 STOPS AT 18 WITHOUT A LOOK AT THE DOB
           IF SL-REL-KIND(SX) = "S" AND SL-DOB-KIND(SX) = "D"
               ADD 1 TO SELF-DOB-CNT
               MOVE 1 TO LIST-FLAG
               MOVE "REL 18 BUT THE DOB IS NOT THE PATIENT'S"
                   TO SL-NOTE(SX)
               GO TO SLOT-1-EXIT
           END-IF

           MOVE "SELF" TO SL-NOTE(SX)

           IF GAR-KIND = "D"
               ADD 1 TO SELF-GAR-CNT
           ELSE
               ADD 1 TO SELF-OK-CNT
           END-IF.

       SLOT-1-EXIT.
           EXIT.

       LIST-1.
           ADD 1 TO LIST-CNT
           MOVE SPACE TO FILEOUT01
           STRING "MRN " X-MEDREC " VISIT " R1-PATNUM " PT " R1-PATNAME
               " " R2-PATSEX " DOB " R2-DOBMM "/" R2-DOBDD "/" R2-DOBYY
               DELIMITED BY SIZE INTO FILEOUT01
           WRITE FILEOUT01

           MOVE SPACE TO FILEOUT01
           STRING "    GUAR " R1-GARNAME " " GAR-NOTE
               DELIMITED BY SIZE INTO FILEOUT01
           WRITE FILEOUT01

           PERFORM LIST-2 THRU LIST-2-EXIT
               VARYING SX FROM 1 BY 1 UNTIL SX > 4

           MOVE SPACE TO FILEOUT01
           WRITE FILEOUT01.

       LIST-1-EXIT.
           EXIT.

       LIST-2.
           IF SL-IP(SX) = SPACE
               GO TO LIST-2-EXIT
           END-IF

           MOVE SPACE TO FILEOUT01
           STRING "    INS" SX " " SL-IP(SX) " SUB " SL-NAME(SX)
               " REL " SL-REL(SX) " DOB " SL-DOB(SX) "  " SL-NOTE(SX)
               DELIMITED BY SIZE INTO FILEOUT01
           WRITE FILEOUT01.

       LIST-2-EXIT.
           EXIT.

      *    LAST NAME AND THE FIRST WORD OF THE FIRST NAME, UPPER CASE.
      *    LAST,FIRST OR LAST, FIRST; WITH NO COMMA IT IS FIRST LAST,
      *    AS RRMC006 TAKES A SUBSCRIBER
       NM-SPLIT.
           MOVE SPACE TO NM-L NM-F NM-REST NM-WORK

           IF NM-IN = SPACE
               GO TO NM-SPLIT-EXIT
           END-IF

           INSPECT NM-IN CONVERTING "abcdefghijklmnopqrstuvwxyz"
               TO "ABCDEFGHIJKLMNOPQRSTUVWXYZ"

           MOVE 1 TO NM-X.

       NM-SPLIT-1.
           IF NM-IN(NM-X:1) = SPACE
               ADD 1 TO NM-X
               GO TO NM-SPLIT-1
           END-IF

           MOVE NM-IN(NM-X:) TO NM-WORK
           UNSTRING NM-WORK DELIMITED BY "," INTO NM-L NM-REST

           IF NM-REST = SPACE
               MOVE SPACE TO NM-L
               UNSTRING NM-WORK DELIMITED BY ALL " " INTO NM-F NM-L
               GO TO NM-SPLIT-EXIT
           END-IF

           MOVE 1 TO NM-X.

       NM-SPLIT-2.
           IF NM-REST(NM-X:1) = SPACE
               ADD 1 TO NM-X
               GO TO NM-SPLIT-2
           END-IF

           MOVE NM-REST(NM-X:) TO NM-WORK
           UNSTRING NM-WORK DELIMITED BY " " INTO NM-F.

       NM-SPLIT-EXIT.
           EXIT.

       REL-CLEAR.
           MOVE 0 TO RT-CNT(RX) RT-SELF(RX) RT-DOB(RX) RT-GAR(RX).

      *    COUNT THE POLICY UNDER ITS RELATE CODE
       REL-ADD.
           MOVE 1 TO RX.

       REL-ADD-1.
           IF RX > REL-USED
               IF REL-USED = 40
                   ADD 1 TO REL-OVER-CNT
                   GO TO REL-ADD-EXIT
               END-IF
               ADD 1 TO REL-USED
               MOVE SL-REL(SX) TO RT-CODE(RX)
           END-IF

           IF RT-CODE(RX) NOT = SL-REL(SX)
               ADD 1 TO RX
               GO TO REL-ADD-1
           END-IF

           ADD 1 TO RT-CNT(RX)

           IF SL-NAME-KIND(SX) = "S"
               ADD 1 TO RT-SELF(RX)
           END-IF

           IF SL-DOB-KIND(SX) = "D"
               ADD 1 TO RT-DOB(RX)
           END-IF

           IF GAR-KIND = "D"
               ADD 1 TO RT-GAR(RX)
           END-IF.

       REL-ADD-EXIT.
           EXIT.

       P9.
           MOVE "VISITS (## RECORDS)" TO CL-TEXT
           MOVE VISIT-CNT TO CL-N
           PERFORM CNT-LINE
           MOVE "  GUARANTOR BLANK" TO CL-TEXT
           MOVE GAR-BLANK-CNT TO CL-N
           PERFORM CNT-LINE
           MOVE "  GUARANTOR IS THE PATIENT" TO CL-TEXT
           MOVE GAR-PAT-CNT TO CL-N
           PERFORM CNT-LINE
           MOVE "  GUARANTOR IS SOMEONE ELSE" TO CL-TEXT
           MOVE GAR-DIFF-CNT TO CL-N
           PERFORM CNT-LINE
           MOVE "## RECORDS WITH NO ++ RECORD, SKIPPED" TO CL-TEXT
           MOVE BAD-CNT TO CL-N
           PERFORM CNT-LINE
           MOVE "VISITS ON THE LIST" TO CL-TEXT
           MOVE LIST-CNT TO CL-N
           PERFORM CNT-LINE
           MOVE "POLICIES (SLOTS WITH A PAYER CODE)" TO CL-TEXT
           MOVE SLOT-CNT TO CL-N
           PERFORM CNT-LINE
           MOVE "SUBSCRIBER SENT AS SELF OR BLANK" TO CL-TEXT
           MOVE SELF-CNT TO CL-N
           PERFORM CNT-LINE
           MOVE "  NEED SUB NAME, GUARANTOR IS SOMEONE ELSE" TO CL-TEXT
           MOVE FLAG-GAR-CNT TO CL-N
           PERFORM CNT-LINE
           MOVE "  NEED SUB NAME, NO OTHER NAME IN THE FILE" TO CL-TEXT
           MOVE FLAG-NOGAR-CNT TO CL-N
           PERFORM CNT-LINE
           MOVE "  REL 18 BUT THE DOB IS NOT THE PATIENT'S" TO CL-TEXT
           MOVE SELF-DOB-CNT TO CL-N
           PERFORM CNT-LINE
           MOVE "  SELF, BUT THE GUARANTOR IS SOMEONE ELSE" TO CL-TEXT
           MOVE SELF-GAR-CNT TO CL-N
           PERFORM CNT-LINE
           MOVE "  SELF, GUARANTOR THE PATIENT OR BLANK" TO CL-TEXT
           MOVE SELF-OK-CNT TO CL-N
           PERFORM CNT-LINE
           MOVE "SUBSCRIBER NAMED" TO CL-TEXT
           MOVE NAMED-CNT TO CL-N
           PERFORM CNT-LINE
           MOVE "  THE PATIENT" TO CL-TEXT
           MOVE NAMED-PAT-CNT TO CL-N
           PERFORM CNT-LINE
           MOVE "  THE GUARANTOR (NOT THE PATIENT)" TO CL-TEXT
           MOVE NAMED-GAR-CNT TO CL-N
           PERFORM CNT-LINE
           MOVE "  A THIRD NAME" TO CL-TEXT
           MOVE NAMED-OTHER-CNT TO CL-N
           PERFORM CNT-LINE
           MOVE "  NOT THE PATIENT BUT REL IS 18" TO CL-TEXT
           MOVE NAMED-REL18-CNT TO CL-N
           PERFORM CNT-LINE

           MOVE SPACE TO CNTOUT01
           WRITE CNTOUT01
           MOVE "REL  POLICIES  SELF/BLANK  DOB NOT PT  GUAR ELSE"
               TO CNTOUT01
           WRITE CNTOUT01
           PERFORM REL-LINE VARYING RX FROM 1 BY 1 UNTIL RX > REL-USED

           IF REL-OVER-CNT > 0
               MOVE "POLICIES PAST THE 40TH RELATE CODE, NOT COUNTED"
                   TO CL-TEXT
               MOVE REL-OVER-CNT TO CL-N
               PERFORM CNT-LINE
           END-IF

           CLOSE FILEIN FILEOUT CNTOUT
           STOP RUN.

       CNT-LINE.
           MOVE CL-N TO CNT-ED
           MOVE SPACE TO CNTOUT01
           STRING CL-TEXT CNT-ED DELIMITED BY SIZE INTO CNTOUT01
           WRITE CNTOUT01.

       REL-LINE.
           MOVE RT-CNT(RX) TO CNT-ED
           MOVE RT-SELF(RX) TO CNT-ED2
           MOVE RT-DOB(RX) TO CNT-ED3
           MOVE RT-GAR(RX) TO CNT-ED4
           MOVE SPACE TO CNTOUT01

           IF RT-CODE(RX) = SPACE
               MOVE "--" TO RT-CODE(RX)
           END-IF

           STRING RT-CODE(RX) "    " CNT-ED "     " CNT-ED2 "     "
               CNT-ED3 "   " CNT-ED4 DELIMITED BY SIZE INTO CNTOUT01
           WRITE CNTOUT01.
