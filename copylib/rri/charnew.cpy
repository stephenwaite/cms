       01  CHARNEW01.
           02 CHARNEW-KEY.
             03 CD-KEY8 PIC X(8).
             03 CD-KEY3 PIC XXX.
           02 CD-PATID PIC X(8).
           02 CD-CLAIM PIC X(6).
           02 CD-SERVICE PIC X.
           02 CD-DIAG PIC X(7).
           02 CD-PROC.
             03 CD-PROC0 PIC X(4).
             03 CD-PROC1.
               04 CD-CPT PIC X(5).
               04 CD-MOD PIC X(2).
           02 CD-MOD2 PIC XX.
           02 CD-MOD3 PIC XX.
           02 CD-MOD4 PIC XX.
           02 CD-AMOUNT PIC S9(4)V99.
           02 CD-DOCR PIC X(3).
           02 CD-DOCP PIC X(2).
           02 CD-PAYCODE PIC XXX.
           02 CD-REC-STAT PIC X.
           02 CD-WORK PIC XX.
           02 CD-DAT1 PIC X(8).
           02 CD-RESULT PIC X.
           02 CD-ACT PIC X.
           02 CD-SORCREF PIC X.
           02 CD-COLLT PIC X.
           02 CD-AUTH PIC X.
           02 CD-PAPER PIC X.
           02 CD-PLACE PIC X.
           02 CD-NAME PIC X(24).
           02 CD-EPSDT PIC X.
           02 CD-DATE-T PIC 9(8).
           02 CD-DATE-E PIC X(8).
           02 CD-ORDER PIC X(6).
           02 CD-DX2 PIC X(7).
           02 CD-DX3 PIC X(7).
           02 CD-DATE-A PIC X(8).
           02 CD-ACC-TYPE PIC X.
           02 CD-DATE-M PIC X(8).
           02 CD-ASSIGN PIC X.
           02 CD-NEIC-ASSIGN PIC X.
           02 CD-DX4 PIC X(7).
           02 CD-QP1 PIC XX.
           02 CD-QP2 PIC XX.
           02 CD-QP3 PIC XX.
      *    what the nightly reading of the report suggests for
      *    CD-QP1..3 (rri-measure-suggest): the answer digit and
      *    H, M or L for how sure; spaces when there is none
           02 CD-QS1 PIC XX.
           02 CD-QS2 PIC XX.
           02 CD-QS3 PIC XX.
      *    set when the diagnosis was read from the report without a
      *    coder (rri-dx-autocode). first byte: A coded from the
      *    report, K a coder reviewed it and kept it, C a coder
      *    reviewed it and changed it, U a coder sent it back to
      *    xxx003c to be coded there; spaces on any other charge.
      *    not on charfile: rrr254 does not carry it on
           02 CD-AUTO PIC XX.
           02 CD-CLINICAL PIC X(40).
           02 CD-ADMIT-DIAG PIC X(23).
           02 CD-VISITNO PIC X(7).
