      ******************************************************************
      * IKFCOMM.CPY - SHARED COMMUNICATION AREA FOR IKFCBL00 LINTER    *
      ******************************************************************
       01  IKF-COMM-AREA.
           05  COMM-CONTROL.
               10  COMM-SRC-FILENAME     PIC X(260).
               10  COMM-COPYLIB-DIR      PIC X(260).
               10  COMM-OPT-SEQ-CHECK    PIC X(1) VALUE "Y".
               10  COMM-OPT-APOST        PIC X(1) VALUE "Y".
               10  COMM-ABORT-FLAG       PIC X(1) VALUE "N".
               10  COMM-MAX-SEVERITY     PIC 9(2) VALUE 0.
               10  COMM-CNT-W            PIC 9(4) VALUE 0.
               10  COMM-CNT-C            PIC 9(4) VALUE 0.
               10  COMM-CNT-E            PIC 9(4) VALUE 0.
               10  COMM-CNT-D            PIC 9(4) VALUE 0.
           05  COMM-SOURCE-DATA.
               10  COMM-LINE-COUNT       PIC 9(5) VALUE 0.
               10  COMM-LINE-ENTRY OCCURS 10000 TIMES
                                         INDEXED BY COMM-LINE-IDX.
                   15  SRC-LINE-NUM      PIC 9(5).
                   15  SRC-ORIG-LEN      PIC 9(3).
                   15  SRC-CARD-IMAGE    PIC X(80).
                   15  SRC-COLS REDEFINES SRC-CARD-IMAGE.
                       20  SRC-SEQ-AREA  PIC X(6).
                       20  SRC-INDICATOR PIC X(1).
                       20  SRC-AREA-A    PIC X(4).
                       20  SRC-AREA-B    PIC X(61).
                       20  SRC-ID-AREA   PIC X(8).
           05  COMM-TOKEN-DATA.
               10  COMM-TOK-COUNT        PIC 9(6) VALUE 0.
               10  COMM-TOK-ENTRY OCCURS 40000 TIMES
                                         INDEXED BY COMM-TOK-IDX.
                   15  TOK-TYPE          PIC X(2).
                   15  TOK-LINE          PIC 9(5).
                   15  TOK-COL           PIC 9(2).
                   15  TOK-AREA          PIC X(1).
                   15  TOK-LEN           PIC 9(3).
                   15  TOK-TEXT          PIC X(120).
           05  COMM-SYMBOL-DATA.
               10  COMM-SYM-COUNT        PIC 9(5) VALUE 0.
               10  COMM-SYM-ENTRY OCCURS 4000 TIMES
                                         INDEXED BY COMM-SYM-IDX.
                   15  SYM-NAME          PIC X(30).
                   15  SYM-LEVEL         PIC 9(2).
                   15  SYM-PARENT-IDX    PIC 9(5).
                   15  SYM-SECTION       PIC X(1).
                   15  SYM-CATEGORY      PIC X(1).
                   15  SYM-USAGE         PIC X(2).
                   15  SYM-BYTE-LEN      PIC 9(6).
                   15  SYM-DIGITS        PIC 9(2).
                   15  SYM-DECIMALS      PIC 9(2).
                   15  SYM-SIGNED        PIC X(1).
                   15  SYM-OCCURS-DIM    PIC 9(1).
                   15  SYM-DEF-LINE      PIC 9(5).
