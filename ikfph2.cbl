      ******************************************************************
      * PROGRAM-ID: IKFPH2                                             *
      * PURPOSE:    PHASE 2 - ENVIRONMENT & DATA DIVISION PARSER,      *
      *             PICTURE VALIDATOR, AND SYMBOL TABLE BUILDER        *
      * AUTHOR:     Ian Stanley (github.com/iandstanley)               *
      * LICENSE:    MIT License                                        *
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. IKFPH2.

       ENVIRONMENT DIVISION.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  WS-DIV-STATE.
           05  WS-CUR-DIV                PIC X(1) VALUE 'N'.
               88  IN-NO-DIV                      VALUE 'N'.
               88  IN-ID-DIV                      VALUE 'I'.
               88  IN-ENV-DIV                     VALUE 'E'.
               88  IN-DATA-DIV                    VALUE 'D'.
               88  IN-PROC-DIV                    VALUE 'P'.
           05  WS-CUR-DATA-SEC           PIC X(1) VALUE SPACE.
           05  WS-SEEN-ID                PIC X(1) VALUE 'N'.
           05  WS-SEEN-PROGID            PIC X(1) VALUE 'N'.
           05  WS-SEEN-ENV               PIC X(1) VALUE 'N'.
           05  WS-SEEN-DATA              PIC X(1) VALUE 'N'.
           05  WS-SEEN-PROC              PIC X(1) VALUE 'N'.
           05  WS-IN-FD-ENTRY            PIC X(1) VALUE 'N'.
           05  WS-FD-HAS-01              PIC X(1) VALUE 'N'.
           05  WS-FD-HAS-LABEL           PIC X(1) VALUE 'N'.

       01  WS-TOK-SCAN.
           05  WS-T-IDX                  PIC S9(6) COMP VALUE 0.
           05  WS-T-TYPE                 PIC X(2) VALUE SPACES.
           05  WS-T-AREA                 PIC X(1) VALUE SPACE.
           05  WS-T-LINE                 PIC 9(5) VALUE 0.
           05  WS-T-TEXT                 PIC X(120) VALUE SPACES.
           05  WS-T-ARR REDEFINES WS-T-TEXT.
               10  WS-T-C                PIC X(1) OCCURS 120 TIMES.
           05  WS-NEXT-TEXT              PIC X(120) VALUE SPACES.

       01  WS-LVL-STACK.
           05  WS-STK-TOP                PIC S9(4) COMP VALUE 0.
           05  WS-STK-ENTRY OCCURS 50 TIMES.
               10  STK-LVL               PIC 9(2).
               10  STK-SYM-IDX           PIC 9(5).
               10  STK-OCCURS-CNT        PIC 9(1).
               10  STK-IS-REDEF          PIC X(1).
               10  STK-HAS-PIC           PIC X(1).
           05  WS-LAST-SIB-LVL           PIC 9(2) VALUE 0.
           05  WS-LAST-SIB-IDX           PIC 9(5) VALUE 0.

       01  WS-ITEM-WORK.
           05  WS-LVL-NUM                PIC 9(2) VALUE 0.
           05  WS-ITEM-NAME              PIC X(30) VALUE SPACES.
           05  WS-ITEM-LINE              PIC 9(5) VALUE 0.
           05  WS-ITEM-AREA              PIC X(1) VALUE SPACE.
           05  WS-ITEM-CAT               PIC X(1) VALUE 'G'.
           05  WS-ITEM-USAGE             PIC X(2) VALUE 'DI'.
           05  WS-ITEM-BYTES             PIC 9(6) VALUE 0.
           05  WS-ITEM-DIGITS            PIC 9(2) VALUE 0.
           05  WS-ITEM-DECIMALS          PIC 9(2) VALUE 0.
           05  WS-ITEM-SIGNED            PIC X(1) VALUE 'N'.
           05  WS-ITEM-OCCURS            PIC 9(1) VALUE 0.
           05  WS-ITEM-HAS-PIC           PIC X(1) VALUE 'N'.
           05  WS-ITEM-HAS-VAL           PIC X(1) VALUE 'N'.
           05  WS-ITEM-HAS-REDEF         PIC X(1) VALUE 'N'.
           05  WS-REDEF-TARGET           PIC X(30) VALUE SPACES.
           05  WS-VAL-TYPE               PIC X(2) VALUE SPACES.
           05  WS-VAL-TEXT               PIC X(120) VALUE SPACES.
           05  WS-PARENT-IDX             PIC 9(5) VALUE 0.
           05  WS-CUR-SYM-IDX            PIC 9(5) VALUE 0.

       01  WS-PIC-WORK.
           05  WS-PIC-STR                PIC X(60) VALUE SPACES.
           05  WS-PIC-ARR REDEFINES WS-PIC-STR.
               10  WS-PIC-C              PIC X(1) OCCURS 60 TIMES.
           05  WS-PIC-LEN                PIC S9(4) COMP VALUE 0.
           05  WS-P-PTR                  PIC S9(4) COMP VALUE 0.
           05  WS-P-CH                   PIC X(1) VALUE SPACE.
           05  WS-P-REP                  PIC 9(5) VALUE 0.
           05  WS-P-DIGITS               PIC 9(4) VALUE 0.
           05  WS-P-DECS                 PIC 9(4) VALUE 0.
           05  WS-P-CHARS                PIC 9(4) VALUE 0.
           05  WS-P-9-CNT                PIC 9(4) VALUE 0.
           05  WS-P-X-CNT                PIC 9(4) VALUE 0.
           05  WS-P-A-CNT                PIC 9(4) VALUE 0.
           05  WS-P-Z-CNT                PIC 9(4) VALUE 0.
           05  WS-P-V-CNT                PIC 9(2) VALUE 0.
           05  WS-P-S-CNT                PIC 9(2) VALUE 0.
           05  WS-P-DOT-CNT              PIC 9(2) VALUE 0.
           05  WS-P-IN-DEC               PIC X(1) VALUE 'N'.

       01  WS-NUM-CONV.
           05  WS-NC-STR                 PIC X(10) VALUE SPACES.
           05  WS-NC-ARR REDEFINES WS-NC-STR.
               10  WS-NC-C               PIC X(1) OCCURS 10 TIMES.
           05  WS-NC-VAL                 PIC 9(6) VALUE 0.
           05  WS-NC-IS-NUM              PIC X(1) VALUE 'N'.
           05  WS-NC-I                   PIC S9(4) COMP VALUE 0.

       01  WS-DIAG-REQUEST.
           05  WS-DIAG-CODE              PIC X(8)    VALUE SPACES.
           05  WS-DIAG-SEV               PIC X(1)    VALUE SPACES.
           05  WS-DIAG-LINE              PIC 9(5)    VALUE 0.
           05  WS-DIAG-TOK1              PIC X(64)   VALUE SPACES.
           05  WS-DIAG-TOK2              PIC X(64)   VALUE SPACES.

       LINKAGE SECTION.
       COPY IKFCOMM.

       PROCEDURE DIVISION USING IKF-COMM-AREA.
       0000-PH2-MAIN.
           PERFORM 1000-INIT-PHASE-2.
           PERFORM 2000-WALK-TOKENS
               UNTIL WS-T-IDX > COMM-TOK-COUNT
                  OR IN-PROC-DIV
                  OR COMM-ABORT-FLAG = 'Y'.
           PERFORM 9000-FINALIZE-PHASE-2.
           GOBACK.

      ******************************************************************
      * 1000-INIT-PHASE-2:                                             *
      * RESETS DIVISION STATE, HIERARCHY STACK, AND SYMBOL COUNT       *
      ******************************************************************
       1000-INIT-PHASE-2.
           MOVE 'N'    TO WS-CUR-DIV
                          WS-SEEN-ID
                          WS-SEEN-PROGID
                          WS-SEEN-ENV
                          WS-SEEN-DATA
                          WS-SEEN-PROC
                          WS-IN-FD-ENTRY
                          WS-FD-HAS-01
                          WS-FD-HAS-LABEL.
           MOVE SPACE  TO WS-CUR-DATA-SEC.
           MOVE 0      TO WS-STK-TOP
                          WS-LAST-SIB-LVL
                          WS-LAST-SIB-IDX
                          COMM-SYM-COUNT.
           MOVE 1      TO WS-T-IDX.

      ******************************************************************
      * 2000-WALK-TOKENS:                                              *
      * DISPATCHES TOKENS BY CURRENT DIVISION CONTEXT                  *
      ******************************************************************
       2000-WALK-TOKENS.
           PERFORM 2050-FETCH-TOK.

           IF WS-T-TYPE = 'WD'
              AND (WS-T-TEXT = 'IDENTIFICATION'
                OR WS-T-TEXT = 'ENVIRONMENT'
                OR WS-T-TEXT = 'DATA'
                OR WS-T-TEXT = 'PROCEDURE')
               PERFORM 2100-HANDLE-DIVISION-HEADER
               GO TO 2000-WALK-EXIT.

           IF IN-NO-DIV
               MOVE 'IKF1129I'  TO WS-DIAG-CODE
               MOVE 'E'         TO WS-DIAG-SEV
               MOVE WS-T-LINE   TO WS-DIAG-LINE
               MOVE SPACES      TO WS-DIAG-TOK1 WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               MOVE 'I'         TO WS-CUR-DIV
               MOVE 'Y'         TO WS-SEEN-ID.

           IF IN-ID-DIV
               PERFORM 2200-PARSE-ID-DIV
           ELSE IF IN-ENV-DIV
               PERFORM 2300-PARSE-ENV-DIV
           ELSE IF IN-DATA-DIV
               PERFORM 2400-PARSE-DATA-DIV.

       2000-WALK-EXIT.
           EXIT.

       2050-FETCH-TOK.
           MOVE TOK-TYPE(WS-T-IDX) TO WS-T-TYPE.
           MOVE TOK-AREA(WS-T-IDX) TO WS-T-AREA.
           MOVE TOK-LINE(WS-T-IDX) TO WS-T-LINE.
           MOVE TOK-TEXT(WS-T-IDX) TO WS-T-TEXT.
           IF WS-T-IDX < COMM-TOK-COUNT
               MOVE TOK-TEXT(WS-T-IDX + 1) TO WS-NEXT-TEXT
           ELSE
               MOVE SPACES TO WS-NEXT-TEXT.

      ******************************************************************
      * 2100-HANDLE-DIVISION-HEADER:                                   *
      * CHECKS DIVISION ORDERING AND CONSUMES 'DIVISION .'             *
      ******************************************************************
       2100-HANDLE-DIVISION-HEADER.
           IF WS-T-TEXT = 'IDENTIFICATION'
               IF WS-SEEN-ID = 'Y' OR WS-SEEN-ENV = 'Y'
                  OR WS-SEEN-DATA = 'Y'
                   MOVE 'IKF1129I'  TO WS-DIAG-CODE
                   MOVE 'E'         TO WS-DIAG-SEV
                   MOVE WS-T-LINE   TO WS-DIAG-LINE
                   MOVE SPACES      TO WS-DIAG-TOK1 WS-DIAG-TOK2
                   CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               END-IF
               MOVE 'I' TO WS-CUR-DIV
               MOVE 'Y' TO WS-SEEN-ID
           ELSE IF WS-T-TEXT = 'ENVIRONMENT'
               IF WS-SEEN-DATA = 'Y' OR WS-SEEN-PROC = 'Y'
                   MOVE 'IKF1005I'  TO WS-DIAG-CODE
                   MOVE 'E'         TO WS-DIAG-SEV
                   MOVE WS-T-LINE   TO WS-DIAG-LINE
                   MOVE SPACES      TO WS-DIAG-TOK1 WS-DIAG-TOK2
                   CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               END-IF
               MOVE 'E' TO WS-CUR-DIV
               MOVE 'Y' TO WS-SEEN-ENV
           ELSE IF WS-T-TEXT = 'DATA'
               IF WS-SEEN-PROC = 'Y'
                   MOVE 'IKF1130I'  TO WS-DIAG-CODE
                   MOVE 'E'         TO WS-DIAG-SEV
                   MOVE WS-T-LINE   TO WS-DIAG-LINE
                   MOVE 'DATA'      TO WS-DIAG-TOK1
                   MOVE WS-T-TEXT   TO WS-DIAG-TOK2
                   CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               END-IF
               MOVE 'D' TO WS-CUR-DIV
               MOVE 'Y' TO WS-SEEN-DATA
           ELSE IF WS-T-TEXT = 'PROCEDURE'
               PERFORM 2150-CLOSE-OPEN-FD
               MOVE 'P' TO WS-CUR-DIV
               MOVE 'Y' TO WS-SEEN-PROC
               GO TO 2100-DIV-EXIT.

           ADD 1 TO WS-T-IDX.
           IF WS-T-IDX <= COMM-TOK-COUNT
              AND TOK-TEXT(WS-T-IDX) = 'DIVISION'
               ADD 1 TO WS-T-IDX
           ELSE
               MOVE 'IKF1095I'  TO WS-DIAG-CODE
               MOVE 'W'         TO WS-DIAG-SEV
               MOVE WS-T-LINE   TO WS-DIAG-LINE
               MOVE SPACES      TO WS-DIAG-TOK1 WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST.

           IF WS-T-IDX <= COMM-TOK-COUNT
              AND TOK-TYPE(WS-T-IDX) = 'PE'
               ADD 1 TO WS-T-IDX.

       2100-DIV-EXIT.
           EXIT.

       2150-CLOSE-OPEN-FD.
           IF WS-IN-FD-ENTRY = 'Y' AND WS-FD-HAS-01 = 'N'
               MOVE 'IKF2183I'  TO WS-DIAG-CODE
               MOVE 'E'         TO WS-DIAG-SEV
               MOVE WS-T-LINE   TO WS-DIAG-LINE
               MOVE SPACES      TO WS-DIAG-TOK1 WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST.
           MOVE 'N' TO WS-IN-FD-ENTRY.

      ******************************************************************
      * 2200-PARSE-ID-DIV: VERIFIES PROGRAM-ID PARAGRAPH               *
      ******************************************************************
       2200-PARSE-ID-DIV.
           IF WS-T-TEXT = 'PROGRAM-ID'
               IF WS-T-AREA NOT = 'A'
                   MOVE 'IKF1086I'   TO WS-DIAG-CODE
                   MOVE 'W'          TO WS-DIAG-SEV
                   MOVE WS-T-LINE    TO WS-DIAG-LINE
                   MOVE 'PROGRAM-ID' TO WS-DIAG-TOK1
                   MOVE SPACES       TO WS-DIAG-TOK2
                   CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               END-IF
               MOVE 'Y' TO WS-SEEN-PROGID.
           ADD 1 TO WS-T-IDX.

      ******************************************************************
      * 2300-PARSE-ENV-DIV: VALIDATES SELECT / ASSIGN SYSTEM-NAMES     *
      ******************************************************************
       2300-PARSE-ENV-DIV.
           IF WS-T-TEXT = 'SELECT'
               PERFORM 2310-PARSE-SELECT-SENTENCE
           ELSE
               ADD 1 TO WS-T-IDX.

       2310-PARSE-SELECT-SENTENCE.
           ADD 1 TO WS-T-IDX.
           IF WS-T-IDX <= COMM-TOK-COUNT
              AND TOK-TEXT(WS-T-IDX) = 'OPTIONAL'
               ADD 1 TO WS-T-IDX.

           IF WS-T-IDX <= COMM-TOK-COUNT
              AND TOK-TYPE(WS-T-IDX) = 'WD'
               PERFORM 2320-REGISTER-FILE-SYMBOL
               ADD 1 TO WS-T-IDX
           ELSE
               MOVE 'IKF1055I'  TO WS-DIAG-CODE
               MOVE 'E'         TO WS-DIAG-SEV
               MOVE WS-T-LINE   TO WS-DIAG-LINE
               MOVE SPACES      TO WS-DIAG-TOK1 WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST.

           IF WS-T-IDX <= COMM-TOK-COUNT
              AND TOK-TEXT(WS-T-IDX) = 'ASSIGN'
               ADD 1 TO WS-T-IDX
               IF WS-T-IDX <= COMM-TOK-COUNT
                  AND TOK-TEXT(WS-T-IDX) = 'TO'
                   ADD 1 TO WS-T-IDX
               END-IF
               IF WS-T-IDX <= COMM-TOK-COUNT
                   PERFORM 2330-CHECK-SYSTEM-NAME
                   ADD 1 TO WS-T-IDX
               END-IF
           ELSE
               MOVE 'IKF1042I'  TO WS-DIAG-CODE
               MOVE 'C'         TO WS-DIAG-SEV
               MOVE WS-T-LINE   TO WS-DIAG-LINE
               MOVE SPACES      TO WS-DIAG-TOK1 WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST.

           PERFORM 2390-SKIP-TO-PERIOD
               UNTIL WS-T-IDX > COMM-TOK-COUNT
                  OR TOK-TYPE(WS-T-IDX) = 'PE'.
           IF WS-T-IDX <= COMM-TOK-COUNT
               ADD 1 TO WS-T-IDX.

       2320-REGISTER-FILE-SYMBOL.
           IF COMM-SYM-COUNT < 4000
               ADD 1 TO COMM-SYM-COUNT
               MOVE TOK-TEXT(WS-T-IDX) TO SYM-NAME(COMM-SYM-COUNT)
               MOVE 0                  TO SYM-LEVEL(COMM-SYM-COUNT)
               MOVE 0                  TO SYM-PARENT-IDX(COMM-SYM-COUNT)
               MOVE 'F'                TO SYM-SECTION(COMM-SYM-COUNT)
               MOVE 'F'                TO SYM-CATEGORY(COMM-SYM-COUNT)
               MOVE 'DI'               TO SYM-USAGE(COMM-SYM-COUNT)
               MOVE 0                  TO SYM-BYTE-LEN(COMM-SYM-COUNT)
               MOVE 0                  TO SYM-DIGITS(COMM-SYM-COUNT)
               MOVE 0                  TO SYM-DECIMALS(COMM-SYM-COUNT)
               MOVE 'N'                TO SYM-SIGNED(COMM-SYM-COUNT)
               MOVE 0                  TO SYM-OCCURS-DIM(COMM-SYM-COUNT)
               MOVE TOK-LINE(WS-T-IDX) TO SYM-DEF-LINE(COMM-SYM-COUNT).

       2330-CHECK-SYSTEM-NAME.
           MOVE TOK-TEXT(WS-T-IDX) TO WS-T-TEXT.
           IF WS-T-C(1) = 'U' AND WS-T-C(2) = 'T' AND WS-T-C(3) = '-'
               NEXT SENTENCE
           ELSE IF WS-T-C(1) = 'D' AND WS-T-C(2) = 'A'
                AND WS-T-C(3) = '-'
               NEXT SENTENCE
           ELSE IF WS-T-C(1) = 'U' AND WS-T-C(2) = 'R'
                AND WS-T-C(3) = '-'
               NEXT SENTENCE
           ELSE
               MOVE 'IKF1132I'       TO WS-DIAG-CODE
               MOVE 'E'              TO WS-DIAG-SEV
               MOVE TOK-LINE(WS-T-IDX) TO WS-DIAG-LINE
               MOVE SPACES           TO WS-DIAG-TOK1 WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST.

       2390-SKIP-TO-PERIOD.
           ADD 1 TO WS-T-IDX.

      ******************************************************************
      * 2400-PARSE-DATA-DIV:                                           *
      * HANDLES DATA SECTIONS, FD/SD ENTRIES, AND DATA DESCRIPTIONS    *
      ******************************************************************
       2400-PARSE-DATA-DIV.
           IF WS-T-TYPE = 'WD'
              AND (WS-T-TEXT = 'FILE'
                OR WS-T-TEXT = 'WORKING-STORAGE'
                OR WS-T-TEXT = 'LINKAGE'
                OR WS-T-TEXT = 'REPORT')
              AND WS-NEXT-TEXT = 'SECTION'
               PERFORM 2410-HANDLE-DATA-SECTION
               GO TO 2400-DATA-EXIT.

           IF WS-T-TYPE = 'WD'
              AND (WS-T-TEXT = 'FD' OR WS-T-TEXT = 'SD')
               PERFORM 2420-PARSE-FD-SD-ENTRY
               GO TO 2400-DATA-EXIT.

           IF WS-T-TYPE = 'NL'
               PERFORM 2500-PARSE-DATA-DESCRIPTION
               GO TO 2400-DATA-EXIT.

           ADD 1 TO WS-T-IDX.

       2400-DATA-EXIT.
           EXIT.

       2410-HANDLE-DATA-SECTION.
           PERFORM 2150-CLOSE-OPEN-FD.
           IF WS-T-AREA NOT = 'A'
               MOVE 'IKF1086I'  TO WS-DIAG-CODE
               MOVE 'W'         TO WS-DIAG-SEV
               MOVE WS-T-LINE   TO WS-DIAG-LINE
               MOVE WS-T-TEXT   TO WS-DIAG-TOK1
               MOVE SPACES      TO WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST.

           IF WS-T-TEXT = 'FILE'
               MOVE 'F' TO WS-CUR-DATA-SEC
           ELSE IF WS-T-TEXT = 'WORKING-STORAGE'
               MOVE 'W' TO WS-CUR-DATA-SEC
           ELSE IF WS-T-TEXT = 'LINKAGE'
               MOVE 'L' TO WS-CUR-DATA-SEC
           ELSE
               MOVE 'R' TO WS-CUR-DATA-SEC.

           MOVE 0 TO WS-STK-TOP WS-LAST-SIB-LVL WS-LAST-SIB-IDX.
           ADD 2 TO WS-T-IDX.
           IF WS-T-IDX <= COMM-TOK-COUNT
              AND TOK-TYPE(WS-T-IDX) = 'PE'
               ADD 1 TO WS-T-IDX.

       2420-PARSE-FD-SD-ENTRY.
           PERFORM 2150-CLOSE-OPEN-FD.
           MOVE 'Y' TO WS-IN-FD-ENTRY.
           MOVE 'N' TO WS-FD-HAS-01.
           MOVE 'N' TO WS-FD-HAS-LABEL.
           MOVE 0   TO WS-STK-TOP WS-LAST-SIB-LVL WS-LAST-SIB-IDX.

           ADD 2 TO WS-T-IDX.
           PERFORM 2425-SCAN-FD-CLAUSES
               UNTIL WS-T-IDX > COMM-TOK-COUNT
                  OR TOK-TYPE(WS-T-IDX) = 'PE'.

           IF WS-FD-HAS-LABEL = 'N'
               MOVE 'IKF2133I'  TO WS-DIAG-CODE
               MOVE 'W'         TO WS-DIAG-SEV
               MOVE WS-T-LINE   TO WS-DIAG-LINE
               MOVE SPACES      TO WS-DIAG-TOK1 WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST.

           IF WS-T-IDX <= COMM-TOK-COUNT
              AND TOK-TYPE(WS-T-IDX) = 'PE'
               ADD 1 TO WS-T-IDX.

       2425-SCAN-FD-CLAUSES.
           IF TOK-TEXT(WS-T-IDX) = 'LABEL'
               MOVE 'Y' TO WS-FD-HAS-LABEL.
           ADD 1 TO WS-T-IDX.

      ******************************************************************
      * 2500-PARSE-DATA-DESCRIPTION:                                   *
      * PARSES LEVEL NUMBER, DATA-NAME, AND DATA CLAUSES UP TO '.'     *
      ******************************************************************
       2500-PARSE-DATA-DESCRIPTION.
           MOVE WS-T-LINE TO WS-ITEM-LINE.
           MOVE WS-T-AREA TO WS-ITEM-AREA.
           MOVE WS-T-TEXT TO WS-NC-STR.
           PERFORM 8000-PARSE-INT.

           IF WS-NC-IS-NUM = 'N' OR WS-NC-VAL > 88
              OR (WS-NC-VAL > 49 AND WS-NC-VAL NOT = 66
                  AND WS-NC-VAL NOT = 77 AND WS-NC-VAL NOT = 88)
              OR WS-NC-VAL = 0
               MOVE 'IKF1001I'   TO WS-DIAG-CODE
               MOVE 'E'          TO WS-DIAG-SEV
               MOVE WS-ITEM-LINE TO WS-DIAG-LINE
               MOVE WS-T-TEXT    TO WS-DIAG-TOK1
               MOVE SPACES       TO WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               PERFORM 2390-SKIP-TO-PERIOD
                   UNTIL WS-T-IDX > COMM-TOK-COUNT
                      OR TOK-TYPE(WS-T-IDX) = 'PE'
               IF WS-T-IDX <= COMM-TOK-COUNT
                   ADD 1 TO WS-T-IDX
               END-IF
               GO TO 2500-DESC-EXIT.

           MOVE WS-NC-VAL TO WS-LVL-NUM.
           PERFORM 2510-CHECK-LEVEL-MARGINS-AND-SEQ.

           ADD 1 TO WS-T-IDX.
           MOVE 'FILLER' TO WS-ITEM-NAME.
           IF WS-T-IDX <= COMM-TOK-COUNT
              AND TOK-TYPE(WS-T-IDX) = 'WD'
              AND TOK-TEXT(WS-T-IDX) NOT = 'PIC'
              AND TOK-TEXT(WS-T-IDX) NOT = 'PICTURE'
              AND TOK-TEXT(WS-T-IDX) NOT = 'REDEFINES'
              AND TOK-TEXT(WS-T-IDX) NOT = 'OCCURS'
              AND TOK-TEXT(WS-T-IDX) NOT = 'USAGE'
              AND TOK-TEXT(WS-T-IDX) NOT = 'COMP'
              AND TOK-TEXT(WS-T-IDX) NOT = 'COMPUTATIONAL'
              AND TOK-TEXT(WS-T-IDX) NOT = 'COMP-3'
              AND TOK-TEXT(WS-T-IDX) NOT = 'VALUE'
              AND TOK-TEXT(WS-T-IDX) NOT = 'VALUES'
               MOVE TOK-TEXT(WS-T-IDX) TO WS-ITEM-NAME
               ADD 1 TO WS-T-IDX.

           PERFORM 2520-INIT-ITEM-ATTRS.
           PERFORM 2530-PARSE-ITEM-CLAUSES
               UNTIL WS-T-IDX > COMM-TOK-COUNT
                  OR TOK-TYPE(WS-T-IDX) = 'PE'.

           IF WS-T-IDX <= COMM-TOK-COUNT
              AND TOK-TYPE(WS-T-IDX) = 'PE'
               ADD 1 TO WS-T-IDX.

           PERFORM 2600-VALIDATE-AND-STORE-ITEM.

       2500-DESC-EXIT.
           EXIT.

       2510-CHECK-LEVEL-MARGINS-AND-SEQ.
           IF WS-LVL-NUM = 01 OR WS-LVL-NUM = 77
               IF WS-ITEM-AREA NOT = 'A'
                   MOVE 'IKF1086I'   TO WS-DIAG-CODE
                   MOVE 'W'          TO WS-DIAG-SEV
                   MOVE WS-ITEM-LINE TO WS-DIAG-LINE
                   MOVE WS-T-TEXT    TO WS-DIAG-TOK1
                   MOVE SPACES       TO WS-DIAG-TOK2
                   CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               END-IF
           ELSE
               IF WS-ITEM-AREA = 'A'
                   MOVE 'IKF1087I'   TO WS-DIAG-CODE
                   MOVE 'W'          TO WS-DIAG-SEV
                   MOVE WS-ITEM-LINE TO WS-DIAG-LINE
                   MOVE WS-T-TEXT    TO WS-DIAG-TOK1
                   MOVE SPACES       TO WS-DIAG-TOK2
                   CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               END-IF.

           IF WS-LVL-NUM = 01 AND WS-IN-FD-ENTRY = 'Y'
               MOVE 'Y' TO WS-FD-HAS-01.

           IF WS-LVL-NUM = 77 AND WS-CUR-DATA-SEC = 'F'
               MOVE 'IKF2030I'   TO WS-DIAG-CODE
               MOVE 'W'          TO WS-DIAG-SEV
               MOVE WS-ITEM-LINE TO WS-DIAG-LINE
               MOVE SPACES       TO WS-DIAG-TOK1 WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               MOVE 01 TO WS-LVL-NUM.

           IF WS-LVL-NUM = 88 AND COMM-SYM-COUNT = 0
               MOVE 'IKF2031I'   TO WS-DIAG-CODE
               MOVE 'E'          TO WS-DIAG-SEV
               MOVE WS-ITEM-LINE TO WS-DIAG-LINE
               MOVE SPACES       TO WS-DIAG-TOK1 WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               MOVE 01 TO WS-LVL-NUM.

           IF WS-STK-TOP = 0 AND WS-LVL-NUM NOT = 01
              AND WS-LVL-NUM NOT = 77 AND WS-LVL-NUM NOT = 88
               MOVE 'IKF2029I'   TO WS-DIAG-CODE
               MOVE 'W'          TO WS-DIAG-SEV
               MOVE WS-ITEM-LINE TO WS-DIAG-LINE
               MOVE SPACES       TO WS-DIAG-TOK1 WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               MOVE 01 TO WS-LVL-NUM.

       2520-INIT-ITEM-ATTRS.
           MOVE 'G'    TO WS-ITEM-CAT.
           MOVE 'DI'   TO WS-ITEM-USAGE.
           MOVE 0      TO WS-ITEM-BYTES
                          WS-ITEM-DIGITS
                          WS-ITEM-DECIMALS
                          WS-ITEM-OCCURS.
           MOVE 'N'    TO WS-ITEM-SIGNED
                          WS-ITEM-HAS-PIC
                          WS-ITEM-HAS-VAL
                          WS-ITEM-HAS-REDEF.
           MOVE SPACES TO WS-REDEF-TARGET
                          WS-VAL-TYPE
                          WS-VAL-TEXT
                          WS-PIC-STR.

      ******************************************************************
      * 2530-PARSE-ITEM-CLAUSES:                                       *
      * SCANS PIC, USAGE, REDEFINES, OCCURS, RENAMES, AND VALUE        *
      ******************************************************************
       2530-PARSE-ITEM-CLAUSES.
           MOVE TOK-TEXT(WS-T-IDX) TO WS-T-TEXT.

           IF WS-T-TEXT = 'PIC' OR WS-T-TEXT = 'PICTURE'
               PERFORM 2540-PARSE-PIC-CLAUSE
           ELSE IF WS-T-TEXT = 'REDEFINES'
               MOVE 'Y' TO WS-ITEM-HAS-REDEF
               ADD 1 TO WS-T-IDX
               IF WS-T-IDX <= COMM-TOK-COUNT
                   MOVE TOK-TEXT(WS-T-IDX) TO WS-REDEF-TARGET
                   ADD 1 TO WS-T-IDX
               END-IF
           ELSE IF WS-T-TEXT = 'OCCURS'
               PERFORM 2550-PARSE-OCCURS-CLAUSE
           ELSE IF WS-T-TEXT = 'USAGE'
               ADD 1 TO WS-T-IDX
               IF WS-T-IDX <= COMM-TOK-COUNT
                  AND TOK-TEXT(WS-T-IDX) = 'IS'
                   ADD 1 TO WS-T-IDX
               END-IF
               IF WS-T-IDX <= COMM-TOK-COUNT
                   PERFORM 2560-SET-USAGE
                   ADD 1 TO WS-T-IDX
               END-IF
           ELSE IF WS-T-TEXT = 'COMP' OR WS-T-TEXT = 'COMPUTATIONAL'
                OR WS-T-TEXT = 'COMP-1' OR WS-T-TEXT = 'COMPUTATIONAL-1'
                OR WS-T-TEXT = 'COMP-2' OR WS-T-TEXT = 'COMPUTATIONAL-2'
                OR WS-T-TEXT = 'COMP-3' OR WS-T-TEXT = 'COMPUTATIONAL-3'
                OR WS-T-TEXT = 'INDEX'
               PERFORM 2560-SET-USAGE
               ADD 1 TO WS-T-IDX
           ELSE IF WS-T-TEXT = 'VALUE' OR WS-T-TEXT = 'VALUES'
               PERFORM 2570-PARSE-VALUE-CLAUSE
           ELSE IF WS-T-TEXT = 'JUST' OR WS-T-TEXT = 'JUSTIFIED'
               IF WS-LVL-NUM = 01 OR WS-ITEM-CAT = 'G'
                   MOVE 'IKF2036I'   TO WS-DIAG-CODE
                   MOVE 'W'          TO WS-DIAG-SEV
                   MOVE WS-ITEM-LINE TO WS-DIAG-LINE
                   MOVE SPACES       TO WS-DIAG-TOK1 WS-DIAG-TOK2
                   CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               END-IF
               ADD 1 TO WS-T-IDX
           ELSE IF WS-T-TEXT = 'BLANK'
               IF WS-ITEM-CAT = 'G'
                   MOVE 'IKF2035I'   TO WS-DIAG-CODE
                   MOVE 'W'          TO WS-DIAG-SEV
                   MOVE WS-ITEM-LINE TO WS-DIAG-LINE
                   MOVE SPACES       TO WS-DIAG-TOK1 WS-DIAG-TOK2
                   CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               END-IF
               ADD 1 TO WS-T-IDX
           ELSE
               ADD 1 TO WS-T-IDX.

       2540-PARSE-PIC-CLAUSE.
           MOVE 'Y' TO WS-ITEM-HAS-PIC.
           ADD 1 TO WS-T-IDX.
           IF WS-T-IDX <= COMM-TOK-COUNT
              AND TOK-TEXT(WS-T-IDX) = 'IS'
               ADD 1 TO WS-T-IDX.

           MOVE SPACES TO WS-PIC-STR.
           MOVE 0      TO WS-PIC-LEN.
           PERFORM 2542-STITCH-PIC-TOKENS
               UNTIL WS-T-IDX > COMM-TOK-COUNT
                  OR TOK-TYPE(WS-T-IDX) = 'PE'
                  OR TOK-TEXT(WS-T-IDX) = 'VALUE'
                  OR TOK-TEXT(WS-T-IDX) = 'VALUES'
                  OR TOK-TEXT(WS-T-IDX) = 'USAGE'
                  OR TOK-TEXT(WS-T-IDX) = 'COMP'
                  OR TOK-TEXT(WS-T-IDX) = 'COMP-3'
                  OR TOK-TEXT(WS-T-IDX) = 'OCCURS'
                  OR TOK-TEXT(WS-T-IDX) = 'BLANK'
                  OR TOK-TEXT(WS-T-IDX) = 'JUST'
                  OR TOK-TEXT(WS-T-IDX) = 'JUSTIFIED'
                  OR TOK-TEXT(WS-T-IDX) = 'SYNC'
                  OR TOK-TEXT(WS-T-IDX) = 'SYNCHRONIZED'.

           IF WS-PIC-LEN > 30
               MOVE 'IKF1085I'   TO WS-DIAG-CODE
               MOVE 'W'          TO WS-DIAG-SEV
               MOVE WS-ITEM-LINE TO WS-DIAG-LINE
               MOVE SPACES       TO WS-DIAG-TOK1 WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST.

           PERFORM 3000-VALIDATE-PICTURE-STRING.

       2542-STITCH-PIC-TOKENS.
           MOVE TOK-TEXT(WS-T-IDX) TO WS-T-TEXT.
           PERFORM 2544-APPEND-PIC-CHARS
               VARYING WS-NC-I FROM 1 BY 1
               UNTIL WS-NC-I > TOK-LEN(WS-T-IDX)
                  OR WS-PIC-LEN >= 60.
           ADD 1 TO WS-T-IDX.

       2544-APPEND-PIC-CHARS.
           ADD 1 TO WS-PIC-LEN.
           MOVE WS-T-C(WS-NC-I) TO WS-PIC-C(WS-PIC-LEN).

       2550-PARSE-OCCURS-CLAUSE.
           IF WS-LVL-NUM = 01 OR WS-LVL-NUM = 77
               MOVE 'IKF2043I'   TO WS-DIAG-CODE
               MOVE 'W'          TO WS-DIAG-SEV
               MOVE WS-ITEM-LINE TO WS-DIAG-LINE
               MOVE SPACES       TO WS-DIAG-TOK1 WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
           ELSE
               MOVE 1 TO WS-ITEM-OCCURS.

           ADD 1 TO WS-T-IDX.
           IF WS-T-IDX <= COMM-TOK-COUNT
              AND TOK-TYPE(WS-T-IDX) = 'NL'
               MOVE TOK-TEXT(WS-T-IDX) TO WS-NC-STR
               PERFORM 8000-PARSE-INT
               IF WS-NC-IS-NUM = 'Y' AND WS-NC-VAL = 0
                   MOVE 'IKF2224I'   TO WS-DIAG-CODE
                   MOVE 'W'          TO WS-DIAG-SEV
                   MOVE WS-ITEM-LINE TO WS-DIAG-LINE
                   MOVE SPACES       TO WS-DIAG-TOK1 WS-DIAG-TOK2
                   CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               END-IF
               ADD 1 TO WS-T-IDX.

       2560-SET-USAGE.
           MOVE TOK-TEXT(WS-T-IDX) TO WS-T-TEXT.
           IF WS-T-TEXT = 'COMP' OR WS-T-TEXT = 'COMPUTATIONAL'
               MOVE 'CO' TO WS-ITEM-USAGE
           ELSE IF WS-T-TEXT = 'COMP-1' OR WS-T-TEXT = 'COMPUTATIONAL-1'
               MOVE 'C1' TO WS-ITEM-USAGE
               MOVE 'N'  TO WS-ITEM-CAT
               MOVE 4    TO WS-ITEM-BYTES
           ELSE IF WS-T-TEXT = 'COMP-2' OR WS-T-TEXT = 'COMPUTATIONAL-2'
               MOVE 'C2' TO WS-ITEM-USAGE
               MOVE 'N'  TO WS-ITEM-CAT
               MOVE 8    TO WS-ITEM-BYTES
           ELSE IF WS-T-TEXT = 'COMP-3' OR WS-T-TEXT = 'COMPUTATIONAL-3'
               MOVE 'C3' TO WS-ITEM-USAGE
           ELSE IF WS-T-TEXT = 'INDEX'
               MOVE 'IX' TO WS-ITEM-USAGE
               MOVE 'I'  TO WS-ITEM-CAT
               MOVE 4    TO WS-ITEM-BYTES
           ELSE
               MOVE 'DI' TO WS-ITEM-USAGE.

       2570-PARSE-VALUE-CLAUSE.
           MOVE 'Y' TO WS-ITEM-HAS-VAL.
           ADD 1 TO WS-T-IDX.
           IF WS-T-IDX <= COMM-TOK-COUNT
              AND (TOK-TEXT(WS-T-IDX) = 'IS'
                OR TOK-TEXT(WS-T-IDX) = 'ARE')
               ADD 1 TO WS-T-IDX.

           IF WS-T-IDX <= COMM-TOK-COUNT
               MOVE TOK-TYPE(WS-T-IDX) TO WS-VAL-TYPE
               MOVE TOK-TEXT(WS-T-IDX) TO WS-VAL-TEXT
               ADD 1 TO WS-T-IDX.

      ******************************************************************
      * 2600-VALIDATE-AND-STORE-ITEM:                                  *
      * CHECKS HIERARCHY, REDEFINES, VALUE RULES, AND STORES SYMBOL    *
      ******************************************************************
       2600-VALIDATE-AND-STORE-ITEM.
           PERFORM 2610-UPDATE-HIERARCHY-STACK.

           IF WS-ITEM-HAS-REDEF = 'Y'
               PERFORM 2620-CHECK-REDEFINES-RULES.

           IF WS-ITEM-HAS-VAL = 'Y'
               PERFORM 2630-CHECK-VALUE-RULES.

           IF WS-ITEM-USAGE = 'C1' OR WS-ITEM-USAGE = 'C2'
               IF WS-ITEM-HAS-PIC = 'Y'
                   MOVE 'IKF2113I'   TO WS-DIAG-CODE
                   MOVE 'W'          TO WS-DIAG-SEV
                   MOVE WS-ITEM-LINE TO WS-DIAG-LINE
                   MOVE SPACES       TO WS-DIAG-TOK1 WS-DIAG-TOK2
                   CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST.

           IF WS-ITEM-USAGE = 'IX' AND WS-ITEM-HAS-PIC = 'Y'
               MOVE 'IKF2114I'   TO WS-DIAG-CODE
               MOVE 'W'          TO WS-DIAG-SEV
               MOVE WS-ITEM-LINE TO WS-DIAG-LINE
               MOVE SPACES       TO WS-DIAG-TOK1 WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST.

           IF COMM-SYM-COUNT < 4000
               ADD 1 TO COMM-SYM-COUNT
               MOVE COMM-SYM-COUNT     TO WS-CUR-SYM-IDX
               MOVE WS-ITEM-NAME       TO SYM-NAME(WS-CUR-SYM-IDX)
               MOVE WS-LVL-NUM         TO SYM-LEVEL(WS-CUR-SYM-IDX)
               MOVE WS-PARENT-IDX      TO SYM-PARENT-IDX(WS-CUR-SYM-IDX)
               MOVE WS-CUR-DATA-SEC    TO SYM-SECTION(WS-CUR-SYM-IDX)
               MOVE WS-ITEM-CAT        TO SYM-CATEGORY(WS-CUR-SYM-IDX)
               MOVE WS-ITEM-USAGE      TO SYM-USAGE(WS-CUR-SYM-IDX)
               MOVE WS-ITEM-BYTES      TO SYM-BYTE-LEN(WS-CUR-SYM-IDX)
               MOVE WS-ITEM-DIGITS     TO SYM-DIGITS(WS-CUR-SYM-IDX)
               MOVE WS-ITEM-DECIMALS   TO SYM-DECIMALS(WS-CUR-SYM-IDX)
               MOVE WS-ITEM-SIGNED     TO SYM-SIGNED(WS-CUR-SYM-IDX)
               MOVE WS-ITEM-OCCURS     TO SYM-OCCURS-DIM(WS-CUR-SYM-IDX)
               MOVE WS-ITEM-LINE       TO SYM-DEF-LINE(WS-CUR-SYM-IDX)
               PERFORM 2650-PUSH-STACK-ENTRY.

       2610-UPDATE-HIERARCHY-STACK.
           MOVE 0 TO WS-PARENT-IDX.
           IF WS-LVL-NUM = 01 OR WS-LVL-NUM = 77
               MOVE 0 TO WS-STK-TOP
           ELSE IF WS-LVL-NUM = 88
               IF WS-STK-TOP > 0
                   MOVE STK-SYM-IDX(WS-STK-TOP) TO WS-PARENT-IDX
               END-IF
           ELSE
               PERFORM 2615-POP-HIGHER-LEVELS
                   UNTIL WS-STK-TOP = 0
                      OR STK-LVL(WS-STK-TOP) < WS-LVL-NUM
               IF WS-STK-TOP > 0
                   MOVE STK-SYM-IDX(WS-STK-TOP) TO WS-PARENT-IDX
                   IF STK-HAS-PIC(WS-STK-TOP) = 'Y'
                       MOVE 'IKF2225I'   TO WS-DIAG-CODE
                       MOVE 'E'          TO WS-DIAG-SEV
                       MOVE WS-ITEM-LINE TO WS-DIAG-LINE
                       MOVE SPACES       TO WS-DIAG-TOK1 WS-DIAG-TOK2
                       CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
                   END-IF
               END-IF.

       2615-POP-HIGHER-LEVELS.
           MOVE STK-LVL(WS-STK-TOP)     TO WS-LAST-SIB-LVL.
           MOVE STK-SYM-IDX(WS-STK-TOP) TO WS-LAST-SIB-IDX.
           SUBTRACT 1 FROM WS-STK-TOP.

       2620-CHECK-REDEFINES-RULES.
           IF WS-LAST-SIB-IDX = 0
              OR WS-LAST-SIB-LVL NOT = WS-LVL-NUM
              OR SYM-NAME(WS-LAST-SIB-IDX) NOT = WS-REDEF-TARGET
               MOVE 'IKF2122I'   TO WS-DIAG-CODE
               MOVE 'W'          TO WS-DIAG-SEV
               MOVE WS-ITEM-LINE TO WS-DIAG-LINE
               MOVE SPACES       TO WS-DIAG-TOK1 WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST.

       2630-CHECK-VALUE-RULES.
           IF WS-LVL-NUM NOT = 88
              AND (WS-CUR-DATA-SEC = 'F' OR WS-CUR-DATA-SEC = 'L')
               MOVE 'IKF2125I'   TO WS-DIAG-CODE
               MOVE 'W'          TO WS-DIAG-SEV
               MOVE WS-ITEM-LINE TO WS-DIAG-LINE
               MOVE SPACES       TO WS-DIAG-TOK1 WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST.

           IF WS-ITEM-OCCURS > 0
               MOVE 'IKF2149I'   TO WS-DIAG-CODE
               MOVE 'W'          TO WS-DIAG-SEV
               MOVE WS-ITEM-LINE TO WS-DIAG-LINE
               MOVE SPACES       TO WS-DIAG-TOK1 WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST.

           IF WS-ITEM-HAS-REDEF = 'Y'
               MOVE 'IKF2119I'   TO WS-DIAG-CODE
               MOVE 'W'          TO WS-DIAG-SEV
               MOVE WS-ITEM-LINE TO WS-DIAG-LINE
               MOVE SPACES       TO WS-DIAG-TOK1 WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST.

           IF WS-ITEM-CAT = 'N' AND WS-VAL-TYPE = 'AL'
               MOVE 'IKF2129I'   TO WS-DIAG-CODE
               MOVE 'W'          TO WS-DIAG-SEV
               MOVE WS-ITEM-LINE TO WS-DIAG-LINE
               MOVE SPACES       TO WS-DIAG-TOK1 WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST.

           IF (WS-ITEM-CAT = 'A' OR WS-ITEM-CAT = 'X')
              AND WS-VAL-TYPE = 'NL'
               MOVE 'IKF2128I'   TO WS-DIAG-CODE
               MOVE 'W'          TO WS-DIAG-SEV
               MOVE WS-ITEM-LINE TO WS-DIAG-LINE
               MOVE SPACES       TO WS-DIAG-TOK1 WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST.

       2650-PUSH-STACK-ENTRY.
           IF WS-LVL-NUM NOT = 88 AND WS-STK-TOP < 50
               ADD 1 TO WS-STK-TOP
               MOVE WS-LVL-NUM       TO STK-LVL(WS-STK-TOP)
               MOVE WS-CUR-SYM-IDX   TO STK-SYM-IDX(WS-STK-TOP)
               MOVE WS-ITEM-OCCURS   TO STK-OCCURS-CNT(WS-STK-TOP)
               MOVE WS-ITEM-HAS-REDEF TO STK-IS-REDEF(WS-STK-TOP)
               MOVE WS-ITEM-HAS-PIC  TO STK-HAS-PIC(WS-STK-TOP)
               IF WS-STK-TOP > 1
                   ADD STK-OCCURS-CNT(WS-STK-TOP - 1)
                    TO STK-OCCURS-CNT(WS-STK-TOP)
                   MOVE STK-OCCURS-CNT(WS-STK-TOP)
                     TO SYM-OCCURS-DIM(WS-CUR-SYM-IDX)
                   IF STK-OCCURS-CNT(WS-STK-TOP) > 3
                       MOVE 'IKF2042I'   TO WS-DIAG-CODE
                       MOVE 'W'          TO WS-DIAG-SEV
                       MOVE WS-ITEM-LINE TO WS-DIAG-LINE
                       MOVE SPACES       TO WS-DIAG-TOK1 WS-DIAG-TOK2
                       CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
                   END-IF
               END-IF.

      ******************************************************************
      * 3000-VALIDATE-PICTURE-STRING:                                  *
      * EXPANDS REPEAT FACTORS, CHECKS COBOL-68 PICTURE RULES, AND     *
      * COMPUTES ITEM CATEGORY, DIGITS, DECIMALS, AND BYTE LENGTH      *
      ******************************************************************
       3000-VALIDATE-PICTURE-STRING.
           MOVE 0   TO WS-P-DIGITS WS-P-DECS WS-P-CHARS
                       WS-P-9-CNT WS-P-X-CNT WS-P-A-CNT
                       WS-P-Z-CNT WS-P-V-CNT WS-P-S-CNT
                       WS-P-DOT-CNT.
           MOVE 'N' TO WS-P-IN-DEC WS-ITEM-SIGNED.
           MOVE 1   TO WS-P-PTR.

           PERFORM 3100-SCAN-PIC-CHAR
               UNTIL WS-P-PTR > WS-PIC-LEN.

           IF WS-P-V-CNT > 1 OR WS-P-S-CNT > 1
               MOVE 'IKF2144I'   TO WS-DIAG-CODE
               MOVE 'W'          TO WS-DIAG-SEV
               MOVE WS-ITEM-LINE TO WS-DIAG-LINE
               MOVE SPACES       TO WS-DIAG-TOK1 WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST.

           IF WS-P-DOT-CNT > 1
               MOVE 'IKF2096I'   TO WS-DIAG-CODE
               MOVE 'E'          TO WS-DIAG-SEV
               MOVE WS-ITEM-LINE TO WS-DIAG-LINE
               MOVE SPACES       TO WS-DIAG-TOK1 WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST.

           PERFORM 3200-CLASSIFY-PIC-ITEM.

       3100-SCAN-PIC-CHAR.
           MOVE WS-PIC-C(WS-P-PTR) TO WS-P-CH.
           MOVE 1 TO WS-P-REP.
           ADD 1 TO WS-P-PTR.

           IF WS-P-PTR <= WS-PIC-LEN AND WS-PIC-C(WS-P-PTR) = '('
               PERFORM 3150-READ-PIC-REPEAT.

           IF WS-P-CH = '9'
               ADD WS-P-REP TO WS-P-9-CNT WS-P-DIGITS WS-P-CHARS
               IF WS-P-IN-DEC = 'Y'
                   ADD WS-P-REP TO WS-P-DECS
               END-IF
           ELSE IF WS-P-CH = 'X'
               ADD WS-P-REP TO WS-P-X-CNT WS-P-CHARS
           ELSE IF WS-P-CH = 'A'
               ADD WS-P-REP TO WS-P-A-CNT WS-P-CHARS
           ELSE IF WS-P-CH = 'Z' OR WS-P-CH = '*'
               ADD WS-P-REP TO WS-P-Z-CNT WS-P-DIGITS WS-P-CHARS
           ELSE IF WS-P-CH = 'V'
               ADD 1 TO WS-P-V-CNT
               MOVE 'Y' TO WS-P-IN-DEC
           ELSE IF WS-P-CH = 'S'
               ADD 1 TO WS-P-S-CNT
               MOVE 'Y' TO WS-ITEM-SIGNED
           ELSE IF WS-P-CH = '.'
               ADD 1 TO WS-P-DOT-CNT
               ADD 1 TO WS-P-CHARS
               MOVE 'Y' TO WS-P-IN-DEC
           ELSE IF WS-P-CH = ',' OR WS-P-CH = '$' OR WS-P-CH = '+'
                OR WS-P-CH = '-' OR WS-P-CH = 'B' OR WS-P-CH = '0'
                OR WS-P-CH = '/'
               ADD WS-P-REP TO WS-P-CHARS
           ELSE
               MOVE 'IKF2039I'   TO WS-DIAG-CODE
               MOVE 'E'          TO WS-DIAG-SEV
               MOVE WS-ITEM-LINE TO WS-DIAG-LINE
               MOVE SPACES       TO WS-DIAG-TOK1 WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST.

       3150-READ-PIC-REPEAT.
           ADD 1 TO WS-P-PTR.
           MOVE SPACES TO WS-NC-STR.
           MOVE 0      TO WS-NC-I.
           PERFORM 3155-COPY-REP-DIGITS
               UNTIL WS-P-PTR > WS-PIC-LEN
                  OR WS-PIC-C(WS-P-PTR) = ')'.
           IF WS-P-PTR <= WS-PIC-LEN
               ADD 1 TO WS-P-PTR.
           PERFORM 8000-PARSE-INT.
           IF WS-NC-IS-NUM = 'Y'
               IF WS-NC-VAL = 0
                   MOVE 'IKF2186I'   TO WS-DIAG-CODE
                   MOVE 'W'          TO WS-DIAG-SEV
                   MOVE WS-ITEM-LINE TO WS-DIAG-LINE
                   MOVE SPACES       TO WS-DIAG-TOK1 WS-DIAG-TOK2
                   CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
                   MOVE 1 TO WS-P-REP
               ELSE
                   MOVE WS-NC-VAL TO WS-P-REP
               END-IF.

       3155-COPY-REP-DIGITS.
           IF WS-NC-I < 10
               ADD 1 TO WS-NC-I
               MOVE WS-PIC-C(WS-P-PTR) TO WS-NC-C(WS-NC-I).
           ADD 1 TO WS-P-PTR.

       3200-CLASSIFY-PIC-ITEM.
           IF WS-P-DIGITS > 18
               MOVE 'IKF2075I'   TO WS-DIAG-CODE
               MOVE 'E'          TO WS-DIAG-SEV
               MOVE WS-ITEM-LINE TO WS-DIAG-LINE
               MOVE SPACES       TO WS-DIAG-TOK1 WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               MOVE 18 TO WS-P-DIGITS.

           MOVE WS-P-DIGITS TO WS-ITEM-DIGITS.
           MOVE WS-P-DECS   TO WS-ITEM-DECIMALS.

           IF WS-P-X-CNT > 0
               MOVE 'X' TO WS-ITEM-CAT
               MOVE WS-P-CHARS TO WS-ITEM-BYTES
           ELSE IF WS-P-A-CNT > 0 AND WS-P-9-CNT = 0
               MOVE 'A' TO WS-ITEM-CAT
               MOVE WS-P-CHARS TO WS-ITEM-BYTES
           ELSE IF WS-P-Z-CNT > 0 OR WS-P-DOT-CNT > 0
               MOVE 'E' TO WS-ITEM-CAT
               MOVE WS-P-CHARS TO WS-ITEM-BYTES
           ELSE
               MOVE 'N' TO WS-ITEM-CAT
               PERFORM 3250-CALC-NUMERIC-BYTES.

       3250-CALC-NUMERIC-BYTES.
           IF WS-ITEM-USAGE = 'C3'
               COMPUTE WS-ITEM-BYTES = (WS-ITEM-DIGITS + 2) / 2
           ELSE IF WS-ITEM-USAGE = 'CO'
               IF WS-ITEM-DIGITS <= 4
                   MOVE 2 TO WS-ITEM-BYTES
               ELSE IF WS-ITEM-DIGITS <= 9
                   MOVE 4 TO WS-ITEM-BYTES
               ELSE
                   MOVE 8 TO WS-ITEM-BYTES
               END-IF
           ELSE
               MOVE WS-ITEM-DIGITS TO WS-ITEM-BYTES.

      ******************************************************************
      * 8000-PARSE-INT: PARSES UNSIGNED INTEGER FROM WS-NC-STR         *
      ******************************************************************
       8000-PARSE-INT.
           MOVE 0   TO WS-NC-VAL.
           MOVE 'N' TO WS-NC-IS-NUM.
           PERFORM 8010-INT-STEP VARYING WS-NC-I FROM 1 BY 1
               UNTIL WS-NC-I > 10.

       8010-INT-STEP.
           IF WS-NC-C(WS-NC-I) >= '0' AND WS-NC-C(WS-NC-I) <= '9'
               MOVE 'Y' TO WS-NC-IS-NUM
               COMPUTE WS-NC-VAL = (WS-NC-VAL * 10)
                   + (FUNCTION ORD(WS-NC-C(WS-NC-I))
                   - FUNCTION ORD('0')).

      ******************************************************************
      * 9000-FINALIZE-PHASE-2:                                         *
      * VERIFIES MANDATORY HEADERS WERE PRESENT                        *
      ******************************************************************
       9000-FINALIZE-PHASE-2.
           IF WS-SEEN-PROGID = 'N'
               MOVE 'IKF1097I'  TO WS-DIAG-CODE
               MOVE 'E'         TO WS-DIAG-SEV
               MOVE 1           TO WS-DIAG-LINE
               MOVE SPACES      TO WS-DIAG-TOK1 WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST.

           IF WS-SEEN-ENV = 'N'
               MOVE 'IKF1128I'  TO WS-DIAG-CODE
               MOVE 'E'         TO WS-DIAG-SEV
               MOVE 1           TO WS-DIAG-LINE
               MOVE 'NONE'      TO WS-DIAG-TOK1
               MOVE SPACES      TO WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST.
