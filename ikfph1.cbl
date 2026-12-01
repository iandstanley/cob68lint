      ******************************************************************
      * PROGRAM-ID: IKFPH1                                             *
      * PURPOSE:    PHASE 1 - FIXED-FORMAT LEXER, MARGINS, SEQUENCE,   *
      *             CONTINUATION, AND TOKENIZER (IKF1xxxI)             *
      * AUTHOR:     Ian Stanley (github.com/iandstanley)               *
      * LICENSE:    MIT License                                        *
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. IKFPH1.

       ENVIRONMENT DIVISION.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  WS-CARD-WORK.
           05  WS-CARD-IMG               PIC X(80).
           05  WS-CARD-ARR REDEFINES WS-CARD-IMG.
               10  WS-CARD-C             PIC X(1) OCCURS 80 TIMES.
           05  WS-CUR-LINE               PIC 9(5) VALUE 0.
           05  WS-IND-CHAR               PIC X(1) VALUE SPACE.

       01  WS-SEQ-CHECK.
           05  WS-PREV-SEQ               PIC X(6) VALUE SPACES.
           05  WS-CUR-SEQ                PIC X(6) VALUE SPACES.
           05  WS-SEQ-ERR-CNT            PIC 9(4) VALUE 0.
           05  WS-SEQ-ERR-DISP           PIC ZZZ9.

       01  WS-SCAN-STATE.
           05  WS-COL                    PIC S9(4) COMP VALUE 0.
           05  WS-START-COL              PIC S9(4) COMP VALUE 0.
           05  WS-CH                     PIC X(1) VALUE SPACE.
           05  WS-NEXT-CH                PIC X(1) VALUE SPACE.
           05  WS-QUOTE-DELIM            PIC X(1) VALUE ''''.
           05  WS-IN-ALPHA-LIT           PIC X(1) VALUE 'N'.
           05  WS-LIT-START-LINE         PIC 9(5) VALUE 0.
           05  WS-LIT-START-COL          PIC 9(2) VALUE 0.
           05  WS-LIT-AREA               PIC X(1) VALUE 'B'.
           05  WS-LAST-TOK-TYPE          PIC X(2) VALUE SPACES.
           05  WS-LAST-TOK-WORD          PIC X(30) VALUE SPACES.
           05  WS-IS-DECIMAL             PIC X(1) VALUE 'N'.
           05  WS-SCAN-DONE              PIC X(1) VALUE 'N'.

       01  WS-TOK-BUF.
           05  WS-BUF-LEN                PIC S9(4) COMP VALUE 0.
           05  WS-BUF-TEXT               PIC X(120) VALUE SPACES.
           05  WS-BUF-ARR REDEFINES WS-BUF-TEXT.
               10  WS-BUF-C              PIC X(1) OCCURS 120 TIMES.

       01  WS-VALID-CHECK.
           05  WS-CHAR-OK                PIC X(1) VALUE 'N'.
           05  WS-IS-DIGIT               PIC X(1) VALUE 'N'.
           05  WS-IS-ALPHA               PIC X(1) VALUE 'N'.
           05  WS-PREV-NONBLANK-COL      PIC S9(4) COMP VALUE 0.
           05  WS-PREV-NONBLANK-CH       PIC X(1) VALUE SPACE.

       01  WS-DIAG-REQUEST.
           05  WS-DIAG-CODE              PIC X(8)    VALUE SPACES.
           05  WS-DIAG-SEV               PIC X(1)    VALUE SPACES.
           05  WS-DIAG-LINE              PIC 9(5)    VALUE 0.
           05  WS-DIAG-TOK1              PIC X(64)   VALUE SPACES.
           05  WS-DIAG-TOK2              PIC X(64)   VALUE SPACES.

       LINKAGE SECTION.
       COPY IKFCOMM.

       PROCEDURE DIVISION USING IKF-COMM-AREA.
       0000-PH1-MAIN.
           PERFORM 1000-INIT-PHASE-1.
           PERFORM 2000-SCAN-SOURCE-DECK
               VARYING WS-CUR-LINE FROM 1 BY 1
               UNTIL WS-CUR-LINE > COMM-LINE-COUNT
                  OR COMM-ABORT-FLAG = 'Y'.
           PERFORM 9000-FINALIZE-PHASE-1.
           GOBACK.

      ******************************************************************
      * 1000-INIT-PHASE-1:                                             *
      * SETS QUOTE DELIMITER (' OR ") AND RESETS LEXER COUNTERS        *
      ******************************************************************
       1000-INIT-PHASE-1.
           IF COMM-OPT-APOST = 'Y'
               MOVE '''' TO WS-QUOTE-DELIM
           ELSE
               MOVE '"'  TO WS-QUOTE-DELIM.

           MOVE SPACES TO WS-PREV-SEQ
                          WS-LAST-TOK-TYPE
                          WS-LAST-TOK-WORD.
           MOVE 0      TO WS-SEQ-ERR-CNT
                          COMM-TOK-COUNT.
           MOVE 'N'    TO WS-IN-ALPHA-LIT.

      ******************************************************************
      * 2000-SCAN-SOURCE-DECK:                                         *
      * PROCESSES ONE 80-BYTE CARD IMAGE PER ITERATION                 *
      ******************************************************************
       2000-SCAN-SOURCE-DECK.
           MOVE SRC-CARD-IMAGE(WS-CUR-LINE) TO WS-CARD-IMG.
           MOVE SRC-SEQ-AREA(WS-CUR-LINE)   TO WS-CUR-SEQ.
           MOVE SRC-INDICATOR(WS-CUR-LINE)  TO WS-IND-CHAR.

           IF COMM-OPT-SEQ-CHECK = 'Y'
               PERFORM 2100-CHECK-SEQUENCE-NUM.

           IF WS-IND-CHAR = '*' OR WS-IND-CHAR = '/'
               GO TO 2000-CARD-EXIT.

           IF WS-IND-CHAR NOT = SPACE
              AND WS-IND-CHAR NOT = '-'
              AND WS-IND-CHAR NOT = 'D'
               MOVE 'IKF1083I'  TO WS-DIAG-CODE
               MOVE 'E'         TO WS-DIAG-SEV
               MOVE WS-CUR-LINE TO WS-DIAG-LINE
               MOVE WS-IND-CHAR TO WS-DIAG-TOK1
               MOVE SPACES      TO WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               GO TO 2000-CARD-EXIT.

           IF WS-IND-CHAR = '-'
               PERFORM 2200-HANDLE-CONTINUATION
           ELSE
               IF WS-IN-ALPHA-LIT = 'Y'
                   MOVE 'IKF1098I'         TO WS-DIAG-CODE
                   MOVE 'E'                TO WS-DIAG-SEV
                   MOVE WS-LIT-START-LINE  TO WS-DIAG-LINE
                   MOVE SPACES             TO WS-DIAG-TOK1
                   MOVE SPACES             TO WS-DIAG-TOK2
                   CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
                   PERFORM 4100-FLUSH-ALPHA-LIT
               END-IF
               MOVE 8 TO WS-COL
               PERFORM 3000-TOKENIZE-CARD-RANGE.

       2000-CARD-EXIT.
           EXIT.

      ******************************************************************
      * 2100-CHECK-SEQUENCE-NUM:                                       *
      * VERIFIES ASCENDING COLS 1-6 WHEN NON-BLANK                     *
      ******************************************************************
       2100-CHECK-SEQUENCE-NUM.
           IF WS-CUR-SEQ NOT = SPACES
               IF WS-PREV-SEQ NOT = SPACES
                  AND WS-CUR-SEQ <= WS-PREV-SEQ
                   ADD 1 TO WS-SEQ-ERR-CNT
               END-IF
               MOVE WS-CUR-SEQ TO WS-PREV-SEQ.

      ******************************************************************
      * 2200-HANDLE-CONTINUATION:                                      *
      * VALIDATES '-' IN COLUMN 7 FOR CONTINUED LITERALS OR WORDS      *
      ******************************************************************
       2200-HANDLE-CONTINUATION.
           IF WS-IN-ALPHA-LIT = 'Y'
               PERFORM 2210-FIND-CONT-QUOTE
           ELSE
               IF SRC-AREA-A(WS-CUR-LINE) NOT = SPACES
                   MOVE 'IKF1160I'  TO WS-DIAG-CODE
                   MOVE 'W'         TO WS-DIAG-SEV
                   MOVE WS-CUR-LINE TO WS-DIAG-LINE
                   MOVE SPACES      TO WS-DIAG-TOK1
                   MOVE SPACES      TO WS-DIAG-TOK2
                   CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
                   GO TO 2200-CONT-EXIT
               END-IF
               MOVE 12 TO WS-COL
               PERFORM 3000-TOKENIZE-CARD-RANGE.

       2200-CONT-EXIT.
           EXIT.

       2210-FIND-CONT-QUOTE.
           MOVE 8 TO WS-COL.
           PERFORM 2215-SKIP-CONT-BLANKS
               UNTIL WS-COL > 72 OR WS-CARD-C(WS-COL) NOT = SPACE.

           IF WS-COL > 72 OR WS-CARD-C(WS-COL) NOT = WS-QUOTE-DELIM
               MOVE 'IKF1098I'  TO WS-DIAG-CODE
               MOVE 'E'         TO WS-DIAG-SEV
               MOVE WS-CUR-LINE TO WS-DIAG-LINE
               MOVE SPACES      TO WS-DIAG-TOK1
               MOVE SPACES      TO WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               PERFORM 4100-FLUSH-ALPHA-LIT
               GO TO 2210-EXIT.

           IF WS-COL < 12
               MOVE 'IKF1077I'  TO WS-DIAG-CODE
               MOVE 'W'         TO WS-DIAG-SEV
               MOVE WS-CUR-LINE TO WS-DIAG-LINE
               MOVE SPACES      TO WS-DIAG-TOK1
               MOVE SPACES      TO WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST.

           ADD 1 TO WS-COL.
           PERFORM 3200-CONTINUE-ALPHA-LIT.
           IF WS-IN-ALPHA-LIT = 'N'
               PERFORM 3000-TOKENIZE-CARD-RANGE.

       2210-EXIT.
           EXIT.

       2215-SKIP-CONT-BLANKS.
           ADD 1 TO WS-COL.

      ******************************************************************
      * 3000-TOKENIZE-CARD-RANGE:                                      *
      * SCANS COLUMNS WS-COL..72 INTO NORMALIZED TOKENS                *
      ******************************************************************
       3000-TOKENIZE-CARD-RANGE.
           MOVE 0     TO WS-PREV-NONBLANK-COL.
           MOVE SPACE TO WS-PREV-NONBLANK-CH.

           PERFORM 3050-NEXT-TOKEN-STEP
               UNTIL WS-COL > 72 OR COMM-ABORT-FLAG = 'Y'.

       3050-NEXT-TOKEN-STEP.
           MOVE WS-CARD-C(WS-COL) TO WS-CH.

           IF WS-CH = SPACE
               ADD 1 TO WS-COL
               GO TO 3050-STEP-EXIT.

           IF WS-CH = '*' AND WS-COL >= 8
               IF WS-LAST-TOK-TYPE = 'PE' OR WS-LAST-TOK-TYPE = SPACES
                   MOVE 'IKF1004I'  TO WS-DIAG-CODE
                   MOVE 'E'         TO WS-DIAG-SEV
                   MOVE WS-CUR-LINE TO WS-DIAG-LINE
                   MOVE '*'         TO WS-DIAG-TOK1
                   MOVE SPACES      TO WS-DIAG-TOK2
                   CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
                   MOVE 73 TO WS-COL
                   GO TO 3050-STEP-EXIT.

           IF WS-CH = WS-QUOTE-DELIM
               PERFORM 3100-SCAN-ALPHA-LITERAL
               GO TO 3050-STEP-EXIT.

           IF WS-CH = '.'
               PERFORM 3300-SCAN-PERIOD
               GO TO 3050-STEP-EXIT.

           IF WS-CH = ',' OR WS-CH = ';'
               PERFORM 3400-SCAN-COMMA
               GO TO 3050-STEP-EXIT.

           IF WS-CH = '(' OR WS-CH = ')'
               PERFORM 3500-SCAN-PAREN
               GO TO 3050-STEP-EXIT.

           IF WS-CH = '+' OR WS-CH = '-' OR WS-CH = '*'
              OR WS-CH = '/' OR WS-CH = '=' OR WS-CH = '<'
              OR WS-CH = '>'
               PERFORM 3600-SCAN-OPERATOR
               GO TO 3050-STEP-EXIT.

           PERFORM 3700-SCAN-WORD-OR-NUMBER.

       3050-STEP-EXIT.
           EXIT.

      ******************************************************************
      * 3100-SCAN-ALPHA-LITERAL & 3200-CONTINUE-ALPHA-LIT              *
      ******************************************************************
       3100-SCAN-ALPHA-LITERAL.
           MOVE SPACES      TO WS-BUF-TEXT.
           MOVE 0           TO WS-BUF-LEN.
           MOVE 'Y'         TO WS-IN-ALPHA-LIT.
           MOVE WS-CUR-LINE TO WS-LIT-START-LINE.
           MOVE WS-COL      TO WS-LIT-START-COL.
           IF WS-COL < 12
               MOVE 'A' TO WS-LIT-AREA
               MOVE 'IKF1087I'  TO WS-DIAG-CODE
               MOVE 'W'         TO WS-DIAG-SEV
               MOVE WS-CUR-LINE TO WS-DIAG-LINE
               MOVE 'LITERAL'   TO WS-DIAG-TOK1
               MOVE SPACES      TO WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
           ELSE
               MOVE 'B' TO WS-LIT-AREA.

           ADD 1 TO WS-COL.
           PERFORM 3200-CONTINUE-ALPHA-LIT.

       3200-CONTINUE-ALPHA-LIT.
           MOVE 'N' TO WS-SCAN-DONE.
           PERFORM 3210-ALPHA-CHAR-STEP
               UNTIL WS-COL > 72 OR WS-SCAN-DONE = 'Y'.

       3210-ALPHA-CHAR-STEP.
           MOVE WS-CARD-C(WS-COL) TO WS-CH.
           IF WS-CH = WS-QUOTE-DELIM
               IF WS-COL < 72 AND WS-CARD-C(WS-COL + 1) = WS-QUOTE-DELIM
                   PERFORM 3220-APPEND-LIT-CHAR
                   ADD 2 TO WS-COL
               ELSE
                   ADD 1 TO WS-COL
                   PERFORM 4100-FLUSH-ALPHA-LIT
                   MOVE 'Y' TO WS-SCAN-DONE
               END-IF
           ELSE
               PERFORM 3220-APPEND-LIT-CHAR
               ADD 1 TO WS-COL.

       3220-APPEND-LIT-CHAR.
           IF WS-BUF-LEN < 120
               ADD 1 TO WS-BUF-LEN
               MOVE WS-CH TO WS-BUF-C(WS-BUF-LEN)
           ELSE IF WS-BUF-LEN = 120
               ADD 1 TO WS-BUF-LEN
               MOVE 'IKF1076I'         TO WS-DIAG-CODE
               MOVE 'W'                TO WS-DIAG-SEV
               MOVE WS-LIT-START-LINE  TO WS-DIAG-LINE
               MOVE SPACES             TO WS-DIAG-TOK1
               MOVE SPACES             TO WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST.

      ******************************************************************
      * 3300-SCAN-PERIOD: CHECKS SPACE BEFORE '.' AND MISSING SPACE    *
      ******************************************************************
       3300-SCAN-PERIOD.
           IF WS-COL > 8 AND WS-CARD-C(WS-COL - 1) = SPACE
               MOVE 'IKF1080I'  TO WS-DIAG-CODE
               MOVE 'W'         TO WS-DIAG-SEV
               MOVE WS-CUR-LINE TO WS-DIAG-LINE
               MOVE SPACES      TO WS-DIAG-TOK1
               MOVE SPACES      TO WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST.

           IF WS-COL < 72 AND WS-CARD-C(WS-COL + 1) NOT = SPACE
               MOVE 'IKF1081I'  TO WS-DIAG-CODE
               MOVE 'W'         TO WS-DIAG-SEV
               MOVE WS-CUR-LINE TO WS-DIAG-LINE
               MOVE SPACES      TO WS-DIAG-TOK1
               MOVE SPACES      TO WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST.

           MOVE 'PE'   TO WS-LAST-TOK-TYPE.
           MOVE '.'    TO WS-BUF-TEXT.
           MOVE 1      TO WS-BUF-LEN.
           MOVE WS-COL TO WS-START-COL.
           PERFORM 4000-EMIT-TOKEN.
           ADD 1 TO WS-COL.

      ******************************************************************
      * 3400-SCAN-COMMA: CHECKS SPACE BEFORE ','                       *
      ******************************************************************
       3400-SCAN-COMMA.
           IF WS-COL > 8 AND WS-CARD-C(WS-COL - 1) = SPACE
               MOVE 'IKF1084I'  TO WS-DIAG-CODE
               MOVE 'W'         TO WS-DIAG-SEV
               MOVE WS-CUR-LINE TO WS-DIAG-LINE
               MOVE SPACES      TO WS-DIAG-TOK1
               MOVE SPACES      TO WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST.

           MOVE 'CM'   TO WS-LAST-TOK-TYPE.
           MOVE ','    TO WS-BUF-TEXT.
           MOVE 1      TO WS-BUF-LEN.
           MOVE WS-COL TO WS-START-COL.
           PERFORM 4000-EMIT-TOKEN.
           ADD 1 TO WS-COL.

      ******************************************************************
      * 3500-SCAN-PAREN: CHECKS PARENTHESIS SPACING RULES              *
      ******************************************************************
       3500-SCAN-PAREN.
           IF WS-CH = '('
               IF WS-COL > 8
                  AND WS-CARD-C(WS-COL - 1) NOT = SPACE
                  AND WS-CARD-C(WS-COL - 1) NOT = '('
                  AND WS-LAST-TOK-TYPE NOT = 'WD'
                   MOVE 'IKF1007I'  TO WS-DIAG-CODE
                   MOVE 'W'         TO WS-DIAG-SEV
                   MOVE WS-CUR-LINE TO WS-DIAG-LINE
                   MOVE '('         TO WS-DIAG-TOK1
                   MOVE SPACES      TO WS-DIAG-TOK2
                   CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               END-IF
               IF WS-COL < 72 AND WS-CARD-C(WS-COL + 1) = SPACE
                   MOVE 'IKF1010I'  TO WS-DIAG-CODE
                   MOVE 'W'         TO WS-DIAG-SEV
                   MOVE WS-CUR-LINE TO WS-DIAG-LINE
                   MOVE SPACES      TO WS-DIAG-TOK1
                   MOVE SPACES      TO WS-DIAG-TOK2
                   CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               END-IF
               MOVE 'LP' TO WS-LAST-TOK-TYPE
           ELSE
               IF WS-COL > 8 AND WS-CARD-C(WS-COL - 1) = SPACE
                   MOVE 'IKF1008I'  TO WS-DIAG-CODE
                   MOVE 'W'         TO WS-DIAG-SEV
                   MOVE WS-CUR-LINE TO WS-DIAG-LINE
                   MOVE SPACES      TO WS-DIAG-TOK1
                   MOVE SPACES      TO WS-DIAG-TOK2
                   CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               END-IF
               MOVE 'RP' TO WS-LAST-TOK-TYPE.

           MOVE WS-CH  TO WS-BUF-TEXT.
           MOVE 1      TO WS-BUF-LEN.
           MOVE WS-COL TO WS-START-COL.
           PERFORM 4000-EMIT-TOKEN.
           ADD 1 TO WS-COL.

      ******************************************************************
      * 3600-SCAN-OPERATOR: SCANS ARITHMETIC / RELATIONAL OPERATORS    *
      ******************************************************************
       3600-SCAN-OPERATOR.
           MOVE SPACES TO WS-BUF-TEXT.
           MOVE WS-CH  TO WS-BUF-C(1).
           MOVE 1      TO WS-BUF-LEN.
           MOVE WS-COL TO WS-START-COL.
           ADD 1       TO WS-COL.

           IF WS-CH = '*' AND WS-COL <= 72 AND WS-CARD-C(WS-COL) = '*'
               MOVE '*' TO WS-BUF-C(2)
               MOVE 2   TO WS-BUF-LEN
               ADD 1    TO WS-COL.

           MOVE 'OP' TO WS-LAST-TOK-TYPE.
           PERFORM 4000-EMIT-TOKEN.

      ******************************************************************
      * 3700-SCAN-WORD-OR-NUMBER:                                      *
      * SCANS COBOL-68 IDENTIFIERS, KEYWORDS, PIC STRINGS, AND NUMBERS *
      ******************************************************************
       3700-SCAN-WORD-OR-NUMBER.
           MOVE SPACES      TO WS-BUF-TEXT.
           MOVE 0           TO WS-BUF-LEN.
           MOVE WS-COL      TO WS-START-COL.
           MOVE 'N'         TO WS-IS-DECIMAL.

           PERFORM 3710-CLASSIFY-CHAR.
           IF WS-CHAR-OK = 'N'
               MOVE 'IKF1083I'  TO WS-DIAG-CODE
               MOVE 'E'         TO WS-DIAG-SEV
               MOVE WS-CUR-LINE TO WS-DIAG-LINE
               MOVE WS-CH       TO WS-DIAG-TOK1
               MOVE SPACES      TO WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               ADD 1 TO WS-COL
               GO TO 3700-EXIT.

           IF WS-IS-DIGIT = 'Y'
               PERFORM 3800-SCAN-NUMERIC-LITERAL
           ELSE
               PERFORM 3900-SCAN-COBOL-WORD.

       3700-EXIT.
           EXIT.

       3710-CLASSIFY-CHAR.
           MOVE 'N' TO WS-CHAR-OK WS-IS-DIGIT WS-IS-ALPHA.
           IF WS-CH >= '0' AND WS-CH <= '9'
               MOVE 'Y' TO WS-CHAR-OK
               MOVE 'Y' TO WS-IS-DIGIT
           ELSE IF (WS-CH >= 'A' AND WS-CH <= 'Z')
                OR (WS-CH >= 'a' AND WS-CH <= 'z')
                OR WS-CH = '-' OR WS-CH = '$' OR WS-CH = '/'
               MOVE 'Y' TO WS-CHAR-OK
               MOVE 'Y' TO WS-IS-ALPHA.

       3800-SCAN-NUMERIC-LITERAL.
           MOVE 'N' TO WS-SCAN-DONE.
           PERFORM 3810-NUM-STEP
               UNTIL WS-COL > 72 OR WS-SCAN-DONE = 'Y'.

           IF WS-BUF-LEN > 18
               MOVE 'IKF1082I'  TO WS-DIAG-CODE
               MOVE 'W'         TO WS-DIAG-SEV
               MOVE WS-CUR-LINE TO WS-DIAG-LINE
               MOVE SPACES      TO WS-DIAG-TOK1
               MOVE SPACES      TO WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               MOVE 18 TO WS-BUF-LEN.

           MOVE 'NL' TO WS-LAST-TOK-TYPE.
           PERFORM 4000-EMIT-TOKEN.

       3810-NUM-STEP.
           MOVE WS-CARD-C(WS-COL) TO WS-CH.
           IF WS-CH >= '0' AND WS-CH <= '9'
               IF WS-BUF-LEN < 120
                   ADD 1 TO WS-BUF-LEN
                   MOVE WS-CH TO WS-BUF-C(WS-BUF-LEN)
               END-IF
               ADD 1 TO WS-COL
           ELSE IF WS-CH = '.' AND WS-IS-DECIMAL = 'N'
                AND WS-COL < 72
                AND WS-CARD-C(WS-COL + 1) >= '0'
                AND WS-CARD-C(WS-COL + 1) <= '9'
               MOVE 'Y' TO WS-IS-DECIMAL
               IF WS-BUF-LEN < 120
                   ADD 1 TO WS-BUF-LEN
                   MOVE WS-CH TO WS-BUF-C(WS-BUF-LEN)
               END-IF
               ADD 1 TO WS-COL
           ELSE
               MOVE 'Y' TO WS-SCAN-DONE.

       3900-SCAN-COBOL-WORD.
           MOVE 'N' TO WS-SCAN-DONE.
           PERFORM 3910-WORD-STEP
               UNTIL WS-COL > 72 OR WS-SCAN-DONE = 'Y'.

           IF WS-BUF-LEN > 30
               MOVE 'IKF1085I'  TO WS-DIAG-CODE
               MOVE 'W'         TO WS-DIAG-SEV
               MOVE WS-CUR-LINE TO WS-DIAG-LINE
               MOVE SPACES      TO WS-DIAG-TOK1
               MOVE SPACES      TO WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               MOVE 30 TO WS-BUF-LEN.

           PERFORM 3950-CHECK-AREA-A-RULES.

           MOVE 'WD'        TO WS-LAST-TOK-TYPE.
           MOVE WS-BUF-TEXT TO WS-LAST-TOK-WORD.
           PERFORM 4000-EMIT-TOKEN.

       3910-WORD-STEP.
           MOVE WS-CARD-C(WS-COL) TO WS-CH.
           IF (WS-CH >= 'A' AND WS-CH <= 'Z')
              OR (WS-CH >= 'a' AND WS-CH <= 'z')
              OR (WS-CH >= '0' AND WS-CH <= '9')
              OR WS-CH = '-' OR WS-CH = '$' OR WS-CH = '/'
               IF WS-BUF-LEN < 120
                   ADD 1 TO WS-BUF-LEN
                   MOVE WS-CH TO WS-BUF-C(WS-BUF-LEN)
               END-IF
               ADD 1 TO WS-COL
           ELSE
               MOVE 'Y' TO WS-SCAN-DONE.

      ******************************************************************
      * 3950-CHECK-AREA-A-RULES:                                       *
      * VERIFIES DIVISION, SECTION, FD/SD/RD, AND VERB PLACEMENT       *
      ******************************************************************
       3950-CHECK-AREA-A-RULES.
           IF WS-START-COL >= 12
               IF WS-BUF-TEXT = 'IDENTIFICATION'
                  OR WS-BUF-TEXT = 'ENVIRONMENT'
                  OR WS-BUF-TEXT = 'DATA'
                  OR WS-BUF-TEXT = 'PROCEDURE'
                  OR WS-BUF-TEXT = 'FD'
                  OR WS-BUF-TEXT = 'SD'
                  OR WS-BUF-TEXT = 'RD'
                   MOVE 'IKF1086I'  TO WS-DIAG-CODE
                   MOVE 'W'         TO WS-DIAG-SEV
                   MOVE WS-CUR-LINE TO WS-DIAG-LINE
                   MOVE WS-BUF-TEXT TO WS-DIAG-TOK1
                   MOVE SPACES      TO WS-DIAG-TOK2
                   CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST.

           IF WS-START-COL < 12
               IF WS-BUF-TEXT = 'MOVE' OR WS-BUF-TEXT = 'ADD'
                  OR WS-BUF-TEXT = 'SUBTRACT' OR WS-BUF-TEXT = 'MULTIPLY'
                  OR WS-BUF-TEXT = 'DIVIDE' OR WS-BUF-TEXT = 'COMPUTE'
                  OR WS-BUF-TEXT = 'IF' OR WS-BUF-TEXT = 'PERFORM'
                  OR WS-BUF-TEXT = 'DISPLAY' OR WS-BUF-TEXT = 'STOP'
                   MOVE 'IKF1087I'  TO WS-DIAG-CODE
                   MOVE 'W'         TO WS-DIAG-SEV
                   MOVE WS-CUR-LINE TO WS-DIAG-LINE
                   MOVE WS-BUF-TEXT TO WS-DIAG-TOK1
                   MOVE SPACES      TO WS-DIAG-TOK2
                   CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST.

      ******************************************************************
      * 4000-EMIT-TOKEN & 4100-FLUSH-ALPHA-LIT                         *
      ******************************************************************
       4000-EMIT-TOKEN.
           IF COMM-TOK-COUNT >= 40000
               MOVE 'IKF1083I'  TO WS-DIAG-CODE
               MOVE 'D'         TO WS-DIAG-SEV
               MOVE WS-CUR-LINE TO WS-DIAG-LINE
               MOVE 'TOK-OVF'   TO WS-DIAG-TOK1
               MOVE SPACES      TO WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               MOVE 'Y' TO COMM-ABORT-FLAG
               GO TO 4000-EXIT.

           ADD 1 TO COMM-TOK-COUNT.
           MOVE WS-LAST-TOK-TYPE TO TOK-TYPE(COMM-TOK-COUNT).
           MOVE WS-CUR-LINE      TO TOK-LINE(COMM-TOK-COUNT).
           MOVE WS-START-COL     TO TOK-COL(COMM-TOK-COUNT).
           IF WS-START-COL < 12
               MOVE 'A' TO TOK-AREA(COMM-TOK-COUNT)
           ELSE
               MOVE 'B' TO TOK-AREA(COMM-TOK-COUNT).
           MOVE WS-BUF-LEN       TO TOK-LEN(COMM-TOK-COUNT).
           MOVE WS-BUF-TEXT      TO TOK-TEXT(COMM-TOK-COUNT).

       4000-EXIT.
           EXIT.

       4100-FLUSH-ALPHA-LIT.
           IF COMM-TOK-COUNT < 40000
               ADD 1 TO COMM-TOK-COUNT
               MOVE 'AL'              TO TOK-TYPE(COMM-TOK-COUNT)
               MOVE WS-LIT-START-LINE TO TOK-LINE(COMM-TOK-COUNT)
               MOVE WS-LIT-START-COL  TO TOK-COL(COMM-TOK-COUNT)
               MOVE WS-LIT-AREA       TO TOK-AREA(COMM-TOK-COUNT)
               IF WS-BUF-LEN > 120
                   MOVE 120 TO TOK-LEN(COMM-TOK-COUNT)
               ELSE
                   MOVE WS-BUF-LEN TO TOK-LEN(COMM-TOK-COUNT)
               END-IF
               MOVE WS-BUF-TEXT       TO TOK-TEXT(COMM-TOK-COUNT).

           MOVE 'AL' TO WS-LAST-TOK-TYPE.
           MOVE 'N'  TO WS-IN-ALPHA-LIT.

      ******************************************************************
      * 9000-FINALIZE-PHASE-1:                                         *
      * FLUSHES UNTERMINATED LITERALS AND REPORTS SEQUENCE ERRORS      *
      ******************************************************************
       9000-FINALIZE-PHASE-1.
           IF WS-IN-ALPHA-LIT = 'Y'
               MOVE 'IKF1098I'        TO WS-DIAG-CODE
               MOVE 'E'               TO WS-DIAG-SEV
               MOVE WS-LIT-START-LINE TO WS-DIAG-LINE
               MOVE SPACES            TO WS-DIAG-TOK1
               MOVE SPACES            TO WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               PERFORM 4100-FLUSH-ALPHA-LIT.

           IF WS-SEQ-ERR-CNT > 0
               MOVE WS-SEQ-ERR-CNT TO WS-SEQ-ERR-DISP
               MOVE 'IKF1100I'     TO WS-DIAG-CODE
               MOVE 'W'            TO WS-DIAG-SEV
               MOVE 1              TO WS-DIAG-LINE
               MOVE WS-SEQ-ERR-DISP TO WS-DIAG-TOK1
               MOVE SPACES         TO WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST.
