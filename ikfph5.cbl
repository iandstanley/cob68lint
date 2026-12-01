      ******************************************************************
      * PROGRAM-ID: IKFPH5                                             *
      * PURPOSE:    PHASE 5 - CODE-GEN LIMITS, INTERMEDIATE ARITHMETIC *
      *             TRUNCATION, ZERO DIVISORS, AND SUBSCRIPT BOUNDS    *
      * AUTHOR:     Ian Stanley (github.com/iandstanley)               *
      * LICENSE:    MIT License                                        *
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. IKFPH5.

       ENVIRONMENT DIVISION.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  WS-SCAN-VARS.
           05  WS-T-IDX                  PIC S9(6) COMP VALUE 0.
           05  WS-PROC-START-IDX         PIC S9(6) COMP VALUE 0.
           05  WS-T-TYPE                 PIC X(2) VALUE SPACES.
           05  WS-T-AREA                 PIC X(1) VALUE SPACE.
           05  WS-T-LINE                 PIC 9(5) VALUE 0.
           05  WS-T-TEXT                 PIC X(120) VALUE SPACES.
           05  WS-STMT-LINE              PIC 9(5) VALUE 0.
           05  WS-CUR-VERB               PIC X(30) VALUE SPACES.
           05  WS-SUB-CELL-CNT           PIC S9(5) COMP VALUE 0.
           05  WS-SUB-OVF-EMITTED        PIC X(1) VALUE 'N'.

       01  WS-SYM-LOOKUP.
           05  WS-LKP-NAME               PIC X(30) VALUE SPACES.
           05  WS-LKP-IDX                PIC S9(5) COMP VALUE 0.
           05  WS-S-IDX                  PIC S9(5) COMP VALUE 0.

       01  WS-MOVE-WORK.
           05  WS-SEND-TYPE              PIC X(2) VALUE SPACES.
           05  WS-SEND-LEN               PIC S9(6) COMP VALUE 0.
           05  WS-SEND-CAT               PIC X(1) VALUE SPACE.
           05  WS-RECV-IDX               PIC S9(5) COMP VALUE 0.

       01  WS-ARITH-WORK.
           05  WS-MAX-DIGITS             PIC S9(4) COMP VALUE 0.
           05  WS-ACCUM-DIGITS           PIC S9(4) COMP VALUE 0.
           05  WS-CONST-DIGITS           PIC S9(4) COMP VALUE 0.
           05  WS-HAS-VAR-OP             PIC X(1) VALUE 'N'.
           05  WS-HAS-CONST-OP           PIC X(1) VALUE 'N'.
           05  WS-SEEN-DIV-BY            PIC X(1) VALUE 'N'.
           05  WS-DIV-IS-INTO            PIC X(1) VALUE 'N'.
           05  WS-IS-ZERO-LIT            PIC X(1) VALUE 'N'.
           05  WS-LIT-ARR REDEFINES WS-LIT-BUF.
               10  WS-LIT-C              PIC X(1) OCCURS 120 TIMES.
           05  WS-LIT-BUF                PIC X(120) VALUE SPACES.
           05  WS-LIT-I                  PIC S9(4) COMP VALUE 0.
           05  WS-LIT-LEN                PIC S9(4) COMP VALUE 0.

       01  WS-IF-WORK.
           05  WS-PREV-NL                PIC X(1) VALUE 'N'.
           05  WS-SEEN-COMP-OP           PIC X(1) VALUE 'N'.

       01  WS-EXH-WORK.
           05  WS-EXH-CHANGED            PIC X(1) VALUE 'N'.

       01  WS-DIAG-REQUEST.
           05  WS-DIAG-CODE              PIC X(8)    VALUE SPACES.
           05  WS-DIAG-SEV               PIC X(1)    VALUE SPACES.
           05  WS-DIAG-LINE              PIC 9(5)    VALUE 0.
           05  WS-DIAG-TOK1              PIC X(64)   VALUE SPACES.
           05  WS-DIAG-TOK2              PIC X(64)   VALUE SPACES.

       LINKAGE SECTION.
       COPY IKFCOMM.

       PROCEDURE DIVISION USING IKF-COMM-AREA.
       0000-PH5-MAIN.
           PERFORM 1000-FIND-PROCEDURE-DIVISION.
           IF WS-PROC-START-IDX = 0
               GO TO 0000-PH5-EXIT.

           MOVE WS-PROC-START-IDX TO WS-T-IDX.
           MOVE 0   TO WS-SUB-CELL-CNT.
           MOVE 'N' TO WS-SUB-OVF-EMITTED.

           PERFORM 2000-SCAN-CODEGEN-LIMITS
               UNTIL WS-T-IDX > COMM-TOK-COUNT
                  OR COMM-ABORT-FLAG = 'Y'.

       0000-PH5-EXIT.
           GOBACK.

      ******************************************************************
      * 1000-FIND-PROCEDURE-DIVISION:                                  *
      * LOCATES FIRST TOKEN AFTER 'PROCEDURE DIVISION ... .'           *
      ******************************************************************
       1000-FIND-PROCEDURE-DIVISION.
           MOVE 0 TO WS-PROC-START-IDX.
           PERFORM 1010-SCAN-FOR-PROC
               VARYING WS-T-IDX FROM 1 BY 1
               UNTIL WS-T-IDX > COMM-TOK-COUNT
                  OR WS-PROC-START-IDX > 0.

       1010-SCAN-FOR-PROC.
           IF TOK-TYPE(WS-T-IDX) = 'WD'
              AND TOK-TEXT(WS-T-IDX) = 'PROCEDURE'
              AND WS-T-IDX < COMM-TOK-COUNT
              AND TOK-TEXT(WS-T-IDX + 1) = 'DIVISION'
               ADD 2 TO WS-T-IDX
               PERFORM 1020-SKIP-PROC-HEADER
                   UNTIL WS-T-IDX > COMM-TOK-COUNT
                      OR TOK-TYPE(WS-T-IDX) = 'PE'
               IF WS-T-IDX <= COMM-TOK-COUNT
                   COMPUTE WS-PROC-START-IDX = WS-T-IDX + 1
               END-IF.

       1020-SKIP-PROC-HEADER.
           ADD 1 TO WS-T-IDX.

      ******************************************************************
      * 2000-SCAN-CODEGEN-LIMITS:                                      *
      * WALKS PROCEDURE STATEMENTS FOR IKF5xxxI CODE-GEN CONDITIONS    *
      ******************************************************************
       2000-SCAN-CODEGEN-LIMITS.
           MOVE TOK-TYPE(WS-T-IDX) TO WS-T-TYPE.
           MOVE TOK-AREA(WS-T-IDX) TO WS-T-AREA.
           MOVE TOK-LINE(WS-T-IDX) TO WS-T-LINE.
           MOVE TOK-TEXT(WS-T-IDX) TO WS-T-TEXT.

           IF WS-T-TYPE = 'LP'
               PERFORM 2100-TRACK-SUBSCRIPT-CELL
               ADD 1 TO WS-T-IDX
               GO TO 2000-SCAN-EXIT.

           IF WS-T-TYPE NOT = 'WD' OR WS-T-AREA = 'A'
               ADD 1 TO WS-T-IDX
               GO TO 2000-SCAN-EXIT.

           MOVE WS-T-TEXT TO WS-CUR-VERB.
           MOVE WS-T-LINE TO WS-STMT-LINE.

           IF WS-CUR-VERB = 'MOVE'
               PERFORM 3000-CHECK-MOVE-LEN-LIMIT
           ELSE IF WS-CUR-VERB = 'ADD' OR WS-CUR-VERB = 'SUBTRACT'
                OR WS-CUR-VERB = 'MULTIPLY' OR WS-CUR-VERB = 'DIVIDE'
               PERFORM 4000-CHECK-ARITH-PRECISION
           ELSE IF WS-CUR-VERB = 'COMPUTE'
               PERFORM 5000-CHECK-COMPUTE-PRECISION
           ELSE IF WS-CUR-VERB = 'IF'
               PERFORM 6000-CHECK-IF-CODEGEN
           ELSE IF WS-CUR-VERB = 'EXHIBIT'
               PERFORM 7000-CHECK-EXHIBIT-LIMITS
           ELSE
               ADD 1 TO WS-T-IDX.

       2000-SCAN-EXIT.
           EXIT.

      ******************************************************************
      * 2100-TRACK-SUBSCRIPT-CELL:                                     *
      * COUNTS SUBSCRIPTED REFERENCES AGAINST 255 ADDRESS CELL LIMIT   *
      ******************************************************************
       2100-TRACK-SUBSCRIPT-CELL.
           IF WS-T-IDX > 1 AND TOK-TYPE(WS-T-IDX - 1) = 'WD'
               MOVE TOK-TEXT(WS-T-IDX - 1) TO WS-LKP-NAME
               PERFORM 8000-LOOKUP-SYMBOL
               IF WS-LKP-IDX > 0 AND SYM-OCCURS-DIM(WS-LKP-IDX) > 0
                   ADD 1 TO WS-SUB-CELL-CNT
                   IF WS-SUB-CELL-CNT > 255
                      AND WS-SUB-OVF-EMITTED = 'N'
                       MOVE 'Y'                 TO WS-SUB-OVF-EMITTED
                       MOVE 'IKF5016I'          TO WS-DIAG-CODE
                       MOVE 'E'                 TO WS-DIAG-SEV
                       MOVE TOK-LINE(WS-T-IDX)  TO WS-DIAG-LINE
                       MOVE SPACES              TO WS-DIAG-TOK1
                                                   WS-DIAG-TOK2
                       CALL 'IKFDIAG' USING IKF-COMM-AREA
                                            WS-DIAG-REQUEST
                   END-IF
               END-IF.

      ******************************************************************
      * 3000-CHECK-MOVE-LEN-LIMIT:                                     *
      * FLAGS ALPHANUMERIC SENDING FIELDS > 18 BYTES MOVED TO NUMERIC  *
      ******************************************************************
       3000-CHECK-MOVE-LEN-LIMIT.
           ADD 1 TO WS-T-IDX.
           IF WS-T-IDX <= COMM-TOK-COUNT
              AND (TOK-TEXT(WS-T-IDX) = 'CORR'
                OR TOK-TEXT(WS-T-IDX) = 'CORRESPONDING')
               ADD 1 TO WS-T-IDX
               GO TO 3000-MOVE-EXIT.

           IF WS-T-IDX <= COMM-TOK-COUNT
              AND TOK-TEXT(WS-T-IDX) = 'ALL'
               ADD 1 TO WS-T-IDX.

           IF WS-T-IDX > COMM-TOK-COUNT
               GO TO 3000-MOVE-EXIT.

           MOVE TOK-TYPE(WS-T-IDX) TO WS-SEND-TYPE.
           MOVE 0                  TO WS-SEND-LEN.
           MOVE SPACE              TO WS-SEND-CAT.

           IF WS-SEND-TYPE = 'AL'
               MOVE 'X'                 TO WS-SEND-CAT
               MOVE TOK-LEN(WS-T-IDX)   TO WS-SEND-LEN
           ELSE IF WS-SEND-TYPE = 'WD'
               MOVE TOK-TEXT(WS-T-IDX)  TO WS-LKP-NAME
               PERFORM 8000-LOOKUP-SYMBOL
               IF WS-LKP-IDX > 0
                   MOVE SYM-CATEGORY(WS-LKP-IDX) TO WS-SEND-CAT
                   MOVE SYM-BYTE-LEN(WS-LKP-IDX) TO WS-SEND-LEN
               END-IF.

           PERFORM 8100-SKIP-QUAL-AND-SUB.

           IF WS-T-IDX <= COMM-TOK-COUNT
              AND TOK-TEXT(WS-T-IDX) = 'TO'
               ADD 1 TO WS-T-IDX
               PERFORM 3100-SCAN-MOVE-TARGETS
                   UNTIL WS-T-IDX > COMM-TOK-COUNT
                      OR TOK-TYPE(WS-T-IDX) = 'PE'
                      OR TOK-TEXT(WS-T-IDX) = 'ELSE'
                      OR TOK-TEXT(WS-T-IDX) = 'MOVE'
                      OR TOK-TEXT(WS-T-IDX) = 'ADD'
                      OR TOK-TEXT(WS-T-IDX) = 'SUBTRACT'
                      OR TOK-TEXT(WS-T-IDX) = 'MULTIPLY'
                      OR TOK-TEXT(WS-T-IDX) = 'DIVIDE'
                      OR TOK-TEXT(WS-T-IDX) = 'COMPUTE'
                      OR TOK-TEXT(WS-T-IDX) = 'IF'
                      OR TOK-TEXT(WS-T-IDX) = 'PERFORM'
                      OR TOK-TEXT(WS-T-IDX) = 'GO'
                      OR TOK-TEXT(WS-T-IDX) = 'DISPLAY'
                      OR TOK-TEXT(WS-T-IDX) = 'STOP'.

       3000-MOVE-EXIT.
           EXIT.

       3100-SCAN-MOVE-TARGETS.
           IF TOK-TYPE(WS-T-IDX) = 'WD'
               MOVE TOK-TEXT(WS-T-IDX) TO WS-LKP-NAME
               PERFORM 8000-LOOKUP-SYMBOL
               IF WS-LKP-IDX > 0
                  AND (SYM-CATEGORY(WS-LKP-IDX) = 'N'
                    OR SYM-CATEGORY(WS-LKP-IDX) = 'E')
                  AND (WS-SEND-CAT = 'X' OR WS-SEND-CAT = 'A')
                  AND WS-SEND-LEN > 18
                   MOVE 'IKF5004I'          TO WS-DIAG-CODE
                   MOVE 'W'                 TO WS-DIAG-SEV
                   MOVE TOK-LINE(WS-T-IDX)  TO WS-DIAG-LINE
                   MOVE SPACES              TO WS-DIAG-TOK1 WS-DIAG-TOK2
                   CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               END-IF.
           ADD 1 TO WS-T-IDX.

      ******************************************************************
      * 4000-CHECK-ARITH-PRECISION:                                    *
      * CHECKS ZERO DIVISORS (IKF5003I) AND >18 DIGIT INTERMEDIATES    *
      ******************************************************************
       4000-CHECK-ARITH-PRECISION.
           MOVE 0   TO WS-MAX-DIGITS WS-ACCUM-DIGITS WS-CONST-DIGITS.
           MOVE 'N' TO WS-HAS-VAR-OP WS-HAS-CONST-OP
                       WS-SEEN-DIV-BY WS-DIV-IS-INTO.
           ADD 1 TO WS-T-IDX.

           PERFORM 4100-EVAL-ARITH-OPERAND
               UNTIL WS-T-IDX > COMM-TOK-COUNT
                  OR TOK-TYPE(WS-T-IDX) = 'PE'
                  OR TOK-TEXT(WS-T-IDX) = 'ELSE'
                  OR TOK-TEXT(WS-T-IDX) = 'MOVE'
                  OR TOK-TEXT(WS-T-IDX) = 'ADD'
                  OR TOK-TEXT(WS-T-IDX) = 'SUBTRACT'
                  OR TOK-TEXT(WS-T-IDX) = 'MULTIPLY'
                  OR TOK-TEXT(WS-T-IDX) = 'DIVIDE'
                  OR TOK-TEXT(WS-T-IDX) = 'COMPUTE'
                  OR TOK-TEXT(WS-T-IDX) = 'IF'
                  OR TOK-TEXT(WS-T-IDX) = 'PERFORM'
                  OR TOK-TEXT(WS-T-IDX) = 'GO'
                  OR TOK-TEXT(WS-T-IDX) = 'DISPLAY'
                  OR TOK-TEXT(WS-T-IDX) = 'STOP'.

           IF WS-CONST-DIGITS > 18 AND WS-HAS-VAR-OP = 'N'
               MOVE 'IKF5010I'   TO WS-DIAG-CODE
               MOVE 'W'          TO WS-DIAG-SEV
               MOVE WS-STMT-LINE TO WS-DIAG-LINE
               MOVE SPACES       TO WS-DIAG-TOK1 WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
           ELSE IF WS-ACCUM-DIGITS > 18 AND WS-HAS-VAR-OP = 'Y'
               MOVE 'IKF5011I'   TO WS-DIAG-CODE
               MOVE 'W'          TO WS-DIAG-SEV
               MOVE WS-STMT-LINE TO WS-DIAG-LINE
               MOVE SPACES       TO WS-DIAG-TOK1 WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST.

       4100-EVAL-ARITH-OPERAND.
           MOVE TOK-TYPE(WS-T-IDX) TO WS-T-TYPE.
           MOVE TOK-TEXT(WS-T-IDX) TO WS-T-TEXT.

           IF WS-T-TEXT = 'BY'
               MOVE 'Y' TO WS-SEEN-DIV-BY
               ADD 1 TO WS-T-IDX
               GO TO 4100-OP-EXIT.

           IF WS-T-TEXT = 'INTO'
               MOVE 'Y' TO WS-DIV-IS-INTO
               ADD 1 TO WS-T-IDX
               GO TO 4100-OP-EXIT.

           IF WS-T-TEXT = 'ZERO' OR WS-T-TEXT = 'ZEROS'
              OR WS-T-TEXT = 'ZEROES'
               IF WS-CUR-VERB = 'DIVIDE'
                  AND (WS-SEEN-DIV-BY = 'Y' OR WS-DIV-IS-INTO = 'N')
                   MOVE 'IKF5003I'          TO WS-DIAG-CODE
                   MOVE 'E'                 TO WS-DIAG-SEV
                   MOVE TOK-LINE(WS-T-IDX)  TO WS-DIAG-LINE
                   MOVE SPACES              TO WS-DIAG-TOK1 WS-DIAG-TOK2
                   CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               END-IF
               ADD 1 TO WS-T-IDX
               GO TO 4100-OP-EXIT.

           IF WS-T-TYPE = 'NL'
               MOVE 'Y' TO WS-HAS-CONST-OP
               MOVE WS-T-TEXT          TO WS-LIT-BUF
               MOVE TOK-LEN(WS-T-IDX)  TO WS-LIT-LEN
               PERFORM 8200-CHECK-ZERO-NUMERIC-LIT
               IF WS-CUR-VERB = 'DIVIDE' AND WS-IS-ZERO-LIT = 'Y'
                  AND (WS-SEEN-DIV-BY = 'Y' OR WS-DIV-IS-INTO = 'N')
                   MOVE 'IKF5003I'          TO WS-DIAG-CODE
                   MOVE 'E'                 TO WS-DIAG-SEV
                   MOVE TOK-LINE(WS-T-IDX)  TO WS-DIAG-LINE
                   MOVE SPACES              TO WS-DIAG-TOK1 WS-DIAG-TOK2
                   CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               END-IF
               IF WS-CUR-VERB = 'MULTIPLY' OR WS-CUR-VERB = 'DIVIDE'
                   ADD WS-LIT-LEN TO WS-CONST-DIGITS WS-ACCUM-DIGITS
               ELSE
                   IF WS-LIT-LEN > WS-CONST-DIGITS
                       MOVE WS-LIT-LEN TO WS-CONST-DIGITS
                   END-IF
                   IF WS-LIT-LEN > WS-ACCUM-DIGITS
                       MOVE WS-LIT-LEN TO WS-ACCUM-DIGITS
                   END-IF
               END-IF
               ADD 1 TO WS-T-IDX
               GO TO 4100-OP-EXIT.

           IF WS-T-TYPE = 'WD'
              AND WS-T-TEXT NOT = 'TO' AND WS-T-TEXT NOT = 'FROM'
              AND WS-T-TEXT NOT = 'GIVING' AND WS-T-TEXT NOT = 'ROUNDED'
              AND WS-T-TEXT NOT = 'ON' AND WS-T-TEXT NOT = 'SIZE'
              AND WS-T-TEXT NOT = 'ERROR' AND WS-T-TEXT NOT = 'REMAINDER'
               MOVE WS-T-TEXT TO WS-LKP-NAME
               PERFORM 8000-LOOKUP-SYMBOL
               IF WS-LKP-IDX > 0
                   MOVE 'Y' TO WS-HAS-VAR-OP
                   IF WS-CUR-VERB = 'MULTIPLY' OR WS-CUR-VERB = 'DIVIDE'
                       ADD SYM-DIGITS(WS-LKP-IDX) TO WS-ACCUM-DIGITS
                   ELSE
                       IF SYM-DIGITS(WS-LKP-IDX) > WS-ACCUM-DIGITS
                           MOVE SYM-DIGITS(WS-LKP-IDX)
                             TO WS-ACCUM-DIGITS
                       END-IF
                   END-IF
               END-IF
               PERFORM 8100-SKIP-QUAL-AND-SUB
               GO TO 4100-OP-EXIT.

           ADD 1 TO WS-T-IDX.

       4100-OP-EXIT.
           EXIT.

      ******************************************************************
      * 5000-CHECK-COMPUTE-PRECISION:                                  *
      * CHECKS '/ 0' AND INTERMEDIATE PRECISION IN COMPUTE EXPRESSIONS *
      ******************************************************************
       5000-CHECK-COMPUTE-PRECISION.
           MOVE 0   TO WS-ACCUM-DIGITS WS-CONST-DIGITS.
           MOVE 'N' TO WS-HAS-VAR-OP WS-HAS-CONST-OP.
           ADD 1 TO WS-T-IDX.

           PERFORM 5100-SKIP-TO-EQUALS
               UNTIL WS-T-IDX > COMM-TOK-COUNT
                  OR TOK-TYPE(WS-T-IDX) = 'PE'
                  OR TOK-TEXT(WS-T-IDX) = '='
                  OR TOK-TEXT(WS-T-IDX) = 'EQUAL'.

           IF WS-T-IDX <= COMM-TOK-COUNT
               ADD 1 TO WS-T-IDX.

           PERFORM 5200-SCAN-COMPUTE-EXPR
               UNTIL WS-T-IDX > COMM-TOK-COUNT
                  OR TOK-TYPE(WS-T-IDX) = 'PE'
                  OR TOK-TEXT(WS-T-IDX) = 'ELSE'
                  OR TOK-TEXT(WS-T-IDX) = 'MOVE'
                  OR TOK-TEXT(WS-T-IDX) = 'ADD'
                  OR TOK-TEXT(WS-T-IDX) = 'SUBTRACT'
                  OR TOK-TEXT(WS-T-IDX) = 'MULTIPLY'
                  OR TOK-TEXT(WS-T-IDX) = 'DIVIDE'
                  OR TOK-TEXT(WS-T-IDX) = 'COMPUTE'
                  OR TOK-TEXT(WS-T-IDX) = 'IF'
                  OR TOK-TEXT(WS-T-IDX) = 'PERFORM'
                  OR TOK-TEXT(WS-T-IDX) = 'GO'
                  OR TOK-TEXT(WS-T-IDX) = 'DISPLAY'
                  OR TOK-TEXT(WS-T-IDX) = 'STOP'.

           IF WS-CONST-DIGITS > 18 AND WS-HAS-VAR-OP = 'N'
               MOVE 'IKF5010I'   TO WS-DIAG-CODE
               MOVE 'W'          TO WS-DIAG-SEV
               MOVE WS-STMT-LINE TO WS-DIAG-LINE
               MOVE SPACES       TO WS-DIAG-TOK1 WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
           ELSE IF WS-ACCUM-DIGITS > 18 AND WS-HAS-VAR-OP = 'Y'
               MOVE 'IKF5011I'   TO WS-DIAG-CODE
               MOVE 'W'          TO WS-DIAG-SEV
               MOVE WS-STMT-LINE TO WS-DIAG-LINE
               MOVE SPACES       TO WS-DIAG-TOK1 WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST.

       5100-SKIP-TO-EQUALS.
           ADD 1 TO WS-T-IDX.

       5200-SCAN-COMPUTE-EXPR.
           MOVE TOK-TYPE(WS-T-IDX) TO WS-T-TYPE.
           MOVE TOK-TEXT(WS-T-IDX) TO WS-T-TEXT.

           IF WS-T-TYPE = 'OP' AND WS-T-TEXT = '/'
               ADD 1 TO WS-T-IDX
               IF WS-T-IDX <= COMM-TOK-COUNT
                   IF TOK-TEXT(WS-T-IDX) = 'ZERO'
                      OR TOK-TEXT(WS-T-IDX) = 'ZEROS'
                      OR TOK-TEXT(WS-T-IDX) = 'ZEROES'
                       MOVE 'IKF5003I'          TO WS-DIAG-CODE
                       MOVE 'E'                 TO WS-DIAG-SEV
                       MOVE TOK-LINE(WS-T-IDX)  TO WS-DIAG-LINE
                       MOVE SPACES              TO WS-DIAG-TOK1
                                                   WS-DIAG-TOK2
                       CALL 'IKFDIAG' USING IKF-COMM-AREA
                                            WS-DIAG-REQUEST
                   ELSE IF TOK-TYPE(WS-T-IDX) = 'NL'
                       MOVE TOK-TEXT(WS-T-IDX)  TO WS-LIT-BUF
                       MOVE TOK-LEN(WS-T-IDX)   TO WS-LIT-LEN
                       PERFORM 8200-CHECK-ZERO-NUMERIC-LIT
                       IF WS-IS-ZERO-LIT = 'Y'
                           MOVE 'IKF5003I'         TO WS-DIAG-CODE
                           MOVE 'E'                TO WS-DIAG-SEV
                           MOVE TOK-LINE(WS-T-IDX) TO WS-DIAG-LINE
                           MOVE SPACES             TO WS-DIAG-TOK1
                                                      WS-DIAG-TOK2
                           CALL 'IKFDIAG' USING IKF-COMM-AREA
                                                WS-DIAG-REQUEST
                       END-IF
                   END-IF
               END-IF
               GO TO 5200-EXPR-EXIT.

           IF WS-T-TYPE = 'NL'
               MOVE 'Y' TO WS-HAS-CONST-OP
               ADD TOK-LEN(WS-T-IDX) TO WS-CONST-DIGITS WS-ACCUM-DIGITS
               ADD 1 TO WS-T-IDX
               GO TO 5200-EXPR-EXIT.

           IF WS-T-TYPE = 'WD'
               IF WS-T-TEXT = 'TIME-OF-DAY'
                  OR WS-T-TEXT = 'CURRENT-DATE'
                   MOVE 'IKF5015I'          TO WS-DIAG-CODE
                   MOVE 'E'                 TO WS-DIAG-SEV
                   MOVE TOK-LINE(WS-T-IDX)  TO WS-DIAG-LINE
                   MOVE SPACES              TO WS-DIAG-TOK1 WS-DIAG-TOK2
                   CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               ELSE
                   MOVE WS-T-TEXT TO WS-LKP-NAME
                   PERFORM 8000-LOOKUP-SYMBOL
                   IF WS-LKP-IDX > 0
                       MOVE 'Y' TO WS-HAS-VAR-OP
                       ADD SYM-DIGITS(WS-LKP-IDX) TO WS-ACCUM-DIGITS
                   END-IF
               END-IF
               PERFORM 8100-SKIP-QUAL-AND-SUB
               GO TO 5200-EXPR-EXIT.

           ADD 1 TO WS-T-IDX.

       5200-EXPR-EXIT.
           EXIT.

      ******************************************************************
      * 6000-CHECK-IF-CODEGEN:                                         *
      * CATCHES NUMERIC LITERAL-TO-LITERAL COMPARISONS (IKF5013I)      *
      ******************************************************************
       6000-CHECK-IF-CODEGEN.
           ADD 1 TO WS-T-IDX.
           MOVE 'N' TO WS-PREV-NL WS-SEEN-COMP-OP.

           PERFORM 6100-SCAN-IF-TOKENS
               UNTIL WS-T-IDX > COMM-TOK-COUNT
                  OR TOK-TYPE(WS-T-IDX) = 'PE'
                  OR TOK-TEXT(WS-T-IDX) = 'THEN'
                  OR TOK-TEXT(WS-T-IDX) = 'MOVE'
                  OR TOK-TEXT(WS-T-IDX) = 'ADD'
                  OR TOK-TEXT(WS-T-IDX) = 'SUBTRACT'
                  OR TOK-TEXT(WS-T-IDX) = 'PERFORM'
                  OR TOK-TEXT(WS-T-IDX) = 'GO'
                  OR TOK-TEXT(WS-T-IDX) = 'DISPLAY'
                  OR TOK-TEXT(WS-T-IDX) = 'STOP'
                  OR TOK-TEXT(WS-T-IDX) = 'NEXT'.

       6100-SCAN-IF-TOKENS.
           MOVE TOK-TYPE(WS-T-IDX) TO WS-T-TYPE.
           MOVE TOK-TEXT(WS-T-IDX) TO WS-T-TEXT.

           IF WS-T-TEXT = 'TIME-OF-DAY' OR WS-T-TEXT = 'CURRENT-DATE'
               MOVE 'IKF5015I'          TO WS-DIAG-CODE
               MOVE 'E'                 TO WS-DIAG-SEV
               MOVE TOK-LINE(WS-T-IDX)  TO WS-DIAG-LINE
               MOVE SPACES              TO WS-DIAG-TOK1 WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               ADD 1 TO WS-T-IDX
               GO TO 6100-IF-EXIT.

           IF WS-T-TYPE = 'NL'
               IF WS-PREV-NL = 'Y' AND WS-SEEN-COMP-OP = 'Y'
                   MOVE 'IKF5013I'          TO WS-DIAG-CODE
                   MOVE 'E'                 TO WS-DIAG-SEV
                   MOVE TOK-LINE(WS-T-IDX)  TO WS-DIAG-LINE
                   MOVE SPACES              TO WS-DIAG-TOK1 WS-DIAG-TOK2
                   CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               END-IF
               MOVE 'Y' TO WS-PREV-NL
               MOVE 'N' TO WS-SEEN-COMP-OP
               ADD 1 TO WS-T-IDX
               GO TO 6100-IF-EXIT.

           IF WS-T-TYPE = 'OP'
              OR WS-T-TEXT = 'EQUAL' OR WS-T-TEXT = 'GREATER'
              OR WS-T-TEXT = 'LESS'
               MOVE 'Y' TO WS-SEEN-COMP-OP
               ADD 1 TO WS-T-IDX
               GO TO 6100-IF-EXIT.

           IF WS-T-TEXT = 'AND' OR WS-T-TEXT = 'OR'
              OR WS-T-TYPE = 'WD'
               MOVE 'N' TO WS-PREV-NL WS-SEEN-COMP-OP.

           ADD 1 TO WS-T-IDX.

       6100-IF-EXIT.
           EXIT.

      ******************************************************************
      * 7000-CHECK-EXHIBIT-LIMITS:                                     *
      * CHECKS EXHIBIT CHANGED >256 BYTES AND >120 CHAR IDENTIFIERS    *
      ******************************************************************
       7000-CHECK-EXHIBIT-LIMITS.
           ADD 1 TO WS-T-IDX.
           MOVE 'N' TO WS-EXH-CHANGED.

           PERFORM 7100-SCAN-EXHIBIT-OPS
               UNTIL WS-T-IDX > COMM-TOK-COUNT
                  OR TOK-TYPE(WS-T-IDX) = 'PE'
                  OR TOK-TEXT(WS-T-IDX) = 'ELSE'
                  OR TOK-TEXT(WS-T-IDX) = 'MOVE'
                  OR TOK-TEXT(WS-T-IDX) = 'ADD'
                  OR TOK-TEXT(WS-T-IDX) = 'SUBTRACT'
                  OR TOK-TEXT(WS-T-IDX) = 'IF'
                  OR TOK-TEXT(WS-T-IDX) = 'PERFORM'
                  OR TOK-TEXT(WS-T-IDX) = 'GO'
                  OR TOK-TEXT(WS-T-IDX) = 'DISPLAY'
                  OR TOK-TEXT(WS-T-IDX) = 'STOP'.

       7100-SCAN-EXHIBIT-OPS.
           MOVE TOK-TYPE(WS-T-IDX) TO WS-T-TYPE.
           MOVE TOK-TEXT(WS-T-IDX) TO WS-T-TEXT.

           IF WS-T-TEXT = 'CHANGED'
               MOVE 'Y' TO WS-EXH-CHANGED
               ADD 1 TO WS-T-IDX
               GO TO 7100-EXH-EXIT.

           IF WS-T-TEXT = 'NAMED'
               ADD 1 TO WS-T-IDX
               GO TO 7100-EXH-EXIT.

           IF WS-T-TYPE = 'WD'
               MOVE WS-T-TEXT TO WS-LKP-NAME
               PERFORM 8000-LOOKUP-SYMBOL
               IF WS-LKP-IDX > 0
                  AND WS-EXH-CHANGED = 'Y'
                  AND SYM-BYTE-LEN(WS-LKP-IDX) > 256
                   MOVE 'IKF5017I'          TO WS-DIAG-CODE
                   MOVE 'W'                 TO WS-DIAG-SEV
                   MOVE TOK-LINE(WS-T-IDX)  TO WS-DIAG-LINE
                   MOVE SPACES              TO WS-DIAG-TOK1 WS-DIAG-TOK2
                   CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               END-IF
               IF TOK-LEN(WS-T-IDX) > 120
                   MOVE 'IKF5018I'          TO WS-DIAG-CODE
                   MOVE 'W'                 TO WS-DIAG-SEV
                   MOVE TOK-LINE(WS-T-IDX)  TO WS-DIAG-LINE
                   MOVE SPACES              TO WS-DIAG-TOK1 WS-DIAG-TOK2
                   CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               END-IF.

           ADD 1 TO WS-T-IDX.

       7100-EXH-EXIT.
           EXIT.

      ******************************************************************
      * 8000-LOOKUP-SYMBOL, 8100-SKIP-QUAL-AND-SUB, 8200-ZERO-CHECK    *
      ******************************************************************
       8000-LOOKUP-SYMBOL.
           MOVE 0 TO WS-LKP-IDX.
           PERFORM 8010-FIND-SYM
               VARYING WS-S-IDX FROM 1 BY 1
               UNTIL WS-S-IDX > COMM-SYM-COUNT
                  OR WS-LKP-IDX > 0.

       8010-FIND-SYM.
           IF SYM-NAME(WS-S-IDX) = WS-LKP-NAME
               MOVE WS-S-IDX TO WS-LKP-IDX.

       8100-SKIP-QUAL-AND-SUB.
           ADD 1 TO WS-T-IDX.
           PERFORM 8110-SKIP-QUAL
               UNTIL WS-T-IDX > COMM-TOK-COUNT
                  OR (TOK-TEXT(WS-T-IDX) NOT = 'OF'
                  AND TOK-TEXT(WS-T-IDX) NOT = 'IN').
           IF WS-T-IDX <= COMM-TOK-COUNT
              AND TOK-TYPE(WS-T-IDX) = 'LP'
               ADD 1 TO WS-T-IDX
               PERFORM 8120-SKIP-SUBSCRIPT
                   UNTIL WS-T-IDX > COMM-TOK-COUNT
                      OR TOK-TYPE(WS-T-IDX) = 'RP'
               IF WS-T-IDX <= COMM-TOK-COUNT
                   ADD 1 TO WS-T-IDX
               END-IF.

       8110-SKIP-QUAL.
           ADD 2 TO WS-T-IDX.

       8120-SKIP-SUBSCRIPT.
           ADD 1 TO WS-T-IDX.

       8200-CHECK-ZERO-NUMERIC-LIT.
           MOVE 'Y' TO WS-IS-ZERO-LIT.
           PERFORM 8210-CHECK-ZERO-CHAR
               VARYING WS-LIT-I FROM 1 BY 1
               UNTIL WS-LIT-I > WS-LIT-LEN
                  OR WS-IS-ZERO-LIT = 'N'.

       8210-CHECK-ZERO-CHAR.
           IF WS-LIT-C(WS-LIT-I) NOT = '0'
              AND WS-LIT-C(WS-LIT-I) NOT = '.'
               MOVE 'N' TO WS-IS-ZERO-LIT.
