      ******************************************************************
      * PROGRAM-ID: IKFPH4                                             *
      * PURPOSE:    PHASE 4 - PROCEDURE DIVISION SYNTAX, VERB OPERAND  *
      *             CHECKS, PERFORM/GO/ALTER, AND COBOL-68 GUARDRAILS  *
      * AUTHOR:     Ian Stanley (github.com/iandstanley)               *
      * LICENSE:    MIT License                                        *
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. IKFPH4.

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
           05  WS-IN-IF                  PIC X(1) VALUE 'N'.
           05  WS-UNREACHABLE            PIC X(1) VALUE 'N'.
           05  WS-PARA-STMT-CNT          PIC S9(4) COMP VALUE 0.
           05  WS-PARA-HAS-EXIT          PIC X(1) VALUE 'N'.
           05  WS-PARA-LINE              PIC 9(5) VALUE 0.
           05  WS-PAREN-DEPTH            PIC S9(4) COMP VALUE 0.

       01  WS-SYM-LOOKUP.
           05  WS-LKP-NAME               PIC X(30) VALUE SPACES.
           05  WS-LKP-IDX                PIC S9(5) COMP VALUE 0.
           05  WS-S-IDX                  PIC S9(5) COMP VALUE 0.
           05  WS-OP1-TYPE               PIC X(2) VALUE SPACES.
           05  WS-OP1-TEXT               PIC X(30) VALUE SPACES.
           05  WS-OP1-SYM                PIC S9(5) COMP VALUE 0.
           05  WS-OP2-TYPE               PIC X(2) VALUE SPACES.
           05  WS-OP2-TEXT               PIC X(30) VALUE SPACES.
           05  WS-OP2-SYM                PIC S9(5) COMP VALUE 0.
           05  WS-GIV-FOUND              PIC X(1) VALUE 'N'.
           05  WS-OP-COUNT               PIC S9(4) COMP VALUE 0.
           05  WS-THRU-NAME              PIC X(30) VALUE SPACES.
           05  WS-THRU-IDX               PIC S9(5) COMP VALUE 0.
           05  WS-PREV-NOT               PIC X(1) VALUE 'N'.
           05  WS-SEEN-REL               PIC X(1) VALUE 'N'.

       01  WS-DIAG-REQUEST.
           05  WS-DIAG-CODE              PIC X(8)    VALUE SPACES.
           05  WS-DIAG-SEV               PIC X(1)    VALUE SPACES.
           05  WS-DIAG-LINE              PIC 9(5)    VALUE 0.
           05  WS-DIAG-TOK1              PIC X(64)   VALUE SPACES.
           05  WS-DIAG-TOK2              PIC X(64)   VALUE SPACES.

       LINKAGE SECTION.
       COPY IKFCOMM.

       PROCEDURE DIVISION USING IKF-COMM-AREA.
       0000-PH4-MAIN.
           PERFORM 1000-FIND-PROCEDURE-DIVISION.
           IF WS-PROC-START-IDX = 0
               GO TO 0000-PH4-EXIT.

           MOVE WS-PROC-START-IDX TO WS-T-IDX.
           MOVE 'N' TO WS-IN-IF WS-UNREACHABLE WS-PARA-HAS-EXIT.
           MOVE 0   TO WS-PARA-STMT-CNT WS-PAREN-DEPTH.

           PERFORM 2000-PARSE-PROCEDURE-STREAM
               UNTIL WS-T-IDX > COMM-TOK-COUNT
                  OR COMM-ABORT-FLAG = 'Y'.

           PERFORM 2090-CHECK-PARA-EXIT-RULE.

       0000-PH4-EXIT.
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
      * 2000-PARSE-PROCEDURE-STREAM:                                   *
      * HANDLES PARAGRAPH HEADERS, SENTENCE PERIODS, AND VERB DISPATCH *
      ******************************************************************
       2000-PARSE-PROCEDURE-STREAM.
           MOVE TOK-TYPE(WS-T-IDX) TO WS-T-TYPE.
           MOVE TOK-AREA(WS-T-IDX) TO WS-T-AREA.
           MOVE TOK-LINE(WS-T-IDX) TO WS-T-LINE.
           MOVE TOK-TEXT(WS-T-IDX) TO WS-T-TEXT.

           IF WS-T-TYPE = 'PE'
               PERFORM 2080-END-OF-SENTENCE
               ADD 1 TO WS-T-IDX
               GO TO 2000-STREAM-EXIT.

           IF WS-T-AREA = 'A' AND WS-T-TYPE = 'WD'
               PERFORM 2090-CHECK-PARA-EXIT-RULE
               MOVE 0          TO WS-PARA-STMT-CNT
               MOVE 'N'        TO WS-PARA-HAS-EXIT
               MOVE 'N'        TO WS-UNREACHABLE
               MOVE WS-T-LINE  TO WS-PARA-LINE
               ADD 1 TO WS-T-IDX
               IF WS-T-IDX <= COMM-TOK-COUNT
                  AND TOK-TEXT(WS-T-IDX) = 'SECTION'
                   ADD 1 TO WS-T-IDX
               END-IF
               IF WS-T-IDX <= COMM-TOK-COUNT
                  AND TOK-TYPE(WS-T-IDX) = 'PE'
                   ADD 1 TO WS-T-IDX
               END-IF
               GO TO 2000-STREAM-EXIT.

           IF WS-T-TYPE = 'WD'
               PERFORM 2100-CHECK-COBOL85-CONSTRUCTS
               IF WS-T-TEXT = 'ELSE' OR WS-T-TEXT = 'OTHERWISE'
                   PERFORM 2200-HANDLE-ELSE-CLAUSE
                   GO TO 2000-STREAM-EXIT
               END-IF
               IF WS-T-TEXT = 'NEXT'
                  AND WS-T-IDX < COMM-TOK-COUNT
                  AND TOK-TEXT(WS-T-IDX + 1) = 'SENTENCE'
                   ADD 2 TO WS-T-IDX
                   GO TO 2000-STREAM-EXIT
               END-IF
               PERFORM 2300-DISPATCH-VERB
               GO TO 2000-STREAM-EXIT.

           MOVE 'IKF4003I'  TO WS-DIAG-CODE.
           MOVE 'E'         TO WS-DIAG-SEV.
           MOVE WS-T-LINE   TO WS-DIAG-LINE.
           MOVE WS-T-TEXT   TO WS-DIAG-TOK1.
           MOVE SPACES      TO WS-DIAG-TOK2.
           CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST.
           ADD 1 TO WS-T-IDX.

       2000-STREAM-EXIT.
           EXIT.

       2080-END-OF-SENTENCE.
           IF WS-PAREN-DEPTH > 0
               MOVE 'IKF4006I'   TO WS-DIAG-CODE
               MOVE 'E'          TO WS-DIAG-SEV
               MOVE WS-STMT-LINE TO WS-DIAG-LINE
               MOVE WS-CUR-VERB  TO WS-DIAG-TOK1
               MOVE SPACES       TO WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
           ELSE IF WS-PAREN-DEPTH < 0
               MOVE 'IKF4010I'   TO WS-DIAG-CODE
               MOVE 'E'          TO WS-DIAG-SEV
               MOVE WS-STMT-LINE TO WS-DIAG-LINE
               MOVE WS-CUR-VERB  TO WS-DIAG-TOK1
               MOVE SPACES       TO WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST.
           MOVE 0   TO WS-PAREN-DEPTH.
           MOVE 'N' TO WS-IN-IF.

       2090-CHECK-PARA-EXIT-RULE.
           IF WS-PARA-HAS-EXIT = 'Y' AND WS-PARA-STMT-CNT > 1
               MOVE 'IKF4022I'   TO WS-DIAG-CODE
               MOVE 'E'          TO WS-DIAG-SEV
               MOVE WS-PARA-LINE TO WS-DIAG-LINE
               MOVE SPACES       TO WS-DIAG-TOK1 WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST.

      ******************************************************************
      * 2100-CHECK-COBOL85-CONSTRUCTS:                                 *
      * FLAGS COBOL-74/85 SCOPE TERMINATORS AND POST-1968 VERBS        *
      ******************************************************************
       2100-CHECK-COBOL85-CONSTRUCTS.
           IF WS-T-TEXT = 'END-IF' OR WS-T-TEXT = 'END-PERFORM'
              OR WS-T-TEXT = 'END-READ' OR WS-T-TEXT = 'END-WRITE'
              OR WS-T-TEXT = 'END-COMPUTE' OR WS-T-TEXT = 'END-ADD'
              OR WS-T-TEXT = 'END-SUBTRACT' OR WS-T-TEXT = 'END-MULTIPLY'
              OR WS-T-TEXT = 'END-DIVIDE' OR WS-T-TEXT = 'END-SEARCH'
              OR WS-T-TEXT = 'END-CALL' OR WS-T-TEXT = 'EVALUATE'
              OR WS-T-TEXT = 'INITIALIZE' OR WS-T-TEXT = 'CONTINUE'
              OR WS-T-TEXT = 'STRING' OR WS-T-TEXT = 'UNSTRING'
              OR WS-T-TEXT = 'INSPECT'
               MOVE 'IKF4003I'  TO WS-DIAG-CODE
               MOVE 'E'         TO WS-DIAG-SEV
               MOVE WS-T-LINE   TO WS-DIAG-LINE
               MOVE WS-T-TEXT   TO WS-DIAG-TOK1
               MOVE SPACES      TO WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST.

       2200-HANDLE-ELSE-CLAUSE.
           IF WS-IN-IF = 'N'
               MOVE 'IKF4017I'  TO WS-DIAG-CODE
               MOVE 'E'         TO WS-DIAG-SEV
               MOVE WS-T-LINE   TO WS-DIAG-LINE
               MOVE SPACES      TO WS-DIAG-TOK1 WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST.
           ADD 1 TO WS-T-IDX.

      ******************************************************************
      * 2300-DISPATCH-VERB:                                            *
      * VALIDATES VERB RECOGNITION, REACHABILITY, AND OPERAND SYNTAX   *
      ******************************************************************
       2300-DISPATCH-VERB.
           MOVE WS-T-TEXT TO WS-CUR-VERB.
           MOVE WS-T-LINE TO WS-STMT-LINE.
           ADD 1 TO WS-PARA-STMT-CNT.

           IF WS-UNREACHABLE = 'Y'
               MOVE 'IKF4096I'   TO WS-DIAG-CODE
               MOVE 'W'          TO WS-DIAG-SEV
               MOVE WS-STMT-LINE TO WS-DIAG-LINE
               MOVE WS-CUR-VERB  TO WS-DIAG-TOK1
               MOVE SPACES       TO WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST.

           IF WS-CUR-VERB = 'MOVE'
               PERFORM 3000-CHECK-MOVE-STMT
           ELSE IF WS-CUR-VERB = 'ADD' OR WS-CUR-VERB = 'SUBTRACT'
                OR WS-CUR-VERB = 'MULTIPLY' OR WS-CUR-VERB = 'DIVIDE'
               PERFORM 3100-CHECK-ARITH-STMT
           ELSE IF WS-CUR-VERB = 'COMPUTE'
               PERFORM 3200-CHECK-COMPUTE-STMT
           ELSE IF WS-CUR-VERB = 'IF'
               PERFORM 3300-CHECK-IF-STMT
           ELSE IF WS-CUR-VERB = 'PERFORM'
               PERFORM 3400-CHECK-PERFORM-STMT
           ELSE IF WS-CUR-VERB = 'GO'
               PERFORM 3500-CHECK-GOTO-STMT
           ELSE IF WS-CUR-VERB = 'ALTER'
               PERFORM 3600-CHECK-ALTER-STMT
           ELSE IF WS-CUR-VERB = 'OPEN'
               PERFORM 3700-CHECK-OPEN-STMT
           ELSE IF WS-CUR-VERB = 'CLOSE' OR WS-CUR-VERB = 'READ'
                OR WS-CUR-VERB = 'WRITE' OR WS-CUR-VERB = 'REWRITE'
               PERFORM 3800-CHECK-IO-STMT
           ELSE IF WS-CUR-VERB = 'EXIT'
               MOVE 'Y' TO WS-PARA-HAS-EXIT
               ADD 1 TO WS-T-IDX
           ELSE IF WS-CUR-VERB = 'STOP'
               ADD 1 TO WS-T-IDX
               IF WS-T-IDX <= COMM-TOK-COUNT
                  AND TOK-TEXT(WS-T-IDX) = 'RUN'
                   IF WS-IN-IF = 'N'
                       MOVE 'Y' TO WS-UNREACHABLE
                   END-IF
                   ADD 1 TO WS-T-IDX
               END-IF
           ELSE IF WS-CUR-VERB = 'GOBACK'
               IF WS-IN-IF = 'N'
                   MOVE 'Y' TO WS-UNREACHABLE
               END-IF
               ADD 1 TO WS-T-IDX
           ELSE IF WS-CUR-VERB = 'DISPLAY' OR WS-CUR-VERB = 'ACCEPT'
                OR WS-CUR-VERB = 'CALL' OR WS-CUR-VERB = 'SET'
                OR WS-CUR-VERB = 'SEARCH' OR WS-CUR-VERB = 'SORT'
                OR WS-CUR-VERB = 'RELEASE' OR WS-CUR-VERB = 'RETURN'
                OR WS-CUR-VERB = 'EXAMINE' OR WS-CUR-VERB = 'TRANSFORM'
                OR WS-CUR-VERB = 'EXHIBIT' OR WS-CUR-VERB = 'NOTE'
                OR WS-CUR-VERB = 'ENTER' OR WS-CUR-VERB = 'ENTRY'
               PERFORM 3900-ADVANCE-TO-NEXT-VERB
           ELSE
               MOVE 'IKF4003I'   TO WS-DIAG-CODE
               MOVE 'E'          TO WS-DIAG-SEV
               MOVE WS-STMT-LINE TO WS-DIAG-LINE
               MOVE WS-CUR-VERB  TO WS-DIAG-TOK1
               MOVE SPACES       TO WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               ADD 1 TO WS-T-IDX.

      ******************************************************************
      * 3000-CHECK-MOVE-STMT: CHECKS SENDING/RECEIVING COMPATIBILITY   *
      ******************************************************************
       3000-CHECK-MOVE-STMT.
           ADD 1 TO WS-T-IDX.
           IF WS-T-IDX <= COMM-TOK-COUNT
              AND (TOK-TEXT(WS-T-IDX) = 'CORR'
                OR TOK-TEXT(WS-T-IDX) = 'CORRESPONDING')
               PERFORM 3900-ADVANCE-TO-NEXT-VERB
               GO TO 3000-MOVE-EXIT.

           IF WS-T-IDX <= COMM-TOK-COUNT
              AND TOK-TEXT(WS-T-IDX) = 'ALL'
               ADD 1 TO WS-T-IDX.

           IF WS-T-IDX > COMM-TOK-COUNT
              OR TOK-TYPE(WS-T-IDX) = 'PE'
               MOVE 'IKF4002I'   TO WS-DIAG-CODE
               MOVE 'E'          TO WS-DIAG-SEV
               MOVE WS-STMT-LINE TO WS-DIAG-LINE
               MOVE 'MOVE'       TO WS-DIAG-TOK1
               MOVE SPACES       TO WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               GO TO 3000-MOVE-EXIT.

           MOVE TOK-TYPE(WS-T-IDX) TO WS-OP1-TYPE.
           MOVE TOK-TEXT(WS-T-IDX) TO WS-OP1-TEXT.
           MOVE WS-OP1-TEXT        TO WS-LKP-NAME.
           PERFORM 8000-LOOKUP-SYMBOL.
           MOVE WS-LKP-IDX         TO WS-OP1-SYM.
           PERFORM 8100-SKIP-QUAL-AND-SUB.

           IF WS-T-IDX > COMM-TOK-COUNT
              OR TOK-TEXT(WS-T-IDX) NOT = 'TO'
               MOVE 'IKF4007I'   TO WS-DIAG-CODE
               MOVE 'E'          TO WS-DIAG-SEV
               MOVE WS-STMT-LINE TO WS-DIAG-LINE
               MOVE 'TO'         TO WS-DIAG-TOK1
               MOVE 'MOVE'       TO WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               GO TO 3000-MOVE-EXIT.

           ADD 1 TO WS-T-IDX.
           PERFORM 3010-CHECK-MOVE-TARGET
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

       3000-MOVE-EXIT.
           EXIT.

       3010-CHECK-MOVE-TARGET.
           IF TOK-TYPE(WS-T-IDX) = 'CM'
               ADD 1 TO WS-T-IDX
               GO TO 3010-TGT-EXIT.

           IF TOK-TYPE(WS-T-IDX) NOT = 'WD'
               MOVE 'IKF4052I'          TO WS-DIAG-CODE
               MOVE 'E'                 TO WS-DIAG-SEV
               MOVE TOK-LINE(WS-T-IDX)  TO WS-DIAG-LINE
               MOVE TOK-TEXT(WS-T-IDX)  TO WS-DIAG-TOK1
               MOVE 'MOVE'              TO WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               ADD 1 TO WS-T-IDX
               GO TO 3010-TGT-EXIT.

           MOVE TOK-TEXT(WS-T-IDX) TO WS-OP2-TEXT WS-LKP-NAME.
           PERFORM 8000-LOOKUP-SYMBOL.
           MOVE WS-LKP-IDX TO WS-OP2-SYM.

           IF WS-OP2-SYM > 0
              AND SYM-CATEGORY(WS-OP2-SYM) = 'N'
               IF WS-OP1-TYPE = 'AL'
                  OR (WS-OP1-SYM > 0
                      AND (SYM-CATEGORY(WS-OP1-SYM) = 'A'
                        OR SYM-CATEGORY(WS-OP1-SYM) = 'X'))
                   MOVE 'IKF4044I'          TO WS-DIAG-CODE
                   MOVE 'C'                 TO WS-DIAG-SEV
                   MOVE TOK-LINE(WS-T-IDX)  TO WS-DIAG-LINE
                   MOVE WS-OP1-TEXT         TO WS-DIAG-TOK1
                   MOVE WS-OP2-TEXT         TO WS-DIAG-TOK2
                   CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               END-IF.

           PERFORM 8100-SKIP-QUAL-AND-SUB.

       3010-TGT-EXIT.
           EXIT.

      ******************************************************************
      * 3100-CHECK-ARITH-STMT: ADD / SUBTRACT / MULTIPLY / DIVIDE      *
      ******************************************************************
       3100-CHECK-ARITH-STMT.
           ADD 1 TO WS-T-IDX.
           MOVE 'N' TO WS-GIV-FOUND.
           MOVE 0   TO WS-OP-COUNT.

           PERFORM 3110-SCAN-ARITH-TOKENS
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

           IF WS-GIV-FOUND = 'Y' AND WS-OP-COUNT < 2
               MOVE 'IKF4024I'   TO WS-DIAG-CODE
               MOVE 'E'          TO WS-DIAG-SEV
               MOVE WS-STMT-LINE TO WS-DIAG-LINE
               MOVE SPACES       TO WS-DIAG-TOK1 WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST.

       3110-SCAN-ARITH-TOKENS.
           MOVE TOK-TYPE(WS-T-IDX) TO WS-T-TYPE.
           MOVE TOK-TEXT(WS-T-IDX) TO WS-T-TEXT.

           IF WS-T-TEXT = 'GIVING'
               MOVE 'Y' TO WS-GIV-FOUND
               ADD 1 TO WS-T-IDX
               IF WS-T-IDX <= COMM-TOK-COUNT
                  AND TOK-TYPE(WS-T-IDX) = 'WD'
                   MOVE TOK-TEXT(WS-T-IDX) TO WS-LKP-NAME
                   PERFORM 8000-LOOKUP-SYMBOL
                   IF WS-LKP-IDX > 0
                      AND SYM-CATEGORY(WS-LKP-IDX) NOT = 'N'
                      AND SYM-CATEGORY(WS-LKP-IDX) NOT = 'E'
                       MOVE 'IKF4023I'          TO WS-DIAG-CODE
                       MOVE 'E'                 TO WS-DIAG-SEV
                       MOVE TOK-LINE(WS-T-IDX)  TO WS-DIAG-LINE
                       MOVE WS-LKP-NAME         TO WS-DIAG-TOK1
                       MOVE SPACES              TO WS-DIAG-TOK2
                       CALL 'IKFDIAG' USING IKF-COMM-AREA
                                            WS-DIAG-REQUEST
                   END-IF
               END-IF
               GO TO 3110-ARITH-EXIT.

           IF WS-T-TEXT = 'TO' OR WS-T-TEXT = 'FROM'
              OR WS-T-TEXT = 'BY' OR WS-T-TEXT = 'INTO'
              OR WS-T-TEXT = 'ROUNDED' OR WS-T-TEXT = 'ON'
              OR WS-T-TEXT = 'SIZE' OR WS-T-TEXT = 'ERROR'
              OR WS-T-TEXT = 'REMAINDER' OR WS-T-TYPE = 'CM'
               ADD 1 TO WS-T-IDX
               GO TO 3110-ARITH-EXIT.

           IF WS-T-TYPE = 'AL'
               MOVE 'IKF4019I'          TO WS-DIAG-CODE
               MOVE 'E'                 TO WS-DIAG-SEV
               MOVE TOK-LINE(WS-T-IDX)  TO WS-DIAG-LINE
               MOVE WS-T-TEXT           TO WS-DIAG-TOK1
               MOVE WS-CUR-VERB         TO WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               ADD 1 TO WS-T-IDX
               GO TO 3110-ARITH-EXIT.

           IF WS-T-TYPE = 'NL'
               ADD 1 TO WS-OP-COUNT
               ADD 1 TO WS-T-IDX
               GO TO 3110-ARITH-EXIT.

           IF WS-T-TYPE = 'WD'
               ADD 1 TO WS-OP-COUNT
               MOVE WS-T-TEXT TO WS-LKP-NAME
               PERFORM 8000-LOOKUP-SYMBOL
               IF WS-LKP-IDX > 0
                  AND SYM-CATEGORY(WS-LKP-IDX) NOT = 'N'
                  AND SYM-CATEGORY(WS-LKP-IDX) NOT = 'E'
                   MOVE 'IKF4019I'          TO WS-DIAG-CODE
                   MOVE 'E'                 TO WS-DIAG-SEV
                   MOVE TOK-LINE(WS-T-IDX)  TO WS-DIAG-LINE
                   MOVE WS-T-TEXT           TO WS-DIAG-TOK1
                   MOVE WS-CUR-VERB         TO WS-DIAG-TOK2
                   CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               END-IF
               PERFORM 8100-SKIP-QUAL-AND-SUB
               GO TO 3110-ARITH-EXIT.

           ADD 1 TO WS-T-IDX.

       3110-ARITH-EXIT.
           EXIT.

      ******************************************************************
      * 3200-CHECK-COMPUTE-STMT: CHECKS TARGET AND PARENTHESES         *
      ******************************************************************
       3200-CHECK-COMPUTE-STMT.
           ADD 1 TO WS-T-IDX.
           IF WS-T-IDX <= COMM-TOK-COUNT
              AND TOK-TYPE(WS-T-IDX) = 'WD'
               MOVE TOK-TEXT(WS-T-IDX) TO WS-LKP-NAME
               PERFORM 8000-LOOKUP-SYMBOL
               IF WS-LKP-IDX > 0
                  AND SYM-CATEGORY(WS-LKP-IDX) NOT = 'N'
                  AND SYM-CATEGORY(WS-LKP-IDX) NOT = 'E'
                   MOVE 'IKF4023I'          TO WS-DIAG-CODE
                   MOVE 'E'                 TO WS-DIAG-SEV
                   MOVE TOK-LINE(WS-T-IDX)  TO WS-DIAG-LINE
                   MOVE WS-LKP-NAME         TO WS-DIAG-TOK1
                   MOVE SPACES              TO WS-DIAG-TOK2
                   CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               END-IF.
           PERFORM 3900-ADVANCE-TO-NEXT-VERB.

      ******************************************************************
      * 3300-CHECK-IF-STMT: CHECKS CONDITIONS, LITERALS, DOUBLE NOT    *
      ******************************************************************
       3300-CHECK-IF-STMT.
           MOVE 'Y' TO WS-IN-IF.
           ADD 1 TO WS-T-IDX.
           MOVE 'N' TO WS-PREV-NOT WS-SEEN-REL.
           MOVE SPACES TO WS-OP1-TYPE WS-OP2-TYPE.
           MOVE 0 TO WS-OP1-SYM WS-OP2-SYM.

           IF WS-T-IDX <= COMM-TOK-COUNT
              AND (TOK-TYPE(WS-T-IDX) = 'NL' OR TOK-TYPE(WS-T-IDX) = 'AL')
               MOVE TOK-TYPE(WS-T-IDX) TO WS-OP1-TYPE
               ADD 1 TO WS-T-IDX
           ELSE IF WS-T-IDX <= COMM-TOK-COUNT
              AND TOK-TYPE(WS-T-IDX) = 'WD'
               MOVE TOK-TYPE(WS-T-IDX) TO WS-OP1-TYPE
               MOVE TOK-TEXT(WS-T-IDX) TO WS-LKP-NAME
               PERFORM 8000-LOOKUP-SYMBOL
               MOVE WS-LKP-IDX TO WS-OP1-SYM
               PERFORM 8100-SKIP-QUAL-AND-SUB.

           PERFORM 3310-SCAN-IF-COND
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

           IF WS-T-IDX <= COMM-TOK-COUNT
              AND TOK-TEXT(WS-T-IDX) = 'THEN'
               ADD 1 TO WS-T-IDX.

       3310-SCAN-IF-COND.
           MOVE TOK-TYPE(WS-T-IDX) TO WS-T-TYPE.
           MOVE TOK-TEXT(WS-T-IDX) TO WS-T-TEXT.

           IF WS-T-TYPE = 'LP'
               ADD 1 TO WS-PAREN-DEPTH
               ADD 1 TO WS-T-IDX
               GO TO 3310-COND-EXIT.

           IF WS-T-TYPE = 'RP'
               SUBTRACT 1 FROM WS-PAREN-DEPTH
               ADD 1 TO WS-T-IDX
               GO TO 3310-COND-EXIT.

           IF WS-T-TEXT = 'NOT'
               IF WS-PREV-NOT = 'Y'
                   MOVE 'IKF4028I'          TO WS-DIAG-CODE
                   MOVE 'W'                 TO WS-DIAG-SEV
                   MOVE TOK-LINE(WS-T-IDX)  TO WS-DIAG-LINE
                   MOVE SPACES              TO WS-DIAG-TOK1 WS-DIAG-TOK2
                   CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               END-IF
               MOVE 'Y' TO WS-PREV-NOT
               ADD 1 TO WS-T-IDX
               GO TO 3310-COND-EXIT.

           MOVE 'N' TO WS-PREV-NOT.

           IF WS-T-TYPE = 'OP'
              OR WS-T-TEXT = 'EQUAL' OR WS-T-TEXT = 'GREATER'
              OR WS-T-TEXT = 'LESS' OR WS-T-TEXT = 'NUMERIC'
              OR WS-T-TEXT = 'ALPHABETIC' OR WS-T-TEXT = 'POSITIVE'
              OR WS-T-TEXT = 'NEGATIVE' OR WS-T-TEXT = 'ZERO'
               MOVE 'Y' TO WS-SEEN-REL
               ADD 1 TO WS-T-IDX
               GO TO 3310-COND-EXIT.

           IF WS-T-TYPE = 'NL' OR WS-T-TYPE = 'AL'
               IF (WS-OP1-TYPE = 'NL' OR WS-OP1-TYPE = 'AL')
                  AND WS-SEEN-REL = 'Y'
                   MOVE 'IKF4012I'          TO WS-DIAG-CODE
                   MOVE 'E'                 TO WS-DIAG-SEV
                   MOVE TOK-LINE(WS-T-IDX)  TO WS-DIAG-LINE
                   MOVE SPACES              TO WS-DIAG-TOK1 WS-DIAG-TOK2
                   CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               END-IF
               ADD 1 TO WS-T-IDX
               GO TO 3310-COND-EXIT.

           ADD 1 TO WS-T-IDX.

       3310-COND-EXIT.
           EXIT.

      ******************************************************************
      * 3400-CHECK-PERFORM-STMT:                                       *
      * REJECTS INLINE PERFORM AND CHECKS 'THRU' PARAGRAPH ORDERING    *
      ******************************************************************
       3400-CHECK-PERFORM-STMT.
           ADD 1 TO WS-T-IDX.
           IF WS-T-IDX > COMM-TOK-COUNT
              OR TOK-TYPE(WS-T-IDX) NOT = 'WD'
              OR TOK-TEXT(WS-T-IDX) = 'UNTIL'
              OR TOK-TEXT(WS-T-IDX) = 'VARYING'
              OR TOK-TEXT(WS-T-IDX) = 'TIMES'
               MOVE 'IKF4050I'   TO WS-DIAG-CODE
               MOVE 'E'          TO WS-DIAG-SEV
               MOVE WS-STMT-LINE TO WS-DIAG-LINE
               MOVE 'PROC-NAME'  TO WS-DIAG-TOK1
               MOVE 'INLINE'     TO WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               GO TO 3400-PERF-EXIT.

           MOVE TOK-TEXT(WS-T-IDX) TO WS-OP1-TEXT WS-LKP-NAME.
           PERFORM 8000-LOOKUP-SYMBOL.
           MOVE WS-LKP-IDX TO WS-OP1-SYM.
           ADD 1 TO WS-T-IDX.

           IF WS-T-IDX <= COMM-TOK-COUNT
              AND (TOK-TEXT(WS-T-IDX) = 'THRU'
                OR TOK-TEXT(WS-T-IDX) = 'THROUGH')
               ADD 1 TO WS-T-IDX
               IF WS-T-IDX > COMM-TOK-COUNT
                  OR TOK-TYPE(WS-T-IDX) NOT = 'WD'
                   MOVE 'IKF4037I'   TO WS-DIAG-CODE
                   MOVE 'E'          TO WS-DIAG-SEV
                   MOVE WS-STMT-LINE TO WS-DIAG-LINE
                   MOVE SPACES       TO WS-DIAG-TOK1 WS-DIAG-TOK2
                   CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               ELSE
                   MOVE TOK-TEXT(WS-T-IDX) TO WS-THRU-NAME WS-LKP-NAME
                   PERFORM 8000-LOOKUP-SYMBOL
                   MOVE WS-LKP-IDX TO WS-THRU-IDX
                   IF WS-OP1-SYM > 0 AND WS-THRU-IDX > 0
                      AND SYM-DEF-LINE(WS-THRU-IDX)
                          < SYM-DEF-LINE(WS-OP1-SYM)
                       MOVE 'IKF4036I'   TO WS-DIAG-CODE
                       MOVE 'W'          TO WS-DIAG-SEV
                       MOVE WS-STMT-LINE TO WS-DIAG-LINE
                       MOVE WS-OP1-TEXT  TO WS-DIAG-TOK1
                       MOVE WS-THRU-NAME TO WS-DIAG-TOK2
                       CALL 'IKFDIAG' USING IKF-COMM-AREA
                                            WS-DIAG-REQUEST
                   END-IF
                   ADD 1 TO WS-T-IDX
               END-IF.

           PERFORM 3900-ADVANCE-TO-NEXT-VERB.

       3400-PERF-EXIT.
           EXIT.

      ******************************************************************
      * 3500-CHECK-GOTO-STMT & 3600-CHECK-ALTER-STMT                   *
      ******************************************************************
       3500-CHECK-GOTO-STMT.
           ADD 1 TO WS-T-IDX.
           IF WS-T-IDX <= COMM-TOK-COUNT
              AND TOK-TEXT(WS-T-IDX) = 'TO'
               ADD 1 TO WS-T-IDX.

           IF WS-T-IDX <= COMM-TOK-COUNT
              AND TOK-TYPE(WS-T-IDX) = 'PE'
               MOVE 'IKF4015I'   TO WS-DIAG-CODE
               MOVE 'E'          TO WS-DIAG-SEV
               MOVE WS-STMT-LINE TO WS-DIAG-LINE
               MOVE SPACES       TO WS-DIAG-TOK1 WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               GO TO 3500-GOTO-EXIT.

           IF WS-IN-IF = 'N'
               MOVE 'Y' TO WS-UNREACHABLE.

           PERFORM 3900-ADVANCE-TO-NEXT-VERB.

       3500-GOTO-EXIT.
           EXIT.

       3600-CHECK-ALTER-STMT.
           ADD 1 TO WS-T-IDX.
           IF WS-T-IDX <= COMM-TOK-COUNT
              AND TOK-TYPE(WS-T-IDX) = 'WD'
               MOVE TOK-TEXT(WS-T-IDX) TO WS-LKP-NAME
               PERFORM 8000-LOOKUP-SYMBOL
               IF WS-LKP-IDX > 0
                  AND SYM-SECTION(WS-LKP-IDX) NOT = 'P'
                   MOVE 'IKF4031I'   TO WS-DIAG-CODE
                   MOVE 'E'          TO WS-DIAG-SEV
                   MOVE WS-STMT-LINE TO WS-DIAG-LINE
                   MOVE SPACES       TO WS-DIAG-TOK1 WS-DIAG-TOK2
                   CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               END-IF.
           PERFORM 3900-ADVANCE-TO-NEXT-VERB.

      ******************************************************************
      * 3700-CHECK-OPEN-STMT & 3800-CHECK-IO-STMT                      *
      ******************************************************************
       3700-CHECK-OPEN-STMT.
           ADD 1 TO WS-T-IDX.
           IF WS-T-IDX > COMM-TOK-COUNT
              OR (TOK-TEXT(WS-T-IDX) NOT = 'INPUT'
              AND TOK-TEXT(WS-T-IDX) NOT = 'OUTPUT'
              AND TOK-TEXT(WS-T-IDX) NOT = 'I-O')
               MOVE 'IKF4041I'   TO WS-DIAG-CODE
               MOVE 'E'          TO WS-DIAG-SEV
               MOVE WS-STMT-LINE TO WS-DIAG-LINE
               IF WS-T-IDX <= COMM-TOK-COUNT
                   MOVE TOK-TEXT(WS-T-IDX) TO WS-DIAG-TOK1
               ELSE
                   MOVE 'EOF' TO WS-DIAG-TOK1
               END-IF
               MOVE SPACES TO WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST.
           PERFORM 3900-ADVANCE-TO-NEXT-VERB.

       3800-CHECK-IO-STMT.
           ADD 1 TO WS-T-IDX.
           IF WS-T-IDX > COMM-TOK-COUNT
              OR TOK-TYPE(WS-T-IDX) NOT = 'WD'
               MOVE 'IKF4042I'   TO WS-DIAG-CODE
               MOVE 'E'          TO WS-DIAG-SEV
               MOVE WS-STMT-LINE TO WS-DIAG-LINE
               MOVE WS-CUR-VERB  TO WS-DIAG-TOK1
               MOVE SPACES       TO WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               GO TO 3800-IO-EXIT.

           IF WS-CUR-VERB = 'OPEN' OR WS-CUR-VERB = 'CLOSE'
              OR WS-CUR-VERB = 'READ'
               MOVE TOK-TEXT(WS-T-IDX) TO WS-LKP-NAME
               PERFORM 8000-LOOKUP-SYMBOL
               IF WS-LKP-IDX > 0
                  AND SYM-CATEGORY(WS-LKP-IDX) NOT = 'F'
                   MOVE 'IKF4042I'   TO WS-DIAG-CODE
                   MOVE 'E'          TO WS-DIAG-SEV
                   MOVE WS-STMT-LINE TO WS-DIAG-LINE
                   MOVE WS-CUR-VERB  TO WS-DIAG-TOK1
                   MOVE WS-LKP-NAME  TO WS-DIAG-TOK2
                   CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               END-IF.

           PERFORM 3900-ADVANCE-TO-NEXT-VERB.

       3800-IO-EXIT.
           EXIT.

      ******************************************************************
      * 3900-ADVANCE-TO-NEXT-VERB:                                     *
      * ADVANCES TOKEN POINTER TO NEXT VERB, ELSE, OR SENTENCE PERIOD  *
      ******************************************************************
       3900-ADVANCE-TO-NEXT-VERB.
           PERFORM 3910-STEP-TO-VERB
               UNTIL WS-T-IDX > COMM-TOK-COUNT
                  OR TOK-TYPE(WS-T-IDX) = 'PE'
                  OR (TOK-AREA(WS-T-IDX) = 'A'
                      AND TOK-TYPE(WS-T-IDX) = 'WD')
                  OR (TOK-TYPE(WS-T-IDX) = 'WD'
                      AND (TOK-TEXT(WS-T-IDX) = 'ELSE'
                        OR TOK-TEXT(WS-T-IDX) = 'OTHERWISE'
                        OR TOK-TEXT(WS-T-IDX) = 'MOVE'
                        OR TOK-TEXT(WS-T-IDX) = 'ADD'
                        OR TOK-TEXT(WS-T-IDX) = 'SUBTRACT'
                        OR TOK-TEXT(WS-T-IDX) = 'MULTIPLY'
                        OR TOK-TEXT(WS-T-IDX) = 'DIVIDE'
                        OR TOK-TEXT(WS-T-IDX) = 'COMPUTE'
                        OR TOK-TEXT(WS-T-IDX) = 'IF'
                        OR TOK-TEXT(WS-T-IDX) = 'PERFORM'
                        OR TOK-TEXT(WS-T-IDX) = 'GO'
                        OR TOK-TEXT(WS-T-IDX) = 'ALTER'
                        OR TOK-TEXT(WS-T-IDX) = 'OPEN'
                        OR TOK-TEXT(WS-T-IDX) = 'CLOSE'
                        OR TOK-TEXT(WS-T-IDX) = 'READ'
                        OR TOK-TEXT(WS-T-IDX) = 'WRITE'
                        OR TOK-TEXT(WS-T-IDX) = 'REWRITE'
                        OR TOK-TEXT(WS-T-IDX) = 'DISPLAY'
                        OR TOK-TEXT(WS-T-IDX) = 'ACCEPT'
                        OR TOK-TEXT(WS-T-IDX) = 'CALL'
                        OR TOK-TEXT(WS-T-IDX) = 'SET'
                        OR TOK-TEXT(WS-T-IDX) = 'SEARCH'
                        OR TOK-TEXT(WS-T-IDX) = 'SORT'
                        OR TOK-TEXT(WS-T-IDX) = 'STOP'
                        OR TOK-TEXT(WS-T-IDX) = 'GOBACK'
                        OR TOK-TEXT(WS-T-IDX) = 'EXIT')).

       3910-STEP-TO-VERB.
           IF TOK-TYPE(WS-T-IDX) = 'LP'
               ADD 1 TO WS-PAREN-DEPTH
           ELSE IF TOK-TYPE(WS-T-IDX) = 'RP'
               SUBTRACT 1 FROM WS-PAREN-DEPTH.
           ADD 1 TO WS-T-IDX.

      ******************************************************************
      * 8000-LOOKUP-SYMBOL & 8100-SKIP-QUAL-AND-SUB                    *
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
