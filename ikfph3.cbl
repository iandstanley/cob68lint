      ******************************************************************
      * PROGRAM-ID: IKFPH3                                             *
      * PURPOSE:    PHASE 3 - CROSS-REFERENCE, NAME UNIQUENESS,        *
      *             QUALIFICATION (OF/IN), AND CORRESPONDING/SEARCH    *
      * AUTHOR:     Ian Stanley (github.com/iandstanley)               *
      * LICENSE:    MIT License                                        *
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. IKFPH3.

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
           05  WS-CUR-VERB               PIC X(30) VALUE SPACES.
           05  WS-IS-RESERVED            PIC X(1) VALUE 'N'.

       01  WS-QUAL-CHAIN.
           05  WS-TARGET-NAME            PIC X(30) VALUE SPACES.
           05  WS-TARGET-LINE            PIC 9(5) VALUE 0.
           05  WS-QUAL-CNT               PIC S9(4) COMP VALUE 0.
           05  WS-QUAL-NAME OCCURS 10 TIMES.
               10  WS-Q-WORD             PIC X(30).
           05  WS-MATCH-CNT              PIC S9(4) COMP VALUE 0.
           05  WS-MATCH-SYM-IDX          PIC S9(5) COMP VALUE 0.
           05  WS-S-IDX                  PIC S9(5) COMP VALUE 0.
           05  WS-ANC-IDX                PIC S9(5) COMP VALUE 0.
           05  WS-Q-I                    PIC S9(4) COMP VALUE 0.
           05  WS-Q-MATCHED              PIC X(1) VALUE 'N'.
           05  WS-QUAL-ANY-EXIST         PIC X(1) VALUE 'N'.

       01  WS-CORR-WORK.
           05  WS-CORR-VERB              PIC X(12) VALUE SPACES.
           05  WS-CORR-OP1-NAME          PIC X(30) VALUE SPACES.
           05  WS-CORR-OP1-IDX           PIC S9(5) COMP VALUE 0.
           05  WS-CORR-OP2-NAME          PIC X(30) VALUE SPACES.
           05  WS-CORR-OP2-IDX           PIC S9(5) COMP VALUE 0.
           05  WS-CORR-PAIRS             PIC S9(4) COMP VALUE 0.
           05  WS-C-I                    PIC S9(5) COMP VALUE 0.
           05  WS-C-J                    PIC S9(5) COMP VALUE 0.

       01  WS-SRCH-WORK.
           05  WS-SRCH-ALL               PIC X(1) VALUE 'N'.
           05  WS-SRCH-NAME              PIC X(30) VALUE SPACES.
           05  WS-SRCH-IDX               PIC S9(5) COMP VALUE 0.

       01  WS-RESERVED-TABLE-DATA.
           05  FILLER PIC X(16) VALUE 'ACCEPT          '.
           05  FILLER PIC X(16) VALUE 'ACCESS          '.
           05  FILLER PIC X(16) VALUE 'ADD             '.
           05  FILLER PIC X(16) VALUE 'ADVANCING       '.
           05  FILLER PIC X(16) VALUE 'AFTER           '.
           05  FILLER PIC X(16) VALUE 'ALL             '.
           05  FILLER PIC X(16) VALUE 'ALPHABETIC      '.
           05  FILLER PIC X(16) VALUE 'ALTER           '.
           05  FILLER PIC X(16) VALUE 'AND             '.
           05  FILLER PIC X(16) VALUE 'ARE             '.
           05  FILLER PIC X(16) VALUE 'ASCENDING       '.
           05  FILLER PIC X(16) VALUE 'AT              '.
           05  FILLER PIC X(16) VALUE 'BEFORE          '.
           05  FILLER PIC X(16) VALUE 'BY              '.
           05  FILLER PIC X(16) VALUE 'CALL            '.
           05  FILLER PIC X(16) VALUE 'CANCEL          '.
           05  FILLER PIC X(16) VALUE 'CHANGED         '.
           05  FILLER PIC X(16) VALUE 'CLOSE           '.
           05  FILLER PIC X(16) VALUE 'COMPUTE         '.
           05  FILLER PIC X(16) VALUE 'CONSOLE         '.
           05  FILLER PIC X(16) VALUE 'CORR            '.
           05  FILLER PIC X(16) VALUE 'CORRESPONDING   '.
           05  FILLER PIC X(16) VALUE 'DECLARATIVES    '.
           05  FILLER PIC X(16) VALUE 'DEPENDING       '.
           05  FILLER PIC X(16) VALUE 'DESCENDING      '.
           05  FILLER PIC X(16) VALUE 'DISPLAY         '.
           05  FILLER PIC X(16) VALUE 'DIVIDE          '.
           05  FILLER PIC X(16) VALUE 'DIVISION        '.
           05  FILLER PIC X(16) VALUE 'DOWN            '.
           05  FILLER PIC X(16) VALUE 'ELSE            '.
           05  FILLER PIC X(16) VALUE 'END             '.
           05  FILLER PIC X(16) VALUE 'ENTER           '.
           05  FILLER PIC X(16) VALUE 'ENTRY           '.
           05  FILLER PIC X(16) VALUE 'EQUAL           '.
           05  FILLER PIC X(16) VALUE 'EXAMINE         '.
           05  FILLER PIC X(16) VALUE 'EXHIBIT         '.
           05  FILLER PIC X(16) VALUE 'EXIT            '.
           05  FILLER PIC X(16) VALUE 'FIRST           '.
           05  FILLER PIC X(16) VALUE 'FOR             '.
           05  FILLER PIC X(16) VALUE 'FROM            '.
           05  FILLER PIC X(16) VALUE 'GENERATE        '.
           05  FILLER PIC X(16) VALUE 'GIVING          '.
           05  FILLER PIC X(16) VALUE 'GO              '.
           05  FILLER PIC X(16) VALUE 'GOBACK          '.
           05  FILLER PIC X(16) VALUE 'GREATER         '.
           05  FILLER PIC X(16) VALUE 'HIGH-VALUE      '.
           05  FILLER PIC X(16) VALUE 'HIGH-VALUES     '.
           05  FILLER PIC X(16) VALUE 'IF              '.
           05  FILLER PIC X(16) VALUE 'IN              '.
           05  FILLER PIC X(16) VALUE 'INITIATE        '.
           05  FILLER PIC X(16) VALUE 'INPUT           '.
           05  FILLER PIC X(16) VALUE 'INTO            '.
           05  FILLER PIC X(16) VALUE 'INVALID         '.
           05  FILLER PIC X(16) VALUE 'IS              '.
           05  FILLER PIC X(16) VALUE 'KEY             '.
           05  FILLER PIC X(16) VALUE 'LEADING         '.
           05  FILLER PIC X(16) VALUE 'LESS            '.
           05  FILLER PIC X(16) VALUE 'LINES           '.
           05  FILLER PIC X(16) VALUE 'LOCK            '.
           05  FILLER PIC X(16) VALUE 'LOW-VALUE       '.
           05  FILLER PIC X(16) VALUE 'LOW-VALUES      '.
           05  FILLER PIC X(16) VALUE 'MOVE            '.
           05  FILLER PIC X(16) VALUE 'MULTIPLY        '.
           05  FILLER PIC X(16) VALUE 'NAMED           '.
           05  FILLER PIC X(16) VALUE 'NEGATIVE        '.
           05  FILLER PIC X(16) VALUE 'NEXT            '.
           05  FILLER PIC X(16) VALUE 'NO              '.
           05  FILLER PIC X(16) VALUE 'NOT             '.
           05  FILLER PIC X(16) VALUE 'NOTE            '.
           05  FILLER PIC X(16) VALUE 'NUMERIC         '.
           05  FILLER PIC X(16) VALUE 'OF              '.
           05  FILLER PIC X(16) VALUE 'ON              '.
           05  FILLER PIC X(16) VALUE 'OPEN            '.
           05  FILLER PIC X(16) VALUE 'OR              '.
           05  FILLER PIC X(16) VALUE 'OTHERWISE       '.
           05  FILLER PIC X(16) VALUE 'OUTPUT          '.
           05  FILLER PIC X(16) VALUE 'PAGE            '.
           05  FILLER PIC X(16) VALUE 'PERFORM         '.
           05  FILLER PIC X(16) VALUE 'POSITIVE        '.
           05  FILLER PIC X(16) VALUE 'PROCEDURE       '.
           05  FILLER PIC X(16) VALUE 'PROCEED         '.
           05  FILLER PIC X(16) VALUE 'QUOTE           '.
           05  FILLER PIC X(16) VALUE 'QUOTES          '.
           05  FILLER PIC X(16) VALUE 'READ            '.
           05  FILLER PIC X(16) VALUE 'RELEASE         '.
           05  FILLER PIC X(16) VALUE 'REMAINDER       '.
           05  FILLER PIC X(16) VALUE 'REPLACING       '.
           05  FILLER PIC X(16) VALUE 'RETURN          '.
           05  FILLER PIC X(16) VALUE 'REWIND          '.
           05  FILLER PIC X(16) VALUE 'REWRITE         '.
           05  FILLER PIC X(16) VALUE 'ROUNDED         '.
           05  FILLER PIC X(16) VALUE 'RUN             '.
           05  FILLER PIC X(16) VALUE 'SEARCH          '.
           05  FILLER PIC X(16) VALUE 'SECTION         '.
           05  FILLER PIC X(16) VALUE 'SEEK            '.
           05  FILLER PIC X(16) VALUE 'SENTENCE        '.
           05  FILLER PIC X(16) VALUE 'SET             '.
           05  FILLER PIC X(16) VALUE 'SIZE            '.
           05  FILLER PIC X(16) VALUE 'SORT            '.
           05  FILLER PIC X(16) VALUE 'SPACE           '.
           05  FILLER PIC X(16) VALUE 'SPACES          '.
           05  FILLER PIC X(16) VALUE 'STOP            '.
           05  FILLER PIC X(16) VALUE 'SUBTRACT        '.
           05  FILLER PIC X(16) VALUE 'SYSOUT          '.
           05  FILLER PIC X(16) VALUE 'TALLYING        '.
           05  FILLER PIC X(16) VALUE 'TERMINATE       '.
           05  FILLER PIC X(16) VALUE 'THAN            '.
           05  FILLER PIC X(16) VALUE 'THEN            '.
           05  FILLER PIC X(16) VALUE 'THRU            '.
           05  FILLER PIC X(16) VALUE 'TIMES           '.
           05  FILLER PIC X(16) VALUE 'TO              '.
           05  FILLER PIC X(16) VALUE 'TRANSFORM       '.
           05  FILLER PIC X(16) VALUE 'UNIT            '.
           05  FILLER PIC X(16) VALUE 'UNTIL           '.
           05  FILLER PIC X(16) VALUE 'UP              '.
           05  FILLER PIC X(16) VALUE 'UPON            '.
           05  FILLER PIC X(16) VALUE 'USE             '.
           05  FILLER PIC X(16) VALUE 'USING           '.
           05  FILLER PIC X(16) VALUE 'VARYING         '.
           05  FILLER PIC X(16) VALUE 'WHEN            '.
           05  FILLER PIC X(16) VALUE 'WITH            '.
           05  FILLER PIC X(16) VALUE 'WRITE           '.
           05  FILLER PIC X(16) VALUE 'ZERO            '.
           05  FILLER PIC X(16) VALUE 'ZEROES          '.
           05  FILLER PIC X(16) VALUE 'ZEROS           '.

       01  WS-RESERVED-TABLE REDEFINES WS-RESERVED-TABLE-DATA.
           05  WS-RES-ENTRY OCCURS 125 TIMES
               ASCENDING KEY IS WS-RES-WORD
               INDEXED BY WS-RES-IDX.
               10  WS-RES-WORD           PIC X(16).

       01  WS-DIAG-REQUEST.
           05  WS-DIAG-CODE              PIC X(8)    VALUE SPACES.
           05  WS-DIAG-SEV               PIC X(1)    VALUE SPACES.
           05  WS-DIAG-LINE              PIC 9(5)    VALUE 0.
           05  WS-DIAG-TOK1              PIC X(64)   VALUE SPACES.
           05  WS-DIAG-TOK2              PIC X(64)   VALUE SPACES.

       LINKAGE SECTION.
       COPY IKFCOMM.

       PROCEDURE DIVISION USING IKF-COMM-AREA.
       0000-PH3-MAIN.
           PERFORM 1000-FIND-PROCEDURE-DIVISION.
           IF WS-PROC-START-IDX = 0
               GO TO 0000-PH3-EXIT.

           PERFORM 2000-REGISTER-PROC-NAMES
               VARYING WS-T-IDX FROM WS-PROC-START-IDX BY 1
               UNTIL WS-T-IDX > COMM-TOK-COUNT.

           MOVE WS-PROC-START-IDX TO WS-T-IDX.
           MOVE SPACES TO WS-CUR-VERB.
           PERFORM 3000-XREF-PROCEDURE-TOKENS
               UNTIL WS-T-IDX > COMM-TOK-COUNT
                  OR COMM-ABORT-FLAG = 'Y'.

       0000-PH3-EXIT.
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
               PERFORM 1020-SKIP-USING-HEADER
                   UNTIL WS-T-IDX > COMM-TOK-COUNT
                      OR TOK-TYPE(WS-T-IDX) = 'PE'
               IF WS-T-IDX <= COMM-TOK-COUNT
                   COMPUTE WS-PROC-START-IDX = WS-T-IDX + 1
               END-IF.

       1020-SKIP-USING-HEADER.
           ADD 1 TO WS-T-IDX.

      ******************************************************************
      * 2000-REGISTER-PROC-NAMES:                                      *
      * COLLECTS AREA A SECTION AND PARAGRAPH NAMES INTO SYMBOL TABLE  *
      ******************************************************************
       2000-REGISTER-PROC-NAMES.
           IF TOK-TYPE(WS-T-IDX) = 'WD'
              AND TOK-AREA(WS-T-IDX) = 'A'
              AND TOK-TEXT(WS-T-IDX) NOT = 'DECLARATIVES'
              AND TOK-TEXT(WS-T-IDX) NOT = 'END'
               MOVE TOK-TEXT(WS-T-IDX) TO WS-T-TEXT
               MOVE TOK-LINE(WS-T-IDX) TO WS-T-LINE
               IF WS-T-IDX < COMM-TOK-COUNT
                  AND TOK-TEXT(WS-T-IDX + 1) = 'SECTION'
                   PERFORM 2100-CHECK-DUP-SECTION
                   PERFORM 2200-ADD-PROC-SYMBOL
               ELSE IF WS-T-IDX < COMM-TOK-COUNT
                  AND TOK-TYPE(WS-T-IDX + 1) = 'PE'
                   PERFORM 2200-ADD-PROC-SYMBOL.

       2100-CHECK-DUP-SECTION.
           PERFORM 2110-FIND-EXISTING-SEC
               VARYING WS-S-IDX FROM 1 BY 1
               UNTIL WS-S-IDX > COMM-SYM-COUNT.

       2110-FIND-EXISTING-SEC.
           IF SYM-SECTION(WS-S-IDX) = 'P'
              AND SYM-NAME(WS-S-IDX) = WS-T-TEXT
               MOVE 'IKF1139I'  TO WS-DIAG-CODE
               MOVE 'E'         TO WS-DIAG-SEV
               MOVE WS-T-LINE   TO WS-DIAG-LINE
               MOVE WS-T-TEXT   TO WS-DIAG-TOK1
               MOVE SPACES      TO WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST.

       2200-ADD-PROC-SYMBOL.
           IF COMM-SYM-COUNT < 4000
               ADD 1 TO COMM-SYM-COUNT
               MOVE WS-T-TEXT TO SYM-NAME(COMM-SYM-COUNT)
               MOVE 0         TO SYM-LEVEL(COMM-SYM-COUNT)
               MOVE 0         TO SYM-PARENT-IDX(COMM-SYM-COUNT)
               MOVE 'P'       TO SYM-SECTION(COMM-SYM-COUNT)
               MOVE 'P'       TO SYM-CATEGORY(COMM-SYM-COUNT)
               MOVE 'DI'      TO SYM-USAGE(COMM-SYM-COUNT)
               MOVE 0         TO SYM-BYTE-LEN(COMM-SYM-COUNT)
               MOVE 0         TO SYM-DIGITS(COMM-SYM-COUNT)
               MOVE 0         TO SYM-DECIMALS(COMM-SYM-COUNT)
               MOVE 'N'       TO SYM-SIGNED(COMM-SYM-COUNT)
               MOVE 0         TO SYM-OCCURS-DIM(COMM-SYM-COUNT)
               MOVE WS-T-LINE TO SYM-DEF-LINE(COMM-SYM-COUNT).

      ******************************************************************
      * 3000-XREF-PROCEDURE-TOKENS:                                    *
      * RESOLVES IDENTIFIERS, QUALIFIERS, SPECIAL REGISTERS, AND CORR  *
      ******************************************************************
       3000-XREF-PROCEDURE-TOKENS.
           MOVE TOK-TYPE(WS-T-IDX) TO WS-T-TYPE.
           MOVE TOK-AREA(WS-T-IDX) TO WS-T-AREA.
           MOVE TOK-LINE(WS-T-IDX) TO WS-T-LINE.
           MOVE TOK-TEXT(WS-T-IDX) TO WS-T-TEXT.

           IF WS-T-TYPE = 'PE'
               MOVE SPACES TO WS-CUR-VERB
               ADD 1 TO WS-T-IDX
               GO TO 3000-XREF-EXIT.

           IF WS-T-TYPE NOT = 'WD'
               ADD 1 TO WS-T-IDX
               GO TO 3000-XREF-EXIT.

           IF WS-T-AREA = 'A'
               ADD 1 TO WS-T-IDX
               IF WS-T-IDX <= COMM-TOK-COUNT
                  AND TOK-TEXT(WS-T-IDX) = 'SECTION'
                   ADD 1 TO WS-T-IDX
               END-IF
               IF WS-T-IDX <= COMM-TOK-COUNT
                  AND TOK-TYPE(WS-T-IDX) = 'PE'
                   ADD 1 TO WS-T-IDX
               END-IF
               GO TO 3000-XREF-EXIT.

           IF WS-T-TEXT = 'TIME-OF-DAY' OR WS-T-TEXT = 'CURRENT-DATE'
               PERFORM 3100-CHECK-SPECIAL-REGISTER
               ADD 1 TO WS-T-IDX
               GO TO 3000-XREF-EXIT.

           IF WS-T-TEXT = 'MOVE' OR WS-T-TEXT = 'ADD'
              OR WS-T-TEXT = 'SUBTRACT'
               MOVE WS-T-TEXT TO WS-CUR-VERB
               IF WS-T-IDX < COMM-TOK-COUNT
                  AND (TOK-TEXT(WS-T-IDX + 1) = 'CORR'
                    OR TOK-TEXT(WS-T-IDX + 1) = 'CORRESPONDING')
                   PERFORM 5000-CHECK-CORRESPONDING
                   GO TO 3000-XREF-EXIT
               END-IF
               ADD 1 TO WS-T-IDX
               GO TO 3000-XREF-EXIT.

           IF WS-T-TEXT = 'SEARCH'
               MOVE 'SEARCH' TO WS-CUR-VERB
               PERFORM 6000-CHECK-SEARCH-STMT
               GO TO 3000-XREF-EXIT.

           PERFORM 3900-CHECK-RESERVED-WORD.
           IF WS-IS-RESERVED = 'Y'
               IF WS-T-TEXT = 'ACCEPT' OR WS-T-TEXT = 'DISPLAY'
                  OR WS-T-TEXT = 'EXHIBIT' OR WS-T-TEXT = 'COMPUTE'
                  OR WS-T-TEXT = 'MULTIPLY' OR WS-T-TEXT = 'DIVIDE'
                  OR WS-T-TEXT = 'IF' OR WS-T-TEXT = 'PERFORM'
                  OR WS-T-TEXT = 'GO' OR WS-T-TEXT = 'ALTER'
                  OR WS-T-TEXT = 'OPEN' OR WS-T-TEXT = 'CLOSE'
                  OR WS-T-TEXT = 'READ' OR WS-T-TEXT = 'WRITE'
                  OR WS-T-TEXT = 'REWRITE' OR WS-T-TEXT = 'SORT'
                  OR WS-T-TEXT = 'EXAMINE' OR WS-T-TEXT = 'TRANSFORM'
                  OR WS-T-TEXT = 'SET'
                   MOVE WS-T-TEXT TO WS-CUR-VERB
               END-IF
               ADD 1 TO WS-T-IDX
               GO TO 3000-XREF-EXIT.

           PERFORM 4000-RESOLVE-IDENTIFIER-REF.

       3000-XREF-EXIT.
           EXIT.

       3100-CHECK-SPECIAL-REGISTER.
           IF WS-CUR-VERB = 'ACCEPT' OR WS-CUR-VERB = 'DISPLAY'
              OR WS-CUR-VERB = 'EXHIBIT'
               MOVE 'IKF3028I'  TO WS-DIAG-CODE
               MOVE 'E'         TO WS-DIAG-SEV
               MOVE WS-T-LINE   TO WS-DIAG-LINE
               MOVE SPACES      TO WS-DIAG-TOK1 WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
           ELSE IF WS-CUR-VERB NOT = 'MOVE'
               MOVE 'IKF3018I'  TO WS-DIAG-CODE
               MOVE 'E'         TO WS-DIAG-SEV
               MOVE WS-T-LINE   TO WS-DIAG-LINE
               MOVE SPACES      TO WS-DIAG-TOK1 WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST.

       3900-CHECK-RESERVED-WORD.
           MOVE 'N' TO WS-IS-RESERVED.
           SEARCH ALL WS-RES-ENTRY
               AT END
                   MOVE 'N' TO WS-IS-RESERVED
               WHEN WS-RES-WORD(WS-RES-IDX) = WS-T-TEXT
                   MOVE 'Y' TO WS-IS-RESERVED.

      ******************************************************************
      * 4000-RESOLVE-IDENTIFIER-REF:                                   *
      * COLLECTS OPTIONAL 'OF'/'IN' QUALIFIER CHAIN AND VALIDATES      *
      * SYMBOL EXISTENCE, ANCESTOR HIERARCHY, AND UNIQUENESS           *
      ******************************************************************
       4000-RESOLVE-IDENTIFIER-REF.
           MOVE WS-T-TEXT TO WS-TARGET-NAME.
           MOVE WS-T-LINE TO WS-TARGET-LINE.
           MOVE 0         TO WS-QUAL-CNT.
           ADD 1          TO WS-T-IDX.

           PERFORM 4100-COLLECT-QUALIFIERS
               UNTIL WS-T-IDX > COMM-TOK-COUNT
                  OR (TOK-TEXT(WS-T-IDX) NOT = 'OF'
                  AND TOK-TEXT(WS-T-IDX) NOT = 'IN').

           IF WS-QUAL-CNT = 0
               PERFORM 4200-RESOLVE-UNQUALIFIED
           ELSE
               PERFORM 4300-RESOLVE-QUALIFIED.

       4100-COLLECT-QUALIFIERS.
           ADD 1 TO WS-T-IDX.
           IF WS-T-IDX <= COMM-TOK-COUNT
              AND TOK-TYPE(WS-T-IDX) = 'WD'
               IF WS-QUAL-CNT < 10
                   ADD 1 TO WS-QUAL-CNT
                   MOVE TOK-TEXT(WS-T-IDX) TO WS-Q-WORD(WS-QUAL-CNT)
               END-IF
               ADD 1 TO WS-T-IDX.

       4200-RESOLVE-UNQUALIFIED.
           MOVE 0 TO WS-MATCH-CNT WS-MATCH-SYM-IDX.
           PERFORM 4210-COUNT-EXACT-MATCHES
               VARYING WS-S-IDX FROM 1 BY 1
               UNTIL WS-S-IDX > COMM-SYM-COUNT.

           IF WS-MATCH-CNT = 0
               MOVE 'IKF3001I'     TO WS-DIAG-CODE
               MOVE 'E'            TO WS-DIAG-SEV
               MOVE WS-TARGET-LINE TO WS-DIAG-LINE
               MOVE WS-TARGET-NAME TO WS-DIAG-TOK1
               MOVE SPACES         TO WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
           ELSE IF WS-MATCH-CNT > 1
               MOVE 'IKF3002I'     TO WS-DIAG-CODE
               MOVE 'E'            TO WS-DIAG-SEV
               MOVE WS-TARGET-LINE TO WS-DIAG-LINE
               MOVE WS-TARGET-NAME TO WS-DIAG-TOK1
               MOVE SPACES         TO WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST.

       4210-COUNT-EXACT-MATCHES.
           IF SYM-NAME(WS-S-IDX) = WS-TARGET-NAME
               ADD 1 TO WS-MATCH-CNT
               MOVE WS-S-IDX TO WS-MATCH-SYM-IDX.

       4300-RESOLVE-QUALIFIED.
           MOVE 'N' TO WS-QUAL-ANY-EXIST.
           PERFORM 4305-CHECK-TOP-QUALIFIER
               VARYING WS-S-IDX FROM 1 BY 1
               UNTIL WS-S-IDX > COMM-SYM-COUNT.

           IF WS-QUAL-ANY-EXIST = 'N'
               MOVE 'IKF3003I'            TO WS-DIAG-CODE
               MOVE 'E'                   TO WS-DIAG-SEV
               MOVE WS-TARGET-LINE        TO WS-DIAG-LINE
               MOVE WS-Q-WORD(WS-QUAL-CNT) TO WS-DIAG-TOK1
               MOVE SPACES                TO WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               GO TO 4300-QUAL-EXIT.

           MOVE 0 TO WS-MATCH-CNT WS-MATCH-SYM-IDX.
           PERFORM 4310-TEST-CANDIDATE-SYMBOL
               VARYING WS-S-IDX FROM 1 BY 1
               UNTIL WS-S-IDX > COMM-SYM-COUNT.

           IF WS-MATCH-CNT = 0
               MOVE 'IKF3006I'     TO WS-DIAG-CODE
               MOVE 'E'            TO WS-DIAG-SEV
               MOVE WS-TARGET-LINE TO WS-DIAG-LINE
               MOVE WS-TARGET-NAME TO WS-DIAG-TOK1
               MOVE WS-Q-WORD(1)   TO WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
           ELSE IF WS-MATCH-CNT > 1
               MOVE 'IKF3007I'     TO WS-DIAG-CODE
               MOVE 'E'            TO WS-DIAG-SEV
               MOVE WS-TARGET-LINE TO WS-DIAG-LINE
               MOVE WS-TARGET-NAME TO WS-DIAG-TOK1
               MOVE WS-Q-WORD(1)   TO WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST.

       4300-QUAL-EXIT.
           EXIT.

       4305-CHECK-TOP-QUALIFIER.
           IF SYM-NAME(WS-S-IDX) = WS-Q-WORD(WS-QUAL-CNT)
               MOVE 'Y' TO WS-QUAL-ANY-EXIST.

       4310-TEST-CANDIDATE-SYMBOL.
           IF SYM-NAME(WS-S-IDX) = WS-TARGET-NAME
               MOVE SYM-PARENT-IDX(WS-S-IDX) TO WS-ANC-IDX
               MOVE 1 TO WS-Q-I
               MOVE 'Y' TO WS-Q-MATCHED
               PERFORM 4320-WALK-ANCESTORS
                   UNTIL WS-Q-I > WS-QUAL-CNT OR WS-Q-MATCHED = 'N'
               IF WS-Q-MATCHED = 'Y'
                   ADD 1 TO WS-MATCH-CNT
                   MOVE WS-S-IDX TO WS-MATCH-SYM-IDX
               END-IF.

       4320-WALK-ANCESTORS.
           IF WS-ANC-IDX = 0
               MOVE 'N' TO WS-Q-MATCHED
           ELSE IF SYM-NAME(WS-ANC-IDX) = WS-Q-WORD(WS-Q-I)
               ADD 1 TO WS-Q-I
               MOVE SYM-PARENT-IDX(WS-ANC-IDX) TO WS-ANC-IDX
           ELSE
               MOVE SYM-PARENT-IDX(WS-ANC-IDX) TO WS-ANC-IDX.

      ******************************************************************
      * 5000-CHECK-CORRESPONDING:                                      *
      * VALIDATES GROUP OPERANDS AND MATCHING SUBORDINATE FIELDS       *
      ******************************************************************
       5000-CHECK-CORRESPONDING.
           MOVE WS-T-TEXT TO WS-CORR-VERB.
           MOVE WS-T-LINE TO WS-TARGET-LINE.
           ADD 2 TO WS-T-IDX.

           IF WS-T-IDX > COMM-TOK-COUNT
              OR TOK-TYPE(WS-T-IDX) NOT = 'WD'
               GO TO 5000-CORR-EXIT.

           MOVE TOK-TEXT(WS-T-IDX) TO WS-CORR-OP1-NAME.
           ADD 1 TO WS-T-IDX.

           IF WS-T-IDX <= COMM-TOK-COUNT
              AND TOK-TEXT(WS-T-IDX) = 'TO'
               IF WS-CORR-VERB = 'MOVE'
                   NEXT SENTENCE
               ELSE
                   MOVE 'IKF3010I'     TO WS-DIAG-CODE
                   MOVE 'W'            TO WS-DIAG-SEV
                   MOVE WS-TARGET-LINE TO WS-DIAG-LINE
                   MOVE WS-CORR-VERB   TO WS-DIAG-TOK1
                   MOVE SPACES         TO WS-DIAG-TOK2
                   CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               END-IF
               ADD 1 TO WS-T-IDX
           ELSE IF WS-T-IDX <= COMM-TOK-COUNT
              AND TOK-TEXT(WS-T-IDX) = 'FROM'
               ADD 1 TO WS-T-IDX.

           IF WS-T-IDX > COMM-TOK-COUNT
              OR TOK-TYPE(WS-T-IDX) NOT = 'WD'
               MOVE 'IKF3026I'     TO WS-DIAG-CODE
               MOVE 'E'            TO WS-DIAG-SEV
               MOVE WS-TARGET-LINE TO WS-DIAG-LINE
               MOVE WS-CORR-VERB   TO WS-DIAG-TOK1
               MOVE SPACES         TO WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               GO TO 5000-CORR-EXIT.

           MOVE TOK-TEXT(WS-T-IDX) TO WS-CORR-OP2-NAME.
           ADD 1 TO WS-T-IDX.

           MOVE 0 TO WS-CORR-OP1-IDX WS-CORR-OP2-IDX.
           PERFORM 5100-FIND-CORR-GROUPS
               VARYING WS-S-IDX FROM 1 BY 1
               UNTIL WS-S-IDX > COMM-SYM-COUNT.

           IF WS-CORR-OP1-IDX = 0
              OR SYM-CATEGORY(WS-CORR-OP1-IDX) NOT = 'G'
               MOVE 'IKF3008I'       TO WS-DIAG-CODE
               MOVE 'E'              TO WS-DIAG-SEV
               MOVE WS-TARGET-LINE   TO WS-DIAG-LINE
               MOVE WS-CORR-OP1-NAME TO WS-DIAG-TOK1
               MOVE WS-CORR-VERB     TO WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               GO TO 5000-CORR-EXIT.

           IF WS-CORR-OP2-IDX = 0
              OR SYM-CATEGORY(WS-CORR-OP2-IDX) NOT = 'G'
               MOVE 'IKF3009I'       TO WS-DIAG-CODE
               MOVE 'E'              TO WS-DIAG-SEV
               MOVE WS-TARGET-LINE   TO WS-DIAG-LINE
               MOVE WS-CORR-OP2-NAME TO WS-DIAG-TOK1
               MOVE WS-CORR-VERB     TO WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               GO TO 5000-CORR-EXIT.

           MOVE 0 TO WS-CORR-PAIRS.
           PERFORM 5200-COUNT-CORR-CHILDREN
               VARYING WS-C-I FROM 1 BY 1
               UNTIL WS-C-I > COMM-SYM-COUNT.

           IF WS-CORR-PAIRS = 0
               MOVE 'IKF3011I'       TO WS-DIAG-CODE
               MOVE 'E'              TO WS-DIAG-SEV
               MOVE WS-TARGET-LINE   TO WS-DIAG-LINE
               MOVE WS-CORR-OP2-NAME TO WS-DIAG-TOK1
               MOVE SPACES           TO WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST.

       5000-CORR-EXIT.
           EXIT.

       5100-FIND-CORR-GROUPS.
           IF SYM-NAME(WS-S-IDX) = WS-CORR-OP1-NAME
              AND WS-CORR-OP1-IDX = 0
               MOVE WS-S-IDX TO WS-CORR-OP1-IDX.
           IF SYM-NAME(WS-S-IDX) = WS-CORR-OP2-NAME
              AND WS-CORR-OP2-IDX = 0
               MOVE WS-S-IDX TO WS-CORR-OP2-IDX.

       5200-COUNT-CORR-CHILDREN.
           IF SYM-PARENT-IDX(WS-C-I) = WS-CORR-OP1-IDX
              AND SYM-NAME(WS-C-I) NOT = 'FILLER'
              AND SYM-LEVEL(WS-C-I) NOT = 88
               IF SYM-USAGE(WS-C-I) = 'IX' OR SYM-OCCURS-DIM(WS-C-I) > 0
                   MOVE 'IKF3023I'     TO WS-DIAG-CODE
                   MOVE 'W'            TO WS-DIAG-SEV
                   MOVE WS-TARGET-LINE TO WS-DIAG-LINE
                   MOVE SPACES         TO WS-DIAG-TOK1 WS-DIAG-TOK2
                   CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST
               ELSE
                   PERFORM 5210-MATCH-IN-OP2
                       VARYING WS-C-J FROM 1 BY 1
                       UNTIL WS-C-J > COMM-SYM-COUNT
               END-IF.

       5210-MATCH-IN-OP2.
           IF SYM-PARENT-IDX(WS-C-J) = WS-CORR-OP2-IDX
              AND SYM-NAME(WS-C-J) = SYM-NAME(WS-C-I)
              AND SYM-LEVEL(WS-C-J) NOT = 88
               ADD 1 TO WS-CORR-PAIRS.

      ******************************************************************
      * 6000-CHECK-SEARCH-STMT:                                        *
      * VALIDATES OCCURS TABLE OPERAND FOR SEARCH / SEARCH ALL         *
      ******************************************************************
       6000-CHECK-SEARCH-STMT.
           MOVE WS-T-LINE TO WS-TARGET-LINE.
           MOVE 'N'       TO WS-SRCH-ALL.
           ADD 1          TO WS-T-IDX.

           IF WS-T-IDX <= COMM-TOK-COUNT
              AND TOK-TEXT(WS-T-IDX) = 'ALL'
               MOVE 'Y' TO WS-SRCH-ALL
               ADD 1 TO WS-T-IDX.

           IF WS-T-IDX > COMM-TOK-COUNT
              OR TOK-TYPE(WS-T-IDX) NOT = 'WD'
               GO TO 6000-SRCH-EXIT.

           MOVE TOK-TEXT(WS-T-IDX) TO WS-SRCH-NAME.
           MOVE 0                  TO WS-SRCH-IDX.
           PERFORM 6100-FIND-SEARCH-TABLE
               VARYING WS-S-IDX FROM 1 BY 1
               UNTIL WS-S-IDX > COMM-SYM-COUNT.

           IF WS-SRCH-IDX = 0
              OR SYM-OCCURS-DIM(WS-SRCH-IDX) = 0
               MOVE 'IKF3022I'     TO WS-DIAG-CODE
               MOVE 'E'            TO WS-DIAG-SEV
               MOVE WS-TARGET-LINE TO WS-DIAG-LINE
               MOVE WS-SRCH-NAME   TO WS-DIAG-TOK1
               MOVE SPACES         TO WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST.

           ADD 1 TO WS-T-IDX.

       6000-SRCH-EXIT.
           EXIT.

       6100-FIND-SEARCH-TABLE.
           IF SYM-NAME(WS-S-IDX) = WS-SRCH-NAME
              AND WS-SRCH-IDX = 0
               MOVE WS-S-IDX TO WS-SRCH-IDX.
