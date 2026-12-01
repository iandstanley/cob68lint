      ******************************************************************
      * PROGRAM-ID: IKFDIAG                                            *
      * PURPOSE:    DIAGNOSTIC LOOKUP, TOKEN SLOT SUBSTITUTION, AND    *
      *             COBOL-68 EDUCATIONAL HINT FORMATTER                *
      * AUTHOR:     Ian Stanley (github.com/iandstanley)               *
      * LICENSE:    MIT License                                        *
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. IKFDIAG.

       ENVIRONMENT DIVISION.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  WS-RAW-MSG                    PIC X(272).
       01  WS-RAW-MSG-ARR REDEFINES WS-RAW-MSG.
           05  WS-RAW-C                  PIC X(1) OCCURS 272 TIMES.

       01  WS-FMT-MSG                    PIC X(360).
       01  WS-FMT-MSG-ARR REDEFINES WS-FMT-MSG.
           05  WS-FMT-C                  PIC X(1) OCCURS 360 TIMES.

       01  WS-TOK1-ARR REDEFINES WS-WORK-TOK1.
           05  WS-TOK1-C                 PIC X(1) OCCURS 64 TIMES.
       01  WS-WORK-TOK1                  PIC X(64).

       01  WS-TOK2-ARR REDEFINES WS-WORK-TOK2.
           05  WS-TOK2-C                 PIC X(1) OCCURS 64 TIMES.
       01  WS-WORK-TOK2                  PIC X(64).

       01  WS-HINT-BUF                   PIC X(160).
       01  WS-HINT-LINE-1                PIC X(72).
       01  WS-HINT-LINE-2                PIC X(72).
       01  WS-HINT-LINE-3                PIC X(72).
       01  WS-HINT-ARR REDEFINES WS-HINT-BUF.
           05  WS-HINT-C                 PIC X(1) OCCURS 160 TIMES.

       01  WS-OUT-HDR                    PIC X(80).
       01  WS-MSG-LINE-1                 PIC X(72).
       01  WS-MSG-LINE-2                 PIC X(72).
       01  WS-MSG-LINE-3                 PIC X(72).
       01  WS-MSG-LINE-4                 PIC X(72).

       01  WS-SCAN-VARS.
           05  WS-IN-PTR                 PIC S9(4) COMP VALUE 0.
           05  WS-OUT-PTR                PIC S9(4) COMP VALUE 0.
           05  WS-TOK-PTR                PIC S9(4) COMP VALUE 0.
           05  WS-TOK-LEN                PIC S9(4) COMP VALUE 0.
           05  WS-SLOT-NUM               PIC S9(4) COMP VALUE 0.
           05  WS-NEXT-PTR               PIC S9(4) COMP VALUE 0.
           05  WS-SEV-VAL                PIC S9(4) COMP VALUE 0.
           05  WS-PHASE-CHAR             PIC X(1)       VALUE SPACE.
           05  WS-CODE-ARR REDEFINES WS-WORK-CODE.
               10  WS-CODE-C             PIC X(1) OCCURS 8 TIMES.
           05  WS-WORK-CODE              PIC X(8)       VALUE SPACES.

       COPY IKFERRS.
       COPY IKFHINTS.

       LINKAGE SECTION.
       COPY IKFCOMM.

       01  LS-DIAG-REQUEST.
           05  LS-DIAG-CODE              PIC X(8).
           05  LS-DIAG-SEV               PIC X(1).
           05  LS-DIAG-LINE              PIC 9(5).
           05  LS-DIAG-TOK1              PIC X(64).
           05  LS-DIAG-TOK2              PIC X(64).

       PROCEDURE DIVISION USING IKF-COMM-AREA LS-DIAG-REQUEST.
       0000-DIAG-MAIN.
           PERFORM 1000-UPDATE-SEVERITY-COUNTS.
           PERFORM 2000-LOOKUP-MVS-MESSAGE.
           PERFORM 3000-SUBSTITUTE-TOKEN-SLOTS.
           PERFORM 4000-LOOKUP-EDUCATIONAL-HINT.
           PERFORM 5000-EMIT-TO-STDOUT.
           GOBACK.

      ******************************************************************
      * 1000-UPDATE-SEVERITY-COUNTS:                                   *
      * INCREMENTS W/C/E/D COUNTERS AND TRACKS HIGHEST MVS RETURN CODE *
      ******************************************************************
       1000-UPDATE-SEVERITY-COUNTS.
           MOVE 0 TO WS-SEV-VAL.
           IF LS-DIAG-SEV = 'W'
               ADD 1 TO COMM-CNT-W
               MOVE 4 TO WS-SEV-VAL
           ELSE IF LS-DIAG-SEV = 'C'
               ADD 1 TO COMM-CNT-C
               MOVE 8 TO WS-SEV-VAL
           ELSE IF LS-DIAG-SEV = 'E'
               ADD 1 TO COMM-CNT-E
               MOVE 12 TO WS-SEV-VAL
           ELSE IF LS-DIAG-SEV = 'D'
               ADD 1 TO COMM-CNT-D
               MOVE 16 TO WS-SEV-VAL
           ELSE
               ADD 1 TO COMM-CNT-W
               MOVE 4 TO WS-SEV-VAL.

           IF WS-SEV-VAL > COMM-MAX-SEVERITY
               MOVE WS-SEV-VAL TO COMM-MAX-SEVERITY.

      ******************************************************************
      * 2000-LOOKUP-MVS-MESSAGE:                                       *
      * BINARY SEARCHES IKF-ERROR-TABLE (555 ENTRIES) FOR LS-DIAG-CODE *
      ******************************************************************
       2000-LOOKUP-MVS-MESSAGE.
           MOVE SPACES TO WS-RAW-MSG.
           SEARCH ALL IKF-ERROR-ENTRY
               AT END
                   MOVE 'UNKNOWN IKFCBL00 DIAGNOSTIC CODE.'
                     TO WS-RAW-MSG
               WHEN IKF-ERR-CODE(IKF-ERR-IDX) = LS-DIAG-CODE
                   MOVE IKF-ERR-MSG(IKF-ERR-IDX) TO WS-RAW-MSG.

      ******************************************************************
      * 3000-SUBSTITUTE-TOKEN-SLOTS:                                   *
      * REPLACES '' RUNTIME PLACEHOLDERS IN WS-RAW-MSG WITH TRIMMED    *
      * LS-DIAG-TOK1 AND LS-DIAG-TOK2 INTO WS-FMT-MSG.                 *
      ******************************************************************
       3000-SUBSTITUTE-TOKEN-SLOTS.
           MOVE SPACES TO WS-FMT-MSG.
           MOVE LS-DIAG-TOK1 TO WS-WORK-TOK1.
           MOVE LS-DIAG-TOK2 TO WS-WORK-TOK2.
           MOVE 1 TO WS-IN-PTR.
           MOVE 1 TO WS-OUT-PTR.
           MOVE 0 TO WS-SLOT-NUM.

           PERFORM 3100-SCAN-MSG-CHARS
               UNTIL WS-IN-PTR > 272 OR WS-OUT-PTR > 350.

       3100-SCAN-MSG-CHARS.
           IF WS-IN-PTR < 272
              AND WS-RAW-C(WS-IN-PTR) = ''''
              AND WS-RAW-C(WS-IN-PTR + 1) = ''''
               ADD 1 TO WS-SLOT-NUM
               PERFORM 3200-INSERT-SLOT-TOKEN
               ADD 2 TO WS-IN-PTR
           ELSE
               MOVE WS-RAW-C(WS-IN-PTR) TO WS-FMT-C(WS-OUT-PTR)
               ADD 1 TO WS-OUT-PTR
               ADD 1 TO WS-IN-PTR.

       3200-INSERT-SLOT-TOKEN.
           IF WS-SLOT-NUM = 1
               PERFORM 3210-WRITE-TOK1
           ELSE IF WS-SLOT-NUM = 2
               PERFORM 3220-WRITE-TOK2.

       3210-WRITE-TOK1.
           MOVE 0 TO WS-TOK-LEN.
           PERFORM 3212-LEN-TOK1 VARYING WS-TOK-PTR FROM 64 BY -1
               UNTIL WS-TOK-PTR < 1 OR WS-TOK-LEN > 0.
           IF WS-TOK-LEN > 0
               PERFORM 3214-COPY-TOK1 VARYING WS-TOK-PTR FROM 1 BY 1
                   UNTIL WS-TOK-PTR > WS-TOK-LEN OR WS-OUT-PTR > 350.

       3212-LEN-TOK1.
           IF WS-TOK1-C(WS-TOK-PTR) NOT = SPACE
               MOVE WS-TOK-PTR TO WS-TOK-LEN.

       3214-COPY-TOK1.
           MOVE WS-TOK1-C(WS-TOK-PTR) TO WS-FMT-C(WS-OUT-PTR).
           ADD 1 TO WS-OUT-PTR.

       3220-WRITE-TOK2.
           MOVE 0 TO WS-TOK-LEN.
           PERFORM 3222-LEN-TOK2 VARYING WS-TOK-PTR FROM 64 BY -1
               UNTIL WS-TOK-PTR < 1 OR WS-TOK-LEN > 0.
           IF WS-TOK-LEN > 0
               PERFORM 3224-COPY-TOK2 VARYING WS-TOK-PTR FROM 1 BY 1
                   UNTIL WS-TOK-PTR > WS-TOK-LEN OR WS-OUT-PTR > 350.

       3222-LEN-TOK2.
           IF WS-TOK2-C(WS-TOK-PTR) NOT = SPACE
               MOVE WS-TOK-PTR TO WS-TOK-LEN.

       3224-COPY-TOK2.
           MOVE WS-TOK2-C(WS-TOK-PTR) TO WS-FMT-C(WS-OUT-PTR).
           ADD 1 TO WS-OUT-PTR.

      ******************************************************************
      * 4000-LOOKUP-EDUCATIONAL-HINT:                                  *
      * SEARCHES IKF-HINT-TABLE; FALLS BACK TO PHASE-LEVEL COBOL-68    *
      * GUIDANCE IF SPECIFIC CODE IS NOT YET IN IKFHINTS.CPY.          *
      ******************************************************************
       4000-LOOKUP-EDUCATIONAL-HINT.
           MOVE SPACES TO WS-HINT-BUF.
           SEARCH ALL IKF-HINT-ENTRY
               AT END
                   PERFORM 4100-PHASE-FALLBACK-HINT
               WHEN IKF-HINT-CODE(IKF-HINT-IDX) = LS-DIAG-CODE
                   MOVE IKF-HINT-TEXT(IKF-HINT-IDX) TO WS-HINT-BUF.

       4100-PHASE-FALLBACK-HINT.
           MOVE LS-DIAG-CODE TO WS-WORK-CODE.
           MOVE WS-CODE-C(4) TO WS-PHASE-CHAR.
           IF WS-PHASE-CHAR = '1'
               MOVE 'Verify fixed-format columns (1-6 seq, 7 indicator, '
                    '8-11 Area A, 12-72 Area B) and COBOL-68 token rules.'
                 TO WS-HINT-BUF
           ELSE IF WS-PHASE-CHAR = '2'
               MOVE 'Check ENVIRONMENT/DATA DIVISION clause order, '
                    'PICTURE length/symbols, and REDEFINES rules.'
                 TO WS-HINT-BUF
           ELSE IF WS-PHASE-CHAR = '3'
               MOVE 'Ensure all identifiers are uniquely defined or '
                    'qualified with OF/IN and match table/group rules.'
                 TO WS-HINT-BUF
           ELSE IF WS-PHASE-CHAR = '4'
               MOVE 'Verify PROCEDURE DIVISION verb syntax, operand '
                    'types, and standard COBOL-68 statement structure.'
                 TO WS-HINT-BUF
           ELSE
               MOVE 'Check arithmetic intermediate precision limits '
                    '(18 digits) and MVT COBOL code generation bounds.'
                 TO WS-HINT-BUF.

      ******************************************************************
      * 5000-EMIT-TO-STDOUT:                                           *
      * FORMATS AND DISPLAYS MVS DIAGNOSTIC HEADER, MESSAGE TEXT, AND  *
      * 1-2 SENTENCE EDUCATIONAL TIP TO STANDARD OUTPUT.               *
      ******************************************************************
       5000-EMIT-TO-STDOUT.
           MOVE WS-FMT-MSG(1:72)   TO WS-MSG-LINE-1.
           MOVE WS-FMT-MSG(73:72)  TO WS-MSG-LINE-2.
           MOVE WS-FMT-MSG(145:72) TO WS-MSG-LINE-3.

           DISPLAY 'LINE ' LS-DIAG-LINE '  '
                   LS-DIAG-CODE '-' LS-DIAG-SEV '  '
                   WS-MSG-LINE-1.

           IF WS-MSG-LINE-2 NOT = SPACES
               DISPLAY '                      ' WS-MSG-LINE-2.
           IF WS-MSG-LINE-3 NOT = SPACES
               DISPLAY '                      ' WS-MSG-LINE-3.

           MOVE WS-HINT-BUF(1:70)  TO WS-HINT-LINE-1.
           MOVE WS-HINT-BUF(71:70) TO WS-HINT-LINE-2.

           DISPLAY '    TIP: ' WS-HINT-LINE-1.
           IF WS-HINT-LINE-2 NOT = SPACES
               DISPLAY '         ' WS-HINT-LINE-2.
