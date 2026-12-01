      ******************************************************************
      * PROGRAM-ID: COB68LINT                                          *
      * PURPOSE:    MAIN CLI DRIVER FOR IBM OS ANS COBOL-68 (IKFCBL00) *
      *             5-PHASE STATIC LINTER                              *
      * AUTHOR:     Ian Stanley (github.com/iandstanley)               *
      * LICENSE:    MIT License                                        *
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. COB68LINT.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT SRC-FILE ASSIGN TO UT-S-SYSIN
               ORGANIZATION IS LINE SEQUENTIAL
               FILE STATUS IS WS-FILE-STATUS.

       DATA DIVISION.
       FILE SECTION.
       FD  SRC-FILE
           RECORD CONTAINS 80 TO 512 CHARACTERS
           BLOCK CONTAINS 0 RECORDS
           LABEL RECORDS ARE STANDARD.
       01  SRC-RAW-RECORD.
           05  SRC-RAW-CHAR              PIC X(1) OCCURS 512 TIMES.

       WORKING-STORAGE SECTION.
       01  WS-CLI-ARGS.
           05  WS-CMD-LINE               PIC X(1024).
           05  WS-ARG-1                  PIC X(260).
           05  WS-ARG-1-ARR REDEFINES WS-ARG-1.
               10  WS-ARG-1-C            PIC X(1) OCCURS 260 TIMES.
           05  WS-ARG-2                  PIC X(260).
           05  WS-ARG-2-ARR REDEFINES WS-ARG-2.
               10  WS-ARG-2-C            PIC X(1) OCCURS 260 TIMES.
           05  WS-ARG-3                  PIC X(260).
           05  WS-ARG-3-ARR REDEFINES WS-ARG-3.
               10  WS-ARG-3-C            PIC X(1) OCCURS 260 TIMES.
           05  WS-ARG-4                  PIC X(260).
           05  WS-ARG-4-ARR REDEFINES WS-ARG-4.
               10  WS-ARG-4-C            PIC X(1) OCCURS 260 TIMES.

       01  WS-FILE-FLAGS.
           05  WS-FILE-STATUS            PIC X(2)    VALUE SPACES.
           05  WS-EOF-FLAG               PIC X(1)    VALUE 'N'.
               88  EOF-REACHED                       VALUE 'Y'.
           05  WS-RAW-LEN                PIC S9(4) COMP VALUE 0.
           05  WS-TRIM-IDX               PIC S9(4) COMP VALUE 0.
           05  WS-COPY-IDX               PIC S9(4) COMP VALUE 0.
           05  WS-CR-CHAR                PIC X(1)    VALUE X'0D'.

       01  WS-CARD-WORK.
           05  WS-CARD-80                PIC X(80).
           05  WS-CARD-80-ARR REDEFINES WS-CARD-80.
               10  WS-CARD-80-C          PIC X(1) OCCURS 80 TIMES.

       01  WS-DIAG-REQUEST.
           05  WS-DIAG-CODE              PIC X(8)    VALUE SPACES.
           05  WS-DIAG-SEV               PIC X(1)    VALUE SPACES.
           05  WS-DIAG-LINE              PIC 9(5)    VALUE 0.
           05  WS-DIAG-TOK1              PIC X(64)   VALUE SPACES.
           05  WS-DIAG-TOK2              PIC X(64)   VALUE SPACES.

       01  WS-DISP-PATH                  PIC X(72)   VALUE SPACES.

       COPY IKFCOMM.

       PROCEDURE DIVISION.
       0000-MAIN-CONTROL.
           PERFORM 1000-INIT-AND-PARSE-CLI.
           PERFORM 2000-LOAD-SOURCE-FILE.
           PERFORM 3000-RUN-COMPILER-PHASES.
           PERFORM 4000-FINALIZE-AND-REPORT.
           STOP RUN.

      ******************************************************************
      * 1000-INIT-AND-PARSE-CLI:                                       *
      * EXTRACTS SOURCE FILE PATH AND OPTIONAL FLAGS FROM COMMAND-LINE *
      ******************************************************************
       1000-INIT-AND-PARSE-CLI.
           MOVE SPACES TO COMM-SRC-FILENAME
                          COMM-COPYLIB-DIR
                          WS-CMD-LINE
                          WS-ARG-1
                          WS-ARG-2
                          WS-ARG-3
                          WS-ARG-4.
           MOVE 'Y'    TO COMM-OPT-SEQ-CHECK.
           MOVE 'Y'    TO COMM-OPT-APOST.
           MOVE 'N'    TO COMM-ABORT-FLAG.
           MOVE ZEROS  TO COMM-MAX-SEVERITY
                          COMM-CNT-W
                          COMM-CNT-C
                          COMM-CNT-E
                          COMM-CNT-D
                          COMM-LINE-COUNT
                          COMM-TOK-COUNT
                          COMM-SYM-COUNT.

           ACCEPT WS-CMD-LINE FROM COMMAND-LINE.
           IF WS-CMD-LINE = SPACES
               PERFORM 1900-PRINT-USAGE
               MOVE 16 TO RETURN-CODE
               STOP RUN.

           UNSTRING WS-CMD-LINE DELIMITED BY ALL SPACES
               INTO WS-ARG-1 WS-ARG-2 WS-ARG-3 WS-ARG-4.

           IF WS-ARG-1 = '-h' OR WS-ARG-1 = '--help' OR WS-ARG-1 = '/?'
               PERFORM 1900-PRINT-USAGE
               MOVE 0 TO RETURN-CODE
               STOP RUN.

           MOVE WS-ARG-1 TO COMM-SRC-FILENAME.
           SET ENVIRONMENT 'SYSIN' TO COMM-SRC-FILENAME.

           PERFORM 1100-PARSE-OPTIONAL-FLAGS.

       1100-PARSE-OPTIONAL-FLAGS.
           IF WS-ARG-2 = '-NOSEQ' OR WS-ARG-3 = '-NOSEQ'
               OR WS-ARG-4 = '-NOSEQ'
               MOVE 'N' TO COMM-OPT-SEQ-CHECK.

           IF WS-ARG-2 = '-QUOTE' OR WS-ARG-3 = '-QUOTE'
               OR WS-ARG-4 = '-QUOTE'
               MOVE 'N' TO COMM-OPT-APOST.

           IF WS-ARG-2-C(1) = '-' AND WS-ARG-2-C(2) = 'I'
               PERFORM 1110-EXTRACT-INC-ARG2.
           IF WS-ARG-3-C(1) = '-' AND WS-ARG-3-C(2) = 'I'
               PERFORM 1120-EXTRACT-INC-ARG3.
           IF WS-ARG-4-C(1) = '-' AND WS-ARG-4-C(2) = 'I'
               PERFORM 1130-EXTRACT-INC-ARG4.

       1110-EXTRACT-INC-ARG2.
           PERFORM 1115-COPY-INC-2 VARYING WS-COPY-IDX FROM 3 BY 1
               UNTIL WS-COPY-IDX > 260.

       1115-COPY-INC-2.
           MOVE WS-ARG-2-C(WS-COPY-IDX)
             TO COMM-COPYLIB-CHAR(WS-COPY-IDX - 2).

       1120-EXTRACT-INC-ARG3.
           PERFORM 1125-COPY-INC-3 VARYING WS-COPY-IDX FROM 3 BY 1
               UNTIL WS-COPY-IDX > 260.

       1125-COPY-INC-3.
           MOVE WS-ARG-3-C(WS-COPY-IDX)
             TO COMM-COPYLIB-CHAR(WS-COPY-IDX - 2).

       1130-EXTRACT-INC-ARG4.
           PERFORM 1135-COPY-INC-4 VARYING WS-COPY-IDX FROM 3 BY 1
               UNTIL WS-COPY-IDX > 260.

       1135-COPY-INC-4.
           MOVE WS-ARG-4-C(WS-COPY-IDX)
             TO COMM-COPYLIB-CHAR(WS-COPY-IDX - 2).

       1900-PRINT-USAGE.
           DISPLAY 'COB68LINT - IBM OS ANS COBOL-68 (IKFCBL00) LINTER'.
           DISPLAY 'USAGE: cob68lint <source-file> [-NOSEQ] [-QUOTE]'
                   ' [-I<dir>]'.
           DISPLAY '  -NOSEQ   Skip sequence number ordering check'.
           DISPLAY '  -QUOTE   Expect double quotes (QUOTE option)'.
           DISPLAY '  -I<dir>  Directory for COPY member resolution'.

      ******************************************************************
      * 2000-LOAD-SOURCE-FILE:                                         *
      * READS SOURCE INTO MEMORY, STRIPS CR/LF, ENFORCES 80-BYTE CARD  *
      * WIDTH, AND POPULATES COMM-LINE-ENTRY TABLE.                    *
      ******************************************************************
       2000-LOAD-SOURCE-FILE.
           OPEN INPUT SRC-FILE.
           IF WS-FILE-STATUS NOT = '00'
               MOVE COMM-SRC-FILENAME TO WS-DISP-PATH
               DISPLAY 'COB68LINT-F  CANNOT OPEN SOURCE FILE: '
                       WS-DISP-PATH ' (STATUS=' WS-FILE-STATUS ')'
               MOVE 16 TO RETURN-CODE
               STOP RUN.

           MOVE COMM-SRC-FILENAME TO WS-DISP-PATH.
           DISPLAY 'COB68LINT (IKFCBL00) - SOURCE: ' WS-DISP-PATH.
           DISPLAY '----------------------------------------'
                   '----------------------------------------'.

           MOVE 'N' TO WS-EOF-FLAG.
           PERFORM 2050-READ-NEXT-CARD UNTIL EOF-REACHED.
           CLOSE SRC-FILE.

           IF COMM-LINE-COUNT = 0
               DISPLAY 'COB68LINT-W  SOURCE FILE IS EMPTY.'
               MOVE 4 TO RETURN-CODE
               STOP RUN.

       2050-READ-NEXT-CARD.
           MOVE SPACES TO SRC-RAW-RECORD.
           READ SRC-FILE AT END MOVE 'Y' TO WS-EOF-FLAG.
           IF NOT EOF-REACHED
               PERFORM 2100-STORE-SOURCE-CARD.

       2100-STORE-SOURCE-CARD.
           IF COMM-LINE-COUNT >= 10000
               DISPLAY 'COB68LINT-E  SOURCE EXCEEDS 10,000 LINE LIMIT.'
               MOVE 12 TO RETURN-CODE
               STOP RUN.

           ADD 1 TO COMM-LINE-COUNT.

           MOVE 0 TO WS-RAW-LEN.
           PERFORM 2110-FIND-EFFECTIVE-LEN
               VARYING WS-TRIM-IDX FROM 512 BY -1
               UNTIL WS-TRIM-IDX < 1 OR WS-RAW-LEN > 0.

           MOVE SPACES TO WS-CARD-80.
           PERFORM 2120-COPY-80-COLS
               VARYING WS-TRIM-IDX FROM 1 BY 1
               UNTIL WS-TRIM-IDX > 80.

           MOVE COMM-LINE-COUNT TO SRC-LINE-NUM(COMM-LINE-COUNT).
           MOVE WS-RAW-LEN      TO SRC-ORIG-LEN(COMM-LINE-COUNT).
           MOVE WS-CARD-80      TO SRC-CARD-IMAGE(COMM-LINE-COUNT).

           IF WS-RAW-LEN > 80
               MOVE 'IKF1083I'      TO WS-DIAG-CODE
               MOVE 'W'             TO WS-DIAG-SEV
               MOVE COMM-LINE-COUNT TO WS-DIAG-LINE
               MOVE 'COL>80'        TO WS-DIAG-TOK1
               MOVE SPACES          TO WS-DIAG-TOK2
               CALL 'IKFDIAG' USING IKF-COMM-AREA WS-DIAG-REQUEST.

       2110-FIND-EFFECTIVE-LEN.
           IF SRC-RAW-CHAR(WS-TRIM-IDX) NOT = SPACE
              AND SRC-RAW-CHAR(WS-TRIM-IDX) NOT = WS-CR-CHAR
               MOVE WS-TRIM-IDX TO WS-RAW-LEN.

       2120-COPY-80-COLS.
           IF SRC-RAW-CHAR(WS-TRIM-IDX) NOT = WS-CR-CHAR
               MOVE SRC-RAW-CHAR(WS-TRIM-IDX)
                 TO WS-CARD-80-C(WS-TRIM-IDX).

      ******************************************************************
      * 3000-RUN-COMPILER-PHASES:                                      *
      * INVOKES EACH IKFCBL00 PHASE SEQUENTIALLY.                      *
      ******************************************************************
       3000-RUN-COMPILER-PHASES.
           CALL 'IKFPH1' USING IKF-COMM-AREA.
           IF COMM-ABORT-FLAG = 'Y'
               GO TO 3000-PHASES-EXIT.

           CALL 'IKFPH2' USING IKF-COMM-AREA.
           IF COMM-ABORT-FLAG = 'Y'
               GO TO 3000-PHASES-EXIT.

           CALL 'IKFPH3' USING IKF-COMM-AREA.
           IF COMM-ABORT-FLAG = 'Y'
               GO TO 3000-PHASES-EXIT.

           CALL 'IKFPH4' USING IKF-COMM-AREA.
           IF COMM-ABORT-FLAG = 'Y'
               GO TO 3000-PHASES-EXIT.

           CALL 'IKFPH5' USING IKF-COMM-AREA.

       3000-PHASES-EXIT.
           EXIT.

      ******************************************************************
      * 4000-FINALIZE-AND-REPORT:                                      *
      * PRINTS MVS-STYLE DIAGNOSTIC SUMMARY TO STDOUT AND SETS         *
      * WINDOWS PROCESS EXIT CODE MATCHING MVS CONDITION CODES.        *
      ******************************************************************
       4000-FINALIZE-AND-REPORT.
           DISPLAY '----------------------------------------'
                   '----------------------------------------'.
           DISPLAY 'DIAGNOSTICS SUMMARY: '
                   'W=' COMM-CNT-W '  '
                   'C=' COMM-CNT-C '  '
                   'E=' COMM-CNT-E '  '
                   'D=' COMM-CNT-D.

           IF COMM-MAX-SEVERITY = 0
               DISPLAY 'COB68LINT-I  NO DIAGNOSTICS ISSUED (RC=00).'
               MOVE 0 TO RETURN-CODE
           ELSE IF COMM-MAX-SEVERITY = 4
               DISPLAY 'COB68LINT-W  WARNINGS ISSUED (RC=04).'
               MOVE 4 TO RETURN-CODE
           ELSE IF COMM-MAX-SEVERITY = 8
               DISPLAY 'COB68LINT-C  CONDITIONAL ERRORS ISSUED (RC=08).'
               MOVE 8 TO RETURN-CODE
           ELSE IF COMM-MAX-SEVERITY = 12
               DISPLAY 'COB68LINT-E  SEVERE ERRORS ISSUED (RC=12).'
               MOVE 12 TO RETURN-CODE
           ELSE
               DISPLAY 'COB68LINT-D  DISASTER/ABORT (RC=16).'
               MOVE 16 TO RETURN-CODE.
