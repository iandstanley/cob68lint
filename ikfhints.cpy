      ******************************************************************
      * IKFHINTS.CPY - COBOL-68 GENERAL EDUCATIONAL GUIDANCE TABLE     *
      * AUTHOR:      Ian Stanley (github.com/iandstanley)              *
      * LICENSE:     MIT License                                       *
      ******************************************************************
       01  IKF-HINT-CONFIG.
           05  IKF-HINT-COUNT            PIC S9(4) COMP VALUE 18.

       01  IKF-HINT-TABLE-DATA.
           05  FILLER PIC X(168) VALUE 'IKF1001I'
               'Level numbers must be 01-49, 66, 77, or 88 and follow '
               'valid Data Division hierarchy rules.'.
           05  FILLER PIC X(168) VALUE 'IKF1004I'
               'Check spelling and verify the word is valid in COBOL-6'
               '8. COBOL-85 verbs and scope terminators are invalid.'.
           05  FILLER PIC X(168) VALUE 'IKF1007I'
               'Leave at least one space before a left parenthesis in '
               'subscripts, conditions, or arithmetic expressions.'.
           05  FILLER PIC X(168) VALUE 'IKF1008I'
               'Do not place spaces immediately before a right parenthe'
               'sis; close it directly after the operand.'.
           05  FILLER PIC X(168) VALUE 'IKF1010I'
               'Do not place spaces immediately after a left parenthesi'
               's; start the subscript or expression directly.'.
           05  FILLER PIC X(168) VALUE 'IKF1076I'
               'Alphanumeric literals in MVT COBOL cannot exceed 120 c'
               'haracters. Split long literals or use continuation.'.
           05  FILLER PIC X(168) VALUE 'IKF1080I'
               'Do not put spaces before a period; attach the sentence'
               '-ending period directly to the final token.'.
           05  FILLER PIC X(168) VALUE 'IKF1082I'
               'Numeric literals in COBOL-68 cannot exceed 18 digits. '
               'Reduce precision to 18 digits or fewer.'.
           05  FILLER PIC X(168) VALUE 'IKF1083I'
               'Verify all characters belong to the COBOL-68 character'
               ' set and place * or / comments in column 7.'.
           05  FILLER PIC X(168) VALUE 'IKF1084I'
               'Do not place spaces before a comma; attach commas dire'
               'ctly to the preceding word followed by a space.'.
           05  FILLER PIC X(168) VALUE 'IKF1085I'
               'COBOL-68 user words and PICTURE strings cannot exceed '
               '30 characters. Shorten the identifier or PIC string.'.
           05  FILLER PIC X(168) VALUE 'IKF1086I'
               'Division, section, paragraph headers, FD/SD, and 01/7'
               '7 levels must begin in Area A (columns 8-11).'.
           05  FILLER PIC X(168) VALUE 'IKF1087I'
               'Statements, clauses, and levels 02-49, 66, and 88 must'
               ' begin in Area B (columns 12-72), not Area A.'.
           05  FILLER PIC X(168) VALUE 'IKF1100I'
               'Sequence numbers in columns 1-6 should be in ascending'
               ' numeric order across the source deck.'.
           05  FILLER PIC X(168) VALUE 'IKF2075I'
               'Numeric PICTURE clauses cannot define more than 18 dig'
               'it positions (9 or Z/P scaling characters).'.
           05  FILLER PIC X(168) VALUE 'IKF3001I'
               'Ensure the data-name or procedure-name is declared in '
               'the DATA or PROCEDURE DIVISION and spelled identically.'.
           05  FILLER PIC X(168) VALUE 'IKF3002I'
               'Qualify duplicate data-names using OF or IN (e.g., FI'
               'ELD-A OF RECORD-B) so the reference is unique.'.
           05  FILLER PIC X(168) VALUE 'IKF4003I'
               'Begin each statement with a valid COBOL-68 verb and en'
               'sure the preceding sentence ended with a period.'.

       01  IKF-HINT-TABLE REDEFINES IKF-HINT-TABLE-DATA.
           05  IKF-HINT-ENTRY OCCURS 18 TIMES
               ASCENDING KEY IS IKF-HINT-CODE
               INDEXED BY IKF-HINT-IDX.
               10  IKF-HINT-CODE         PIC X(8).
               10  IKF-HINT-TEXT         PIC X(160).
      
