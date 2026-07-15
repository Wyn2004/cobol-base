       IDENTIFICATION DIVISION.
       PROGRAM-ID. CLASS-TO-JSON.
      *=================================================================
      * Serializes a CLASS-RECORD into a JSON object matching the
      * MockAPI /classes schema and appends it to a buffer.
      * Output fields: id, createdAt, name, amount, teacher_name
      *=================================================================

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER. IBM-370.
       OBJECT-COMPUTER. IBM-370.

       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  WS-QUOTE               PIC X VALUE '"'.

       LINKAGE SECTION.
       01  LK-RECORD.
           COPY CLASS-RECORD REPLACING ==CLASS-RECORD== BY ==LK-RECORD==.
       01  LK-BUFFER              PIC X(8192).
       01  LK-POINTER             PIC 9(4) COMP.

       PROCEDURE DIVISION USING LK-RECORD LK-BUFFER LK-POINTER.

       MAIN-LOGIC.
           STRING "{" DELIMITED BY SIZE
                  INTO LK-BUFFER
                  WITH POINTER LK-POINTER

           STRING WS-QUOTE "id" WS-QUOTE ":" WS-QUOTE
                  FUNCTION TRIM(CR-CLASS-ID OF LK-RECORD) WS-QUOTE ","
                  DELIMITED BY SIZE
                  INTO LK-BUFFER
                  WITH POINTER LK-POINTER

           STRING WS-QUOTE "createdAt" WS-QUOTE ":" WS-QUOTE
                  FUNCTION TRIM(CR-CREATED-AT OF LK-RECORD) WS-QUOTE ","
                  DELIMITED BY SIZE
                  INTO LK-BUFFER
                  WITH POINTER LK-POINTER

           STRING WS-QUOTE "name" WS-QUOTE ":" WS-QUOTE
                  FUNCTION TRIM(CR-CLASS-NAME OF LK-RECORD) WS-QUOTE ","
                  DELIMITED BY SIZE
                  INTO LK-BUFFER
                  WITH POINTER LK-POINTER

           STRING WS-QUOTE "amount" WS-QUOTE ":" WS-QUOTE
                  FUNCTION TRIM(CR-AVATAR-URL OF LK-RECORD) WS-QUOTE ","
                  DELIMITED BY SIZE
                  INTO LK-BUFFER
                  WITH POINTER LK-POINTER

           STRING WS-QUOTE "teacher_name" WS-QUOTE ":" WS-QUOTE
                  FUNCTION TRIM(CR-TEACHER-NAME OF LK-RECORD) WS-QUOTE
                  "}" DELIMITED BY SIZE
                  INTO LK-BUFFER
                  WITH POINTER LK-POINTER

           GOBACK.
