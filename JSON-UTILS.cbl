       IDENTIFICATION DIVISION.
       PROGRAM-ID. JSON-UTILS.
      *=================================================================
      * Simple JSON utilities for the COBOL REST API.
      * BUSINESS-TO-JSON serializes a business record.
      * JSON-TO-BUSINESS parses a JSON body into a business record.
      * EXTRACT-ID parses /businesses/{id} from PATH_INFO.
      * READ-STDIN reads CONTENT_LENGTH bytes from standard input.
      *=================================================================

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER. IBM-PC.
       OBJECT-COMPUTER. IBM-PC.

       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  WS-WORK.
           05  WS-POS            PIC 9(8) COMP.
           05  WS-KEY-POS        PIC 9(8) COMP.
           05  WS-VAL-POS        PIC 9(8) COMP.
           05  WS-END-POS        PIC 9(8) COMP.
           05  WS-LEN            PIC 9(8) COMP.
           05  WS-KEY            PIC X(16).
           05  WS-CH             PIC X.
           05  WS-IN-STRING      PIC X VALUE 'N'.

       01  WS-QUOTE            PIC X VALUE '"'.

       LINKAGE SECTION.
       01  LK-BUSINESS.
           05  LK-ID           PIC X(36).
           05  LK-NAME         PIC X(64).
           05  LK-INDUSTRY     PIC X(32).
           05  LK-REVENUE      PIC X(16).
           05  LK-EMPLOYEES    PIC X(8).
           05  LK-FOUNDED      PIC X(4).

       01  LK-JSON             PIC X(4096).
       01  LK-PATH             PIC X(256).
       01  LK-OUT-ID           PIC X(36).
       01  LK-LENGTH           PIC 9(8) COMP.
       01  LK-VALUE-OUT        PIC X(64).

       PROCEDURE DIVISION.

      *-----------------------------------------------------------------
      * BUSINESS-TO-JSON
      *-----------------------------------------------------------------
       ENTRY "BUSINESS-TO-JSON" USING LK-BUSINESS LK-JSON.
           MOVE SPACES TO LK-JSON
           STRING "{" DELIMITED BY SIZE
                  WS-QUOTE "id" WS-QUOTE ": " WS-QUOTE
                  FUNCTION TRIM(LK-ID) WS-QUOTE ","
                  WS-QUOTE "name" WS-QUOTE ": " WS-QUOTE
                  FUNCTION TRIM(LK-NAME) WS-QUOTE ","
                  WS-QUOTE "industry" WS-QUOTE ": " WS-QUOTE
                  FUNCTION TRIM(LK-INDUSTRY) WS-QUOTE ","
                  WS-QUOTE "revenue" WS-QUOTE ": " WS-QUOTE
                  FUNCTION TRIM(LK-REVENUE) WS-QUOTE ","
                  WS-QUOTE "employees" WS-QUOTE ": " WS-QUOTE
                  FUNCTION TRIM(LK-EMPLOYEES) WS-QUOTE ","
                  WS-QUOTE "foundedYear" WS-QUOTE ": " WS-QUOTE
                  FUNCTION TRIM(LK-FOUNDED) WS-QUOTE
                  "}" DELIMITED BY SIZE
                  INTO LK-JSON
           GOBACK.

      *-----------------------------------------------------------------
      * JSON-TO-BUSINESS
      * Minimal parser: extracts quoted values for known keys.
      *-----------------------------------------------------------------
       ENTRY "JSON-TO-BUSINESS" USING LK-JSON LK-BUSINESS.
           MOVE SPACES TO LK-BUSINESS

           CALL "GET-JSON-VALUE" USING LK-JSON "id"          LK-ID
           CALL "GET-JSON-VALUE" USING LK-JSON "name"        LK-NAME
           CALL "GET-JSON-VALUE" USING LK-JSON "industry"    LK-INDUSTRY
           CALL "GET-JSON-VALUE" USING LK-JSON "revenue"     LK-REVENUE
           CALL "GET-JSON-VALUE" USING LK-JSON "employees"   LK-EMPLOYEES
           CALL "GET-JSON-VALUE" USING LK-JSON "foundedYear" LK-FOUNDED

           GOBACK.

      *-----------------------------------------------------------------
      * GET-JSON-VALUE helper
      *-----------------------------------------------------------------
       ENTRY "GET-JSON-VALUE" USING LK-JSON WS-KEY LK-VALUE-OUT.

           MOVE SPACES TO LK-VALUE-OUT
           COMPUTE WS-LEN = FUNCTION LENGTH(FUNCTION TRIM(WS-KEY))

      *    Find quoted key
           PERFORM VARYING WS-POS FROM 1 BY 1
                   UNTIL WS-POS > 4090
              IF LK-JSON(WS-POS:WS-LEN + 2) =
                 (WS-QUOTE & FUNCTION TRIM(WS-KEY) & WS-QUOTE)
                 COMPUTE WS-VAL-POS = WS-POS + WS-LEN + 2
      *          Skip to colon and opening quote
                 PERFORM UNTIL WS-VAL-POS > 4094
                    IF LK-JSON(WS-VAL-POS:1) = WS-QUOTE
                       ADD 1 TO WS-VAL-POS
                       MOVE WS-VAL-POS TO WS-END-POS
                       PERFORM UNTIL WS-END-POS > 4094
                          IF LK-JSON(WS-END-POS:1) = WS-QUOTE
                             MOVE LK-JSON(WS-VAL-POS:WS-END-POS - WS-VAL-POS)
                                TO LK-VALUE-OUT
                             GOBACK
                          END-IF
                          ADD 1 TO WS-END-POS
                       END-PERFORM
                    END-IF
                    ADD 1 TO WS-VAL-POS
                 END-PERFORM
              END-IF
           END-PERFORM

           GOBACK.

      *-----------------------------------------------------------------
      * EXTRACT-ID: parse /businesses/{id}
      *-----------------------------------------------------------------
       ENTRY "EXTRACT-ID" USING LK-PATH LK-OUT-ID.
           MOVE SPACES TO LK-OUT-ID
           COMPUTE WS-LEN = FUNCTION LENGTH(FUNCTION TRIM(LK-PATH))

      *    Skip leading /businesses/
           PERFORM VARYING WS-POS FROM 1 BY 1
                   UNTIL WS-POS > WS-LEN - 11
              IF LK-PATH(WS-POS:11) = "/businesses"
                 COMPUTE WS-POS = WS-POS + 11
                 IF WS-POS <= WS-LEN AND LK-PATH(WS-POS:1) = "/"
                    ADD 1 TO WS-POS
                    MOVE LK-PATH(WS-POS:WS-LEN - WS-POS + 1) TO LK-OUT-ID
                 END-IF
                 GOBACK
              END-IF
           END-PERFORM
           GOBACK.

      *-----------------------------------------------------------------
      * READ-STDIN: read N bytes from stdin into buffer
      *-----------------------------------------------------------------
       ENTRY "READ-STDIN" USING LK-LENGTH LK-JSON.
           ACCEPT LK-JSON
           GOBACK.
