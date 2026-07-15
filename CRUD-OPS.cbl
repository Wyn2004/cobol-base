       IDENTIFICATION DIVISION.
       PROGRAM-ID. CRUD-OPS.
      *=================================================================
      * CRUD Operations for Business Records
      * Uses an in-memory table. Replace with VSAM/DB for production.
      *=================================================================

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER. IBM-PC.
       OBJECT-COMPUTER. IBM-PC.

       DATA DIVISION.
       WORKING-STORAGE SECTION.
      *--- In-memory business table (max 100 records) ------------------
       01  WS-BUSINESS-TABLE.
           05  WS-BUSINESS-ENTRY OCCURS 100 INDEXED BY WS-IDX.
               10  BT-ID          PIC X(36).
               10  BT-NAME        PIC X(64).
               10  BT-INDUSTRY    PIC X(32).
               10  BT-REVENUE     PIC X(16).
               10  BT-EMPLOYEES   PIC X(8).
               10  BT-FOUNDED     PIC X(4).
               10  BT-ACTIVE      PIC X VALUE 'N'.

       01  WS-COUNTERS.
           05  WS-TABLE-SIZE      PIC 9(4) COMP VALUE 100.
           05  WS-RECORD-COUNT    PIC 9(4) COMP VALUE 0.
           05  WS-WRITE-PTR       PIC 9(4) COMP VALUE 0.
           05  WS-STRING-PTR      PIC 9(4) COMP VALUE 1.

       01  WS-TEMP-BUSINESS.
           05  TB-ID              PIC X(36).
           05  TB-NAME            PIC X(64).
           05  TB-INDUSTRY        PIC X(32).
           05  TB-REVENUE         PIC X(16).
           05  TB-EMPLOYEES       PIC X(8).
           05  TB-FOUNDED         PIC X(4).

       01  WS-UUID-COUNTER       PIC 9(8) COMP VALUE 10000000.

       01  WS-TEMP-JSON          PIC X(1024).

       LINKAGE SECTION.
      *--- Parameters for CRUD-LIST ------------------------------------
       01  LK-LIST-OUT           PIC X(4096).

      *--- Parameters for CRUD-READ/DELETE ------------------------------
       01  LK-ID                 PIC X(36).
       01  LK-OUT                PIC X(4096).
       01  LK-OK-FLAG            PIC X.

      *--- Parameter for CREATE/UPDATE body ----------------------------
       01  LK-BODY               PIC X(4096).

       PROCEDURE DIVISION.

      *-----------------------------------------------------------------
      * CRUD-LIST: Return all active businesses as JSON array
      *-----------------------------------------------------------------
       ENTRY "CRUD-LIST" USING LK-LIST-OUT.
           MOVE SPACES TO LK-LIST-OUT
           MOVE 1 TO WS-STRING-PTR

           STRING "[" DELIMITED BY SIZE
                  INTO LK-LIST-OUT
                  WITH POINTER WS-STRING-PTR

           PERFORM VARYING WS-IDX FROM 1 BY 1
                   UNTIL WS-IDX > WS-TABLE-SIZE
              IF BT-ACTIVE(WS-IDX) = 'Y'
                 IF WS-STRING-PTR > 2
                    STRING ", " DELIMITED BY SIZE
                           INTO LK-LIST-OUT
                           WITH POINTER WS-STRING-PTR
                 END-IF
                 CALL "BUSINESS-TO-JSON" USING WS-BUSINESS-ENTRY(WS-IDX)
                                               WS-TEMP-JSON
                 STRING FUNCTION TRIM(WS-TEMP-JSON) DELIMITED BY SIZE
                        INTO LK-LIST-OUT
                        WITH POINTER WS-STRING-PTR
              END-IF
           END-PERFORM

           STRING "]" DELIMITED BY SIZE
                  INTO LK-LIST-OUT
                  WITH POINTER WS-STRING-PTR
           GOBACK.

      *-----------------------------------------------------------------
      * CRUD-READ: Return one business by ID
      *-----------------------------------------------------------------
       ENTRY "CRUD-READ" USING LK-ID LK-OUT LK-OK-FLAG.
           MOVE 'N' TO LK-OK-FLAG
           PERFORM VARYING WS-IDX FROM 1 BY 1
                   UNTIL WS-IDX > WS-TABLE-SIZE
              IF BT-ACTIVE(WS-IDX) = 'Y' AND BT-ID(WS-IDX) = LK-ID
                 CALL "BUSINESS-TO-JSON" USING WS-BUSINESS-ENTRY(WS-IDX)
                                               LK-OUT
                 MOVE 'Y' TO LK-OK-FLAG
                 GOBACK
              END-IF
           END-PERFORM
           MOVE "{ ""error"": ""Not found"" }" TO LK-OUT
           GOBACK.

      *-----------------------------------------------------------------
      * CRUD-CREATE: Parse JSON body and add new business
      *-----------------------------------------------------------------
       ENTRY "CRUD-CREATE" USING LK-BODY LK-OUT LK-OK-FLAG.
           MOVE 'N' TO LK-OK-FLAG
           CALL "JSON-TO-BUSINESS" USING LK-BODY WS-TEMP-BUSINESS

           PERFORM VARYING WS-IDX FROM 1 BY 1
                   UNTIL WS-IDX > WS-TABLE-SIZE
              IF BT-ACTIVE(WS-IDX) = 'N'
                 ADD 1 TO WS-UUID-COUNTER
                 STRING "BIZ-" WS-UUID-COUNTER DELIMITED BY SIZE
                        INTO BT-ID(WS-IDX)
                 MOVE TB-NAME      TO BT-NAME(WS-IDX)
                 MOVE TB-INDUSTRY  TO BT-INDUSTRY(WS-IDX)
                 MOVE TB-REVENUE   TO BT-REVENUE(WS-IDX)
                 MOVE TB-EMPLOYEES TO BT-EMPLOYEES(WS-IDX)
                 MOVE TB-FOUNDED   TO BT-FOUNDED(WS-IDX)
                 MOVE 'Y'          TO BT-ACTIVE(WS-IDX)
                 ADD 1 TO WS-RECORD-COUNT
                 CALL "BUSINESS-TO-JSON" USING WS-BUSINESS-ENTRY(WS-IDX)
                                               LK-OUT
                 MOVE 'Y' TO LK-OK-FLAG
                 GOBACK
              END-IF
           END-PERFORM

           MOVE "{ ""error"": ""Table full"" }" TO LK-OUT
           GOBACK.

      *-----------------------------------------------------------------
      * CRUD-UPDATE: Update existing business by ID
      *-----------------------------------------------------------------
       ENTRY "CRUD-UPDATE" USING LK-ID LK-BODY LK-OUT LK-OK-FLAG.
           MOVE 'N' TO LK-OK-FLAG
           CALL "JSON-TO-BUSINESS" USING LK-BODY WS-TEMP-BUSINESS

           PERFORM VARYING WS-IDX FROM 1 BY 1
                   UNTIL WS-IDX > WS-TABLE-SIZE
              IF BT-ACTIVE(WS-IDX) = 'Y' AND BT-ID(WS-IDX) = LK-ID
                 MOVE TB-NAME      TO BT-NAME(WS-IDX)
                 MOVE TB-INDUSTRY  TO BT-INDUSTRY(WS-IDX)
                 MOVE TB-REVENUE   TO BT-REVENUE(WS-IDX)
                 MOVE TB-EMPLOYEES TO BT-EMPLOYEES(WS-IDX)
                 MOVE TB-FOUNDED   TO BT-FOUNDED(WS-IDX)
                 CALL "BUSINESS-TO-JSON" USING WS-BUSINESS-ENTRY(WS-IDX)
                                               LK-OUT
                 MOVE 'Y' TO LK-OK-FLAG
                 GOBACK
              END-IF
           END-PERFORM

           MOVE "{ ""error"": ""Not found"" }" TO LK-OUT
           GOBACK.

      *-----------------------------------------------------------------
      * CRUD-DELETE: Mark business inactive by ID
      *-----------------------------------------------------------------
       ENTRY "CRUD-DELETE" USING LK-ID LK-OUT LK-OK-FLAG.
           MOVE 'N' TO LK-OK-FLAG
           PERFORM VARYING WS-IDX FROM 1 BY 1
                   UNTIL WS-IDX > WS-TABLE-SIZE
              IF BT-ACTIVE(WS-IDX) = 'Y' AND BT-ID(WS-IDX) = LK-ID
                 MOVE 'N' TO BT-ACTIVE(WS-IDX)
                 SUBTRACT 1 FROM WS-RECORD-COUNT
                 MOVE "{ ""message"": ""Deleted"" }" TO LK-OUT
                 MOVE 'Y' TO LK-OK-FLAG
                 GOBACK
              END-IF
           END-PERFORM

           MOVE "{ ""error"": ""Not found"" }" TO LK-OUT
           GOBACK.
