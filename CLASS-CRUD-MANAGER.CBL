       IDENTIFICATION DIVISION.
       PROGRAM-ID. CLASS-CRUD-MANAGER.
      *=================================================================
      * Class CRUD Manager - Core Business Logic
      * Manages a fixed-size in-memory table of class records.
      * Initial data is mocked from MockAPI:
      *   https://6a56f2e7b17de7bebbdea6e2.mockapi.io/api/v1/classes
      * Internal packed-decimal (COMP-3) fields are converted to display
      * form when records cross the COM/DLL boundary.
      *=================================================================

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER. IBM-370.
       OBJECT-COMPUTER. IBM-370.
       SPECIAL-NAMES.
           DECIMAL-POINT IS COMMA.

       DATA DIVISION.
       WORKING-STORAGE SECTION.

       01  WS-TABLE-CONSTANTS.
           05  WS-MAX-CLASSES       PIC 9(4) COMP VALUE 100.

       01  WS-CLASS-TABLE.
           05  WS-CLASS-ENTRY OCCURS 100 INDEXED BY WS-IDX.
               COPY CLASS-RECORD REPLACING ==CLASS-RECORD== BY ==WS-CLASS-ENTRY==.

      *--- Internal COMP-3 packed-decimal business fields ---------------
       01  WS-CLASS-NUMERICS.
           05  WS-ENROLLMENT-COUNT  PIC 9(5) COMP-3 OCCURS 100.
           05  WS-TUITION-FEE       PIC 9(7)V99 COMP-3 OCCURS 100.

       01  WS-WORK-NUMERICS.
           05  WS-ENROLLMENT-DISP   PIC ZZ,ZZ9.
           05  WS-FEE-WHOLE         PIC 9(7).
           05  WS-FEE-DEC           PIC 9(2).

       01  WS-SEARCH-IDX            PIC 9(4) COMP.
       01  WS-NEXT-ID               PIC 9(4) COMP VALUE 20.
       01  WS-POINTER               PIC 9(4) COMP.

      *--- Mock data flag: set to 'Y' after first initialization --------
       01  WS-INITIALIZED-FLAG      PIC X VALUE 'N'.
           88  WS-INITIALIZED               VALUE 'Y'.

       LINKAGE SECTION.
       01  LK-OPERATION             PIC X(8).
           88  OP-CREATE                VALUE 'CREATE  '.
           88  OP-READ                  VALUE 'READ    '.
           88  OP-UPDATE                VALUE 'UPDATE  '.
           88  OP-DELETE                VALUE 'DELETE  '.
           88  OP-LIST                  VALUE 'LIST    '.
       01  LK-ID                    PIC X(4).
       01  LK-RECORD.
           COPY CLASS-RECORD REPLACING ==CLASS-RECORD== BY ==LK-RECORD==.
       01  LK-STATUS                PIC 9(4) COMP.
       01  LK-MESSAGE               PIC X(256).
       01  LK-LIST                  PIC X(8192).

       PROCEDURE DIVISION USING LK-OPERATION
                                LK-ID
                                LK-RECORD
                                LK-STATUS
                                LK-MESSAGE
                                LK-LIST.

       MAIN-ENTRY.
           IF NOT WS-INITIALIZED
              PERFORM INIT-MOCK-DATA
              SET WS-INITIALIZED TO TRUE
           END-IF

           EVALUATE TRUE
              WHEN OP-CREATE
                 PERFORM DO-CREATE
              WHEN OP-READ
                 PERFORM DO-READ
              WHEN OP-UPDATE
                 PERFORM DO-UPDATE
              WHEN OP-DELETE
                 PERFORM DO-DELETE
              WHEN OP-LIST
                 PERFORM DO-LIST
              WHEN OTHER
                 MOVE 400 TO LK-STATUS
                 MOVE "Invalid operation code" TO LK-MESSAGE
           END-EVALUATE

           GOBACK.

      *=================================================================
      * Initialize table with 19 records mocked from MockAPI.
      *=================================================================
       INIT-MOCK-DATA.
      *    Mark every slot free before loading mock data
           PERFORM VARYING WS-IDX FROM 1 BY 1
                   UNTIL WS-IDX > WS-MAX-CLASSES
              SET CLASS-DELETED(WS-IDX) TO TRUE
           END-PERFORM

           PERFORM LOAD-CLASS
              VARYING WS-IDX FROM 1 BY 1
              UNTIL WS-IDX > 19

      *--- Seed deterministic COMP-3 business fields ---------------------
           PERFORM VARYING WS-IDX FROM 1 BY 1
                   UNTIL WS-IDX > 19
              COMPUTE WS-ENROLLMENT-COUNT(WS-IDX) = 100 + (WS-IDX * 7)
              COMPUTE WS-TUITION-FEE(WS-IDX) = 150000 + (WS-IDX * 2500)
              PERFORM FORMAT-NUMERIC-FIELDS
           END-PERFORM
           .

       FORMAT-NUMERIC-FIELDS.
           MOVE WS-ENROLLMENT-COUNT(WS-IDX) TO WS-ENROLLMENT-DISP
           MOVE FUNCTION TRIM(WS-ENROLLMENT-DISP)
              TO CR-ENROLLMENT-COUNT(WS-IDX)

           COMPUTE WS-FEE-WHOLE = WS-TUITION-FEE(WS-IDX) / 100
           COMPUTE WS-FEE-DEC   = FUNCTION MOD(WS-TUITION-FEE(WS-IDX), 100)
           STRING FUNCTION TRIM(WS-FEE-WHOLE) "." WS-FEE-DEC
                  DELIMITED BY SIZE
                  INTO CR-TUITION-FEE(WS-IDX)
           .

       LOAD-CLASS.
           EVALUATE WS-IDX
              WHEN 1
                 MOVE "1"  TO CR-CLASS-ID(WS-IDX)
                 MOVE "2026-07-14T19:43:00.586Z" TO CR-CREATED-AT(WS-IDX)
                 MOVE "Raul Erdman" TO CR-CLASS-NAME(WS-IDX)
                 MOVE "https://cdn.jsdelivr.net/gh/faker-js/assets-person-portrait/male/512/26.jpg"
                    TO CR-AVATAR-URL(WS-IDX)
                 MOVE "Ivan Mraz" TO CR-TEACHER-NAME(WS-IDX)
              WHEN 2
                 MOVE "2"  TO CR-CLASS-ID(WS-IDX)
                 MOVE "2026-07-14T16:46:45.600Z" TO CR-CREATED-AT(WS-IDX)
                 MOVE "Essie Jenkins" TO CR-CLASS-NAME(WS-IDX)
                 MOVE "https://cdn.jsdelivr.net/gh/faker-js/assets-person-portrait/male/512/16.jpg"
                    TO CR-AVATAR-URL(WS-IDX)
                 MOVE "Miss Shelia Schroeder" TO CR-TEACHER-NAME(WS-IDX)
              WHEN 3
                 MOVE "3"  TO CR-CLASS-ID(WS-IDX)
                 MOVE "2026-07-14T20:10:21.313Z" TO CR-CREATED-AT(WS-IDX)
                 MOVE "Steve Block" TO CR-CLASS-NAME(WS-IDX)
                 MOVE "https://avatars.githubusercontent.com/u/32856706"
                    TO CR-AVATAR-URL(WS-IDX)
                 MOVE "Salvatore McGlynn" TO CR-TEACHER-NAME(WS-IDX)
              WHEN 4
                 MOVE "4"  TO CR-CLASS-ID(WS-IDX)
                 MOVE "2026-07-14T04:15:58.219Z" TO CR-CREATED-AT(WS-IDX)
                 MOVE "Brent Kilback" TO CR-CLASS-NAME(WS-IDX)
                 MOVE "https://avatars.githubusercontent.com/u/1562175"
                    TO CR-AVATAR-URL(WS-IDX)
                 MOVE "Gertrude Balistreri" TO CR-TEACHER-NAME(WS-IDX)
              WHEN 5
                 MOVE "5"  TO CR-CLASS-ID(WS-IDX)
                 MOVE "2026-07-14T08:08:50.164Z" TO CR-CREATED-AT(WS-IDX)
                 MOVE "Ervin Beier" TO CR-CLASS-NAME(WS-IDX)
                 MOVE "https://cdn.jsdelivr.net/gh/faker-js/assets-person-portrait/male/512/82.jpg"
                    TO CR-AVATAR-URL(WS-IDX)
                 MOVE "Lula Kozey Jr." TO CR-TEACHER-NAME(WS-IDX)
              WHEN 6
                 MOVE "6"  TO CR-CLASS-ID(WS-IDX)
                 MOVE "2026-07-14T22:49:21.870Z" TO CR-CREATED-AT(WS-IDX)
                 MOVE "Travis Kshlerin" TO CR-CLASS-NAME(WS-IDX)
                 MOVE "https://cdn.jsdelivr.net/gh/faker-js/assets-person-portrait/male/512/71.jpg"
                    TO CR-AVATAR-URL(WS-IDX)
                 MOVE "Jack Blick" TO CR-TEACHER-NAME(WS-IDX)
              WHEN 7
                 MOVE "7"  TO CR-CLASS-ID(WS-IDX)
                 MOVE "2026-07-14T14:55:01.462Z" TO CR-CREATED-AT(WS-IDX)
                 MOVE "Lori Wilderman" TO CR-CLASS-NAME(WS-IDX)
                 MOVE "https://avatars.githubusercontent.com/u/27339578"
                    TO CR-AVATAR-URL(WS-IDX)
                 MOVE "Gina West" TO CR-TEACHER-NAME(WS-IDX)
              WHEN 8
                 MOVE "8"  TO CR-CLASS-ID(WS-IDX)
                 MOVE "2026-07-14T03:17:02.619Z" TO CR-CREATED-AT(WS-IDX)
                 MOVE "Taylor Gulgowski" TO CR-CLASS-NAME(WS-IDX)
                 MOVE "https://avatars.githubusercontent.com/u/54048828"
                    TO CR-AVATAR-URL(WS-IDX)
                 MOVE "Beverly Hills MD" TO CR-TEACHER-NAME(WS-IDX)
              WHEN 9
                 MOVE "9"  TO CR-CLASS-ID(WS-IDX)
                 MOVE "2026-07-14T19:25:09.686Z" TO CR-CREATED-AT(WS-IDX)
                 MOVE "Steven Crona" TO CR-CLASS-NAME(WS-IDX)
                 MOVE "https://cdn.jsdelivr.net/gh/faker-js/assets-person-portrait/female/512/1.jpg"
                    TO CR-AVATAR-URL(WS-IDX)
                 MOVE "Mabel Osinski" TO CR-TEACHER-NAME(WS-IDX)
              WHEN 10
                 MOVE "10" TO CR-CLASS-ID(WS-IDX)
                 MOVE "2026-07-14T23:23:45.299Z" TO CR-CREATED-AT(WS-IDX)
                 MOVE "Arthur Lehner" TO CR-CLASS-NAME(WS-IDX)
                 MOVE "https://avatars.githubusercontent.com/u/63302876"
                    TO CR-AVATAR-URL(WS-IDX)
                 MOVE "Ms. Mamie Borer" TO CR-TEACHER-NAME(WS-IDX)
              WHEN 11
                 MOVE "11" TO CR-CLASS-ID(WS-IDX)
                 MOVE "2026-07-14T23:41:35.697Z" TO CR-CREATED-AT(WS-IDX)
                 MOVE "Terry Farrell" TO CR-CLASS-NAME(WS-IDX)
                 MOVE "https://avatars.githubusercontent.com/u/96761365"
                    TO CR-AVATAR-URL(WS-IDX)
                 MOVE "Kirk Ledner" TO CR-TEACHER-NAME(WS-IDX)
              WHEN 12
                 MOVE "12" TO CR-CLASS-ID(WS-IDX)
                 MOVE "2026-07-14T23:14:11.632Z" TO CR-CREATED-AT(WS-IDX)
                 MOVE "Jacquelyn Krajcik" TO CR-CLASS-NAME(WS-IDX)
                 MOVE "https://cdn.jsdelivr.net/gh/faker-js/assets-person-portrait/female/512/17.jpg"
                    TO CR-AVATAR-URL(WS-IDX)
                 MOVE "Terrance O'Connell-Schultz" TO CR-TEACHER-NAME(WS-IDX)
              WHEN 13
                 MOVE "13" TO CR-CLASS-ID(WS-IDX)
                 MOVE "2026-07-14T18:41:48.696Z" TO CR-CREATED-AT(WS-IDX)
                 MOVE "Leslie Streich" TO CR-CLASS-NAME(WS-IDX)
                 MOVE "https://avatars.githubusercontent.com/u/15450227"
                    TO CR-AVATAR-URL(WS-IDX)
                 MOVE "Audrey Sawayn" TO CR-TEACHER-NAME(WS-IDX)
              WHEN 14
                 MOVE "14" TO CR-CLASS-ID(WS-IDX)
                 MOVE "2026-07-14T19:24:41.300Z" TO CR-CREATED-AT(WS-IDX)
                 MOVE "Roberta Gerlach" TO CR-CLASS-NAME(WS-IDX)
                 MOVE "https://cdn.jsdelivr.net/gh/faker-js/assets-person-portrait/female/512/21.jpg"
                    TO CR-AVATAR-URL(WS-IDX)
                 MOVE "Mathew Beier" TO CR-TEACHER-NAME(WS-IDX)
              WHEN 15
                 MOVE "15" TO CR-CLASS-ID(WS-IDX)
                 MOVE "2026-07-14T13:04:19.574Z" TO CR-CREATED-AT(WS-IDX)
                 MOVE "June Rolfson" TO CR-CLASS-NAME(WS-IDX)
                 MOVE "https://avatars.githubusercontent.com/u/48081068"
                    TO CR-AVATAR-URL(WS-IDX)
                 MOVE "Judith Littel" TO CR-TEACHER-NAME(WS-IDX)
              WHEN 16
                 MOVE "16" TO CR-CLASS-ID(WS-IDX)
                 MOVE "2026-07-14T13:38:18.348Z" TO CR-CREATED-AT(WS-IDX)
                 MOVE "Wendy Herzog" TO CR-CLASS-NAME(WS-IDX)
                 MOVE "https://avatars.githubusercontent.com/u/29591312"
                    TO CR-AVATAR-URL(WS-IDX)
                 MOVE "Candice Collins" TO CR-TEACHER-NAME(WS-IDX)
              WHEN 17
                 MOVE "17" TO CR-CLASS-ID(WS-IDX)
                 MOVE "2026-07-14T17:22:14.394Z" TO CR-CREATED-AT(WS-IDX)
                 MOVE "Erma Beatty" TO CR-CLASS-NAME(WS-IDX)
                 MOVE "https://avatars.githubusercontent.com/u/71669231"
                    TO CR-AVATAR-URL(WS-IDX)
                 MOVE "Frederick Grant" TO CR-TEACHER-NAME(WS-IDX)
              WHEN 18
                 MOVE "18" TO CR-CLASS-ID(WS-IDX)
                 MOVE "2026-07-14T05:59:33.053Z" TO CR-CREATED-AT(WS-IDX)
                 MOVE "Ruth Cummerata" TO CR-CLASS-NAME(WS-IDX)
                 MOVE "https://avatars.githubusercontent.com/u/45504537"
                    TO CR-AVATAR-URL(WS-IDX)
                 MOVE "Melba Stiedemann" TO CR-TEACHER-NAME(WS-IDX)
              WHEN 19
                 MOVE "19" TO CR-CLASS-ID(WS-IDX)
                 MOVE "2026-07-14T23:29:52.000Z" TO CR-CREATED-AT(WS-IDX)
                 MOVE "Eula Ankunding" TO CR-CLASS-NAME(WS-IDX)
                 MOVE "https://avatars.githubusercontent.com/u/28405010"
                    TO CR-AVATAR-URL(WS-IDX)
                 MOVE "Dwayne Wiegand II" TO CR-TEACHER-NAME(WS-IDX)
           END-EVALUATE

           MOVE 'Y' TO CR-ACTIVE-FLAG(WS-IDX)
           .

      *=================================================================
      * CRUD Operations
      *=================================================================
       DO-CREATE.
           PERFORM VARYING WS-IDX FROM 1 BY 1
                   UNTIL WS-IDX > WS-MAX-CLASSES
              IF CLASS-DELETED(WS-IDX)
                 MOVE LK-RECORD TO WS-CLASS-ENTRY(WS-IDX)
                 MOVE WS-NEXT-ID TO CR-CLASS-ID(WS-IDX)
                 ADD 1 TO WS-NEXT-ID
                 MOVE 'Y' TO CR-ACTIVE-FLAG(WS-IDX)
                 COMPUTE WS-ENROLLMENT-COUNT(WS-IDX) =
                    FUNCTION NUMVAL(CR-ENROLLMENT-COUNT(WS-IDX))
                 COMPUTE WS-TUITION-FEE(WS-IDX) =
                    FUNCTION NUMVAL(CR-TUITION-FEE(WS-IDX))
                 MOVE WS-CLASS-ENTRY(WS-IDX) TO LK-RECORD
                 MOVE 201 TO LK-STATUS
                 MOVE "Class created" TO LK-MESSAGE
                 GOBACK
              END-IF
           END-PERFORM
           MOVE 500 TO LK-STATUS
           MOVE "Class table full" TO LK-MESSAGE
           .

       DO-READ.
           PERFORM FIND-CLASS
           IF LK-STATUS = 0
              MOVE WS-CLASS-ENTRY(WS-SEARCH-IDX) TO LK-RECORD
              MOVE 200 TO LK-STATUS
              MOVE "Class found" TO LK-MESSAGE
           END-IF
           .

       DO-UPDATE.
           PERFORM FIND-CLASS
           IF LK-STATUS = 0
              MOVE LK-RECORD TO WS-CLASS-ENTRY(WS-SEARCH-IDX)
              MOVE LK-ID TO CR-CLASS-ID(WS-SEARCH-IDX)
              MOVE 'Y' TO CR-ACTIVE-FLAG(WS-SEARCH-IDX)
              COMPUTE WS-ENROLLMENT-COUNT(WS-SEARCH-IDX) =
                 FUNCTION NUMVAL(CR-ENROLLMENT-COUNT(WS-SEARCH-IDX))
              COMPUTE WS-TUITION-FEE(WS-SEARCH-IDX) =
                 FUNCTION NUMVAL(CR-TUITION-FEE(WS-SEARCH-IDX))
              MOVE WS-CLASS-ENTRY(WS-SEARCH-IDX) TO LK-RECORD
              MOVE 200 TO LK-STATUS
              MOVE "Class updated" TO LK-MESSAGE
           END-IF
           .

       DO-DELETE.
           PERFORM FIND-CLASS
           IF LK-STATUS = 0
              SET CLASS-DELETED(WS-SEARCH-IDX) TO TRUE
              MOVE 200 TO LK-STATUS
              MOVE "Class deleted" TO LK-MESSAGE
           END-IF
           .

       DO-LIST.
           MOVE SPACES TO LK-LIST
           MOVE 2 TO WS-POINTER
           STRING "[" DELIMITED BY SIZE
                  INTO LK-LIST
                  WITH POINTER WS-POINTER

           PERFORM VARYING WS-IDX FROM 1 BY 1
                   UNTIL WS-IDX > WS-MAX-CLASSES
              IF CLASS-ACTIVE(WS-IDX)
                 IF WS-POINTER > 2
                    STRING "," DELIMITED BY SIZE
                           INTO LK-LIST
                           WITH POINTER WS-POINTER
                 END-IF
                 CALL "CLASS-TO-JSON" USING WS-CLASS-ENTRY(WS-IDX)
                                            LK-LIST
                                            WS-POINTER
              END-IF
           END-PERFORM

           STRING "]" DELIMITED BY SIZE
                  INTO LK-LIST
                  WITH POINTER WS-POINTER
           MOVE 200 TO LK-STATUS
           MOVE "Class list returned" TO LK-MESSAGE
           .

      *=================================================================
      * Search helper
      *=================================================================
       FIND-CLASS.
           MOVE 404 TO LK-STATUS
           MOVE "Class not found" TO LK-MESSAGE
           PERFORM VARYING WS-SEARCH-IDX FROM 1 BY 1
                   UNTIL WS-SEARCH-IDX > WS-MAX-CLASSES
              IF CLASS-ACTIVE(WS-SEARCH-IDX) AND
                 CR-CLASS-ID(WS-SEARCH-IDX) = LK-ID
                 MOVE 0 TO LK-STATUS
                 MOVE SPACES TO LK-MESSAGE
                 EXIT PERFORM
              END-IF
           END-PERFORM
           .
