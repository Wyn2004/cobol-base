       IDENTIFICATION DIVISION.
       PROGRAM-ID. CLASS-COM-SERVER.
      *=================================================================
      * COM / DLL Bridge Server for VB4 Client
      * Exposes flat C-style entry points that can be wrapped as a COM
      * object by a type library (IClassCRUDServer), or called directly
      * from VB4 via Declare Function.
      *
      * Exported functions:
      *   ClassCRUD_Create   (input/output CLASS-RECORD, status, message)
      *   ClassCRUD_Read     (id, output CLASS-RECORD, status, message)
      *   ClassCRUD_Update   (id, input CLASS-RECORD, status, message)
      *   ClassCRUD_Delete   (id, status, message)
      *   ClassCRUD_List     (output JSON buffer, status, message)
      *
      * Compile as DLL (Micro Focus: /dll, GnuCOBOL: -m/-module).
      *=================================================================

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER. IBM-370.
       OBJECT-COMPUTER. IBM-370.
       SPECIAL-NAMES.
           DECIMAL-POINT IS COMMA.

       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  WS-OPERATION             PIC X(8).
       01  WS-CLASS-ID              PIC X(4) VALUE SPACES.
       01  WS-DUMMY-LIST            PIC X(8192).
       01  WS-DUMMY-RECORD.
           COPY CLASS-RECORD REPLACING ==CLASS-RECORD== BY ==WS-DUMMY-RECORD==.

       LINKAGE SECTION.
       COPY CLASS-LINKAGE.

       PROCEDURE DIVISION.

      *=================================================================
      * DLL export: Create a new class record.
      *=================================================================
       ENTRY "ClassCRUD_Create" USING LK-CLASS-DATA
                                      LK-RETURN-STATUS
                                      LK-RETURN-MESSAGE.

           MOVE "CREATE  " TO WS-OPERATION
           MOVE SPACES TO WS-CLASS-ID
           CALL "CLASS-CRUD-MANAGER" USING WS-OPERATION
                                            WS-CLASS-ID
                                            LK-CLASS-DATA
                                            LK-RETURN-STATUS
                                            LK-RETURN-MESSAGE
                                            WS-DUMMY-LIST
           GOBACK.

      *=================================================================
      * DLL export: Read a class record by ID.
      *=================================================================
       ENTRY "ClassCRUD_Read" USING LK-CLASS-ID
                                    LK-CLASS-DATA
                                    LK-RETURN-STATUS
                                    LK-RETURN-MESSAGE.

           MOVE "READ    " TO WS-OPERATION
           MOVE LK-CLASS-ID TO WS-CLASS-ID
           CALL "CLASS-CRUD-MANAGER" USING WS-OPERATION
                                            WS-CLASS-ID
                                            LK-CLASS-DATA
                                            LK-RETURN-STATUS
                                            LK-RETURN-MESSAGE
                                            WS-DUMMY-LIST
           GOBACK.

      *=================================================================
      * DLL export: Update an existing class record by ID.
      *=================================================================
       ENTRY "ClassCRUD_Update" USING LK-CLASS-ID
                                      LK-CLASS-DATA
                                      LK-RETURN-STATUS
                                      LK-RETURN-MESSAGE.

           MOVE "UPDATE  " TO WS-OPERATION
           MOVE LK-CLASS-ID TO WS-CLASS-ID
           CALL "CLASS-CRUD-MANAGER" USING WS-OPERATION
                                            WS-CLASS-ID
                                            LK-CLASS-DATA
                                            LK-RETURN-STATUS
                                            LK-RETURN-MESSAGE
                                            WS-DUMMY-LIST
           GOBACK.

      *=================================================================
      * DLL export: Delete a class record by ID.
      *=================================================================
       ENTRY "ClassCRUD_Delete" USING LK-CLASS-ID
                                      LK-RETURN-STATUS
                                      LK-RETURN-MESSAGE.

           MOVE "DELETE  " TO WS-OPERATION
           MOVE LK-CLASS-ID TO WS-CLASS-ID
           MOVE SPACES TO WS-DUMMY-RECORD
           CALL "CLASS-CRUD-MANAGER" USING WS-OPERATION
                                            WS-CLASS-ID
                                            WS-DUMMY-RECORD
                                            LK-RETURN-STATUS
                                            LK-RETURN-MESSAGE
                                            WS-DUMMY-LIST
           GOBACK.

      *=================================================================
      * DLL export: List all active class records as JSON.
      *=================================================================
       ENTRY "ClassCRUD_List" USING LK-LIST-BUFFER
                                    LK-RETURN-STATUS
                                    LK-RETURN-MESSAGE.

           MOVE "LIST    " TO WS-OPERATION
           MOVE SPACES TO WS-CLASS-ID
           CALL "CLASS-CRUD-MANAGER" USING WS-OPERATION
                                            WS-CLASS-ID
                                            WS-DUMMY-RECORD
                                            LK-RETURN-STATUS
                                            LK-RETURN-MESSAGE
                                            LK-LIST-BUFFER
           GOBACK.
