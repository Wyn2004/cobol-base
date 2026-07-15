       IDENTIFICATION DIVISION.
       PROGRAM-ID. BUSINESS-API.
      *=================================================================
      * COBOL REST API Entry Point
      * Reads CGI environment variables, routes to CRUD operations,
      * and returns an HTTP/JSON response.
      * Compatible with Micro Focus COBOL and GnuCOBOL CGI deployments.
      *=================================================================

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER. IBM-PC.
       OBJECT-COMPUTER. IBM-PC.

       DATA DIVISION.
       WORKING-STORAGE SECTION.
      *--- CGI / HTTP environment variables ----------------------------
       01  WS-ENV-VARS.
           05  WS-REQUEST-METHOD    PIC X(16).
           05  WS-PATH-INFO         PIC X(256).
           05  WS-QUERY-STRING      PIC X(512).
           05  WS-CONTENT-LENGTH    PIC X(16).
           05  WS-CONTENT-TYPE      PIC X(64).

      *--- Parsed request details --------------------------------------
       01  WS-REQUEST.
           05  WS-METHOD            PIC X(8).
           05  WS-PATH              PIC X(256).
           05  WS-BODY              PIC X(4096).
           05  WS-BODY-LEN          PIC 9(8) COMP VALUE 0.
           05  WS-RESOURCE-ID       PIC X(36).

      *--- Response buffer ---------------------------------------------
       01  WS-RESPONSE.
           05  WS-STATUS-LINE       PIC X(64).
           05  WS-CONTENT-HEADER    PIC X(64).
           05  WS-JSON-BODY         PIC X(4096).

       01  WS-FLAGS.
           05  WS-FOUND-FLAG        PIC X VALUE 'N'.
               88  WS-FOUND                   VALUE 'Y'.
               88  WS-NOT-FOUND               VALUE 'N'.
           05  WS-OK-FLAG           PIC X VALUE 'N'.
               88  WS-OK                      VALUE 'Y'.

       PROCEDURE DIVISION.
       MAIN-LOGIC.
      *--- Read CGI environment ----------------------------------------
           ACCEPT WS-REQUEST-METHOD FROM ENVIRONMENT "REQUEST_METHOD"
           ACCEPT WS-PATH-INFO      FROM ENVIRONMENT "PATH_INFO"
           ACCEPT WS-QUERY-STRING   FROM ENVIRONMENT "QUERY_STRING"
           ACCEPT WS-CONTENT-LENGTH FROM ENVIRONMENT "CONTENT_LENGTH"
           ACCEPT WS-CONTENT-TYPE   FROM ENVIRONMENT "CONTENT_TYPE"

           MOVE FUNCTION UPPER-CASE(WS-REQUEST-METHOD) TO WS-METHOD
           MOVE WS-PATH-INFO TO WS-PATH

      *--- Read request body if present --------------------------------
           IF WS-CONTENT-LENGTH NOT = SPACES
              COMPUTE WS-BODY-LEN = FUNCTION NUMVAL(WS-CONTENT-LENGTH)
              IF WS-BODY-LEN > 0
                 CALL "READ-STDIN" USING WS-BODY-LEN WS-BODY
              END-IF
           END-IF

      *--- Extract resource ID from /businesses/{id} -------------------
           CALL "EXTRACT-ID" USING WS-PATH WS-RESOURCE-ID

      *--- Route by HTTP method ----------------------------------------
           EVALUATE WS-METHOD
              WHEN "GET"
                 IF WS-RESOURCE-ID = SPACES OR WS-RESOURCE-ID = LOW-VALUES
                    CALL "CRUD-LIST"   USING WS-JSON-BODY
                    MOVE "HTTP/1.1 200 OK" TO WS-STATUS-LINE
                 ELSE
                    CALL "CRUD-READ"   USING WS-RESOURCE-ID
                                             WS-JSON-BODY
                                             WS-FOUND-FLAG
                    IF WS-FOUND
                       MOVE "HTTP/1.1 200 OK" TO WS-STATUS-LINE
                    ELSE
                       MOVE "{ ""error"": ""Business not found"" }"
                          TO WS-JSON-BODY
                       MOVE "HTTP/1.1 404 Not Found" TO WS-STATUS-LINE
                    END-IF
                 END-IF

              WHEN "POST"
                 CALL "CRUD-CREATE" USING WS-BODY
                                            WS-JSON-BODY
                                            WS-OK-FLAG
                 IF WS-OK
                    MOVE "HTTP/1.1 201 Created" TO WS-STATUS-LINE
                 ELSE
                    MOVE "{ ""error"": ""Create failed"" }" TO WS-JSON-BODY
                    MOVE "HTTP/1.1 400 Bad Request" TO WS-STATUS-LINE
                 END-IF

              WHEN "PUT"
                 IF WS-RESOURCE-ID = SPACES
                    MOVE "{ ""error"": ""ID required"" }" TO WS-JSON-BODY
                    MOVE "HTTP/1.1 400 Bad Request" TO WS-STATUS-LINE
                 ELSE
                    CALL "CRUD-UPDATE" USING WS-RESOURCE-ID
                                               WS-BODY
                                               WS-JSON-BODY
                                               WS-OK-FLAG
                    IF WS-OK
                       MOVE "HTTP/1.1 200 OK" TO WS-STATUS-LINE
                    ELSE
                       MOVE "{ ""error"": ""Update failed"" }"
                          TO WS-JSON-BODY
                       MOVE "HTTP/1.1 400 Bad Request" TO WS-STATUS-LINE
                    END-IF
                 END-IF

              WHEN "DELETE"
                 IF WS-RESOURCE-ID = SPACES
                    MOVE "{ ""error"": ""ID required"" }" TO WS-JSON-BODY
                    MOVE "HTTP/1.1 400 Bad Request" TO WS-STATUS-LINE
                 ELSE
                    CALL "CRUD-DELETE" USING WS-RESOURCE-ID
                                               WS-JSON-BODY
                                               WS-OK-FLAG
                    IF WS-OK
                       MOVE "HTTP/1.1 200 OK" TO WS-STATUS-LINE
                    ELSE
                       MOVE "{ ""error"": ""Delete failed"" }"
                          TO WS-JSON-BODY
                       MOVE "HTTP/1.1 400 Bad Request" TO WS-STATUS-LINE
                    END-IF
                 END-IF

              WHEN OTHER
                 MOVE "{ ""error"": ""Method not allowed"" }"
                    TO WS-JSON-BODY
                 MOVE "HTTP/1.1 405 Method Not Allowed" TO WS-STATUS-LINE
           END-EVALUATE

      *--- Output HTTP response ----------------------------------------
           DISPLAY WS-STATUS-LINE
           DISPLAY "Content-Type: application/json"
           DISPLAY ""
           DISPLAY FUNCTION TRIM(WS-JSON-BODY)

           STOP RUN.
