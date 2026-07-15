      *=================================================================
      * COPYBOOK: CLASS-RECORD.CPY
      * Wire-format class record layout for the COM/DLL bridge.
      * All fields are PIC X so VB4 fixed-length strings can map directly.
      * Data is mocked from MockAPI:
      *   https://6a56f2e7b17de7bebbdea6e2.mockapi.io/api/v1/classes
      *
      * Encoding note:
      *   - On z/OS: compile with CODEPAGE(1140) / EBCDIC.
      *   - On Windows: compile with ASCII (default).
      * Internal COMP-3 business fields are kept in CLASS-CRUD-MANAGER
      * and converted when crossing the COM/DLL boundary.
      *=================================================================

       01  CLASS-RECORD.
           05  CR-CLASS-ID          PIC X(4).
           05  CR-CREATED-AT        PIC X(30).
           05  CR-CLASS-NAME        PIC X(40).
           05  CR-AVATAR-URL        PIC X(128).
               88  AVATAR-IS-GITHUB     VALUE "https://avatars.githubusercontent.com/".
           05  CR-TEACHER-NAME      PIC X(40).
      *--- Displayable numeric fields for COM/DLL interoperability ------
           05  CR-ENROLLMENT-COUNT  PIC X(8).
           05  CR-TUITION-FEE       PIC X(12).
      *--- Control flag -------------------------------------------------
           05  CR-ACTIVE-FLAG       PIC X VALUE 'Y'.
               88  CLASS-ACTIVE         VALUE 'Y'.
               88  CLASS-DELETED        VALUE 'N'.
