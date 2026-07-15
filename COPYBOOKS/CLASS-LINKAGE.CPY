      *=================================================================
      * COPYBOOK: CLASS-LINKAGE.CPY
      * Common linkage-section parameters for the Class CRUD COM/DLL
      * entry points. Included by CLASS-COM-SERVER.CBL.
      *=================================================================

       01  LK-OPERATION-CODE       PIC X(8).
           88  OP-CREATE                VALUE 'CREATE  '.
           88  OP-READ                  VALUE 'READ    '.
           88  OP-UPDATE                VALUE 'UPDATE  '.
           88  OP-DELETE                VALUE 'DELETE  '.
           88  OP-LIST                  VALUE 'LIST    '.

       01  LK-CLASS-ID             PIC X(4).

       01  LK-CLASS-DATA.
           COPY CLASS-RECORD REPLACING ==CLASS-RECORD== BY ==LK-CLASS-DATA==.

       01  LK-RETURN-STATUS        PIC 9(4) COMP VALUE 0.
           88  STATUS-OK                VALUE 0.
           88  STATUS-NOT-FOUND         VALUE 404.
           88  STATUS-BAD-REQUEST       VALUE 400.
           88  STATUS-ERROR             VALUE 500.

       01  LK-RETURN-MESSAGE       PIC X(256).

       01  LK-LIST-BUFFER          PIC X(8192).
