#!/bin/bash
# Build script for the COBOL Class CRUD COM/DLL bridge
# Requires GnuCOBOL (cobc) or Micro Focus COBOL.

set -e

# Ensure COPYBOOKS directory is on the search path
export COB_COPY_DIR="${COB_COPY_DIR:-$(pwd)/COPYBOOKS}"

echo "=== Compiling CLASS-CRUD-MANAGER ==="
cobc -c -Wall CLASS-CRUD-MANAGER.CBL

echo "=== Compiling CLASS-TO-JSON ==="
cobc -c -Wall CLASS-TO-JSON.CBL

echo "=== Building ClassCrud.dll (COM/DLL server) ==="
cobc -m -o ClassCrud.dll \
     CLASS-COM-SERVER.CBL \
     CLASS-CRUD-MANAGER.o \
     CLASS-TO-JSON.o

echo "=== Build complete: ClassCrud.dll ==="
