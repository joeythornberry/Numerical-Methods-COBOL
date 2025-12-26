       IDENTIFICATION DIVISION.
       PROGRAM-ID. RUNGE-KUTTA.
       
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
       SELECT OUTPUT-FILE ASSIGN TO "OUTPUT.dat"
              FILE STATUS IS FILE-CHECK-KEY
              ORGANIZATION IS LINE SEQUENTIAL.

       DATA DIVISION.
       FILE SECTION.
       FD OUTPUT-FILE.
       01 OUTPUT-RECORD.
              05 XVAL       PIC 9(5)V9(6).
              05 FILLER     PIC X.
              05 YVAL       PIC 9(5)V9(6).

       WORKING-STORAGE SECTION.
       01 WS-A              PIC 99V99.
       01 WS-B              PIC 99V99.
       01 WS-N              PIC 99999.
       01 WS-Y0             PIC 99V99.
       01 WS-I              PIC 99999.
       01 WS-H              COMP-1.
       
       01 WS-K1             COMP-1.
       01 WS-K2             COMP-1.
       01 WS-K3             COMP-1.
       01 WS-K4             COMP-1.

       01 FILE-CHECK-KEY    PIC X(2). 
       01 WS-FIXEDRECORD.
              05 XFIXED     PIC 9(5)V9(6).
              05 FILLER     PIC X VALUE " ".
              05 YFIXED     PIC 9(5)V9(6).

       01 WS-X              COMP-1.
       01 WS-Y              COMP-1.
       01 WS-YTMP           COMP-1.
       01 WS-F              COMP-1.
       01 FPROG           PIC X VALUE "F".

       PROCEDURE DIVISION.
       OPEN OUTPUT OUTPUT-FILE.
       IF FILE-CHECK-KEY NOT="00"
              DISPLAY "Non-zero file status: " FILE-CHECK-KEY
       END-IF

       ACCEPT WS-A FROM ARGUMENT-VALUE.
       ACCEPT WS-B FROM ARGUMENT-VALUE.
       ACCEPT WS-N FROM ARGUMENT-VALUE.
       ACCEPT WS-Y0 FROM ARGUMENT-VALUE.

       COMPUTE WS-H = (WS-B - WS-A) / WS-N.
       
       MOVE WS-A TO WS-X.
       MOVE WS-Y0 TO WS-Y.
       PERFORM 0001-WRITE-FLOAT.
       
       PERFORM 0010-I-LOOP VARYING WS-I FROM 1 BY 1 UNTIL WS-I > WS-N.
       
       CLOSE OUTPUT-FILE.

       STOP RUN.

       0001-WRITE-FLOAT.
              MOVE WS-X TO XFIXED.
              MOVE WS-Y TO YFIXED.
              WRITE OUTPUT-RECORD FROM WS-FIXEDRECORD.

       0005-CALL-FPROG.
              CALL FPROG USING WS-X, WS-Y, WS-F.

       0010-I-LOOP.
              MOVE WS-Y TO WS-YTMP.
              PERFORM 0005-CALL-FPROG.
              COMPUTE WS-K1 = WS-H * WS-F.

              COMPUTE WS-X = WS-X + (0.5 * WS-H).
              COMPUTE WS-Y = WS-YTMP + (0.5 * WS-K1).

              PERFORM 0005-CALL-FPROG.
              COMPUTE WS-K2 = WS-H * WS-F.

              COMPUTE WS-Y = WS-YTMP + (0.5 * WS-K2).

              PERFORM 0005-CALL-FPROG.
              COMPUTE WS-K3 = WS-H * WS-F.
              
              COMPUTE WS-X = WS-X + (0.5 * WS-H).
              COMPUTE WS-Y = WS-YTMP + WS-K3.

              PERFORM 0005-CALL-FPROG.
              COMPUTE WS-K4 = WS-H * WS-F.

              COMPUTE WS-Y = WS-YTMP + (1/6)*(WS-K1 + 2 * WS-K2
                                          + 2 * WS-K3 + WS-K4).

              PERFORM 0001-WRITE-FLOAT.
