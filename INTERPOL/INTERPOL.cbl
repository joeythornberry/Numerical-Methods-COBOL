       IDENTIFICATION DIVISION.
       PROGRAM-ID. FLOATER.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
       SELECT Data-File ASSIGN TO "f.dat"
              FILE STATUS IS FILE-CHECK-KEY
              ORGANIZATION IS SEQUENTIAL.

       DATA DIVISION.
       FILE SECTION.
       FD Data-File.
       01 Data-Record.
            05 x	PIC 999V999999.
            05 f	PIC 999V999999.

       WORKING-STORAGE SECTION.

       01 X-EVALUATE-FIXED PIC 99V99.
       01 X-EVALUATE 	COMP-1.

       01 FILE-CHECK-KEY PIC X(2).

       01 RECORD-COUNT	PIC 9(05) VALUE ZERO.
       01 X-STORAGE.
              05 X-RECORD OCCURS 1 TO 100 TIMES
              DEPENDING ON RECORD-COUNT
              COMP-1.

       01 DD-COUNT      PIC 9(05) VALUE ZERO.
       01 DD-STORAGE.
              05 DD-RECORD OCCURS 1 TO 100 TIMES 
              DEPENDING ON DD-COUNT
              COMP-1.

       01 DD-FINDEX 	PIC 9(05).
       01 DD-XINDEX1    PIC 9(05).
       01 DD-XINDEX2    PIC 9(05).
       01 DD-OUTPUT     PIC 9(05).

       01 M 		PIC 9(05).
       01 J      	PIC 9(05).
       01 K      	PIC 9(05).
       01 OUT-OFFSET	PIC 9(05) VALUE 0.
       01 IN-OFFSET	PIC 9(05) VALUE 0.
       01 P-OFFSET	PIC 9(05) VALUE 0.
       01 P		COMP-1 VALUE 0.
       01 X-BUFFER      COMP-1 VALUE 1.

       01 FIXED-RECORD.
              05 FIXEDX 	PIC 999V999999.
              05 FIXEDF	        PIC 999V999999.

       01 end-of-file	PIC X VALUE 'N'.
       01 eof-flag 	PIC X VALUE 'N'.

       01 NEWLINE-UNIX	PIC X VALUE X'0A'.

       PROCEDURE DIVISION.

       ACCEPT X-EVALUATE-FIXED FROM COMMAND-LINE.
       MOVE X-EVALUATE-FIXED TO X-EVALUATE

       OPEN INPUT Data-File.
       IF FILE-CHECK-KEY NOT="00"
              DISPLAY "Non-zero file status: " FILE-CHECK-KEY
       END-IF
       PERFORM READ-LOOP UNTIL eof-flag = 'Y'
       CLOSE Data-File.

       PERFORM M-LOOP VARYING M FROM 1 BY 1 UNTIL M = RECORD-COUNT.

       PERFORM P-LOOP VARYING K FROM 1 BY 1 UNTIL K = RECORD-COUNT + 1.

       DISPLAY "********************"
       DISPLAY "P("X-EVALUATE-FIXED") = " P
       DISPLAY "********************"

       STOP RUN.

       READ-LOOP.
              READ Data-File INTO FIXED-RECORD
                     AT END
                           COMPUTE DD-COUNT = RECORD-COUNT *
                           (RECORD-COUNT + 1) / 2
                           SET eof-flag TO 'Y'
                     NOT AT END
                           IF FIXEDX(1:1)=NEWLINE-UNIX
                                  CONTINUE
                           ELSE
                                  ADD 1 TO RECORD-COUNT
                                  MOVE FIXEDX TO X-RECORD(RECORD-COUNT)
                                  MOVE FIXEDF TO DD-RECORD(RECORD-COUNT)
                           END-IF
              END-READ.

       DD-CALCULATE.
              COMPUTE DD-RECORD(DD-OUTPUT) = (DD-RECORD(DD-FINDEX + 1)
              - DD-RECORD(DD-FINDEX)) / 
              (X-RECORD(DD-XINDEX1) - X-RECORD(DD-XINDEX2)).

       M-LOOP.
              COMPUTE OUT-OFFSET = OUT-OFFSET + RECORD-COUNT - M + 1
              PERFORM J-LOOP VARYING J FROM 1 BY 1
              UNTIL J=RECORD-COUNT - M + 1
              MOVE OUT-OFFSET TO IN-OFFSET.

       J-LOOP.
              COMPUTE DD-OUTPUT = OUT-OFFSET + J
              COMPUTE DD-XINDEX1 = J + M
              COMPUTE DD-XINDEX2 = J
              COMPUTE DD-FINDEX = IN-OFFSET + J
              PERFORM DD-CALCULATE.

       P-LOOP.
              COMPUTE P = P + X-BUFFER * DD-RECORD(P-OFFSET + 1)
              COMPUTE X-BUFFER = 
              X-BUFFER * (X-EVALUATE - X-RECORD(K))
              COMPUTE P-OFFSET = P-OFFSET + RECORD-COUNT - K + 1.
