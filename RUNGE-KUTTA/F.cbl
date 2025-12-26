       IDENTIFICATION DIVISION.
       PROGRAM-ID. F.
       
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.

       DATA DIVISION.
       LINKAGE SECTION.
       01 LN-X       COMP-1.
       01 LN-Y       COMP-1.
       01 LN-F       COMP-1.

       PROCEDURE DIVISION USING LN-X, LN-Y, LN-F.
       
       COMPUTE LN-F = LN-X + LN-Y.
       GO-BACK.
