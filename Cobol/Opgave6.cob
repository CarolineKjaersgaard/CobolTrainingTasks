       IDENTIFICATION DIVISION.
       PROGRAM-ID. Opgave6.

       environment division.
       input-output SECTION.
       file-control.
           SELECT CUSTOMERS assign TO "Kundeoplysninger.txt"
           organization IS LINE sequential

       DATA DIVISION.
       FILE section.
       FD CUSTOMERS.
       01 CUSTOMER-INFO.
       copy "KUNDER.cpy".
       WORKING-STORAGE SECTION. 
       01 FULL-NAME PIC X(40) VALUE SPACES.
       01 INDEX-VALUE PIC 9(2) value 1.
       01 INDEX-OUTPUT-VALUE PIC 9(2) VALUE 0.
       01 CURRENT-CHAR PIC X(1) VALUE SPACE.
       01 PREVIOUS-CHAR PIC X(1) VALUE SPACE.
       01 CLEANED-FULL-NAME PIC X(40) VALUE SPACES.
       01 END-OF-FILE pic x value "N".


       PROCEDURE DIVISION.
           open input CUSTOMERS
           perform until END-OF-FILE = "Y"
           read CUSTOMERS into CUSTOMER-INFO
           at END
           move "Y" to END-OF-FILE
           not at end
           STRING FIRST-NAME OF CUSTOMER-NAME OF CUSTOMER-INFO
                   DELIMITED BY size
                   " " delimited by size
                   LAST-NAME OF CUSTOMER-NAME OF CUSTOMER-INFO 
                   delimited by size
                   into FULL-NAME
               end-string
               MOVE SPACE TO CLEANED-FULL-NAME
               MOVE 1 TO INDEX-VALUE
               MOVE 0 TO INDEX-OUTPUT-VALUE
               MOVE SPACE TO PREVIOUS-CHAR
               PERFORM VARYING INDEX-VALUE FROM 1 BY 1
                   UNTIL INDEX-VALUE > length OF FULL-NAME
                   MOVE FULL-NAME(INDEX-VALUE:1) TO CURRENT-CHAR
                   IF CURRENT-CHAR NOT = space OR 
                   PREVIOUS-CHAR NOT = space
                       ADD 1 TO INDEX-OUTPUT-VALUE
                       MOVE CURRENT-CHAR TO 
                       CLEANED-FULL-NAME(INDEX-OUTPUT-VALUE:1)
                   end-if
                   MOVE CURRENT-CHAR TO PREVIOUS-CHAR
               end-perform
           display "--------------------------------"
           display "Kunde ID    :" CUSTOMER-ID OF CUSTOMER-INFO
           display "Navn        :" CLEANED-FULL-NAME
           display "Kontonummer :" ACOUNT-NUMBER OF ACOUNT-INFO OF 
           CUSTOMER-INFO
           display "Balance     :" BALANCE OF ACOUNT-INFO OF 
           CUSTOMER-INFO
           display "--------------------------------"
           end-read
           end-perform
           close CUSTOMERS
       STOP RUN.