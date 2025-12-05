       IDENTIFICATION DIVISION.
       PROGRAM-ID. Opgave4. 

       DATA DIVISION. 
       WORKING-STORAGE SECTION. 
       01 CUSTOMER-INFO.
       02 CUSTOMER-ID PIC X(10) VALUE SPACES.
       02 CUSTOMER-NAME.
       03 FIRST-NAME PIC X(20) VALUE SPACES.
       03 LAST-NAME PIC X(20) VALUE SPACES.
       02 ACOUNT-INFO.
       03 ACOUNT-NUMBER PIC X(20) VALUE SPACES.
       03 BALANCE PIC 9(7)V99 VALUE ZEROS.
       03 VALUTA-CODE PIC X(3) VALUE SPACES.

       01 FULL-NAME PIC X(40) VALUE SPACES.
       01 INDEX-VALUE PIC 9(2) value 1.
       01 INDEX-OUTPUT-VALUE PIC 9(2) VALUE 0.
       01 CURRENT-CHAR PIC X(1) VALUE SPACE.
       01 PREVIOUS-CHAR PIC X(1) VALUE SPACE.
       01 CLEANED-FULL-NAME PIC X(40) VALUE SPACES.


       PROCEDURE DIVISION.
           MOVE "AB90459012" TO CUSTOMER-ID OF CUSTOMER-INFO
           MOVE "Knud" TO FIRST-NAME OF CUSTOMER-NAME OF CUSTOMER-INFO
           MOVE "Knudsen" TO LAST-NAME OF CUSTOMER-NAME OF 
           CUSTOMER-INFO
           MOVE "KNUD882244KNUD998877" TO ACOUNT-NUMBER OF ACOUNT-INFO
           OF CUSTOMER-INFO
           MOVE 4090.99 TO BALANCE OF ACOUNT-INFO of CUSTOMER-INFO
           MOVE "DKK" TO VALUTA-CODE OF ACOUNT-INFO OF CUSTOMER-INFO

           display "entire structure of customer ID:"
           display CUSTOMER-INFO

           DISPLAY "Kunde ID: " CUSTOMER-ID
           DISPLAY "Fornavn: " FIRST-NAME
           DISPLAY "Efternavn: " LAST-NAME
           DISPLAY "Konto nummer: " ACOUNT-NUMBER
           DISPLAY "Balance: " BALANCE
           DISPLAY "Valuta kode: " VALUTA-CODE

           STRING FIRST-NAME OF CUSTOMER-NAME OF CUSTOMER-INFO
           DELIMITED BY size
           " " delimited by size
           LAST-NAME OF CUSTOMER-NAME OF CUSTOMER-INFO delimited by size
           into FULL-NAME
           end-string

           display "Fulde navn: " FULL-NAME

           MOVE SPACE TO CLEANED-FULL-NAME
           MOVE 1 TO INDEX-VALUE
           MOVE 0 TO INDEX-OUTPUT-VALUE
           MOVE SPACE TO PREVIOUS-CHAR

           PERFORM VARYING INDEX-VALUE FROM 1 BY 1
           UNTIL INDEX-VALUE > length OF FULL-NAME
           MOVE FULL-NAME(INDEX-VALUE:1) TO CURRENT-CHAR
           IF CURRENT-CHAR NOT = space OR PREVIOUS-CHAR NOT = space
           ADD 1 TO INDEX-OUTPUT-VALUE
           MOVE CURRENT-CHAR TO CLEANED-FULL-NAME(INDEX-OUTPUT-VALUE:1)
           end-if
           MOVE CURRENT-CHAR TO PREVIOUS-CHAR
           end-perform

           display "Renset fulde navn: " CLEANED-FULL-NAME

           display "--------------------------------"
           display "Kunde ID    :" CUSTOMER-ID OF CUSTOMER-INFO
           display "Navn        :" CLEANED-FULL-NAME
           display "Kontonummer :" ACOUNT-NUMBER OF ACOUNT-INFO OF 
           CUSTOMER-INFO
           display "Balance     :" BALANCE OF ACOUNT-INFO OF 
           CUSTOMER-INFO
           display "--------------------------------"

       STOP RUN.