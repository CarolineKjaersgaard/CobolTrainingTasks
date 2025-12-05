       IDENTIFICATION DIVISION.
       PROGRAM-ID. Opgave9.

       environment division.
       input-output SECTION.
       file-control.
           SELECT CUSTOMERS assign TO "Kundeoplysninger.txt"
               organization IS LINE sequential
           SELECT CUSTOMERS-OUT assign TO "KundeoplysningerOut.txt"
               organization is line sequential
           select ACOUNTS assign to "KontoOpl.txt" 
               organization is line sequential
           select ACOUNTS-OUT assign to "KUNDEKONTO.txt"
               organization is line sequential

       DATA DIVISION.
       FILE section.
       FD CUSTOMERS.
           01 CUSTOMER-INFO.
               copy "KUNDER.cpy".
       FD ACOUNTS.
           01 ACOUNTS-INFO.
               COPY "KONTOOPL.cpy".
       fd CUSTOMERS-OUT.
           01 CUSTOMER-ADRESS.
               02 ADRESS-NAME PIC X(100).
       fd ACOUNTS-OUT.
           01 CUSTOMER-ACOUNT.
               02 OUTPUT-TEXT PIC X(100).
       
       WORKING-STORAGE SECTION. 
       01 FULL-NAME PIC X(40) VALUE SPACES.
       01 INDEX-VALUE PIC 9(2) value 1.
       01 INDEX-OUTPUT-VALUE PIC 9(2) VALUE 0.
       01 CURRENT-CHAR PIC X(1) VALUE SPACE.
       01 PREVIOUS-CHAR PIC X(1) VALUE SPACE.
       01 CLEANED-FULL-NAME PIC X(40) VALUE SPACES.
       01 END-OF-FILE pic x value "N".
       01 END-OF-KONTO-FILE PIC X VALUE "N".
       01 ALL-ACOUNT pic X(40) value spaces.
       01 FULL-ADRESS PIC X(40) VALUE SPACES.
       01 CITY-WITH-NUMBER PIC X(20) VALUE SPACES.
       01 FULL-CONTACT-INFO PIC X(70) VALUE SPACES.

       01 ACOUNT-ARRAY OCCURS 20 TIMES.
           COPY "KONTOOPL.cpy". 
       01 ACOUNT-ARRAY-COUNTER PIC 9(2) VALUE 0.
       01 ACOUNT-ARRAY-INDEX PIC 9(2) VALUE 1.

       PROCEDURE DIVISION.
           PERFORM MAKE-ARRAY
           open input CUSTOMERS
           output ACOUNTS-OUT
               perform until END-OF-FILE = "Y"
                       read CUSTOMERS into CUSTOMER-INFO
                   at END
                       move "Y" to END-OF-FILE
                   not at end
                       PERFORM FORMAT-NAME
                       perform FORMAT-ACOUNT
                       PERFORM FORMAT-ADRESS
                       PERFORM FORMAT-CITY
                       PERFORM FORMAT-CONTACT

                       PERFORM READ-WRITE-CUSTOMERS
                       PERFORM READ-WRITE-ACOUNTS

                       MOVE SPACES TO OUTPUT-TEXT
                       WRITE CUSTOMER-ACOUNT
                   end-read
               end-perform
           close CUSTOMERS ACOUNTS-OUT
           STOP RUN.

           MAKE-ARRAY.
               OPEN INPUT ACOUNTS
               MOVE 1 TO ACOUNT-ARRAY-COUNTER
               PERFORM UNTIL END-OF-KONTO-FILE = "Y"
                   READ ACOUNTS
                       AT END
                           MOVE "Y" TO END-OF-KONTO-FILE
                       NOT AT END
                           MOVE ACOUNTS-INFO TO 
                           ACOUNT-ARRAY(ACOUNT-ARRAY-COUNTER)
                           ADD 1 TO ACOUNT-ARRAY-COUNTER
                       end-read
               end-perform
               CLOSE ACOUNTS
               EXIT.

           FORMAT-NAME.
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
               EXIT.

           FORMAT-ACOUNT.
               string ACOUNT-NUMBER OF ACOUNT-INFO OF CUSTOMER-INFO
                   delimited by size
                   " " delimited by size
                   BALANCE OF ACOUNT-INFO OF CUSTOMER-INFO 
                   delimited by size
                   " " delimited by size
                   VALUTA-CODE OF ACOUNT-INFO OF CUSTOMER-INFO 
                   delimited by size
                   INTO ALL-ACOUNT
               END-STRING
               EXIT.

           FORMAT-ADRESS.
               STRING ROAD OF ADRESS OF CUSTOMER-INFO delimited by size
                   " " delimited by size
                   HOUSE-NUMBER OF ADRESS OF CUSTOMER-INFO 
                   delimited by size
                   " " delimited by size
                   FLOOR OF ADRESS OF CUSTOMER-INFO delimited by size
                   " " delimited by size
                   SIDE OF ADRESS OF CUSTOMER-INFO delimited by size
                   INTO FULL-ADRESS
               end-string
               EXIT.

           FORMAT-CITY.
               STRING CITY OF ADRESS OF CUSTOMER-INFO delimited by size
                   " " delimited by size
                   AREA-CODE OF ADRESS OF CUSTOMER-INFO 
                   delimited by size
                   INTO CITY-WITH-NUMBER
               end-string
               EXIT.

           FORMAT-CONTACT.
               STRING PHONE OF CONTACT-INFO OF CUSTOMER-INFO 
                   delimited by size
                   " " delimited by size
                   EMAIL OF CONTACT-INFO OF CUSTOMER-INFO 
                   delimited by size
                   INTO FULL-CONTACT-INFO
               end-string
               EXIT.

           READ-WRITE-CUSTOMERS.
                       move spaces to OUTPUT-TEXT
                       string CUSTOMER-ID OF CUSTOMER-INFO 
                           delimited by size 
                           into OUTPUT-TEXT
                       end-string
                       write CUSTOMER-ACOUNT
                       
                       move spaces to OUTPUT-TEXT
                       string CLEANED-FULL-NAME 
                           delimited by size 
                           into OUTPUT-TEXT
                       end-string
                       write CUSTOMER-ACOUNT

                       MOVE spaces TO OUTPUT-TEXT
                       STRING ALL-ACOUNT 
                           delimited by size 
                           INTO OUTPUT-TEXT
                       end-string
                       WRITE CUSTOMER-ACOUNT

                       MOVE SPACES TO OUTPUT-TEXT
                       STRING FULL-ADRESS delimited by size 
                           INTO OUTPUT-TEXT
                       end-string
                       WRITE CUSTOMER-ACOUNT

                       MOVE spaces TO OUTPUT-TEXT
                       STRING CITY-WITH-NUMBER 
                           delimited by size INTO OUTPUT-TEXT
                       end-string
                       WRITE CUSTOMER-ACOUNT

                       MOVE SPACES TO OUTPUT-TEXT
                       STRING FULL-CONTACT-INFO 
                           delimited by size INTO OUTPUT-TEXT
                       end-string
                       WRITE CUSTOMER-ACOUNT

                       move spaces to OUTPUT-TEXT
                       write CUSTOMER-ACOUNT
                  EXIT.
           
           READ-WRITE-ACOUNTS.
               PERFORM VARYING ACOUNT-ARRAY-INDEX FROM 1 BY 1 UNTIL
                   ACOUNT-ARRAY-INDEX >= ACOUNT-ARRAY-COUNTER
                   IF CUSTOMER-ID OF ACOUNT-ARRAY(ACOUNT-ARRAY-INDEX) =
                       CUSTOMER-ID OF CUSTOMER-INFO
                       MOVE SPACES TO OUTPUT-TEXT  
                       STRING ACOUNT-ID OF 
                           ACOUNT-ARRAY(ACOUNT-ARRAY-INDEX) 
                           delimited by size
                           ACOUNT-TYPE OF 
                           ACOUNT-ARRAY(ACOUNT-ARRAY-INDEX) 
                           delimited by size
                           BALANCE OF ACOUNT-ARRAY(ACOUNT-ARRAY-INDEX)
                           delimited by size
                           VALUTA-KD OF ACOUNT-ARRAY(ACOUNT-ARRAY-INDEX)
                           delimited by size
                           INTO OUTPUT-TEXT
                       end-string
                       WRITE CUSTOMER-ACOUNT
                   end-if
               end-perform
               EXIT.
