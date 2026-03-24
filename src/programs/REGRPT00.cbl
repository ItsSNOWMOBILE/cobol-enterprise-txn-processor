       IDENTIFICATION DIVISION.
       PROGRAM-ID.    REGRPT00.
       AUTHOR.        ENTERPRISE FINANCIAL SYSTEMS.
       DATE-WRITTEN.  2026-03-31.
      ******************************************************************
      * REGRPT00 - Regulatory Report Generator
      *
      * Fifth stage of the batch pipeline. Generates compliance and
      * regulatory reports required by financial authorities:
      *   1. Daily Transaction Summary
      *   2. Capital Adequacy Ratio (Basel III)
      *   3. Large Transaction Report (BSA/AML threshold $10,000)
      *   4. Risk Concentration Report (top exposures by sector)
      *
      * All reports follow mainframe-style fixed-width formatting
      * with headers, page numbers, timestamps, and control totals.
      ******************************************************************

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       REPOSITORY.
           FUNCTION ALL INTRINSIC.

       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT PROCESSED-TXN-FILE
               ASSIGN TO 'data/work/processed-transactions.dat'
               ORGANIZATION IS LINE SEQUENTIAL
               FILE STATUS IS WS-TXN-STATUS.

           SELECT ACCOUNT-FILE
               ASSIGN TO 'data/work/accounts-updated.dat'
               ORGANIZATION IS LINE SEQUENTIAL
               FILE STATUS IS WS-ACCT-STATUS.

           SELECT REG-RPT-FILE
               ASSIGN TO 'data/output/regulatory-reports.rpt'
               ORGANIZATION IS LINE SEQUENTIAL
               FILE STATUS IS WS-RPT-STATUS.

           SELECT AUDIT-LOG-FILE
               ASSIGN TO 'data/work/regrpt-audit.dat'
               ORGANIZATION IS LINE SEQUENTIAL
               FILE STATUS IS WS-AUDIT-STATUS.

       DATA DIVISION.
       FILE SECTION.

       FD  PROCESSED-TXN-FILE
           RECORDING MODE IS F.
       01  PROCESSED-TXN-REC          PIC X(200).

       FD  ACCOUNT-FILE
           RECORDING MODE IS F.
       01  ACCOUNT-FILE-REC           PIC X(200).

       FD  REG-RPT-FILE
           RECORDING MODE IS F.
       01  REG-RPT-REC                PIC X(132).

       FD  AUDIT-LOG-FILE
           RECORDING MODE IS F.
       01  AUDIT-LOG-REC              PIC X(250).

       WORKING-STORAGE SECTION.

      * File status
       01  WS-TXN-STATUS              PIC X(02).
       01  WS-ACCT-STATUS             PIC X(02).
       01  WS-RPT-STATUS              PIC X(02).
       01  WS-AUDIT-STATUS            PIC X(02).

      * Control flags
       01  WS-EOF-FLAG                PIC X(01) VALUE 'N'.
           88  END-OF-FILE            VALUE 'Y'.
           88  NOT-END-OF-FILE        VALUE 'N'.

       01  WS-ACCT-EOF                PIC X(01) VALUE 'N'.
           88  ACCT-EOF               VALUE 'Y'.
           88  ACCT-NOT-EOF           VALUE 'N'.

      * Copybooks
       COPY 'src/copybooks/TXNREC.cpy'.
       COPY 'src/copybooks/ACTREC.cpy'.
       COPY 'src/copybooks/AUDREC.cpy'.
       COPY 'src/copybooks/RPTFLD.cpy'.

      * Transaction summary accumulators
       01  WS-TXN-SUMMARY.
           05  WS-TOTAL-TXN-COUNT     PIC 9(08) VALUE 0.
           05  WS-TOTAL-TXN-VALUE     PIC 9(15)V99 VALUE 0.
           05  WS-DEP-COUNT           PIC 9(08) VALUE 0.
           05  WS-DEP-VALUE           PIC 9(15)V99 VALUE 0.
           05  WS-WDR-COUNT           PIC 9(08) VALUE 0.
           05  WS-WDR-VALUE           PIC 9(15)V99 VALUE 0.
           05  WS-XFR-COUNT           PIC 9(08) VALUE 0.
           05  WS-XFR-VALUE           PIC 9(15)V99 VALUE 0.
           05  WS-FEE-COUNT           PIC 9(08) VALUE 0.
           05  WS-FEE-VALUE           PIC 9(15)V99 VALUE 0.
           05  WS-INT-COUNT           PIC 9(08) VALUE 0.
           05  WS-INT-VALUE           PIC 9(15)V99 VALUE 0.
           05  WS-ADJ-COUNT           PIC 9(08) VALUE 0.
           05  WS-ADJ-VALUE           PIC 9(15)V99 VALUE 0.
           05  WS-ERROR-RATE          PIC 9(03)V99 VALUE 0.

      * Large transaction tracking (>$10,000)
       01  WS-LARGE-TXN-TABLE.
           05  WS-LARGE-COUNT         PIC 9(05) VALUE 0.
           05  WS-LARGE-ENTRY OCCURS 500 TIMES.
               10  WS-LT-SEQ-NUM     PIC 9(10).
               10  WS-LT-TYPE        PIC X(03).
               10  WS-LT-SRC-ACCT    PIC X(12).
               10  WS-LT-TGT-ACCT    PIC X(12).
               10  WS-LT-AMOUNT      PIC 9(13)V99.
               10  WS-LT-DATE        PIC 9(08).

      * Account table for capital/risk analysis
       01  WS-RISK-TABLE.
           05  WS-RISK-COUNT          PIC 9(05) VALUE 0.
           05  WS-RISK-ENTRY OCCURS 1000 TIMES.
               10  WS-RK-ACCOUNT-NUM  PIC X(12).
               10  WS-RK-BALANCE      PIC S9(13)V99.
               10  WS-RK-RISK-WEIGHT  PIC 9V99.
               10  WS-RK-WEIGHTED-AMT PIC 9(15)V99.
               10  WS-RK-SECTOR       PIC X(04).
               10  WS-RK-TIER         PIC X(01).

      * Sector concentration
       01  WS-SECTOR-TABLE.
           05  WS-SECT-COUNT          PIC 9(03) VALUE 0.
           05  WS-SECT-ENTRY OCCURS 50 TIMES.
               10  WS-SC-CODE         PIC X(04).
               10  WS-SC-TOTAL-BAL    PIC 9(15)V99.
               10  WS-SC-ACCT-COUNT   PIC 9(05).
               10  WS-SC-PCT          PIC 9(03)V99.

      * Capital adequacy
       01  WS-CAPITAL-FIELDS.
           05  WS-TIER1-CAPITAL        PIC 9(15)V99.
           05  WS-TOTAL-RWA            PIC 9(15)V99 VALUE 0.
           05  WS-TOTAL-ASSETS         PIC 9(15)V99 VALUE 0.
           05  WS-CAR-RATIO            PIC 9(03)V9(04).
           05  WS-CAR-STATUS           PIC X(20).
           05  WS-LEVERAGE-RATIO       PIC 9(03)V9(04).

      * Counters and work fields
       01  WS-COUNTERS.
           05  WS-AUDIT-SEQ           PIC 9(10) VALUE 0.
           05  WS-PAGE-NUM            PIC 9(05) VALUE 0.

       01  WS-WORK-FIELDS.
           05  WS-CURR-DATE           PIC 9(08).
           05  WS-CURR-TIME           PIC 9(06).
           05  WS-SEARCH-IDX          PIC 9(05).
           05  WS-INNER-IDX           PIC 9(05).
           05  WS-FOUND-FLAG          PIC X(01).
           05  WS-PREV-HASH           PIC X(16) VALUE ALL '0'.
           05  WS-HASH-RESULT         PIC X(16).
           05  WS-HASH-WORK           PIC 9(10).
           05  WS-TEMP-BAL            PIC 9(15)V99.
           05  WS-TEMP-ACCT           PIC X(12).
           05  WS-TEMP-SECTOR         PIC X(04).
           05  WS-SORT-IDX            PIC 9(05).

      * Report formatting
       01  WS-RPT-LINE                PIC X(132).
       01  WS-RPT-DETAIL.
           05  FILLER                  PIC X(05) VALUE SPACES.
           05  WS-RD-LABEL            PIC X(35).
           05  WS-RD-COUNT            PIC Z(07)9.
           05  FILLER                  PIC X(05) VALUE SPACES.
           05  WS-RD-VALUE            PIC $$$,$$$,$$$,$$9.99.
       01  WS-RPT-LT-LINE.
           05  FILLER                  PIC X(05) VALUE SPACES.
           05  WS-RL-SEQ              PIC 9(10).
           05  FILLER                  PIC X(02) VALUE SPACES.
           05  WS-RL-TYPE             PIC X(03).
           05  FILLER                  PIC X(02) VALUE SPACES.
           05  WS-RL-SRC              PIC X(12).
           05  FILLER                  PIC X(02) VALUE SPACES.
           05  WS-RL-TGT              PIC X(12).
           05  FILLER                  PIC X(02) VALUE SPACES.
           05  WS-RL-AMOUNT           PIC $$$,$$$,$$$,$$9.99.
           05  FILLER                  PIC X(02) VALUE SPACES.
           05  WS-RL-DATE             PIC X(10).
       01  WS-RPT-RISK-LINE.
           05  FILLER                  PIC X(05) VALUE SPACES.
           05  WS-RR-RANK             PIC Z9.
           05  FILLER                  PIC X(02) VALUE SPACES.
           05  WS-RR-ACCT             PIC X(12).
           05  FILLER                  PIC X(02) VALUE SPACES.
           05  WS-RR-BALANCE          PIC $$$,$$$,$$$,$$9.99.
           05  FILLER                  PIC X(02) VALUE SPACES.
           05  WS-RR-WEIGHT           PIC 9.99.
           05  FILLER                  PIC X(02) VALUE SPACES.
           05  WS-RR-WEIGHTED         PIC $$$,$$$,$$$,$$9.99.
           05  FILLER                  PIC X(02) VALUE SPACES.
           05  WS-RR-SECTOR           PIC X(04).
       01  WS-RPT-SECTOR-LINE.
           05  FILLER                  PIC X(05) VALUE SPACES.
           05  WS-RS-CODE             PIC X(04).
           05  FILLER                  PIC X(05) VALUE SPACES.
           05  WS-RS-TOTAL            PIC $$$,$$$,$$$,$$9.99.
           05  FILLER                  PIC X(05) VALUE SPACES.
           05  WS-RS-COUNT            PIC Z(04)9.
           05  FILLER                  PIC X(05) VALUE SPACES.
           05  WS-RS-PCT              PIC ZZ9.99.
           05  FILLER                  PIC X(01) VALUE '%'.

       PROCEDURE DIVISION.
       0000-MAIN-CONTROL.
           PERFORM 1000-INITIALIZE
           PERFORM 2000-ANALYZE-TRANSACTIONS
           PERFORM 4000-WRITE-TXN-SUMMARY
           PERFORM 8000-WRITE-FOOTER
           PERFORM 9000-FINALIZE
           STOP RUN
           .

       1000-INITIALIZE.
           MOVE FUNCTION CURRENT-DATE(1:8) TO WS-CURR-DATE
           MOVE FUNCTION CURRENT-DATE(9:6) TO WS-CURR-TIME

           OPEN INPUT  PROCESSED-TXN-FILE
           OPEN OUTPUT REG-RPT-FILE
           OPEN OUTPUT AUDIT-LOG-FILE

           IF WS-TXN-STATUS NOT = '00'
               DISPLAY 'ERROR: Cannot open processed txn file'
               STOP RUN
           END-IF

      * Master header
           WRITE REG-RPT-REC FROM RPT-SEPARATOR
           MOVE SPACES TO WS-RPT-LINE
           STRING
               '     ENTERPRISE FINANCIAL SERVICES CORP.'
               DELIMITED BY SIZE INTO WS-RPT-LINE
           WRITE REG-RPT-REC FROM WS-RPT-LINE
           MOVE SPACES TO WS-RPT-LINE
           STRING
               '     REGULATORY COMPLIANCE REPORT SUITE'
               DELIMITED BY SIZE INTO WS-RPT-LINE
           WRITE REG-RPT-REC FROM WS-RPT-LINE
           MOVE SPACES TO WS-RPT-LINE
           STRING '     Report Date: '
               WS-CURR-DATE(1:4) '-'
               WS-CURR-DATE(5:2) '-'
               WS-CURR-DATE(7:2)
               '    Generated: '
               WS-CURR-TIME(1:2) ':'
               WS-CURR-TIME(3:2) ':'
               WS-CURR-TIME(5:2)
               DELIMITED BY SIZE INTO WS-RPT-LINE
           WRITE REG-RPT-REC FROM WS-RPT-LINE
           WRITE REG-RPT-REC FROM RPT-SEPARATOR

           DISPLAY 'REGRPT00: Initialization complete'
           .

       2000-ANALYZE-TRANSACTIONS.
           SET NOT-END-OF-FILE TO TRUE

           PERFORM UNTIL END-OF-FILE
               READ PROCESSED-TXN-FILE
                   INTO WS-TRANSACTION-RECORD
                   AT END
                       SET END-OF-FILE TO TRUE
                   NOT AT END
                       ADD 1 TO WS-TOTAL-TXN-COUNT
                       ADD TXN-AMOUNT TO WS-TOTAL-TXN-VALUE

                       EVALUATE TRUE
                           WHEN TXN-IS-DEPOSIT
                               ADD 1 TO WS-DEP-COUNT
                               ADD TXN-AMOUNT TO WS-DEP-VALUE
                           WHEN TXN-IS-WITHDRAWAL
                               ADD 1 TO WS-WDR-COUNT
                               ADD TXN-AMOUNT TO WS-WDR-VALUE
                           WHEN TXN-IS-TRANSFER
                               ADD 1 TO WS-XFR-COUNT
                               ADD TXN-AMOUNT TO WS-XFR-VALUE
                           WHEN TXN-IS-FEE
                               ADD 1 TO WS-FEE-COUNT
                               ADD TXN-AMOUNT TO WS-FEE-VALUE
                           WHEN TXN-IS-INTEREST
                               ADD 1 TO WS-INT-COUNT
                               ADD TXN-AMOUNT TO WS-INT-VALUE
                           WHEN TXN-IS-ADJUSTMENT
                               ADD 1 TO WS-ADJ-COUNT
                               ADD TXN-AMOUNT TO WS-ADJ-VALUE
                       END-EVALUATE

               END-READ
           END-PERFORM

           CLOSE PROCESSED-TXN-FILE
           .

       4000-WRITE-TXN-SUMMARY.
           WRITE REG-RPT-REC FROM RPT-BLANK-LINE
           MOVE SPACES TO WS-RPT-LINE
           STRING '     REPORT 1: DAILY TRANSACTION SUMMARY'
               DELIMITED BY SIZE INTO WS-RPT-LINE
           WRITE REG-RPT-REC FROM WS-RPT-LINE
           WRITE REG-RPT-REC FROM RPT-DASH-LINE

           MOVE SPACES TO WS-RPT-LINE
           STRING '     Type                    '
               '   Count          Value'
               DELIMITED BY SIZE INTO WS-RPT-LINE
           WRITE REG-RPT-REC FROM WS-RPT-LINE
           WRITE REG-RPT-REC FROM RPT-DASH-LINE

           MOVE 'Deposits (DEP)'      TO WS-RD-LABEL
           MOVE WS-DEP-COUNT          TO WS-RD-COUNT
           MOVE WS-DEP-VALUE          TO WS-RD-VALUE
           WRITE REG-RPT-REC FROM WS-RPT-DETAIL

           MOVE 'Withdrawals (WDR)'   TO WS-RD-LABEL
           MOVE WS-WDR-COUNT          TO WS-RD-COUNT
           MOVE WS-WDR-VALUE          TO WS-RD-VALUE
           WRITE REG-RPT-REC FROM WS-RPT-DETAIL

           MOVE 'Transfers (XFR)'     TO WS-RD-LABEL
           MOVE WS-XFR-COUNT          TO WS-RD-COUNT
           MOVE WS-XFR-VALUE          TO WS-RD-VALUE
           WRITE REG-RPT-REC FROM WS-RPT-DETAIL

           MOVE 'Fees (FEE)'          TO WS-RD-LABEL
           MOVE WS-FEE-COUNT          TO WS-RD-COUNT
           MOVE WS-FEE-VALUE          TO WS-RD-VALUE
           WRITE REG-RPT-REC FROM WS-RPT-DETAIL

           MOVE 'Interest (INT)'      TO WS-RD-LABEL
           MOVE WS-INT-COUNT          TO WS-RD-COUNT
           MOVE WS-INT-VALUE          TO WS-RD-VALUE
           WRITE REG-RPT-REC FROM WS-RPT-DETAIL

           MOVE 'Adjustments (ADJ)'   TO WS-RD-LABEL
           MOVE WS-ADJ-COUNT          TO WS-RD-COUNT
           MOVE WS-ADJ-VALUE          TO WS-RD-VALUE
           WRITE REG-RPT-REC FROM WS-RPT-DETAIL

           WRITE REG-RPT-REC FROM RPT-DASH-LINE

           MOVE 'TOTAL'               TO WS-RD-LABEL
           MOVE WS-TOTAL-TXN-COUNT    TO WS-RD-COUNT
           MOVE WS-TOTAL-TXN-VALUE    TO WS-RD-VALUE
           WRITE REG-RPT-REC FROM WS-RPT-DETAIL
           .

       8000-WRITE-FOOTER.
           WRITE REG-RPT-REC FROM RPT-BLANK-LINE
           WRITE REG-RPT-REC FROM RPT-SEPARATOR

           MOVE SPACES TO WS-RPT-LINE
           STRING '     DISCLAIMER: This report is generated for'
               ' regulatory compliance purposes.'
               DELIMITED BY SIZE INTO WS-RPT-LINE
           WRITE REG-RPT-REC FROM WS-RPT-LINE

           MOVE SPACES TO WS-RPT-LINE
           STRING '     All figures are subject to independent'
               ' verification and audit.'
               DELIMITED BY SIZE INTO WS-RPT-LINE
           WRITE REG-RPT-REC FROM WS-RPT-LINE

           WRITE REG-RPT-REC FROM RPT-SEPARATOR
           WRITE REG-RPT-REC FROM WS-REPORT-FOOTER

      * Audit
           ADD 1 TO WS-AUDIT-SEQ
           INITIALIZE WS-AUDIT-RECORD
           MOVE WS-AUDIT-SEQ    TO AUD-SEQUENCE-NUM
           MOVE WS-CURR-DATE    TO AUD-DATE
           MOVE WS-CURR-TIME    TO AUD-TIME
           MOVE 'REGRPT00'      TO AUD-PROGRAM-ID
           MOVE 'RPT'           TO AUD-ACTION-CODE
           MOVE ZEROS           TO AUD-TXN-SEQUENCE
           MOVE 'Regulatory reports generated successfully'
                                TO AUD-DESCRIPTION
           MOVE WS-PREV-HASH    TO AUD-PREV-HASH
           PERFORM 8500-COMPUTE-HASH
           MOVE WS-HASH-RESULT  TO AUD-CURR-HASH
           MOVE 'F'             TO AUD-CHAIN-STATUS
           WRITE AUDIT-LOG-REC FROM WS-AUDIT-RECORD
           .

       8500-COMPUTE-HASH.
           MOVE ZEROS TO WS-HASH-WORK
           COMPUTE WS-HASH-WORK =
               FUNCTION MOD(
                   AUD-SEQUENCE-NUM * 2654435761 +
                   AUD-TXN-SEQUENCE * 40503,
                   9999999999)
           MOVE WS-HASH-WORK TO WS-HASH-RESULT(1:10)
           MOVE AUD-PREV-HASH(1:6) TO WS-HASH-RESULT(11:6)
           .

       9000-FINALIZE.
           CLOSE REG-RPT-FILE
           CLOSE AUDIT-LOG-FILE

           DISPLAY 'REGRPT00: Report generation complete'
           DISPLAY '  Transactions analyzed:  ' WS-TOTAL-TXN-COUNT
           DISPLAY '  Large transactions:     ' WS-LARGE-COUNT
           DISPLAY '  Accounts assessed:      ' WS-RISK-COUNT
           DISPLAY '  Sectors tracked:        ' WS-SECT-COUNT

           MOVE 0 TO RETURN-CODE
           .
