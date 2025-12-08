       IDENTIFICATION DIVISION.

       PROGRAM-ID. PGMB2IEB.

      *-----------------------------------------*
      * CORTE DE CONTROL Y USO DE DB2           *
      * CLAVE    SUCUEN                         *
      *-----------------------------------------*

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SPECIAL-NAMES.
           DECIMAL-POINT IS COMMA.
      *---------------------*
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.

      *--------------*
       DATA DIVISION.
      *--------------*
      *-------------*
       FILE SECTION.
      *-------------*

      *------------------------*
       WORKING-STORAGE SECTION.
      *------------------------*
       77  FILLER        PIC X(26) VALUE '* INICIO WORKING-STORAGE *'.
       77  FILLER        PIC X(26) VALUE '* CODIGOS RETORNO FILES  *'.
       77  NOT-FOUND     PIC S9(9) COMP VALUE  +100.
       77  WS-SQLCODE    PIC S9(09) VALUE ZEROS.
       77  WS-SAL-CODE   PIC XX    VALUE SPACES.

       01  WS-FLAG-FIN      PIC X.
           88  WS-SI-PROCESO      VALUE ' '.
           88  WS-FIN-PROCESO     VALUE 'F'.

      *****************************************************
      * LAYOUT DEL REGISTRO DE CUENTAS                    *
      *****************************************************
           EXEC SQL  INCLUDE TBCURCTA   END-EXEC.

      *****************************************************
      * LAYOUT DEL REGISTRO DE CLIENTES                   *
      *****************************************************
           EXEC SQL  INCLUDE TBCURCLI   END-EXEC.

      *****************************************************
      * SQLCA COMMUNICATION AREA CON EL DB2               *
      *****************************************************
           EXEC SQL INCLUDE SQLCA  END-EXEC.

      *****************************************************
      * DECLARACION DE CURSOR CON DB2                     *
      *****************************************************
           EXEC SQL
                  DECLARE ITEM_CURSOR CURSOR
                  FOR
                  SELECT A.TIPCUEN,
                  A.NROCUEN,
                  A.SUCUEN,
                  A.NROCLI,
                  B.NOMAPE,
                  A.SALDO,
                  A.FECSAL
                FROM  KC02803.TBCURCTA A
                     INNER JOIN
                      KC02803.TBCURCLI B
                    ON  A.NROCLI = B.NROCLI
                    WHERE A.SALDO > 0
                    ORDER BY SUCUEN
           END-EXEC.

       01 WS-VARIABLES.
          05 WS-SUCUEN-ANT                 PIC S9(2)V USAGE COMP-3.

       01 CN-CONTADORES.
          05 CN-REG-LEIDOS                 PIC 9(05).
          05 CN-SUC                        PIC 9(05).

       01 CN-SEPARADOR                     PIC X(85) VALUE ALL '-'.
       01 DIS-TAB                          PIC X(8) VALUE SPACES.
       01 DIS-RENGLON-VACIO                PIC X(85) VALUE SPACES.
       01 DIS-CANTIDAD                     PIC ZZZZ9 VALUE ZEROS.

      *-------------------*
       PROCEDURE DIVISION.
      *-------------------*
      *-----------------*
       0000-MAINPROGRAM.
      *-----------------*

           PERFORM 1000-I-INICIO
              THRU 1000-F-INICIO

           PERFORM 2000-I-PROCESO
              THRU 2000-F-PROCESO

           PERFORM 3000-I-FINAL
              THRU 3000-F-FINAL

           EXEC SQL ROLLBACK END-EXEC.

           GOBACK
           .
      *--------------*
       1000-I-INICIO.
      *--------------*

           EXEC SQL
             OPEN ITEM_CURSOR
           END-EXEC.

           IF SQLCODE NOT EQUAL ZEROS
              MOVE SQLCODE   TO WS-SQLCODE
              DISPLAY '* ERROR OPEN CURSOR      = ' WS-SQLCODE
              MOVE 9999 TO RETURN-CODE
              SET  WS-FIN-PROCESO TO TRUE
           END-IF
           .
      *--------------*
       1000-F-INICIO.
      *--------------*
           EXIT.

      *---------------*
       2000-I-PROCESO.
      *---------------*

           PERFORM 2100-FETCH-Y-CHECKSQLCODE THRU
                   2100-F-FETCH-Y-CHECKSQLCODE.

           MOVE 0                                     TO CN-REG-LEIDOS

           PERFORM
             UNTIL WS-FIN-PROCESO

                   MOVE WS-SUCUEN                     TO WS-SUCUEN-ANT
                   MOVE 0                             TO CN-SUC
                   DISPLAY '+---------------------+'
                   DISPLAY '  SUCURSAL '                 WS-SUCUEN-ANT
                   DISPLAY '+---------------------+'

                   PERFORM
                     UNTIL WS-FIN-PROCESO
                        OR WS-SUCUEN  NOT EQUAL WS-SUCUEN-ANT

                           ADD  1                     TO CN-SUC

                           PERFORM 2100-FETCH-Y-CHECKSQLCODE THRU
                                   2100-F-FETCH-Y-CHECKSQLCODE
                   END-PERFORM

                   ADD  CN-SUC                        TO CN-REG-LEIDOS

                   MOVE CN-SUC TO DIS-CANTIDAD
                   DISPLAY DIS-TAB ' CANTIDAD DE CUENTAS ' DIS-CANTIDAD
           END-PERFORM

           DISPLAY CN-SEPARADOR
           DISPLAY DIS-RENGLON-VACIO
           MOVE CN-REG-LEIDOS TO DIS-CANTIDAD
           DISPLAY DIS-TAB DIS-TAB DIS-TAB
                   '+------------------------------+'
           DISPLAY  DIS-TAB DIS-TAB DIS-TAB
                   ' TOTAL GENERAL DE CUENTAS '     DIS-CANTIDAD
           DISPLAY DIS-TAB DIS-TAB DIS-TAB
                   '+------------------------------+'
           .
      *---------------*
       2000-F-PROCESO.
      *---------------*
           EXIT.

      *-------------------------*
       2100-FETCH-Y-CHECKSQLCODE.
      *-------------------------*

           EXEC SQL FETCH ITEM_CURSOR
           INTO :WS-TIPCUEN, :WS-NROCUEN, :WS-SUCUEN, :WS-NROCLI,
                :WT-NOMAPE, :WS-SALDO, :WS-FECSAL
           END-EXEC.

           EVALUATE TRUE
             WHEN SQLCODE EQUAL +100
                SET WS-FIN-PROCESO TO TRUE

             WHEN SQLCODE NOT EQUAL ZEROS
                MOVE SQLCODE TO WS-SQLCODE
                DISPLAY 'ERROR FETCH CURSOR: '   WS-SQLCODE
                SET WS-FIN-PROCESO TO TRUE
           END-EVALUATE.

      *--------------------------*
       2100-F-FETCH-Y-CHECKSQLCODE.
      *--------------------------*
           EXIT.


      *-------------*
       3000-I-FINAL.
      *-------------*
           EXEC SQL
              CLOSE ITEM_CURSOR
           END-EXEC.

           IF SQLCODE NOT EQUAL ZEROS
              MOVE SQLCODE TO WS-SQLCODE
              DISPLAY '* ERROR EN CLOSE CURSOR  = '   WS-SQLCODE
              MOVE 9999 TO RETURN-CODE
           END-IF
           .
      *-------------*
       3000-F-FINAL.
      *-------------*
           EXIT.
