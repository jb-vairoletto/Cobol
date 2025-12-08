      *------------------------*
       IDENTIFICATION DIVISION.
      *------------------------*
       PROGRAM-ID. PGMFBIEB.
      *-----------------------------------------*
      * CORTE DE CONTROL                        *
      * CLAVE 01 TIPO DE CUENTA                 *
      * CLAVE 02 SUCURSAL                       *
      *-----------------------------------------*
      *---------------------*
       ENVIRONMENT DIVISION.
      *---------------------*
       CONFIGURATION SECTION.
       SPECIAL-NAMES.
           DECIMAL-POINT IS COMMA.

       INPUT-OUTPUT SECTION.

       FILE-CONTROL.
           SELECT LISTADO
           ASSIGN      TO DDLISTA
           FILE STATUS IS WS-FS-LISTADO.

      *--------------*
       DATA DIVISION.
      *--------------*

       FILE SECTION.

       FD  LISTADO
           BLOCK CONTAINS  0 RECORDS
           RECORDING MODE IS F.

       01 REG-SALIDA                      PIC X(92).
      *------------------------*
       WORKING-STORAGE SECTION.
      *------------------------*
       77  FILLER        PIC X(26) VALUE '* INICIO WORKING-STORAGE *'.
       77  FILLER        PIC X(26) VALUE '* CODIGOS RETORNO FILES  *'.
       77  NOT-FOUND     PIC S9(9) COMP VALUE  +100.
       77  WS-SQLCODE    PIC S9(09) VALUE ZEROS.
       77  WS-SAL-CODE   PIC XX    VALUE SPACES.

      * FLAG FIN PROCESAMIENTO
       01  WS-FLAG-FIN      PIC X.
           88  WS-SI-PROCESO      VALUE ' '.
           88  WS-FIN-PROCESO     VALUE 'F'.

      * FILE STATUS LISTADO
       01 WS-FS-LISTADO                   PIC X(02).

      *****************************************************
      * LAYOUT DEL REGISTRO DE CUENTAS                    *
      *****************************************************
           EXEC SQL  INCLUDE TBCURCTA   END-EXEC.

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
                  A.SALDO,
                  A.FECSAL
                FROM  KC02803.TBCURCTA A
                    WHERE A.FECSAL < '2025-06-05'
                    ORDER BY TIPCUEN,SUCUEN
           END-EXEC.

      **************************************
      *         LAYOUT LISTADO             *
      *     LARGO REGISTRO = 133 BYTES     *
      **************************************
       01  WS-REG-LISTADO.

           03  FILLER         PIC X(3)        VALUE ' | '.
           03  LIS-TIPCUEN    PIC X(07)       VALUE SPACES.
           03  FILLER         PIC X(08)       VALUE SPACES.
           03  FILLER         PIC X(03)       VALUE ' | '.
           03  LIS-NROCUEN    PIC -ZZZZ9      VALUE ZEROS.
           03  FILLER         PIC X(03)       VALUE SPACES.
           03  FILLER         PIC X(03)       VALUE ' | '.
           03  LIS-SALDO      PIC -$$$.$$9,99 VALUE ZEROS.
           03  FILLER         PIC X(5)        VALUE '   | '.
           03  LIS-NROCLI     PIC -ZZ9        VALUE ZEROS.
           03  FILLER         PIC X(09)       VALUE SPACES.
           03  FILLER         PIC X(03)       VALUE ' | '.

      * CUENTA LINEAS POR PGINA
       77  WS-CUENTA-LINEA         PIC 9(02)    VALUE ZEROS.
       77  WS-CUENTA-PAGINA        PIC 9(02)    VALUE 01.

      * TITULO CON FECHA
       01  WS-TITULO.
           03  WS-DD               PIC Z9       VALUE ZEROS.
           03  FILLER              PIC X        VALUE '-'.
           03  WS-MM               PIC Z9       VALUE ZEROS.
           03  FILLER              PIC X        VALUE '-'.
           03  FILLER              PIC 99       VALUE 20.
           03  WS-AA               PIC 99       VALUE ZEROS.
           03  FILLER              PIC X(10)    VALUE SPACES.
           03  FILLER              PIC X(20)    VALUE
             'DETALLE DE CUENTAS ' .
           03  FILLER              PIC X        VALUE SPACES.
           03  FILLER              PIC X(25)   VALUE
                'PGMFBIEB KC03IEB PAGINA: '.
           03  WS-PAGINA           PIC Z9       VALUE ZEROS.
           03  FILLER              PIC X(2)    VALUE SPACES.

      **************************************
       01  WS-SUBTITULO.

           03  FILLER         PIC X(3)        VALUE ' | '.
           03  FILLER         PIC X(15)      VALUE 'TIPO DE CUENTA'.
           03  FILLER         PIC X(3)       VALUE ' | '.
           03  FILLER         PIC X(9)       VALUE 'NRO CTA'.
           03  FILLER         PIC X(3)       VALUE ' | '.
           03  FILLER         PIC X(13)       VALUE 'SALDO'.
           03  FILLER         PIC X(3)       VALUE ' | '.
           03  FILLER         PIC X(13)       VALUE 'NRO CLIENTE'.
           03  FILLER         PIC X(3)       VALUE ' | '.

      ********     CONTADOR DE LEIDOS Y GRABADOS  *

       01  WS-LEIDOS            PIC 9(05)        VALUE ZEROS.
       01  WS-IMPRESOS          PIC 9(05)        VALUE ZEROS.


      ********     FECHA DE PROCESO ***************
       01  WS-FECHA.
           03  WS-FECHA-AA      PIC 99            VALUE ZEROS.
           03  WS-FECHA-MM      PIC 99            VALUE ZEROS.
           03  WS-FECHA-DD      PIC Z9            VALUE ZEROS.

      * SUBTITULO CLAVE 01
       01  WS-LEYENDA1.
           03  FILLER              PIC X(16) VALUE 'TIPO DE CUENTA '.
           03  FILLER              PIC X(03) VALUE ' : '.
           03  TITULO-TC           PIC X(25) VALUE SPACES.
      * SUBTITULO CLAVE 02
       01  WS-LEYENDA2.
           03  FILLER              PIC X(11) VALUE 'SUCURSAL '.
           03  FILLER              PIC X(03) VALUE ' : '.
           03  TITULO-SU           PIC X(02) VALUE SPACES.

       01 WS-LISTOTAL.
          03 FILLER           PIC X(06) VALUE 'TOTAL '.
          03 WS-DESCRIPCION   PIC X(15) VALUE SPACES.
          03 FILLER           PIC X(23) VALUE ' | CANTIDAD CLIENTES : '.
          03 WS-DIS-CANT      PIC ZZZZ9 VALUE SPACES.
          03 FILLER           PIC X(18) VALUE ' |  SALDO TOTAL : '.
          03 WS-IMP-EDI       PIC -$$$.$$9,99.

      * VARIABLES UTILES DE SALIDA
       01 WS-TAB                      PIC X(15) VALUE SPACES.
       01 WS-RENGLON-VACIO            PIC X(92) VALUE SPACES.
       01 CN-SEPARADOR                PIC X(92) VALUE ALL '='.

      * VARIABLES DE CORTE
       01 WS-VARIABLES.
          05 WS-SUC-ANT                 PIC 9(02).
          05 WS-TIP-ANT                 PIC 9(02).

       01 AC-ACUMULADORES.
          05 AC-SUC-IMP                    PIC S9(06)V9(02).
          05 AC-TIP-IMP                 PIC S9(06)V9(02).
          05 AC-TOT-IMP                    PIC S9(06)V9(02).

       01 CN-CONTADORES.
          05 CN-LEIDOS                     PIC 9(05).
          05 CN-SUC                        PIC 9(05).
          05 CN-TIP                        PIC 9(05).

      *-------------------*
       PROCEDURE DIVISION.
      *-------------------*
       MAIN-PROGRAM.
      *-------------------*

           PERFORM 1000-I-INICIO
              THRU 1000-F-INICIO

           PERFORM 2000-I-PROCESO
              THRU 2000-F-PROCESO

           PERFORM 3000-I-FINAL
              THRU 3000-F-FINAL

           EXEC SQL ROLLBACK END-EXEC.

       F-MAIN-PROGRAM. GOBACK.
      *--------------*
       1000-I-INICIO.
      *--------------*
           ACCEPT WS-FECHA FROM DATE.
           MOVE WS-FECHA-AA TO WS-AA.
           MOVE WS-FECHA-MM TO WS-MM.
           MOVE WS-FECHA-DD TO WS-DD.
           MOVE 99 TO WS-CUENTA-LINEA.

           EXEC SQL
             OPEN ITEM_CURSOR
           END-EXEC.

           IF SQLCODE NOT EQUAL ZEROS
              MOVE SQLCODE   TO WS-SQLCODE
              DISPLAY '* ERROR OPEN CURSOR      = ' WS-SQLCODE
              MOVE 9999 TO RETURN-CODE
              SET  WS-FIN-PROCESO TO TRUE
           END-IF

           OPEN OUTPUT LISTADO.
           IF WS-FS-LISTADO IS NOT EQUAL '00'
              DISPLAY '* ERROR EN OPEN LISTADO   = ' WS-FS-LISTADO
              MOVE 9999 TO RETURN-CODE
              SET  WS-FIN-PROCESO TO TRUE
           END-IF.

           PERFORM 2500-FETCH  THRU F-2500-FETCH

           .
       1000-F-INICIO. EXIT.

      *---------------*
       2000-I-PROCESO.
      *---------------*

           MOVE 0                                     TO CN-LEIDOS
           MOVE 0                                     TO AC-TOT-IMP

           PERFORM
             UNTIL WS-FIN-PROCESO

                   MOVE WS-TIPCUEN                    TO WS-TIP-ANT
                   MOVE 0                             TO AC-TIP-IMP
                   MOVE 0                             TO CN-TIP
                   PERFORM 2750-IMPRIMIR-LEYENDA1 THRU
                                     F-2750-IMPRIMIR-LEYENDA1

                   PERFORM
                     UNTIL WS-FIN-PROCESO
                        OR WS-TIPCUEN NOT =   WS-TIP-ANT

                           MOVE WS-SUCUEN       TO WS-SUC-ANT
                           MOVE 0               TO AC-SUC-IMP
                           MOVE 0               TO CN-SUC
                           PERFORM 2800-IMPRIMIR-LEYENDA2 THRU
                                     F-2800-IMPRIMIR-LEYENDA2

                           PERFORM
                             UNTIL WS-FIN-PROCESO
                                OR WS-SUCUEN   NOT = WS-SUC-ANT
                                OR WS-TIPCUEN  NOT = WS-TIP-ANT

                                   ADD  1              TO CN-SUC
                                   ADD  1              TO CN-LEIDOS
                                   ADD  WS-SALDO       TO AC-SUC-IMP

                                   PERFORM 2550-MOVE-REGLISTADO THRU
                                             F-2550-MOVE-REGLISTADO

                                   PERFORM 2600-GRABAR-SALIDA   THRU
                                             F-2600-GRABAR-SALIDA

                                   PERFORM 2500-FETCH THRU
                                                F-2500-FETCH

                           END-PERFORM

      * PROCESO FINAL DE CORTE INTERIOR
                           ADD  CN-SUC             TO CN-TIP
                           ADD  AC-SUC-IMP         TO AC-TIP-IMP
                           MOVE AC-SUC-IMP         TO WS-IMP-EDI
                           MOVE CN-SUC             TO WS-DIS-CANT

                           MOVE 'SUCURSAL' TO WS-DESCRIPCION
                           PERFORM 2850-IMPRIMIR-TOTALES THRU
                                    F-2850-IMPRIMIR-TOTALES

                   END-PERFORM

                   MOVE AC-TIP-IMP                    TO WS-IMP-EDI
                   MOVE CN-TIP                        TO WS-DIS-CANT

                   MOVE 'TIPO DE CUENTA' TO WS-DESCRIPCION
                   PERFORM 2850-IMPRIMIR-TOTALES THRU
                             F-2850-IMPRIMIR-TOTALES

                   ADD AC-TIP-IMP                     TO AC-TOT-IMP
           END-PERFORM

           MOVE AC-TOT-IMP                            TO WS-IMP-EDI
           MOVE CN-LEIDOS                             TO WS-DIS-CANT

           MOVE 'GENERAL' TO WS-DESCRIPCION
           PERFORM 2850-IMPRIMIR-TOTALES THRU
                     F-2850-IMPRIMIR-TOTALES
           .
       2000-F-PROCESO. EXIT.

      **************************************
      * LECTURA CONSULTA                   *
      **************************************
      *-------------*
       2500-FETCH.
      *-------------*
           EXEC SQL FETCH ITEM_CURSOR
           INTO :WS-TIPCUEN, :WS-NROCUEN, :WS-SUCUEN, :WS-NROCLI,
                :WS-SALDO, :WS-FECSAL
           END-EXEC.

           EVALUATE TRUE
             WHEN SQLCODE EQUAL ZEROS
                ADD 1 TO WS-LEIDOS
             WHEN SQLCODE EQUAL +100
                SET WS-FIN-PROCESO TO TRUE

             WHEN SQLCODE NOT EQUAL ZEROS
                MOVE SQLCODE TO WS-SQLCODE
                DISPLAY 'ERROR FETCH CURSOR: '   WS-SQLCODE
                SET WS-FIN-PROCESO TO TRUE
           END-EVALUATE.

       F-2500-FETCH. EXIT.

      *-------------------*
       2550-MOVE-REGLISTADO.
      *-------------------*

           MOVE WS-TIPCUEN         TO
                 LIS-TIPCUEN
           MOVE  WS-NROCUEN        TO
                 LIS-NROCUEN
           MOVE  WS-NROCLI         TO
                 LIS-NROCLI
           MOVE  WS-SALDO          TO
                 LIS-SALDO

           .

       F-2550-MOVE-REGLISTADO. EXIT.
      ***************************************************
      *PARRAFO PARA GRABAR LA SALIDA ACTUALIZADA
      ***************************************************
      *-------------------*
       2600-GRABAR-SALIDA.
      *-------------------*
           IF WS-CUENTA-LINEA GREATER  15
               PERFORM 2900-IMPRIMIR-TITULOS THRU
                     F-2900-IMPRIMIR-TITULOS
           END-IF

           WRITE REG-SALIDA   FROM WS-REG-LISTADO AFTER 1
           IF WS-FS-LISTADO IS NOT EQUAL '00'
                DISPLAY '* ERROR EN WRITE LISTADO = '
                                            WS-FS-LISTADO
                MOVE 9999 TO RETURN-CODE
                SET WS-FIN-PROCESO TO TRUE
           END-IF

           ADD 1 TO WS-IMPRESOS
           ADD 1 TO WS-CUENTA-LINEA.

       F-2600-GRABAR-SALIDA. EXIT.
      *----------------------*
       2700-ARMOTITULO.
      *----------------------*
           EVALUATE WS-TIPCUEN
                 WHEN '01'
                         MOVE 'CUENTAS CORRIENTES'
                            TO TITULO-TC
                 WHEN '02'
                         MOVE 'CAJA DE AHORROS'
                            TO TITULO-TC
                 WHEN '03'
                         MOVE 'PLAZO FIJO'
                            TO TITULO-TC
                 WHEN OTHER
                         MOVE 'TIPO NO VALIDO'
                            TO TITULO-TC
           END-EVALUATE
           .
       F-2700-ARMOTITULO. EXIT.
      *----------------------*
       2750-IMPRIMIR-LEYENDA1.
      *----------------------*
           IF WS-CUENTA-LINEA GREATER  14
               PERFORM 2900-IMPRIMIR-TITULOS THRU
                     F-2900-IMPRIMIR-TITULOS
           END-IF

           PERFORM 2700-ARMOTITULO THRU
                          F-2700-ARMOTITULO

           WRITE REG-SALIDA     FROM WS-LEYENDA1 AFTER 1

           IF WS-FS-LISTADO IS NOT EQUAL '00'
                DISPLAY '* ERROR EN WRITE LISTADO = '
                                            WS-FS-LISTADO
                MOVE 9999 TO RETURN-CODE
                SET WS-FIN-PROCESO TO TRUE
           END-IF
           ADD 1 TO WS-CUENTA-LINEA
           ADD 1 TO WS-IMPRESOS.

       F-2750-IMPRIMIR-LEYENDA1. EXIT.

       2800-IMPRIMIR-LEYENDA2.

           IF WS-CUENTA-LINEA GREATER  13
               PERFORM 2900-IMPRIMIR-TITULOS THRU
                     F-2900-IMPRIMIR-TITULOS
           END-IF

           MOVE WS-SUC-ANT      TO TITULO-SU
           WRITE REG-SALIDA     FROM WS-LEYENDA2 AFTER 1
           WRITE REG-SALIDA     FROM WS-RENGLON-VACIO AFTER 1
           WRITE REG-SALIDA     FROM WS-SUBTITULO AFTER 1

           IF WS-FS-LISTADO IS NOT EQUAL '00'
                DISPLAY '* ERROR EN WRITE LISTADO = '
                                            WS-FS-LISTADO
                MOVE 9999 TO RETURN-CODE
                SET WS-FIN-PROCESO TO TRUE
           END-IF
           ADD 3 TO WS-CUENTA-LINEA
           ADD 3 TO WS-IMPRESOS.

       F-2800-IMPRIMIR-LEYENDA2. EXIT.

       2850-IMPRIMIR-TOTALES.

               IF WS-CUENTA-LINEA GREATER  13
                   PERFORM 2900-IMPRIMIR-TITULOS THRU
                         F-2900-IMPRIMIR-TITULOS
               END-IF

               WRITE REG-SALIDA     FROM CN-SEPARADOR AFTER 1
               WRITE REG-SALIDA     FROM WS-LISTOTAL AFTER 1
               WRITE REG-SALIDA     FROM WS-RENGLON-VACIO AFTER 1

               IF WS-FS-LISTADO IS NOT EQUAL '00'
                    DISPLAY '* ERROR EN WRITE LISTADO = '
                                                WS-FS-LISTADO
                    MOVE 9999 TO RETURN-CODE
                    SET WS-FIN-PROCESO TO TRUE
               END-IF
               ADD 3 TO WS-CUENTA-LINEA
               ADD 3 TO WS-IMPRESOS.

       F-2850-IMPRIMIR-TOTALES. EXIT.

      *----------------------*
       2900-IMPRIMIR-TITULOS.
      *----------------------*
           MOVE WS-CUENTA-PAGINA      TO WS-PAGINA
           MOVE 2     TO WS-CUENTA-LINEA
           ADD  1     TO WS-CUENTA-PAGINA
           ADD  2     TO WS-IMPRESOS


           WRITE   REG-SALIDA    FROM WS-TITULO   AFTER PAGE
           WRITE   REG-SALIDA    FROM WS-RENGLON-VACIO AFTER 1

           IF WS-FS-LISTADO IS NOT EQUAL '00'
                DISPLAY '* ERROR EN WRITE LISTADO = '
                                            WS-FS-LISTADO
                MOVE 9999 TO RETURN-CODE
                SET WS-FIN-PROCESO TO TRUE
           END-IF.

       F-2900-IMPRIMIR-TITULOS. EXIT.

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

           CLOSE LISTADO
           IF WS-FS-LISTADO IS NOT EQUAL '00'
                DISPLAY '* ERROR EN CLOSE LISTADO = '
                                            WS-FS-LISTADO
                MOVE 9999 TO RETURN-CODE
                SET WS-FIN-PROCESO TO TRUE
           END-IF.

      **************************************
      *   MOSTRAR TOTALES DE CONTROL
      **************************************

           DISPLAY 'LEIDOS:     ' WS-LEIDOS.
           DISPLAY 'LINEAS IMPRESAS (INCLUYE TITULOS) : ' WS-IMPRESOS.

       3000-F-FINAL. EXIT.
