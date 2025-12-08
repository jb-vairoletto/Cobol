      *------------------------*
       IDENTIFICATION DIVISION.
      *------------------------*
       PROGRAM-ID. PGMCCIEB.
      *---------------------*
      *-----------------------------------------*
      * CORTE DE CONTROL CLIENTES PATRIMONIO    *
      * CLAVE 01 TIPO DE CLIENTE                *
      *-----------------------------------------*
      *---------------------*
       ENVIRONMENT DIVISION.
      *---------------------*
       CONFIGURATION SECTION.
       SPECIAL-NAMES.
           DECIMAL-POINT IS COMMA.

       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT CLIENTES
           ASSIGN      TO DDENTRA
           FILE STATUS IS SW-FS-CLIENTES.

      *--------------*
       DATA DIVISION.
      *--------------*
      *-------------*
       FILE SECTION.
      *-------------*
       FD  CLIENTES
           BLOCK CONTAINS  0 RECORDS
           RECORDING MODE IS F.

       01 REC-CLIENTES                     PIC X(126).
      *------------------------*
       WORKING-STORAGE SECTION.
      *------------------------*
          COPY CPDATOAB.

      * VARIABLES DE SALIDA
       01 WS-TAB                 PIC X(20) VALUE SPACES.
       01 WS-LEYENDA1            PIC X(18) VALUE 'TIPO DE CLIENTE : '.
       01 WS-LEYENDAT            PIC X(34) VALUE SPACES.
       01 WS-LEYENDAP            PIC X(18) VALUE 'PATRIMONIO EN $ : '.
       01 WS-LEYENDAD            PIC X(18) VALUE 'DEUDA      EN $ : '.
       01 WS-DIS-CANT            PIC ZZZZ9 VALUE SPACES.
       01 WS-RENGLON-VACIO       PIC X(85) VALUE SPACES.
       01 WS-SEPARADOR           PIC X(85) VALUE ALL '-'.

       01 SW-FS-CLIENTES                   PIC X(02).
          88 SW-FS-OK                              VALUE '00'.
          88 SW-FS-EOF                             VALUE '10'.
          88 SW-FS-NOK                             VALUE '01' THRU '09'
                                                         '11' THRU '99'.

       01 WS-VARIABLES.
          05 WS-TIP-CL-ANT                 PIC X(02).
          05 WS-IMP-EDI                    PIC -ZZZ.ZZZ.ZZZ.ZZZ.ZZ9,99.

       01 AC-ACUMULADORES.
          05 AC-PAT-IMP               PIC S9(15)V99 COMP-3 VALUE ZEROS.
          05 AC-DEU-IMP               PIC S9(15)V99 COMP-3 VALUE ZEROS.
          05 AC-TOT-PAT-IMP           PIC S9(15)V99 COMP-3 VALUE ZEROS.
          05 AC-TOT-DEU-IMP           PIC S9(15)V99 COMP-3 VALUE ZEROS.

       01 CN-CONTADORES.
          05 CN-CLI-LEIDOS                 PIC 9(05).
          05 CN-CLI-TIP                    PIC 9(05).

      *-------------------*
       PROCEDURE DIVISION.
      *-------------------*
      *-------------*
       MAIN-PROGRAM.
      *-------------*

           PERFORM 1000-I-INICIO
              THRU 1000-F-INICIO

           PERFORM 2000-I-PROCESO
              THRU 2000-F-PROCESO

           PERFORM 3000-I-FINAL
              THRU 3000-F-FINAL
           .

       F-MAIN-PROGRAM. GOBACK
           .
      *--------------*
       1000-I-INICIO.
      *--------------*
           OPEN INPUT  CLIENTES

           IF NOT SW-FS-OK
              DISPLAY '* ERROR EN OPEN CLIENTES = '      SW-FS-CLIENTES
              MOVE 9999 TO RETURN-CODE
           END-IF
           .
       1000-F-INICIO. EXIT.

      *---------------*
       2000-I-PROCESO.
      *---------------*
           READ CLIENTES                            INTO WS-REG-DATOS

           MOVE 0                                     TO CN-CLI-LEIDOS
           MOVE 0                                     TO AC-TOT-DEU-IMP
           MOVE 0                                     TO AC-TOT-PAT-IMP

           PERFORM
             UNTIL SW-FS-EOF
                OR SW-FS-NOK

                   MOVE WS-DATO-TIP-CL                TO WS-TIP-CL-ANT
                   MOVE 0                             TO CN-CLI-TIP
                   MOVE 0                             TO AC-PAT-IMP
                   MOVE 0                             TO AC-DEU-IMP

                   PERFORM 2200-NOMBRE-TIPO THRU F-2200-NOMBRE-TIPO

                   DISPLAY '+---------------------------+'
                   DISPLAY WS-LEYENDA1                 WS-LEYENDAT
                   DISPLAY '+---------------------------+'

                   PERFORM
                     UNTIL SW-FS-EOF
                        OR SW-FS-NOK
                        OR WS-DATO-TIP-CL NOT = WS-TIP-CL-ANT

                           ADD  1                     TO CN-CLI-TIP
                           ADD  WS-DATO-PATRIM        TO AC-PAT-IMP
                           ADD  WS-DATO-DEUDOR        TO AC-DEU-IMP


                           READ CLIENTES            INTO WS-REG-DATOS

                   END-PERFORM

                   ADD  CN-CLI-TIP                    TO CN-CLI-LEIDOS
                   MOVE AC-PAT-IMP                    TO WS-IMP-EDI
                   DISPLAY WS-SEPARADOR

                   DISPLAY WS-TAB WS-LEYENDAP          WS-IMP-EDI
                   MOVE AC-DEU-IMP                    TO WS-IMP-EDI
                   DISPLAY WS-TAB WS-LEYENDAD          WS-IMP-EDI
                   DISPLAY WS-RENGLON-VACIO

                   MOVE CN-CLI-TIP                    TO WS-DIS-CANT
                   DISPLAY WS-TAB WS-TAB
                           '               REGISTROS LEIDOS '
                           WS-DIS-CANT
                   DISPLAY WS-SEPARADOR

                   ADD AC-PAT-IMP                     TO AC-TOT-PAT-IMP
                   ADD AC-DEU-IMP                     TO AC-TOT-DEU-IMP

           END-PERFORM

           DISPLAY WS-RENGLON-VACIO
           MOVE AC-TOT-PAT-IMP                        TO WS-IMP-EDI
           DISPLAY ' TOTALES GENERALES'
           DISPLAY  WS-TAB WS-LEYENDAP                WS-IMP-EDI
           MOVE AC-TOT-DEU-IMP                        TO WS-IMP-EDI
           DISPLAY  WS-TAB WS-LEYENDAP                WS-IMP-EDI
           DISPLAY WS-RENGLON-VACIO
           MOVE CN-CLI-LEIDOS                         TO WS-DIS-CANT
           DISPLAY WS-TAB ' REGISTROS LEIDOS ' WS-DIS-CANT
           DISPLAY WS-SEPARADOR
           .

       2000-F-PROCESO. EXIT.

       2200-NOMBRE-TIPO.

           EVALUATE WS-TIP-CL-ANT
               WHEN '1A'
                  MOVE 'P.FISICA - RESIDENTE EN EL PAIS' TO WS-LEYENDAT
               WHEN '1B'
                  MOVE 'P.FISICA - NO RESIDENTE        ' TO WS-LEYENDAT
               WHEN '1C'
                  MOVE 'P.JURIDICA - EMPRESA PYME      ' TO WS-LEYENDAT
               WHEN '1D'
                  MOVE 'P.JURIDICA -  EMPRESA UNICORNIO' TO WS-LEYENDAT
               WHEN '1E'
                  MOVE 'P.JURIDICA - EMPRESA MULTINACIONAL'
                                                    TO WS-LEYENDAT
               WHEN OTHER
                  MOVE 'TIPO DE CLIENTE INVALIDO'        TO WS-LEYENDAT

           END-EVALUATE
           .

       F-2200-NOMBRE-TIPO. EXIT.
      *-------------*
       3000-I-FINAL.
      *-------------*
           CLOSE CLIENTES
           IF NOT SW-FS-OK
              DISPLAY '* ERROR EN CLOSE CLIENTES= '      SW-FS-CLIENTES
              MOVE 9999 TO RETURN-CODE
           END-IF
           .

       3000-F-FINAL. EXIT.
