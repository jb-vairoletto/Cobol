       IDENTIFICATION DIVISION.                                         00010019
      *                                                        *        00020019
        PROGRAM-ID PGMVAIEB.                                            00030020
      **********************************************************        00040019
      *                                                        *        00050019
      *  OBJETIVO: PRCTICA CODIFICACIìN COBOL                 *        00060019
      *                                                        *        00070019
      *                                                        *        00080019
      **********************************************************        00090019
       ENVIRONMENT DIVISION.                                            00100019
       INPUT-OUTPUT SECTION.                                            00110019
       FILE-CONTROL.                                                    00120019
             SELECT CLIENTES ASSIGN DDCLIEN                             00130021
                    FILE STATUS IS WS-FILE-CLI.                         00140021
                                                                        00210019
       DATA DIVISION.                                                   00220019
       FILE SECTION.                                                    00230019
       FD CLIENTES                                                      00240021
            BLOCK CONTAINS 0 RECORDS                                    00250019
            RECORDING MODE IS F.                                        00260019
                                                                        00270019
       01 REG-CLIENTE PIC X(50).                                        00280021
                                                                        00290019
      **************************************                            00420019
       WORKING-STORAGE SECTION.                                         00430019
      **************************************                            00440019
       77  FILLER        PIC X(26) VALUE '* INICIO WORKING-STORAGE *'.  00450019
                                                                        00460019
      **************************************                            00470019
      * FILE STATUS                                                     00480019
      **************************************                            00490023
                                                                        00500019
       77  WS-FILE-CLI      PIC XX    VALUE SPACES.                     00510021
                                                                        00520021
       77  WS-STATUS-CLI    PIC X.                                      00540021
          88  WS-FIN-CLI             VALUE 'Y'.                         00600021
          88  WS-NO-FIN-CLI          VALUE 'N'.                         00610021
                                                                        00611021
      * TOTALES                                                         00612021
       77  WS-CANT-LEIDOS          PIC 9(3)      VALUE ZEROS.           00620019
       77  WS-CANT-GRAB            PIC 9(3)      VALUE ZEROS.           00630021
       77  WS-CANT-ERRO            PIC 9(3)      VALUE ZEROS.           00640021
                                                                        00650019
      **************************************                            00700019
      * COPY PARA ESTRUCTURA DE DATOS                                   00710019
      **************************************                            00720019
                                                                        00730019
       COPY CPNOVCLI.                                                   00740021
                                                                        00750019
       01  FILLER        PIC X(26) VALUE '* FINAL  WORKING-STORAGE *'.  00760019
                                                                        00770019
      ***************************************************************.  00780019
       PROCEDURE DIVISION.                                              00790019
      **************************************                            00800019
      *                                    *                            00810019
      *  CUERPO PRINCIPAL DEL PROGRAMA     *                            00820019
      *                                    *                            00830019
      **************************************                            00840019
       MAIN-PROGRAM.                                                    00850019
                                                                        00860019
           PERFORM 1000-INICIO   THRU    1000-INICIO-F                  00870019
                                                                        00880019
           PERFORM 2000-PROCESO  THRU    2000-PROCESO-F                 00890019
                   UNTIL WS-FIN-CLI                                     00900021
                                                                        00910019
           PERFORM 3000-FINAL    THRU    3000-FINAL-F                   00920019
           .                                                            00930019
       F-MAIN-PROGRAM. GOBACK.                                          00940019
                                                                        00950019
      **************************************                            00960019
      *                                    *                            00970019
      *  CUERPO INICIO APERTURA ARCHIVOS   *                            00980019
      *                                    *                            00990019
      **************************************                            01000019
       1000-INICIO.                                                     01010019
                                                                        01020019
      *                                                                 01030019
           OPEN INPUT  CLIENTES                                         01040021
                                                                        01050019
           IF WS-FILE-CLI IS NOT EQUAL '00'                             01060021
              DISPLAY '* ERROR EN OPEN CLIENTES= '  WS-FILE-CLI         01070021
              MOVE 9999 TO RETURN-CODE                                  01080019
              SET  WS-FIN-CLI TO TRUE                                   01090021
           ELSE                                                         01100019
              PERFORM 2100-LEER          THRU 2100-LEER-F               01110019
           END-IF                                                       01120019
      *                                                                 01130019
           .                                                            01290019
       1000-INICIO-F. EXIT.                                             01300019
                                                                        01310019
      **************************************                            01320019
      *                                    *                            01330019
      *  CUERPO PRINCIPAL DE PROCESOS      *                            01340019
      *                                    *                            01350019
      **************************************                            01360019
       2000-PROCESO.                                                    01370019
      *                                                                 01380019
           EVALUATE NOV-TIP-DOC                                         01440021
           WHEN 'DU'                                                    01441021
           WHEN 'PA'                                                    01442021
           WHEN 'PE'                                                    01443021
           WHEN 'CI'                                                    01444021
               DISPLAY NOV-TIP-DOC '= ' NOV-NRO-DOC '-> REG VALIDADO OK'01444124
               ADD 1 TO WS-CANT-GRAB                                    01444221
           WHEN OTHER                                                   01447021
               DISPLAY NOV-TIP-DOC '= ' NOV-NRO-DOC '-> REG INVALIDO'   01448024
               ADD 1 TO WS-CANT-ERRO                                    01448121
           END-EVALUATE                                                 01449021
           .                                                            01449121
                                                                        01449421
           PERFORM 2100-LEER           THRU 2100-LEER-F                 01450019
           .                                                            01460019
       2000-PROCESO-F. EXIT.                                            01470019
                                                                        01480019
      **************************************                            01490019
      *  LEER REGISTROS                    *                            01500019
      **************************************                            01510019
       2100-LEER.                                                       01520019
           READ CLIENTES      INTO WS-REG-NOVCLIE                       01530021
                                                                        01540019
           EVALUATE WS-FILE-CLI                                         01550021
             WHEN '00'                                                  01560019
                            ADD 1 TO WS-CANT-LEIDOS                     01570019
                            MOVE REG-CLIENTE TO WS-REG-NOVCLIE          01571021
              WHEN '10'                                                 01580019
                SET WS-FIN-CLI TO TRUE                                  01590023
                                                                        01600019
              WHEN OTHER                                                01610019
              DISPLAY '* ERROR EN LECTURA CLIENTE= ' WS-FILE-CLI        01620021
              MOVE 9999 TO RETURN-CODE                                  01630019
              SET WS-FIN-CLI  TO TRUE                                   01640021
                                                                        01650019
           END-EVALUATE                                                 01660019
           .                                                            01670019
       2100-LEER-F. EXIT.                                               01680019
                                                                        01690019
      **************************************                            02120019
      *                                    *                            02130019
      *  CUERPO FINAL                      *                            02140019
      *                                    *                            02150019
      **************************************                            02160019
       3000-FINAL.                                                      02170019
           IF RETURN-CODE NOT EQUAL 9999                                02180019
            PERFORM  3010-CLOSE-FILES      THRU  3010-CLOSE-FILES-F     02190019
            PERFORM  3020-MOSTRAR-TOTALES  THRU  3020-MOSTRAR-TOTALES-F 02200019
           END-IF                                                       02210019
           .                                                            02220019
       3000-FINAL-F. EXIT.                                              02230019
      **************************************                            02240019
      *   CERRAR ARCHIVOS                  *                            02250019
      **************************************                            02260019
       3010-CLOSE-FILES.                                                02270019
           CLOSE CLIENTES                                               02280021
              IF WS-FILE-CLI IS NOT EQUAL '00'                          02290021
                DISPLAY '* ERROR EN CLOSE SUCURSAL= '                   02300019
                                            WS-FILE-CLI                 02310021
                MOVE 9999 TO RETURN-CODE                                02320019
             END-IF                                                     02330019
                                                                        02340019
           .                                                            02480019
       3010-CLOSE-FILES-F. EXIT.                                        02490019
                                                                        02500019
      **************************************                            02510019
      *  MOSTRAR TOTALES                   *                            02520019
      **************************************                            02530019
       3020-MOSTRAR-TOTALES.                                            02540019
           DISPLAY ' TOTAL DE ENTRADAS LEIDAS '  WS-CANT-LEIDOS         02550019
           DISPLAY ' TOTAL DE VALIDOS         '  WS-CANT-GRAB           02560021
           DISPLAY ' TOTAL DE INVALIDOS       '  WS-CANT-ERRO           02570021
           .                                                            02580019
       3020-MOSTRAR-TOTALES-F. EXIT.                                    02590019
                                                                        02600019
