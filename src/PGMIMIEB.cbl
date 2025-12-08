       IDENTIFICATION DIVISION.                                         00010000
      *                                                        *        00020000
        PROGRAM-ID. PGMIMIEB.                                           00030006
      **********************************************************        00040000
      *                                                        *        00050000
      *  PROGRAMA LISTADOR                                     *        00060000
      *                                                        *        00070000
      **********************************************************        00080000
      *      MANTENIMIENTO DE PROGRAMA                         *        00090000
      **********************************************************        00100000
      *  FECHA   *    DETALLE        * COD *                            00110000
      **************************************                            00120000
      *          *                   *     *                            00130000
      *          *                   *     *                            00140000
      **************************************                            00150000
       ENVIRONMENT DIVISION.                                            00160000
       CONFIGURATION SECTION.                                           00170000
       SPECIAL-NAMES.                                                   00180000
           DECIMAL-POINT IS COMMA.                                      00190000
                                                                        00200000
       INPUT-OUTPUT SECTION.                                            00210000
       FILE-CONTROL.                                                    00220000
             SELECT FILE1   ASSIGN DDFILE1                              00230000
                    FILE STATUS IS WS-FIL1-CODE.                        00240000
                                                                        00250000
                                                                        00260000
             SELECT LISTADO   ASSIGN DDLISTA                            00270000
                    FILE STATUS IS WS-FS-LISTADO.                       00280000
                                                                        00290000
       DATA DIVISION.                                                   00300000
       FILE SECTION.                                                    00310000
       FD FILE1                                                         00320000
            BLOCK CONTAINS 0 RECORDS                                    00330000
            RECORDING MODE IS F.                                        00340000
                                                                        00350000
       01 REG-FILE1      PIC X(50).                                     00360001
                                                                        00370000
                                                                        00380000
       FD LISTADO                                                       00390000
            BLOCK CONTAINS 0 RECORDS                                    00400000
            RECORDING MODE IS F.                                        00410000
                                                                        00420000
       01 REG-SALIDA     PIC  X(132).                                   00430000
                                                                        00440000
      **************************************                            00450000
       WORKING-STORAGE SECTION.                                         00460000
      **************************************                            00470000
       77  FILLER        PIC X(26) VALUE '* INICIO WORKING-STORAGE *'.  00480000
       77  FILLER        PIC X(26) VALUE '* CODIGOS RETORNO FILES  *'.  00490000
       77  WS-FIL1-CODE      PIC XX    VALUE ZEROS.                     00500000
       77  WS-FS-LISTADO     PIC XX    VALUE ZEROS.                     00510000
                                                                        00520000
       01  WS-STATUS-FIN    PIC X.                                      00530000
           88  WS-FIN-LECTURA         VALUE 'Y'.                        00540000
           88  WS-NO-FIN-LECTURA      VALUE 'N'.                        00550000
                                                                        00560000
                                                                        00561001
       01 WS-REG-VALIDO     PIC X.                                      00562001
           88 WS-VALIDO               VALUE 'Y'.                        00563001
           88 WS-NO-VALIDO            VALUE 'N'.                        00564001
                                                                        00565001
                                                                        00720000
       COPY CPCLIENS.                                                   00721002
                                                                        00722001
      **************************************                            00730000
      *         LAYOUT LISTADO             *                            00740000
      *     LARGO REGISTRO = 133 BYTES     *                            00750000
      **************************************                            00760000
       01  WS-REG-LISTADO.                                              00770027
           05  WS-TIP-DOC          PIC X(23)    VALUE ZEROS.            00800031
           05  FILLER              PIC X(3)     VALUE ' | '.            00810026
           05  WS-NRO-DOC          PIC ZZZZZZZZZZ9   VALUE ZEROS.       00820012
           05  FILLER              PIC X(3)     VALUE ' | '.            00830026
           05  WS-SUC              PIC ZZZZZZZ9  VALUE ZEROS.           00840012
           05  FILLER              PIC X(3)     VALUE ' | '.            00850026
           05  WS-TIPO             PIC X(18)    VALUE SPACES.           00860020
           05  FILLER              PIC X(3)     VALUE ' | '.            00870026
           05  WS-NRO              PIC 9(03)    VALUE ZEROS.            00880011
           05  FILLER              PIC X(3)     VALUE ' | '.            00890026
           05  WS-IMPORTE          PIC -$.$$$.$$$.$$9,99                00900019
                                                VALUE ZEROS.            00901002
           05  FILLER             PIC X(3)     VALUE ' | '.             00910026
           05  WS-AAAAMMDD.                                             00920018
               10 WS-DIA           PIC 99       VALUE ZEROS.            00921018
               10 FILLER           PIC X        VALUE '/'.              00922026
               10 WS-MES           PIC 99       VALUE ZEROS.            00923018
               10 FILLER           PIC X        VALUE '/'.              00924026
               10 WS-ANIO          PIC 9999     VALUE ZEROS.            00925018
           05  FILLER              PIC X(3)     VALUE ' | '.            00930026
           05  WS-LOCALIDAD        PIC X(15)    VALUE SPACES.           00940011
           05  FILLER              PIC X(3)     VALUE ' | '.            00950026
                                                                        00961010
      * ULTIMA LINEA POR PGINA 40                                      00970025
       77  WS-CUENTA-LINEA         PIC 9(02)    VALUE 41.               00980001
       77  WS-CUENTA-PAGINA        PIC 9(02)    VALUE 01.               00990000
                                                                        01000000
       01  WS-TITULO.                                                   01010000
           05  FILLER              PIC X(35)    VALUE                   01050011
             '       DETALLE DE CUENTAS - FECHA: ' .                    01060009
           05  FILLER              PIC X        VALUE SPACES.           01070011
           05  WS-DD               PIC 99       VALUE ZEROS.            01080011
           05  FILLER              PIC X        VALUE '-'.              01090011
           05  WS-MM               PIC 99       VALUE ZEROS.            01100011
           05  FILLER              PIC X        VALUE '-'.              01110011
           05  FILLER              PIC 99       VALUE 20.               01120011
           05  WS-AA               PIC 99       VALUE ZEROS.            01130011
           05  FILLER              PIC X(4)     VALUE SPACES.           01140011
           05  FILLER              PIC X(15)   VALUE                    01150011
                'NUMERO PAGINA: '.                                      01160000
           05  WS-PAGINA           PIC Z9       VALUE ZEROS.            01170011
           05  FILLER              PIC X(41)    VALUE SPACES.           01180011
                                                                        01190051
       01  WS-SUBTITULO.                                                01190101
           05 FILLER               PIC X(1)  VALUE SPACES.              01190211
           05 TIPO                 PIC X(21) VALUE 'TIPO DOCUMENTO'.    01190364
           05 FILLER               PIC X(2)   VALUE SPACES.             01190511
           05 NRO                  PIC X(14)  VALUE 'NŒ DOCUMENTO'.     01190618
           05 FILLER               PIC X(2)   VALUE SPACES.             01190811
           05 SUCURSAL             PIC X(12)  VALUE 'SUCURSAL'.         01190965
           05 FILLER               PIC X(2)   VALUE SPACES.             01191011
           05 TIPOCUENTA           PIC X(15)  VALUE 'TIPO CUENTA'.      01191165
           05 FILLER               PIC X(2)   VALUE SPACES.             01191211
           05 NROCUENTA            PIC X(15)  VALUE 'NŒ CUENTA'.        01191316
           05 FILLER               PIC X(2)   VALUE SPACES.             01191411
           05 IMPORTE              PIC X(13)  VALUE 'IMPORTE'.          01191523
           05 FILLER               PIC X(2)   VALUE SPACES.             01191611
           05 FECHA                PIC X(9)   VALUE 'FECHA'.            01191721
           05 FILLER               PIC X(2)   VALUE SPACES.             01191811
           05 LOCALIDAD            PIC X(10)  VALUE 'LOCALIDAD'.        01191911
                                                                        01192001
       01  WS-DIS-TOTAL.                                                01192102
           05 WS-TOTAL-TIP-CUE   PIC X(20)  VALUE SPACES.               01192323
           05 WS-LEYENDA         PIC X(15)  VALUE ' => CANTIDAD: '.     01192424
           05 WS-TOTAL-CANT      PIC ZZ9    VALUE ZEROS.                01192523
           05 WS-LEYENDA2        PIC X(20) VALUE ', SUBTOTAL IMPORTE: '.01192624
           05 WS-TOTAL-IMPORTE   PIC -$.$$$.$$$.$$9,99                  01192723
                                                VALUE ZEROS.            01192802
       01  WS-DIS-RENGLON-BLANCO   PIC X(132) VALUE SPACES.             01192956
       01  WS-DIS-LINEA            PIC X(132) VALUE ALL "-".            01193021
       01  WS-REG-INVALIDO.                                             01193102
           05 WS-RNV-TIP-CUE       PIC 99       VALUE ZEROS.            01193255
           05 WS-RNV-TIP-DOC       PIC X(21)    VALUE SPACES.           01193304
           05 WS-RNV-NRO-DOC       PIC ZZZZZZZZZZ9  VALUE ZEROS.        01193415
                                                                        01194001
       01  WS-DIS-FINAL.                                                01195029
           05 WS-LEYENDA-TOTAL     PIC X(24)                            01196029
                                       VALUE 'EL IMPORTE TOTAL ES => '. 01196129
           05 WS-FINAL-IMPORTE   PIC -$.$$$.$$$.$$9,99.                 01197032
      ********     CONTADOR DE LEIDOS Y GRABADOS  *                     01200000
                                                                        01210000
       01  WS-LEIDOS-FILE1      PIC 9(05)        VALUE ZEROS.           01220000
       01  WS-IMPRESOS          PIC 9(05)        VALUE ZEROS.           01230000
                                                                        01240000
                                                                        01250000
      ********     FECHA DE PROCESO ***************                     01260000
       01  WS-FECHA.                                                    01270000
           05  WS-FECHA-AA      PIC 99            VALUE ZEROS.          01280012
           05  WS-FECHA-MM      PIC 99            VALUE ZEROS.          01290012
           05  WS-FECHA-DD      PIC 99            VALUE ZEROS.          01300012
                                                                        01310000
      *******      ACUMULADORES Y CONTROL  ***********                  01311002
                                                                        01311101
       01  WS-TIPO-CUENTA-ANT  PIC 99               VALUE ZEROS.        01312002
       01  WS-TOTAL-TIPO       PIC S9(10)V99 COMP-3 VALUE ZEROS.        01313001
       01  WS-TOTAL-TOTAL      PIC S9(10)V99 COMP-3 VALUE ZEROS.        01314001
       01  WS-CANT-TIPO        PIC 99               VALUE ZEROS.        01314101
                                                                        01314201
                                                                        01315001
       01  FILLER        PIC X(26) VALUE '* FINAL  WORKING-STORAGE *'.  01320000
                                                                        01330000
      ***************************************************************.  01340000
       PROCEDURE DIVISION.                                              01350000
      **************************************                            01360000
      *                                    *                            01370000
      *  CUERPO PRINCIPAL DEL PROGRAMA     *                            01380000
      *                                    *                            01390000
      **************************************                            01400000
       MAIN-PROGRAM.                                                    01410000
                                                                        01420000
           PERFORM 1000-INICIO  THRU   F-1000-INICIO.                   01430000
                                                                        01440000
           PERFORM 2000-PROCESO  THRU  F-2000-PROCESO                   01450000
                   UNTIL WS-FIN-LECTURA.                                01460000
                                                                        01470000
           PERFORM 9999-FINAL    THRU  F-9999-FINAL.                    01480000
                                                                        01490000
       F-MAIN-PROGRAM. GOBACK.                                          01500000
                                                                        01510000
      **************************************                            01520000
      *                                    *                            01530000
      *  CUERPO INICIO APERTURA ARCHIVOS   *                            01540000
      *                                    *                            01550000
      **************************************                            01560000
       1000-INICIO.                                                     01570000
           ACCEPT WS-FECHA FROM DATE.                                   01580000
           MOVE WS-FECHA-AA TO WS-AA.                                   01590000
           MOVE WS-FECHA-MM TO WS-MM.                                   01600000
           MOVE WS-FECHA-DD TO WS-DD.                                   01610000
                                                                        01630000
                                                                        01640000
           SET WS-NO-FIN-LECTURA TO TRUE.                               01650000
                                                                        01660000
           OPEN INPUT  FILE1.                                           01670000
           IF WS-FIL1-CODE IS NOT EQUAL '00'                            01680000
              DISPLAY '* ERROR EN OPEN FILE1   = ' WS-FIL1-CODE         01690000
              MOVE 9999 TO RETURN-CODE                                  01700000
              SET  WS-FIN-LECTURA TO TRUE                               01710000
           END-IF.                                                      01720000
                                                                        01730000
           OPEN OUTPUT LISTADO.                                         01740000
           IF WS-FS-LISTADO IS NOT EQUAL '00'                           01750000
              DISPLAY '* ERROR EN OPEN LISTADO   = ' WS-FS-LISTADO      01760000
              MOVE 9999 TO RETURN-CODE                                  01770000
              SET  WS-FIN-LECTURA TO TRUE                               01780000
           END-IF.                                                      01790000
                                                                        01800000
           PERFORM 3000-LEER-FILE1  THRU F-3000-LEER-FILE1.             01810033
           MOVE CLIS-TIPO TO WS-TIPO-CUENTA-ANT.                        01820033
                                                                        01821001
       F-1000-INICIO.   EXIT.                                           01830000
                                                                        01840000
      **************************************                            01850000
      *                                    *                            01860000
      *  CUERPO PRINCIPAL DE PROCESOS      *                            01870000
      *                                    *                            01880000
      **************************************                            01890000
       2000-PROCESO.                                                    01900000
           PERFORM 3100-VALIDAR-TIPO                                    01900138
                        THRU F-3100-VALIDAR-TIPO.                       01900244
           IF WS-REG-VALIDO = 'N'                                       01900338
                PERFORM  2400-MOSTRAR-NOVALIDO                          01900438
                       THRU F-2400-MOSTRAR-NOVALIDO                     01900538
                IF WS-CANT-TIPO > 0                                     01900638
                                                                        01900750
                        PERFORM 2200-CORTE THRU F-2200-CORTE            01900838
                END-IF                                                  01900938
           ELSE                                                         01901038
                IF CLIS-TIPO = WS-TIPO-CUENTA-ANT                       01902038
                          PERFORM  6000-GRABAR-SALIDA                   01903038
                                            THRU F-6000-GRABAR-SALIDA   02112038
                          ADD CLIS-IMPORTE TO WS-TOTAL-TIPO             02112538
                          ADD 1 TO WS-CANT-TIPO                         02112638
                ELSE                                                    02119438
                       PERFORM 2200-CORTE THRU F-2200-CORTE             02119738
                       PERFORM 6500-IMPRIMIR-TITULOS                    02119842
                                THRU F-6500-IMPRIMIR-TITULOS            02119944
                       PERFORM  6000-GRABAR-SALIDA                      02120054
                                        THRU F-6000-GRABAR-SALIDA       02120154
                END-IF                                                  02120239
           END-IF.                                                      02120339
           PERFORM 3000-LEER-FILE1  THRU F-3000-LEER-FILE1.             02121036
                                                                        02130036
       F-2000-PROCESO. EXIT.                                            02140000
                                                                        02150000
      **************************************                            02150101
      * CORTE DE CONTROL POR TIPO DE CUENTA*                            02150201
      **************************************                            02150301
                                                                        02150401
       2200-CORTE.                                                      02152005
      * 01: CUENTAS CORRIENTES, 02: CAJA DE AHORROS; 03: PLAZO FIJO     02153009
                                                                        02154027
           MOVE WS-TIPO-CUENTA-ANT TO WS-TOTAL-TIP-CUE.                 02154527
           EVALUATE WS-TIPO-CUENTA-ANT                                  02154609
                WHEN '01'                                               02154709
                    MOVE 'CUENTAS CORRIENTES' TO WS-TOTAL-TIP-CUE       02154809
                WHEN '02'                                               02154909
                    MOVE 'CAJA DE AHORROS' TO WS-TOTAL-TIP-CUE          02155009
                WHEN '03'                                               02155109
                    MOVE 'PLAZO FIJO' TO WS-TOTAL-TIP-CUE               02155209
           END-EVALUATE.                                                02155309
           MOVE WS-CANT-TIPO         TO WS-TOTAL-CANT.                  02155401
           MOVE WS-TOTAL-TIPO        TO WS-TOTAL-IMPORTE.               02155501
                                                                        02155648
                                                                        02155748
           WRITE REG-SALIDA FROM WS-DIS-LINEA.                          02155801
           WRITE REG-SALIDA FROM WS-DIS-TOTAL.                          02155901
           WRITE REG-SALIDA FROM WS-DIS-LINEA.                          02156022
                                                                        02156142
                                                                        02156242
           MOVE CLIS-TIPO TO WS-TIPO-CUENTA-ANT.                        02157003
           MOVE 0 TO WS-CANT-TIPO.                                      02157133
           ADD WS-TOTAL-TIPO TO WS-TOTAL-TOTAL.                         02157243
           MOVE 0 TO WS-TOTAL-TIPO.                                     02157343
           IF WS-REG-VALIDO = 'Y'                                       02157438
                ADD 1 TO WS-CANT-TIPO                                   02157538
                MOVE CLIS-IMPORTE TO WS-TOTAL-TIPO                      02157646
           END-IF.                                                      02157746
       F-2200-CORTE. EXIT.                                              02158101
                                                                        02158201
      *************************************                             02158301
      * MUESTRO REGISTRO N0 VALIDO        *                             02158401
      *************************************                             02158501
                                                                        02158601
       2400-MOSTRAR-NOVALIDO.                                           02159002
                                                                        02160001
            EVALUATE CLIS-TIP-DOC                                       02160108
                 WHEN 'DU'                                              02160207
                    MOVE 'DOCUMENTO UNICO'                              02160307
                                      TO WS-RNV-TIP-DOC                 02160407
                                                                        02160507
                 WHEN 'PA'                                              02160607
                    MOVE 'PASAPORTE ARGENTINO'                          02160707
                                      TO WS-RNV-TIP-DOC                 02160807
                                                                        02160907
                 WHEN 'PE'                                              02161007
                    MOVE 'PASAPORTE EXTRANJERO'                         02161107
                                      TO WS-RNV-TIP-DOC                 02161207
                                                                        02161307
            END-EVALUATE                                                02161401
            MOVE CLIS-NRO-DOC TO WS-RNV-NRO-DOC                         02161545
            MOVE CLIS-TIPO    TO WS-RNV-TIP-CUE                         02161655
            DISPLAY 'TIPO CUENTA INVALIDO [ ' WS-RNV-TIP-CUE            02161755
                ' ] DE DOCUMENTO => ' WS-RNV-TIP-DOC ':' WS-RNV-NRO-DOC.02161858
            DISPLAY WS-DIS-LINEA.                                       02161901
                                                                        02162001
       F-2400-MOSTRAR-NOVALIDO. EXIT.                                   02162101
      **************************************                            02163000
      * LECTURA FILE1                      *                            02170000
      **************************************                            02180000
       3000-LEER-FILE1.                                                 02190000
                                                                        02200000
           READ FILE1   INTO REG-CLIENTES.                              02210005
                                                                        02220000
           EVALUATE WS-FIL1-CODE                                        02230000
              WHEN '00'                                                 02240001
                         ADD 1 TO WS-LEIDOS-FILE1                       02250000
                                                                        02256038
              WHEN '10'                                                 02260000
              SET WS-FIN-LECTURA TO TRUE                                02270000
                                                                        02271032
              IF WS-VALIDO                                              02272052
                   PERFORM 2200-CORTE                                   02273051
                               THRU F-2200-CORTE                        02274032
              END-IF                                                    02275051
              PERFORM 7000-IMPRIMIR-TOTAL                               02280029
                          THRU F-7000-IMPRIMIR-TOTAL                    02290029
           WHEN OTHER                                                   02300000
              DISPLAY '* ERROR EN LECTURA FILE1   = ' WS-FIL1-CODE      02310000
              MOVE 9999 TO RETURN-CODE                                  02320000
              SET WS-FIN-LECTURA  TO TRUE                               02330000
                                                                        02340000
           END-EVALUATE.                                                02350000
                                                                        02360000
       F-3000-LEER-FILE1. EXIT.                                         02370000
                                                                        02380000
       3100-VALIDAR-TIPO.                                               02381001
                                                                        02382001
           SET WS-VALIDO TO TRUE                                        02382135
           IF CLIS-TIPO > 3                                             02383035
              MOVE 'N' TO WS-REG-VALIDO                                 02384001
           END-IF.                                                      02385001
                                                                        02385101
      ******* VALIDACION OPCIONAL                                       02386001
      *    IF CLIS-AAAAMMDD EQUALS 0                                    02387001
      *       MOVE 'N' TO WS-REG-VALIDO                                 02388001
      *    END-IF                                                       02389001
      ***************************                                       02389101
       F-3100-VALIDAR-TIPO. EXIT.                                       02389201
                                                                        02389301
       3200-BLANQUEO-REG-LISTADO.                                       02389460
           MOVE ZEROS  TO WS-TIP-DOC.                                   02389561
           MOVE ZEROS  TO WS-NRO-DOC.                                   02389761
           MOVE ZEROS  TO WS-SUC.                                       02389962
           MOVE ZEROS  TO WS-TIPO.                                      02390161
           MOVE ZEROS  TO WS-NRO.                                       02390360
           MOVE ZEROS  TO WS-IMPORTE.                                   02390561
                                                                        02390660
           MOVE ZEROS  TO WS-DIA.                                       02390961
           MOVE ZEROS  TO WS-MES.                                       02391161
           MOVE ZEROS  TO WS-ANIO.                                      02391361
           MOVE ZEROS  TO WS-LOCALIDAD.                                 02391560
                                                                        02391660
       F-3200-BLANQUEO-REG-LISTADO. EXIT.                               02391760
      ***************************************************               02392000
      *PARRAFO PARA GRABAR LA SALIDA ACTUALIZADA                        02400000
      ***************************************************               02410000
                                                                        02420000
       6000-GRABAR-SALIDA.                                              02430000
                                                                        02431001
           PERFORM 3200-BLANQUEO-REG-LISTADO                            02432060
                                THRU F-3200-BLANQUEO-REG-LISTADO.       02432160
           EVALUATE CLIS-TIP-DOC                                        02433008
               WHEN 'DU'                                                02436007
                  MOVE 'DOCUMENTO UNICO' TO WS-TIP-DOC                  02436107
               WHEN 'PA'                                                02438007
                  MOVE 'PASAPORTE ARGENTINO' TO WS-TIP-DOC              02439007
               WHEN 'PE'                                                02439107
                   MOVE 'PASAPORTE EXTRANJERO' TO WS-TIP-DOC            02439207
           END-EVALUATE                                                 02439301
                                                                        02439401
           MOVE CLIS-NRO-DOC     TO                                     02439501
                 WS-NRO-DOC                                             02439601
           MOVE  CLIS-SUC        TO                                     02439701
                 WS-SUC                                                 02439801
           EVALUATE CLIS-TIPO                                           02440114
                WHEN '01'                                               02440214
                    MOVE 'CUENTA CORRIENTE' TO WS-TIPO                  02440359
                WHEN '02'                                               02440414
                    MOVE 'CAJA DE AHORRO' TO WS-TIPO                    02440559
                WHEN '03'                                               02440614
                    MOVE 'PLAZO FIJO' TO WS-TIPO                        02440714
           END-EVALUATE.                                                02440814
           MOVE  CLIS-NRO        TO                                     02440901
                 WS-NRO                                                 02441001
           MOVE  CLIS-IMPORTE    TO                                     02441101
                 WS-IMPORTE                                             02441201
           MOVE CLIS-AAAAMMDD(7:2) TO WS-DIA                            02441518
           MOVE CLIS-AAAAMMDD(5:2) TO WS-MES                            02441618
           MOVE CLIS-AAAAMMDD(1:4) TO WS-ANIO                           02441718
           MOVE  CLIS-LOCALIDAD  TO                                     02441801
                 WS-LOCALIDAD                                           02441901
                                                                        02442000
           IF WS-CUENTA-LINEA GREATER 40                                02450001
               PERFORM 6500-IMPRIMIR-TITULOS THRU                       02460000
                     F-6500-IMPRIMIR-TITULOS                            02470000
           END-IF.                                                      02480000
                                                                        02490000
           WRITE REG-SALIDA   FROM WS-REG-LISTADO AFTER 1               02491001
            IF WS-FS-LISTADO IS NOT EQUAL '00'                          02492001
              DISPLAY '* ERROR EN WRITE LISTADO = '                     02493001
                                          WS-FS-LISTADO                 02494001
              MOVE 9999 TO RETURN-CODE                                  02495001
              SET WS-FIN-LECTURA TO TRUE                                02496001
           END-IF                                                       02497001
                                                                        02498001
           ADD 1 TO WS-IMPRESOS                                         02499001
           ADD 1 TO WS-CUENTA-LINEA.                                    02499103
                                                                        02600000
       F-6000-GRABAR-SALIDA. EXIT.                                      02610000
                                                                        02620000
       6500-IMPRIMIR-TITULOS.                                           02630000
           MOVE WS-CUENTA-PAGINA      TO WS-PAGINA.                     02640000
           MOVE 1     TO WS-CUENTA-LINEA.                               02650000
           ADD  1     TO WS-CUENTA-PAGINA.                              02660000
           WRITE   REG-SALIDA    FROM WS-TITULO   AFTER PAGE.           02680000
           WRITE   REG-SALIDA    FROM WS-DIS-RENGLON-BLANCO AFTER 1.    02681057
           WRITE   REG-SALIDA    FROM WS-SUBTITULO AFTER 1.             02690001
           WRITE   REG-SALIDA    FROM WS-DIS-LINEA AFTER 1.             02691001
           IF WS-FS-LISTADO IS NOT EQUAL '00'                           02700001
                DISPLAY '* ERROR EN WRITE LISTADO = '                   02710000
                                            WS-FS-LISTADO               02720000
                MOVE 9999 TO RETURN-CODE                                02730000
                SET WS-FIN-LECTURA TO TRUE                              02740000
           END-IF.                                                      02750001
                                                                        02760000
       F-6500-IMPRIMIR-TITULOS. EXIT.                                   02770000
                                                                        02780000
       7000-IMPRIMIR-TOTAL.                                             02781029
           MOVE WS-TOTAL-TOTAL TO WS-FINAL-IMPORTE.                     02781140
           WRITE REG-SALIDA FROM WS-DIS-RENGLON-BLANCO.                 02782057
           WRITE REG-SALIDA FROM WS-DIS-LINEA.                          02783029
           WRITE REG-SALIDA FROM WS-DIS-FINAL.                          02784029
       F-7000-IMPRIMIR-TOTAL. EXIT.                                     02785029
      **************************************                            02790000
      *                                    *                            02800000
      *  CUERPO FINAL CIERRE DE FILES      *                            02810000
      *                                    *                            02820000
      **************************************                            02830000
       9999-FINAL.                                                      02840000
                                                                        02850000
           CLOSE FILE1.                                                 02860000
              IF WS-FIL1-CODE IS NOT EQUAL '00'                         02870000
                DISPLAY '* ERROR EN CLOSE FILE1   = '                   02880000
                                            WS-FIL1-CODE                02890000
                MOVE 9999 TO RETURN-CODE                                02900000
                SET WS-FIN-LECTURA TO TRUE                              02910000
             END-IF.                                                    02920000
                                                                        02930000
           CLOSE LISTADO                                                02940000
              IF WS-FS-LISTADO IS NOT EQUAL '00'                        02950000
                DISPLAY '* ERROR EN CLOSE LISTADO = '                   02960000
                                            WS-FS-LISTADO               02970000
                MOVE 9999 TO RETURN-CODE                                02980000
                SET WS-FIN-LECTURA TO TRUE                              02990000
             END-IF.                                                    03000000
                                                                        03010000
      **************************************                            03020000
      *   MOSTRAR TOTALES DE CONTROL                                    03030000
      **************************************                            03040000
                                                                        03050000
           DISPLAY 'LEIDOS:     ' WS-LEIDOS-FILE1.                      03060000
           DISPLAY 'IMPRESOS:   ' WS-IMPRESOS.                          03070000
                                                                        03080000
       F-9999-FINAL.                                                    03090000
           EXIT.                                                        03100000
      *                                                                 03110000
