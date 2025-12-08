      **************************************                            00010000
      *         LAYOUT DATOS               *                            00070001
      *     KC02788.ALU9999.DATOS          *                            00071001
      *     LARGO REGISTRO = 126 BYTES     *                            00072009
      **************************************                            00080000
                                                                        00081000
       01  WS-REG-DATOS.                                                00090001
                                                                        00100000
      * TIPO DOCUMENTO VALIDOS: 'DU'; 'PA'; 'PE'; 'CI';'CU'             00110007
           03  WS-DATO-TIP-DOC     PIC XX       VALUE SPACES.           00110201
                                                                        00110300
           03  WS-DATO-NRO-DOC     PIC 9(11)    VALUE ZEROS.            00110801
                                                                        00110900
           03  WS-DATO-NOMAPE      PIC X(30)    VALUE SPACES.           00111201
                                                                        00111300
      * ESTADO CIVIL   VALIDOS: 'SOLTERO   '; 'VIUDO     '              00111400
      *                         'DIVORCIADO'; 'CASADO    '              00111501
      *                         'JURIDICA'                              00111707
           03  WS-DATO-EST-CIV     PIC X(10)    VALUE SPACES.           00111801
                                                                        00111901
      * SEXO           VALIDOS: 'F'; 'M'; 'O'; 'X'(PERSONA JUR)         00112006
           03  WS-DATO-SEXO        PIC X        VALUE SPACES.           00112101
      * NACIONALIDAD                                                    00112201
           03  WS-DATO-NACION      PIC X(17)    VALUE SPACES.           00112303
                                                                        00112401
      * TIPO DE CLIENTE                                                 00112501
      *                 VALIDOS: '1A', '1B', '1C', '1D', '1E'           00112601
      *                                                                 00112701
      *      1A= P.FISICA   - RESIDENTE EN EL PAIS                      00112801
      *      1B= P.FISICA   - NO RESIDENTE                              00112901
      *      1C= P.JURIDICA - EMPRESA PYME                              00113001
      *      1D= P.JURIDICA - EMPRESA UNICORNIO                         00113101
      *      1E= P.JURIDICA - EMPRESA MULTINACIONAL                     00113201
           03  WS-DATO-TIP-CL      PIC X(02)    VALUE SPACES.           00113303
                                                                        00113401
      *      PATRIMONIO EN $                                            00113501
           03  WS-DATO-PATRIM      PIC S9(13)V99 COMP-3 VALUE ZEROS.    00113601
                                                                        00113701
      *      IMPORTE DEUDOR EN $                                        00113801
           03  WS-DATO-DEUDOR      PIC S9(13)V99 COMP-3 VALUE ZEROS.    00113901
                                                                        00114001
      *      PATRIMONIO EN U$S                                          00114201
           03  WS-DATO-PATRIM-DOL  PIC S9(13)V99 COMP-3 VALUE ZEROS.    00114301
                                                                        00114401
      *      IMPORTE DEUDOR EN U$S                                      00114501
           03  WS-DATO-DEUDOR-DOL  PIC S9(13)V99 COMP-3 VALUE ZEROS.    00114601
                                                                        00114701
           03  FILLER              PIC X(21)    VALUE SPACES.           00114805
                                                                        00115001
