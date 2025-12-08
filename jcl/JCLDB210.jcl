//KC03IEBJ JOB CLASS=A,MSGCLASS=O,MSGLEVEL=(1,1),NOTIFY=&SYSUID         00010009
//JOBLIB  DD  DSN=DSND10.SDSNLOAD,DISP=SHR                              00020001
//        DD DSN=KC03IEB.CURSOS.PGMLIB,DISP=SHR                         00021007
//***************************************************************       00030000
//* EJECUTAR STEP1 SOLO LA PRIMERA VEZ PARA DEFINIR SALIDA      *       00040002
//***************************************************************       00050000
//*                                                                     00060009
//*STEP1    EXEC PGM=IEFBR14                                            00070009
//*DD1      DD DSN=KC03IEB.ARCHIVOS.DB2.SALIDA,UNIT=SYSDA,              00080009
//*            DCB=(LRECL=80,BLKSIZE=8000,RECFM=FB),                    00090009
//*            SPACE=(TRK,(1,1),RLSE),DISP=(,CATLG)                     00100009
//*                                                                     00110009
//***************************************************************       00120000
//*      EJECUTAR PROGRAMA COBOL CON SQL EMBEBIDO               *       00130000
//***************************************************************       00140000
//*                                                                     00150000
//STEP2    EXEC PGM=IKJEFT01,DYNAMNBR=20,COND=(4,LT)                    00160000
//SYSTSPRT DD SYSOUT=*                                                  00170000
//DDSALID  DD DSN=KC03IEB.ARCHIVOS.DB2.SALIDA,DISP=SHR                  00180007
//DDNOVED  DD DSN=KC03IEB.NOVECLI.KSDS.VSAM,DISP=SHR                    00181010
//SYSOUT   DD SYSOUT=*                                                  00190000
//SYSTSIN  DD *                                                         00200000
  DSN SYSTEM(DBDG)                                                      00210000
  RUN  PROGRAM(PGMB2IEB) PLAN(CURSOIEB) +                               00220010
      LIB('KC03IEB.CURSOS.PGMLIB')                                      00230007
  END                                                                   00240000
//SYSPRINT DD SYSOUT=*                                                  00250000
//SYSUDUMP DD SYSOUT=*                                                  00260000
//SYSIN    DD *                                                         00270000
//*                                                                     00280000
//                                                                      00290000
