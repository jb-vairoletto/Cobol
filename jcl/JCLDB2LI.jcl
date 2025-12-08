//KC03IEBJ JOB CLASS=A,MSGCLASS=O,MSGLEVEL=(1,1),NOTIFY=&SYSUID         00010009
//JOBLIB  DD  DSN=DSND10.SDSNLOAD,DISP=SHR                              00020001
//        DD DSN=KC03IEB.CURSOS.PGMLIB,DISP=SHR                         00021007
//STEP1    EXEC PGM=IDCAMS,COND=(8,LT)                                  00029211
//SYSPRINT DD SYSOUT=*                                                  00029311
//SYSIN    DD *                                                         00029411
     DELETE   KC03IEB.ARCHIVOS.DB2.SALIDA                               00029511
     DELETE   KC03IEB.LISTADO.CLIENTES                                  00029611
     SET MAXCC=00                                                       00029711
//***************************************************************       00030000
//* EJECUTAR STEP1 SOLO LA PRIMERA VEZ PARA DEFINIR SALIDA      *       00040002
//***************************************************************       00050000
//*                                                                     00060011
//STEP2    EXEC PGM=IEFBR14                                             00070011
//DD1      DD DSN=KC03IEB.ARCHIVOS.DB2.SALIDA,UNIT=SYSDA,               00080011
//            DCB=(LRECL=80,BLKSIZE=8000,RECFM=FB),                     00090011
//            SPACE=(TRK,(1,1),RLSE),DISP=(,CATLG)                      00100011
//*                                                                     00110011
//***************************************************************       00120000
//*      EJECUTAR PROGRAMA COBOL CON SQL EMBEBIDO               *       00130000
//***************************************************************       00140000
//*                                                                     00150000
//STEP3    EXEC PGM=IKJEFT01,DYNAMNBR=20,COND=(4,LT)                    00160011
//SYSTSPRT DD SYSOUT=*                                                  00170000
//DDSALID  DD DSN=KC03IEB.ARCHIVOS.DB2.SALIDA,DISP=SHR                  00180007
//DDLISTA  DD DSN=KC03IEB.LISTADO.CLIENTES,DISP=(,CATLG),               00181011
//          UNIT=SYSDA,VOL=SER=ZASWO1,                                  00182011
//          DCB=(LRECL=93,BLKSIZE=9300,RECFM=FBA),                      00183012
//          SPACE=(TRK,(1,1),RLSE)                                      00184011
//SYSOUT   DD SYSOUT=*                                                  00190000
//SYSTSIN  DD *                                                         00200000
  DSN SYSTEM(DBDG)                                                      00210000
  RUN  PROGRAM(PGMFBIEB) PLAN(CURSOIEB) +                               00220013
      LIB('KC03IEB.CURSOS.PGMLIB')                                      00230007
  END                                                                   00240000
//SYSPRINT DD SYSOUT=*                                                  00250000
//SYSUDUMP DD SYSOUT=*                                                  00260000
//SYSIN    DD *                                                         00270000
//*                                                                     00280000
//                                                                      00290000
