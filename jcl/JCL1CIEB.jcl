//KC03IEBJ JOB CLASS=A,MSGCLASS=O,MSGLEVEL=(1,1),NOTIFY=&SYSUID,
//             TIME=(,5)
//************************************
//* EJEMPLO EJECUCION JOB BATCH      *
//************************************
//*
//STEP1    EXEC PGM=IDCAMS,COND=(8,LT)
//SYSPRINT DD SYSOUT=*
//SYSIN    DD *
     DELETE   KC03IEB.ARCHIVOS.EVAL.SORT
     SET MAXCC=0
//*
//*********************************
//*     SORT POR TIPO DE CLIENTE  *
//*********************************
//STEP2     EXEC PGM=SORT,COND=EVEN
//SYSOUT    DD SYSOUT=*
//SORTIN    DD DSN=KC03IEB.CURSOS.DATOS,DISP=SHR
//SORTOUT   DD DSN=KC03IEB.ARCHIVOS.EVAL.SORT,DISP=(,CATLG),
//          UNIT=SYSDA,VOL=SER=ZASWO1,
//          DCB=(LRECL=126,BLKSIZE=12600,RECFM=FB),
//          SPACE=(TRK,(1,1),RLSE)
//SYSIN     DD *
 SORT       FORMAT=BI,FIELDS=(72,2,A)
//*
//************************************
//* EJECUCION PROGRAMA PGMCCIEB      *
//************************************
//STEP3    EXEC PGM=PGMCCIEB
//STEPLIB  DD DSN=KC03IEB.CURSOS.PGMLIB,DISP=SHR
//DDENTRA  DD DSN=KC03IEB.ARCHIVOS.EVAL.SORT,DISP=SHR
//SYSOUT   DD SYSOUT=*
//SYSUDUMP DD SYSOUT=*
//SYSIN    DD SYSOUT=*
//*
//
