# Portfolio de Desarrollo Mainframe (COBOL/CICS/DB2/JCL)

Hola, soy **Rodrigo Méndez**. Este repositorio consolida mi experiencia práctica en el desarrollo de aplicaciones para entorno Mainframe z/OS.

Aquí encontrarás una arquitectura completa de procesamiento de datos: desde la ingesta y validación (Batch), pasando por la lógica de negocio compleja y reportes, hasta la interacción transaccional (Online).

## 🛠 Tech Stack
* **Lenguaje:** COBOL Enterprise
* **JCL:** Job Control Language (Orquestación de procesos, SORT, IDCAMS)
* **Base de Datos:** DB2 for z/OS (SQL Embebido)
* **Online:** CICS Transaction Server (BMS Maps, Command Level)
* **Herramientas:** DFSORT, IDCAMS

## 📂 Contenido del Repositorio

### 1. Source Code (`/src`)
* **PGMFBIEB (DB2 Reporting):** Generación de reportes financieros complejos utilizando cursores DB2. Implementa lógica de **doble corte de control** (Tipo de Cuenta + Sucursal).
* **PGMCCIEB (Batch Processing):** Proceso masivo de evaluación de patrimonio de clientes.
* **PGMIMIEB (Advanced Reporting):** Maquetado de informes con control de paginación, cabeceras dinámicas y cortes de control.
* **PGMVAIEB (Data Quality):** Módulo de validación de datos de entrada. Filtra registros erróneos antes del procesamiento central.
* **PGMB2IEB (DB2 Join Logic):** Proceso de cursado de cuentas bancarias uniendo tablas relacionales (JOINs).
* **PGMMEIEB (CICS Controller):** Programa de control de menú interactivo. Gestiona navegación `XCTL`, manejo de mapas BMS y teclas de función (PF-Keys).

### 2. Job Control Language (`/jcl`)
Scripts de ejecución que demuestran el ciclo de vida del proceso batch:
* **Pre-procesamiento:** Pasos de limpieza de datasets (`IDCAMS DELETE`) y ordenamiento de archivos de entrada (`DFSORT`) para preparar los cortes de control.
* **Ejecución DB2:** Utilización de `IKJEFT01` para la ejecución de programas con SQL embebido bajo el plan `CURSOIEB`.
* **Gestión de Archivos:** Definición de DDs para archivos secuenciales (QSAM) y VSAM.

### 3. Dependencias (`/copybooks` & `/maps`)
* Includes de estructuras de datos (Copybooks).
* Definiciones de mapas BMS para las transacciones CICS.

---

### ⚠️ Nota sobre el Entorno
Debido a la finalización del acceso al entorno mainframe académico donde se desarrollaron estos ejercicios, algunos recursos dependientes del sistema no se incluyen en este repositorio:
* **DCLGENs:** Las declaraciones de tablas DB2 (`TBCURCTA`, `TBCURCLI`) son generadas automáticamente por el sistema.
* **Input Data:** Los archivos de datos de prueba (`.DAT`) no fueron extraídos.
* **Load Modules:** Solo se conserva el código fuente.

El código está estructurado para ser recompilado en cualquier entorno z/OS estándar con las definiciones de tabla correspondientes.

---

## 🎓 Certificación

Este repositorio contiene los ejercicios prácticos realizados para la aprobación del curso de **Programación Mainframe (COBOL/CICS/DB2)**.

![Certificado de Aprobación](assets/Rodrigo_Mendez-Certificado_Formación_COBOL.jpg)

---
*Desarrollado por Rodrigo Méndez - Buenos Aires, Argentina.*