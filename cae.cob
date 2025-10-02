>>SOURCE FORMAT IS FREE
*> =========================================================
*> Programa : CAE
*> Objetivo : Generar Cuadro de Pago (consumo, cuotas iguales) + CTC y CAE
*>            - Multicliente (según clientes.dat)
*>            - salida.txt SOLO con H/D/R (CTC/CAE solo en consola)
*>            - Consola con tabla clara y completa
*> Buenas Prácticas:
*>   * Párrafos numerados
*>   * Comentarios explicativos
*>   * REDEFINES para los 3 formatos de salida
*>   * Redondeos con ROUNDED (GnuCOBOL)
*> =========================================================

IDENTIFICATION DIVISION.
PROGRAM-ID. CAE.

ENVIRONMENT DIVISION.
INPUT-OUTPUT SECTION.
FILE-CONTROL.
    SELECT ARCH-CLIENTES ASSIGN TO "clientes.dat"
      ORGANIZATION LINE SEQUENTIAL.
    SELECT ARCH-CREDITOS ASSIGN TO "creditos.dat"
      ORGANIZATION LINE SEQUENTIAL.
    SELECT ARCH-TASAS    ASSIGN TO "tasas.dat"
      ORGANIZATION LINE SEQUENTIAL.
    SELECT ARCH-SALIDA   ASSIGN TO "salida.txt"
      ORGANIZATION LINE SEQUENTIAL.

DATA DIVISION.
FILE SECTION.

FD  ARCH-CLIENTES.
01  REG-CLI-LINE                  PIC X(256).

FD  ARCH-CREDITOS.
01  REG-CRE-LINE                  PIC X(256).

FD  ARCH-TASAS.
01  REG-TAS-LINE                  PIC X(256).

FD  ARCH-SALIDA.
01  SALIDA-REC                    PIC X(256).

*> ---- Salida con REDEFINES para formatos H/D/R ----------
01  REG-ENCABEZADO REDEFINES SALIDA-REC.
    05 T-ENC-TIPO                 PIC X(1).     *> 'H'
    05 T-ENC-RUT                  PIC X(15).
    05 FILLER                     PIC X.
    05 T-ENC-NOMBRE               PIC X(60).
    05 FILLER                     PIC X.
    05 T-ENC-NCRED                PIC X(12).

01  REG-DETALLE REDEFINES SALIDA-REC.
    05 T-DET-TIPO                 PIC X(1).     *> 'D'
    05 T-DET-NCUOTA               PIC 9(4).
    05 FILLER                     PIC X.
    05 T-DET-FPAGO                PIC X(10).    *> DD-MM-YYYY
    05 FILLER                     PIC X.
    05 T-DET-SALDO-FMT            PIC X(20).
    05 FILLER                     PIC X.
    05 T-DET-CUOTA-FMT            PIC X(20).
    05 FILLER                     PIC X.
    05 T-DET-CAP-FMT              PIC X(20).
    05 FILLER                     PIC X.
    05 T-DET-INT-FMT              PIC X(20).
    05 FILLER                     PIC X.
    05 T-DET-SALDOFIN-FMT         PIC X(20).

01  REG-RESUMEN REDEFINES SALIDA-REC.
    05 T-RES-TIPO                 PIC X(1).     *> 'R'
    05 T-RES-COSTO-FMT            PIC X(20).
    05 FILLER                     PIC X.
    05 T-RES-INTTOT-FMT           PIC X(20).

WORKING-STORAGE SECTION.

*> ---- Flags de control ----------------------------------
01  W-EOF.
    05 WS-EOF-CLI                 PIC X VALUE "N".

01  W-FLAGS.
    05 WS-ENCONTRO-CREDITO        PIC X VALUE "N".
    05 WS-ENCONTRO-TASA           PIC X VALUE "N".
    05 WS-AJUSTE-ULTIMA-CUOTA     PIC X VALUE "S".
       *> "S": ajusta última cuota para dejar saldo final = 0
       *> "N": no ajusta (queda la diferencia por redondeos)

*> ---- Datos Cliente --------------------------------------
01  W-CLI.
    05 W-NOMBRE                   PIC X(30).
    05 W-APEPAT                   PIC X(30).
    05 W-APEMAT                   PIC X(30).
    05 W-RUT                      PIC X(15).
    05 W-NCRED                    PIC X(12).

*> ---- Datos Crédito --------------------------------------
01  W-CRED.
    05 W-NCRED-CRE                PIC X(12).
    05 W-MONTO-TXT                PIC X(20).
    05 W-FECHA-OT-STR             PIC X(10).    *> "DD-MM-YYYY"
    05 W-PERIODICIDAD-DIAS        PIC 9(03).
    05 W-NCUOTAS                  PIC 9(04).

*> ---- Datos Tasas ----------------------------------------
01  W-TASA.
    05 W-NCRED-TAS                PIC X(12).
    05 W-TA-ANUAL-TXT             PIC X(10).    *> "31,92" o "31.92"
    05 W-TM-MENSUAL-TXT           PIC X(10).    *> "2,66"  o "2.66"

*> ---- Números de trabajo --------------------------------
01  W-NUM.
    05 W-MONTO                    PIC 9(15) COMP-3.
    05 W-TA-ANUAL-PCT             PIC 9(03)V9(04) COMP-3.
    05 W-TM-MENSUAL-PCT           PIC 9(03)V9(06) COMP-3.
    05 W-MONTO-F                  COMP-2.
    05 W-TM-FRACCION              COMP-2.
    05 W-CUOTA-REAL               COMP-2.
    05 W-UNO                      COMP-2 VALUE 1.
    05 W-BASE                     COMP-2.
    05 W-NCUOTAS-D                COMP-2.
    05 W-PAGO-CUOTA               PIC 9(15) COMP-3.   *> cuota entera (CLP)
    05 W-SALDO-INICIAL            PIC 9(15) COMP-3.
    05 W-SALDO-FINAL              PIC 9(15) COMP-3.
    05 W-INTERES-CUOTA            PIC 9(15) COMP-3.
    05 W-CAPITAL-CUOTA            PIC 9(15) COMP-3.
    05 W-INT-TOTAL                PIC 9(15) COMP-3 VALUE 0.
    05 W-COSTO-TOTAL              PIC 9(15) COMP-3 VALUE 0.
    05 W-CTC                      PIC 9(15) COMP-3 VALUE 0.
    05 W-CAE-PCT                  COMP-2.            *> p.ej. 37.02 (%)

*> ---- Fechas ---------------------------------------------
01  W-FECHAS.
    05 W-FECHA-OT-YYYY            PIC 9(4).
    05 W-FECHA-OT-MM              PIC 99.
    05 W-FECHA-OT-DD              PIC 99.
    05 W-FECHA-OT-YYYYMMDD        PIC 9(8).
    05 W-FECHA-PAGO-YYYYMMDD      PIC 9(8).
    05 W-FECHA-PAGO-ALFA REDEFINES W-FECHA-PAGO-YYYYMMDD PIC X(8).
    05 W-FECHA-PAGO-STR           PIC X(10).

*> ---- Formateo de montos --------------------------------
01  W-EDIT.
    05 WS-EDIT-MONTO              PIC $ZZZ,ZZZ,ZZZ,ZZ9.
    05 WS-EDIT-TEXT REDEFINES WS-EDIT-MONTO PIC X(16).

*> ---- Formateo de porcentaje CAE ------------------------
01  W-EDIT-PCT.
    05 WS-EDIT-PCT                PIC ZZZ9.99.
    05 WS-EDIT-PCT-TXT REDEFINES WS-EDIT-PCT PIC X(7).
    05 STR-PCT-OUT                PIC X(8).

*> ---- Aux Tabla Consola ---------------------------------
01  WS-DISPLAY.
    05 S-SALDO-INI       PIC X(20).
    05 S-VALOR-CUOTA     PIC X(20).
    05 S-CAPITAL         PIC X(20).
    05 S-INTERES         PIC X(20).
    05 S-SALDO-FIN       PIC X(20).
    05 BUF               PIC X(400).
    05 EDIT-NCUOTA       PIC 99.
    05 EDIT-NCUOTA-TXT REDEFINES EDIT-NCUOTA PIC XX.

*> ---- Loop y parsing ------------------------------------
01  W-LOOP.
    05 W-I                        PIC 9(04) VALUE 0.

01  W-TMP.
    05 W-LINE                     PIC X(256).
    05 W-INSTR                    PIC X(256).
    05 W-OUTSTR                   PIC X(256).
    05 W-IN-LEN                   PIC 9(4).
    05 W-OUT-IX                   PIC 9(4) VALUE 0.
    05 WS-CH                      PIC X.

01  W-FORMAT.
    05 W-FMT-IN                   PIC 9(15) COMP-3.
    05 W-FMT-OUT                  PIC X(20).

PROCEDURE DIVISION.

*> =========================================================
*> 1000 - MAIN
*> =========================================================
1000-INICIO.
    PERFORM 1010-ABRIR-ARCHIVOS
    PERFORM 1055-DISPLAY-CABECERA
    PERFORM 1020-LEER-CLIENTE
    PERFORM UNTIL WS-EOF-CLI = "S"
       PERFORM 1030-CARGAR-DATOS
       IF WS-ENCONTRO-CREDITO = "S" AND WS-ENCONTRO-TASA = "S"
          PERFORM 1040-CALCULAR-CUOTA
          PERFORM 1050-ESCRIBIR-ENCABEZADO
          PERFORM 1060-GENERAR-CUADRO-PAGO
          PERFORM 1070-ESCRIBIR-RESUMEN-Y-ANALISIS
       END-IF
       PERFORM 1020-LEER-CLIENTE
    END-PERFORM
    PERFORM 1080-CERRAR-ARCHIVOS
    GOBACK.

*> ---------------------------------------------------------
*> 1010: abrir archivos base
*> ---------------------------------------------------------
1010-ABRIR-ARCHIVOS.
    OPEN INPUT  ARCH-CLIENTES
         OUTPUT ARCH-SALIDA.

*> ---------------------------------------------------------
*> 1020: leer cliente (Nombre;ApePat;ApeMat;Rut;NumCredito)
*> ---------------------------------------------------------
1020-LEER-CLIENTE.
    READ ARCH-CLIENTES
      AT END
        MOVE "S" TO WS-EOF-CLI
      NOT AT END
        MOVE REG-CLI-LINE TO W-LINE
        UNSTRING W-LINE DELIMITED BY ALL ";"
          INTO W-NOMBRE W-APEPAT W-APEMAT W-RUT W-NCRED
        END-UNSTRING
        MOVE FUNCTION TRIM(W-NOMBRE) TO W-NOMBRE
        MOVE FUNCTION TRIM(W-APEPAT) TO W-APEPAT
        MOVE FUNCTION TRIM(W-APEMAT) TO W-APEMAT
        MOVE FUNCTION TRIM(W-RUT)    TO W-RUT
        MOVE FUNCTION TRIM(W-NCRED)  TO W-NCRED
    END-READ.

*> ---------------------------------------------------------
*> 1030: buscar datos de crédito y tasas
*> ---------------------------------------------------------
1030-CARGAR-DATOS.
    MOVE "N" TO WS-ENCONTRO-CREDITO WS-ENCONTRO-TASA

    OPEN INPUT ARCH-CREDITOS
    PERFORM UNTIL WS-ENCONTRO-CREDITO = "S"
        READ ARCH-CREDITOS
          AT END
            EXIT PERFORM
          NOT AT END
            MOVE REG-CRE-LINE TO W-LINE
            PERFORM 2030-PARSE-CREDITO
            IF W-NCRED-CRE = W-NCRED
               MOVE "S" TO WS-ENCONTRO-CREDITO
            END-IF
        END-READ
    END-PERFORM
    CLOSE ARCH-CREDITOS

    OPEN INPUT ARCH-TASAS
    PERFORM UNTIL WS-ENCONTRO-TASA = "S"
        READ ARCH-TASAS
          AT END
            EXIT PERFORM
          NOT AT END
            MOVE REG-TAS-LINE TO W-LINE
            PERFORM 2040-PARSE-TASA
            IF W-NCRED-TAS = W-NCRED
               MOVE "S" TO WS-ENCONTRO-TASA
            END-IF
        END-READ
    END-PERFORM
    CLOSE ARCH-TASAS.

*> ---------------------------------------------------------
*> 2030: parse crédito (normaliza monto a solo dígitos)
*> ---------------------------------------------------------
2030-PARSE-CREDITO.
    UNSTRING W-LINE DELIMITED BY ALL ";"
      INTO W-NCRED-CRE W-MONTO-TXT W-FECHA-OT-STR
           W-PERIODICIDAD-DIAS W-NCUOTAS
    END-UNSTRING

    MOVE FUNCTION TRIM(W-MONTO-TXT) TO W-INSTR
    PERFORM 2060-STRIP-DIGITS
    MOVE FUNCTION NUMVAL(W-OUTSTR)  TO W-MONTO

    MOVE FUNCTION NUMVAL(W-FECHA-OT-STR(7:4)) TO W-FECHA-OT-YYYY
    MOVE FUNCTION NUMVAL(W-FECHA-OT-STR(4:2)) TO W-FECHA-OT-MM
    MOVE FUNCTION NUMVAL(W-FECHA-OT-STR(1:2)) TO W-FECHA-OT-DD
    COMPUTE W-FECHA-OT-YYYYMMDD =
            W-FECHA-OT-YYYY * 10000
          + W-FECHA-OT-MM   * 100
          + W-FECHA-OT-DD.

*> ---------------------------------------------------------
*> 2040: parse tasas (permite coma o punto decimal) duda
*> ---------------------------------------------------------
2040-PARSE-TASA.
    UNSTRING W-LINE DELIMITED BY ALL ";"
      INTO W-NCRED-TAS W-TA-ANUAL-TXT W-TM-MENSUAL-TXT
    END-UNSTRING
    INSPECT W-TA-ANUAL-TXT   REPLACING ALL "," BY "."
    INSPECT W-TM-MENSUAL-TXT REPLACING ALL "," BY "."
    COMPUTE W-TA-ANUAL-PCT   = FUNCTION NUMVAL(W-TA-ANUAL-TXT)
    COMPUTE W-TM-MENSUAL-PCT = FUNCTION NUMVAL(W-TM-MENSUAL-TXT)
    COMPUTE W-TM-FRACCION    = W-TM-MENSUAL-PCT / 100.0.

*> ---------------------------------------------------------
*> 1040: calcular cuota (ROUNDED) duda
*> ---------------------------------------------------------
1040-CALCULAR-CUOTA.
    COMPUTE W-MONTO-F   = W-MONTO
    COMPUTE W-NCUOTAS-D = W-NCUOTAS
    COMPUTE W-BASE = (1 + W-TM-FRACCION) ** W-NCUOTAS-D
    COMPUTE W-CUOTA-REAL =
          (W-MONTO-F * (W-TM-FRACCION * W-BASE))
        / (W-BASE - 1)
    COMPUTE W-PAGO-CUOTA ROUNDED = W-CUOTA-REAL
    MOVE W-MONTO TO W-SALDO-INICIAL
    MOVE 0       TO W-INT-TOTAL.

*> ---------------------------------------------------------
*> 1050: escribir encabezado (H) y mostrar cabecera de cliente
*> ---------------------------------------------------------
1050-ESCRIBIR-ENCABEZADO.
    MOVE SPACES TO SALIDA-REC
    MOVE "H"     TO T-ENC-TIPO
    MOVE W-RUT   TO T-ENC-RUT
    MOVE SPACES  TO T-ENC-NOMBRE
    STRING FUNCTION TRIM(W-NOMBRE) DELIMITED BY SIZE
           " "                     DELIMITED BY SIZE
           FUNCTION TRIM(W-APEPAT) DELIMITED BY SIZE
           " "                     DELIMITED BY SIZE
           FUNCTION TRIM(W-APEMAT) DELIMITED BY SIZE
      INTO T-ENC-NOMBRE
    END-STRING
    MOVE W-NCRED TO T-ENC-NCRED
    WRITE SALIDA-REC
    PERFORM 1056-DISPLAY-CLIENTE-Y-TASAS.

*> ---------------------------------------------------------
*> 1055: cabecera general consola
*> ---------------------------------------------------------
1055-DISPLAY-CABECERA.
    DISPLAY "==============================================================="
    DISPLAY "                CUADRO DE PAGO (CUOTAS IGUALES)               "
    DISPLAY "==============================================================.".

*> ---------------------------------------------------------
*> 1056: datos de cliente + tasas a consola
*> ---------------------------------------------------------
1056-DISPLAY-CLIENTE-Y-TASAS.
    MOVE SPACES TO BUF
    STRING
      "Cliente: "           DELIMITED BY SIZE
      FUNCTION TRIM(W-NOMBRE) DELIMITED BY SIZE
      " "                   DELIMITED BY SIZE
      FUNCTION TRIM(W-APEPAT) DELIMITED BY SIZE
      " "                   DELIMITED BY SIZE
      FUNCTION TRIM(W-APEMAT) DELIMITED BY SIZE
      "   |   RUT: "        DELIMITED BY SIZE
      W-RUT                 DELIMITED BY SIZE
      "   |   N° Crédito: " DELIMITED BY SIZE
      W-NCRED               DELIMITED BY SIZE
      INTO BUF
    END-STRING
    DISPLAY BUF
    DISPLAY "Tasa Mensual: " W-TM-MENSUAL-TXT
    DISPLAY "Tasa Anual  : " W-TA-ANUAL-TXT
    MOVE W-PAGO-CUOTA TO W-FMT-IN
    PERFORM 4020-FORMATEAR-MONTO
    MOVE SPACES TO BUF
    STRING "Valor de la cuota: " DELIMITED BY SIZE
           W-FMT-OUT            DELIMITED BY SIZE
      INTO BUF
    END-STRING
    DISPLAY BUF
    DISPLAY "---------------------------------------------------------------"
    DISPLAY "CUOTA | FECHA      |   SALDO INICIO   |   VALOR CUOTA    |   CAPITAL       |   INTERES       |  SALDO FINAL"
    DISPLAY "------+------------+------------------+------------------+-----------------+-----------------+--------------.".

*> ---------------------------------------------------------
*> 1060: cuadro de pago (D) + consola por fila -- que hace el varying? (for)
*> ---------------------------------------------------------
1060-GENERAR-CUADRO-PAGO.
    MOVE 0 TO W-I
    PERFORM 3020-CALC-FPAGO-PRIMERA
    PERFORM VARYING W-I FROM 1 BY 1 UNTIL W-I > W-NCUOTAS
       PERFORM 3030-CALC-INTERES

       *> --- Ajuste última cuota (opcional) ---
       IF WS-AJUSTE-ULTIMA-CUOTA = "S" AND W-I = W-NCUOTAS
          COMPUTE W-INTERES-CUOTA = W-PAGO-CUOTA - W-SALDO-INICIAL
          IF W-INTERES-CUOTA < 0
             MOVE 0 TO W-INTERES-CUOTA
          END-IF
       END-IF

        COMPUTE W-CAPITAL-CUOTA = W-PAGO-CUOTA - W-INTERES-CUOTA
        IF W-CAPITAL-CUOTA < 0 THEN MOVE 0 TO W-CAPITAL-CUOTA END-IF

        COMPUTE W-SALDO-FINAL = W-SALDO-INICIAL - W-CAPITAL-CUOTA
        IF W-SALDO-FINAL < 0 THEN MOVE 0 TO W-SALDO-FINAL END-IF

        ADD W-INTERES-CUOTA TO W-INT-TOTAL

        PERFORM 4010-EMITIR-DETALLE
        PERFORM 4060-DISPLAY-DETALLE-TABLA

        MOVE W-SALDO-FINAL TO W-SALDO-INICIAL
        PERFORM 3040-SUMAR-PERIODICIDAD
    END-PERFORM.

*> ---------------------------------------------------------
*> 1070: resumen + análisis (R) archivo y (CTC/CAE) solo consola
*> ---------------------------------------------------------
1070-ESCRIBIR-RESUMEN-Y-ANALISIS.
    COMPUTE W-COSTO-TOTAL = W-MONTO + W-INT-TOTAL
    MOVE W-COSTO-TOTAL TO W-CTC

    *> CAE aprox: (1 + i_mensual) ^ 12 - 1
    COMPUTE W-CAE-PCT = ((1 + W-TM-FRACCION) ** 12) - 1
    COMPUTE W-CAE-PCT = W-CAE-PCT * 100

    *> Registro R (archivo)
    MOVE SPACES TO SALIDA-REC
    MOVE "R"    TO T-RES-TIPO
    MOVE W-COSTO-TOTAL TO W-FMT-IN
    PERFORM 4020-FORMATEAR-MONTO
    MOVE W-FMT-OUT TO T-RES-COSTO-FMT
    MOVE W-INT-TOTAL  TO W-FMT-IN
    PERFORM 4020-FORMATEAR-MONTO
    MOVE W-FMT-OUT TO T-RES-INTTOT-FMT
    WRITE SALIDA-REC

    *> Consola: Resumen + Análisis (CTC/CAE)
    PERFORM 4070-DISPLAY-RESUMEN
    PERFORM 4080-DISPLAY-ANALISIS.

*> ---------------------------------------------------------
*> 1080: cerrar archivos
*> ---------------------------------------------------------
1080-CERRAR-ARCHIVOS.
    CLOSE ARCH-CLIENTES ARCH-SALIDA.

*> ==================== UTILIDADES =========================

*> 2060: STRIP-DIGITS - deja solo 0-9 en W-OUTSTR desde W-INSTR
2060-STRIP-DIGITS.
    MOVE 0       TO W-OUT-IX
    MOVE SPACES  TO W-OUTSTR
    COMPUTE W-IN-LEN = FUNCTION LENGTH(FUNCTION TRIM(W-INSTR TRAILING))
    IF W-IN-LEN = 0
       EXIT PARAGRAPH
    END-IF
    PERFORM VARYING W-I FROM 1 BY 1 UNTIL W-I > W-IN-LEN
       MOVE W-INSTR(W-I:1) TO WS-CH
       IF WS-CH >= "0" AND WS-CH <= "9"
          ADD 1 TO W-OUT-IX
          MOVE WS-CH TO W-OUTSTR(W-OUT-IX:1)
       END-IF
    END-PERFORM
    .

*> 3020: 1ra fecha = otorgamiento + periodicidad
3020-CALC-FPAGO-PRIMERA.
    COMPUTE W-FECHA-PAGO-YYYYMMDD =
      FUNCTION DATE-OF-INTEGER(
          FUNCTION INTEGER-OF-DATE(W-FECHA-OT-YYYYMMDD)
        + W-PERIODICIDAD-DIAS )
    PERFORM 3050-FECHA-NUM-A-STR
    .

*> 3030: interés 30/360 (ROUNDED a entero)
3030-CALC-INTERES.
    COMPUTE W-INTERES-CUOTA ROUNDED =
      ((W-SALDO-INICIAL * W-TA-ANUAL-PCT) / 100) * 30 / 360
    .

*> 3040: sumar periodicidad
3040-SUMAR-PERIODICIDAD.
    COMPUTE W-FECHA-PAGO-YYYYMMDD =
      FUNCTION DATE-OF-INTEGER(
          FUNCTION INTEGER-OF-DATE(W-FECHA-PAGO-YYYYMMDD)
        + W-PERIODICIDAD-DIAS )
    PERFORM 3050-FECHA-NUM-A-STR
    .

*> ---------------------------------------------------------
*> 3050: Convierte fecha YYYYMMDD a formato DD-MM-YYYY
*> Usa REDEFINES (W-FECHA-PAGO-ALFA) para manipular como texto
*> ---------------------------------------------------------
3050-FECHA-NUM-A-STR.
    MOVE SPACES                 TO W-FECHA-PAGO-STR
    MOVE W-FECHA-PAGO-ALFA(7:2) TO W-FECHA-PAGO-STR(1:2)  *> DD
    MOVE "-"                    TO W-FECHA-PAGO-STR(3:1)
    MOVE W-FECHA-PAGO-ALFA(5:2) TO W-FECHA-PAGO-STR(4:2)  *> MM
    MOVE "-"                    TO W-FECHA-PAGO-STR(6:1)
    MOVE W-FECHA-PAGO-ALFA(1:4) TO W-FECHA-PAGO-STR(7:4)  *> YYYY
    .

*> 4010: emitir detalle (D) + formateos
4010-EMITIR-DETALLE.
    MOVE SPACES           TO SALIDA-REC
    MOVE "D"              TO T-DET-TIPO
    MOVE W-I              TO T-DET-NCUOTA
    MOVE W-FECHA-PAGO-STR TO T-DET-FPAGO

    MOVE W-SALDO-INICIAL TO W-FMT-IN
    PERFORM 4020-FORMATEAR-MONTO
    MOVE W-FMT-OUT TO T-DET-SALDO-FMT

    MOVE W-PAGO-CUOTA TO W-FMT-IN
    PERFORM 4020-FORMATEAR-MONTO
    MOVE W-FMT-OUT TO T-DET-CUOTA-FMT

    MOVE W-CAPITAL-CUOTA TO W-FMT-IN
    PERFORM 4020-FORMATEAR-MONTO
    MOVE W-FMT-OUT TO T-DET-CAP-FMT

    MOVE W-INTERES-CUOTA TO W-FMT-IN
    PERFORM 4020-FORMATEAR-MONTO
    MOVE W-FMT-OUT TO T-DET-INT-FMT

    MOVE W-SALDO-FINAL TO W-FMT-IN
    PERFORM 4020-FORMATEAR-MONTO
    MOVE W-FMT-OUT TO T-DET-SALDOFIN-FMT

    WRITE SALIDA-REC
    .

*> 4020: formatea CLP a "$X.XXX.XXX" (coma->punto)
4020-FORMATEAR-MONTO.
    MOVE W-FMT-IN     TO WS-EDIT-MONTO
    MOVE WS-EDIT-TEXT TO W-FMT-OUT
    INSPECT W-FMT-OUT REPLACING ALL "," BY "."
    .

*> 4030: formatea CAE en "##,##%"
4030-FORMATEAR-CAE-PORCENTAJE.
    MOVE 0 TO WS-EDIT-PCT
    COMPUTE WS-EDIT-PCT ROUNDED = W-CAE-PCT
    MOVE WS-EDIT-PCT-TXT TO STR-PCT-OUT
    INSPECT STR-PCT-OUT REPLACING ALL "." BY ","
    IF STR-PCT-OUT(8:1) = " "
       MOVE "%" TO STR-PCT-OUT(8:1)
    ELSE
       MOVE "%" TO STR-PCT-OUT(7:1)
    END-IF
    .

*> 4060: imprimir fila en consola
4060-DISPLAY-DETALLE-TABLA.
    MOVE W-SALDO-INICIAL TO W-FMT-IN
    PERFORM 4020-FORMATEAR-MONTO
    MOVE W-FMT-OUT        TO S-SALDO-INI

    MOVE W-PAGO-CUOTA     TO W-FMT-IN
    PERFORM 4020-FORMATEAR-MONTO
    MOVE W-FMT-OUT        TO S-VALOR-CUOTA

    MOVE W-CAPITAL-CUOTA  TO W-FMT-IN
    PERFORM 4020-FORMATEAR-MONTO
    MOVE W-FMT-OUT        TO S-CAPITAL

    MOVE W-INTERES-CUOTA  TO W-FMT-IN
    PERFORM 4020-FORMATEAR-MONTO
    MOVE W-FMT-OUT        TO S-INTERES

    MOVE W-SALDO-FINAL    TO W-FMT-IN
    PERFORM 4020-FORMATEAR-MONTO
    MOVE W-FMT-OUT        TO S-SALDO-FIN

    MOVE W-I TO EDIT-NCUOTA
    MOVE SPACES TO BUF
    STRING
       EDIT-NCUOTA-TXT      DELIMITED BY SIZE
       "    | "             DELIMITED BY SIZE
       W-FECHA-PAGO-STR     DELIMITED BY SIZE
       " | "                DELIMITED BY SIZE
       S-SALDO-INI          DELIMITED BY SIZE
       " | "                DELIMITED BY SIZE
       S-VALOR-CUOTA        DELIMITED BY SIZE
       " | "                DELIMITED BY SIZE
       S-CAPITAL            DELIMITED BY SIZE
       " | "                DELIMITED BY SIZE
       S-INTERES            DELIMITED BY SIZE
       " | "                DELIMITED BY SIZE
       S-SALDO-FIN          DELIMITED BY SIZE
      INTO BUF
    END-STRING
    DISPLAY BUF
    .

*> 4070: resumen a consola
4070-DISPLAY-RESUMEN.
    MOVE W-COSTO-TOTAL     TO W-FMT-IN
    PERFORM 4020-FORMATEAR-MONTO
    MOVE W-FMT-OUT         TO S-VALOR-CUOTA

    MOVE W-INT-TOTAL       TO W-FMT-IN
    PERFORM 4020-FORMATEAR-MONTO
    MOVE W-FMT-OUT         TO S-INTERES

    MOVE SPACES TO BUF
    STRING
      "RESUMEN  |  Costo Total: " DELIMITED BY SIZE
      S-VALOR-CUOTA               DELIMITED BY SIZE
      "  |  Intereses: "          DELIMITED BY SIZE
      S-INTERES                   DELIMITED BY SIZE
      INTO BUF
    END-STRING
    DISPLAY BUF
    DISPLAY "---------------------------------------------------------------"
    .

*> 4080: análisis (CTC y CAE) a consola
4080-DISPLAY-ANALISIS.
    MOVE W-CTC TO W-FMT-IN
    PERFORM 4020-FORMATEAR-MONTO
    MOVE W-FMT-OUT   TO S-VALOR-CUOTA

    PERFORM 4030-FORMATEAR-CAE-PORCENTAJE
    MOVE STR-PCT-OUT TO S-INTERES

    MOVE SPACES TO BUF
    STRING
      "ANALISIS |  CTC: " DELIMITED BY SIZE
      S-VALOR-CUOTA       DELIMITED BY SIZE
      "  |  CAE: "        DELIMITED BY SIZE
      S-INTERES           DELIMITED BY SIZE
      INTO BUF
    END-STRING
    DISPLAY BUF
    DISPLAY "==============================================================="
    .
