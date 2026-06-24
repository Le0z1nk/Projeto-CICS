       IDENTIFICATION DIVISION.
       PROGRAM-ID. CLIPGM.
       ENVIRONMENT DIVISION.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  CLIMAPSET-I.
           COPY CLIMAPCPY.
       01  CLIMAPSET-O.
           COPY CLIMAPCPY.
       01  WS-CLIENTE.
           05  WS-CODCLI           PIC 9(06).
           05  WS-NOME             PIC X(30).
           05  WS-TELEFONE         PIC X(15).
           05  WS-CIDADE           PIC X(20).
       01  WS-CODCLI-NUM           PIC 9(06).
      *essa variavel recebe o código de retorno de cada comando CICS
       01  WS-RESP                 PIC S9(08) COMP.

       01  WS-AID                  PIC X(01).
       01  WS-MSG-ENCONTRADO       PIC X(40)
               VALUE 'CLIENTE ENCONTRADO'.
       01  WS-MSG-NAO-ENCONTRADO   PIC X(40)
               VALUE 'CLIENTE NAO ENCONTRADO'.
       01  WS-MSG-ALTERADO         PIC X(40)
               VALUE 'ALTERACAO REALIZADA'.
       01  WS-MSG-COD-INVALIDO     PIC X(40)
               VALUE 'INFORME O CODIGO DO CLIENTE'.
       01  WS-MSG-ERRO-LEITURA     PIC X(40)
               VALUE 'ERRO NA LEITURA DO ARQUIVO'.
       01  WS-MSG-ERRO-GRAVACAO    PIC X(40)
               VALUE 'ERRO NA GRAVACAO DO ARQUIVO'.
       01  WS-TRANSID              PIC X(04) VALUE 'CLIE'.
       01  WS-MAPSET               PIC X(08) VALUE 'CLIMAP  '.
       01  WS-MAP                  PIC X(08) VALUE 'CLIMAPST'.
       01  WS-PRIMEIRA-VEZ         PIC X(01) VALUE 'N'.
           88  PRIMEIRA-VEZ                  VALUE 'S'.
           88  NAO-PRIMEIRA-VEZ              VALUE 'N'.
       LINKAGE SECTION.
       01  DFHCOMMAREA.
           05  CA-CODCLI           PIC 9(06).
           05  CA-PRIMEIRA-VEZ     PIC X(01).
       PROCEDURE DIVISION.
       0001-PRINCIPAL.
      *verifica se é a primeira entrada
           IF EIBCALEN = ZERO
               MOVE 'S'        TO WS-PRIMEIRA-VEZ
               MOVE ZERO       TO WS-CODCLI-NUM
           ELSE
               MOVE CA-CODCLI       TO WS-CODCLI-NUM
               MOVE CA-PRIMEIRA-VEZ TO WS-PRIMEIRA-VEZ
           MOVE EIBAID TO WS-AID.
           IF WS-AID = DFHPF3
               GO TO 1000-ENCERRAR.
           IF WS-AID = DFHPF5
               GO TO 2000-CONSULTAR.
           IF WS-AID = DFHPF6
               GO TO 3000-SALVAR.
           IF WS-PRIMEIRA-VEZ = 'S'
               PERFORM 9000-ENVIAR-MAPA-LIMPO
           ELSE
               MOVE 'USE PF5-CONSULTAR PF6-SALVAR PF3-SAIR'
                                       TO MSGO-F
               PERFORM 9000-ENVIAR-MAPA.
           GO TO 0002-RETORNAR.
       1000-ENCERRAR.
           EXEC CICS SEND TEXT
               FROM  ('TRANSACAO ENCERRADA.')
               LENGTH(20)
               ERASE
           END-EXEC.

           EXEC CICS RETURN
           END-EXEC.
       2000-CONSULTAR.
           EXEC CICS RECEIVE MAP   ('CLIMAPST')
                              MAPSET('CLIMAP  ')
                              INTO  (CLIMAPSET-I)
                              RESP  (WS-RESP)
           END-EXEC.
           IF CODCLII-F = SPACES
               MOVE WS-MSG-COD-INVALIDO TO MSGO-F
               PERFORM 9000-ENVIAR-MAPA
               GO TO 0002-RETORNAR.
           MOVE CODCLII-F TO WS-CODCLI-NUM.
           EXEC CICS READ
               FILE     ('CLIENTES')
               INTO     (WS-REGISTRO-CLIENTE)
               LENGTH   (71)
               RIDFLD   (WS-CODCLI-NUM)
               NOHANDLE
               RESP     (WS-RESP)
           END-EXEC.
           IF WS-RESP = DFHRESP(NORMAL)
               MOVE WS-CODCLI              TO CODCLIO-F
               MOVE WS-NOME               TO NOMEO-F
               MOVE WS-TELEFONE           TO TELEFONEO-F
               MOVE WS-CIDADE             TO CIDADEO-F
               MOVE WS-MSG-ENCONTRADO     TO MSGO-F
               GO TO 2001-ENVIAR.

           IF WS-RESP = DFHRESP(NOTFND)
               MOVE SPACES                TO NOMEO-F
               MOVE SPACES                TO TELEFONEO-F
               MOVE SPACES                TO CIDADEO-F
               MOVE WS-MSG-NAO-ENCONTRADO TO MSGO-F
               GO TO 2001-ENVIAR.
           PERFORM 9000-ENVIAR-MAPA.
       2001-ENVIAR.
           PERFORM 9000-ENVIAR-MAPA.
           GO TO 0002-RETORNAR.
       3000-SALVAR.
           EXEC CICS RECEIVE MAP   ('CLIMAPST')
                              MAPSET('CLIMAP  ')
                              INTO  (CLIMAPSET-I)
                              RESP  (WS-RESP)
           END-EXEC.
           IF CODCLII-F = SPACES
               MOVE WS-MSG-COD-INVALIDO TO MSGO-F
               PERFORM 9000-ENVIAR-MAPA
               GO TO 0002-RETORNAR.
           MOVE CODCLII-F TO WS-CODCLI-NUM.
           EXEC CICS READ
               FILE     ('CLIENTES')
               INTO     (WS-REGISTRO-CLIENTE)
               LENGTH   (71)
               RIDFLD   (WS-CODCLI-NUM)
               UPDATE
               NOHANDLE
               RESP     (WS-RESP)
           END-EXEC.
           IF WS-RESP = DFHRESP(NOTFND)
               MOVE WS-MSG-NAO-ENCONTRADO TO MSGO-F
               PERFORM 9000-ENVIAR-MAPA
               GO TO 0002-RETORNAR.
           IF WS-RESP NOT = DFHRESP(NORMAL)
               MOVE WS-MSG-ERRO-LEITURA   TO MSGO-F
               PERFORM 9000-ENVIAR-MAPA
               GO TO 0002-RETORNAR.
           MOVE TELEFONEI-F TO WS-TELEFONE.
           MOVE CIDADEI-F   TO WS-CIDADE.
           EXEC CICS REWRITE
               FILE   ('CLIENTES')
               FROM   (WS-REGISTRO-CLIENTE)
               LENGTH (71)
               NOHANDLE
               RESP   (WS-RESP)
           END-EXEC.
           IF WS-RESP = DFHRESP(NORMAL)
               MOVE WS-CODCLI         TO CODCLIO-F
               MOVE WS-NOME           TO NOMEO-F
               MOVE WS-TELEFONE       TO TELEFONEO-F
               MOVE WS-CIDADE         TO CIDADEO-F
               MOVE WS-MSG-ALTERADO   TO MSGO-F
           ELSE
               MOVE WS-MSG-ERRO-GRAVACAO TO MSGO-F.

           PERFORM 9000-ENVIAR-MAPA.
           GO TO 0002-RETORNAR.
       9000-ENVIAR-MAPA.

           EXEC CICS SEND MAP   ('CLIMAPST')
                          MAPSET('CLIMAP  ')
                          FROM  (CLIMAPSET-O)
                          DATAONLY
                          CURSOR
           END-EXEC.
       0002-RETORNAR.
           MOVE WS-CODCLI-NUM   TO CA-CODCLI.
           MOVE WS-PRIMEIRA-VEZ TO CA-PRIMEIRA-VEZ.
           EXEC CICS RETURN
               TRANSID  (WS-TRANSID)
               COMMAREA (DFHCOMMAREA)
               LENGTH   (7)
           END-EXEC.
           STOP RUN.
