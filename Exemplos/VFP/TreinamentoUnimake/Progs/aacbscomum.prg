* AACBS - suporte dos exemplos. O main inclui PROGS no SET PATH.
* NEWOBJECT carrega estas classes sem alterar o SET PROCEDURE da aplicacao.

DEFINE CLASS AACBSContexto AS Custom
   ClientID = ""
   ClientSecret = ""
   Cnpj = ""
   Tiquete = ""
   TipoAmbiente = 1 && 2 = Producao Restrita (Piloto).
   TipoConsulta = 1 && Valores COM: 1=Debitos; 2=Creditos; 3=Pagamentos; 4=Recolhimentos; 5=RAD; 6=PCONT.
   UrlAssinada = ""
   UrlAssinadaExpiraEm = ""
   Diagnostico = .NULL.
   ChavesDFE = .NULL.
   ValoresParciais = .NULL.
   OpcaoPagamento = "PAGAMENTO_TOTAL"
   Pa = ""
   ValorParcial = ""

   PROCEDURE Init
      THIS.ChavesDFE = CREATEOBJECT("Collection")
      THIS.ValoresParciais = CREATEOBJECT("Collection")
   ENDPROC
ENDDEFINE

* Somente metadados locais: nunca manter XML, credencial, URL ou servico aqui.
DEFINE CLASS AACBSDiagnostico AS Custom
   Etapa = "PREPARAR_CHAMADA"
   HttpStatusCode = 0
   CodigoVFP = 0
ENDDEFINE

DEFINE CLASS AACBSExemplo AS Custom
   Fabrica = .NULL.
   Diagnostico = .NULL.

   PROCEDURE Init
      LPARAMETERS toFabrica, toContexto
      LOCAL loDiagnostico
      * Sem fabrica, usar os ProgIDs registrados para o executavel VFP (32 bits).
      IF VARTYPE(toFabrica) == "O"
         THIS.Fabrica = toFabrica
      ENDIF
      * Contextos de consumidores anteriores nao precisam ter Diagnostico.
      TRY
         IF VARTYPE(toContexto) == "O"
            IF PEMSTATUS(toContexto, "Diagnostico", 5)
               loDiagnostico = toContexto.Diagnostico
               IF VARTYPE(loDiagnostico) == "O"
                  THIS.Diagnostico = loDiagnostico
                  THIS.Diagnostico.HttpStatusCode = 0
                  THIS.Diagnostico.CodigoVFP = 0
                  THIS.MarcarEtapa("PREPARAR_CHAMADA")
               ENDIF
            ENDIF
         ENDIF
      CATCH
         * Falha na observacao opcional nao pode impedir a chamada.
      ENDTRY
   ENDPROC

   FUNCTION Criar
      LPARAMETERS tcProgID
      LOCAL lcOperacao, loErro, loObjeto
      IF tcProgID == "Unimake.Business.DFe.Servicos.Configuracao"
         THIS.MarcarEtapa("CRIAR_CONFIGURACAO")
      ELSE
         lcOperacao = ""
         IF LEFT(tcProgID, 31) == "Unimake.Business.DFe.Xml.AACBS."
            lcOperacao = SUBSTR(tcProgID, 32)
         ENDIF
         IF LEFT(tcProgID, 36) == "Unimake.Business.DFe.Servicos.AACBS."
            lcOperacao = SUBSTR(tcProgID, 37)
         ENDIF
         IF lcOperacao == "Autenticar" OR lcOperacao == "ConsultarDebitos" OR ;
            lcOperacao == "ConsultarCreditos" OR lcOperacao == "ConsultarPagamentos" OR ;
            lcOperacao == "ConsultarRecolhimentos" OR lcOperacao == "ConsultarSituacaoSolicitacao" OR ;
            lcOperacao == "ConsultarLinkDownload" OR lcOperacao == "BaixarArquivoRetorno" OR ;
            lcOperacao == "GerarDarfAdquirente" OR lcOperacao == "GerarDarfContribuinte"
            IF LEFT(tcProgID, 31) == "Unimake.Business.DFe.Xml.AACBS."
               THIS.MarcarEtapa("CRIAR_MODELO")
            ELSE
               THIS.MarcarEtapa("CRIAR_SERVICO")
            ENDIF
         ENDIF
      ENDIF
      TRY
         IF VARTYPE(THIS.Fabrica) == "O"
            loObjeto = THIS.Fabrica.Criar(tcProgID)
         ELSE
            loObjeto = CREATEOBJECT(tcProgID)
         ENDIF
      CATCH TO loErro
         THIS.RegistrarCodigoVFP(loErro)
         THROW
      ENDTRY
      RETURN loObjeto
   ENDFUNC

   PROCEDURE MarcarEtapa(tcEtapa)
      * Comparacao exata: nunca propagar uma fase arbitraria recebida do chamador.
      IF NOT INLIST(VARTYPE(tcEtapa), "C", "M")
         RETURN
      ENDIF
      IF tcEtapa == "PREPARAR_CHAMADA" OR tcEtapa == "VALIDAR_CAMPOS" OR ;
         tcEtapa == "CRIAR_CONFIGURACAO" OR tcEtapa == "CRIAR_MODELO" OR ;
         tcEtapa == "CRIAR_SERVICO" OR tcEtapa == "EXECUTAR_SERVICO" OR ;
         tcEtapa == "LER_XML_RETORNO" OR tcEtapa == "LER_RESULTADO_TIPADO"
         TRY
            IF VARTYPE(THIS.Diagnostico) == "O"
               THIS.Diagnostico.Etapa = tcEtapa
            ENDIF
         CATCH
            * Metadados opcionais nao substituem uma excecao do servico.
         ENDTRY
      ENDIF
   ENDPROC

   PROCEDURE RegistrarHttp(toServico)
      LOCAL luHttp
      TRY
         IF VARTYPE(THIS.Diagnostico) == "O"
            luHttp = toServico.HttpStatusCode
            IF INLIST(VARTYPE(luHttp), "N", "I")
               IF BETWEEN(luHttp, 100, 599) AND luHttp = INT(luHttp)
                  THIS.Diagnostico.HttpStatusCode = luHttp
               ENDIF
            ENDIF
         ENDIF
      CATCH
         * Nao usar outra resposta ou inventar HTTP quando o getter falha.
      ENDTRY
   ENDPROC

   PROCEDURE RegistrarCodigoVFP(toErro)
      LOCAL luCodigo
      TRY
         IF VARTYPE(THIS.Diagnostico) == "O"
            luCodigo = toErro.ErrorNo
            IF INLIST(VARTYPE(luCodigo), "N", "I")
               IF luCodigo > 0 AND luCodigo = INT(luCodigo)
                  THIS.Diagnostico.CodigoVFP = luCodigo
               ENDIF
            ENDIF
         ENDIF
      CATCH
         * Nao ler Message, Details, ThrowHelper ou conteudo remoto.
      ENDTRY
   ENDPROC

   FUNCTION ExecutarServico(tcProgID, toModelo, toConfiguracao)
      LOCAL loServico, loErro
      loServico = THIS.Criar(tcProgID)
      THIS.MarcarEtapa("EXECUTAR_SERVICO")
      TRY
         * Uma unica execucao: nenhuma retentativa em caso de falha.
         loServico.Executar(toModelo, toConfiguracao)
      CATCH TO loErro
         THIS.RegistrarHttp(loServico)
         THIS.RegistrarCodigoVFP(loErro)
         THROW
      ENDTRY
      THIS.RegistrarHttp(loServico)
      RETURN loServico
   ENDFUNC

   FUNCTION LerResultado(toServico)
      LOCAL loErro, loResultado
      THIS.MarcarEtapa("LER_RESULTADO_TIPADO")
      TRY
         loResultado = toServico.Result
      CATCH TO loErro
         THIS.RegistrarCodigoVFP(loErro)
         THROW
      ENDTRY
      RETURN loResultado
   ENDFUNC

   FUNCTION NovoResultado
      LOCAL loResultado
      loResultado = CREATEOBJECT("Custom")
      ADDPROPERTY(loResultado, "HttpStatusCode", 0)
      ADDPROPERTY(loResultado, "Xml", "")
      ADDPROPERTY(loResultado, "Tiquete", "")
      ADDPROPERTY(loResultado, "UrlAssinada", "")
      ADDPROPERTY(loResultado, "UrlAssinadaExpiraEm", "")
      ADDPROPERTY(loResultado, "Situacao", 0)
      ADDPROPERTY(loResultado, "CodigoOAuth", "")
      ADDPROPERTY(loResultado, "TokenDisponivel", .F.)
      RETURN loResultado
   ENDFUNC

   FUNCTION CriarConfiguracao
      LPARAMETERS toContexto, tlExigirCredenciais
      LOCAL loConfiguracao, lnAmbiente
      THIS.MarcarEtapa("VALIDAR_CAMPOS")
      IF tlExigirCredenciais
         IF EMPTY(ALLTRIM(THIS.Texto(toContexto.ClientID))) OR ;
            EMPTY(ALLTRIM(THIS.Texto(toContexto.ClientSecret)))
            ERROR "Informe o Client ID e o Client Secret do AACBS."
         ENDIF
      ENDIF
      * Contextos antigos sem este membro preservam Producao (1), sem selecionar o piloto.
      lnAmbiente = 1
      IF PEMSTATUS(toContexto, "TipoAmbiente", 5)
         lnAmbiente = toContexto.TipoAmbiente
      ENDIF
      IF NOT INLIST(m.lnAmbiente, 1, 2)
         ERROR "Escolha Producao (1) ou Producao Restrita (Piloto) (2)."
      ENDIF
      loConfiguracao = THIS.Criar("Unimake.Business.DFe.Servicos.Configuracao")
      loConfiguracao.TipoDFe = 24 && AACBS.
      loConfiguracao.TipoAmbiente = m.lnAmbiente
      loConfiguracao.HasProxy = .F. && Conexao direta.
      IF tlExigirCredenciais
         * Preservar o par original. Nao aparar nem montar Basic neste exemplo.
         loConfiguracao.ClientID = toContexto.ClientID
         loConfiguracao.ClientSecret = toContexto.ClientSecret
      ENDIF
      RETURN loConfiguracao
   ENDFUNC

   FUNCTION RetornoFiscal
      LPARAMETERS toServico
      LOCAL loResultado, loErro
      THIS.MarcarEtapa("LER_XML_RETORNO")
      loResultado = THIS.NovoResultado()
      TRY
         loResultado.HttpStatusCode = toServico.HttpStatusCode
         loResultado.Xml = THIS.Texto(toServico.RetornoWSString)
      CATCH TO loErro
         THIS.RegistrarCodigoVFP(loErro)
         THROW
      ENDTRY
      RETURN loResultado
   ENDFUNC

   PROCEDURE ValidarBase
      LPARAMETERS tcCnpj
      LOCAL lnIndice, lcDigito
      THIS.MarcarEtapa("VALIDAR_CAMPOS")
      IF NOT INLIST(VARTYPE(tcCnpj), "C", "M")
         ERROR "Informe o CNPJ base como texto, com exatamente oito digitos."
      ENDIF
      IF LEN(tcCnpj) <> 8
         ERROR "Informe o CNPJ base da matriz com exatamente oito digitos."
      ENDIF
      FOR lnIndice = 1 TO LEN(tcCnpj)
         lcDigito = SUBSTR(tcCnpj, lnIndice, 1)
         IF NOT BETWEEN(ASC(lcDigito), ASC("0"), ASC("9"))
            ERROR "O CNPJ base deve conter somente oito digitos."
         ENDIF
      ENDFOR
   ENDPROC

   PROCEDURE ValidarTiquete
      LPARAMETERS tcTiquete
      THIS.MarcarEtapa("VALIDAR_CAMPOS")
      IF EMPTY(ALLTRIM(THIS.Texto(tcTiquete)))
         ERROR "Informe o tiquete da solicitacao original."
      ENDIF
   ENDPROC

   PROCEDURE ValidarOpcaoPagamento(tcOpcao)
      THIS.MarcarEtapa("VALIDAR_CAMPOS")
      IF NOT INLIST(VARTYPE(tcOpcao), "C", "M")
         ERROR "Informe a opcao de pagamento como texto."
      ENDIF
      * == tambem exige o token completo com SET EXACT OFF.
      IF NOT (tcOpcao == "PAGAMENTO_TOTAL" OR tcOpcao == "PAGAMENTO_PARCIAL")
         ERROR "Escolha PAGAMENTO_TOTAL ou PAGAMENTO_PARCIAL."
      ENDIF
   ENDPROC

   PROCEDURE ValidarValorParcial(tcValor)
      LOCAL lnIndice, lcCaractere, lnPonto, lnFimInteiro, lnInicioInteiro
      THIS.MarcarEtapa("VALIDAR_CAMPOS")
      * Somente texto: nunca VAL(), Double ou Currency antes do metodo COM.
      IF NOT INLIST(VARTYPE(tcValor), "C", "M")
         ERROR "Informe o valor parcial como texto com ponto decimal."
      ENDIF
      IF LEN(tcValor) = 0
         ERROR "Informe o valor parcial, sem linhas vazias."
      ENDIF
      lnPonto = 0
      FOR lnIndice = 1 TO LEN(tcValor)
         lcCaractere = SUBSTR(tcValor, lnIndice, 1)
         IF lcCaractere == "."
            IF lnPonto <> 0
               ERROR "Use somente um ponto decimal no valor parcial."
            ENDIF
            lnPonto = lnIndice
         ELSE
            IF NOT BETWEEN(ASC(lcCaractere), ASC("0"), ASC("9"))
               ERROR "Use digitos e ponto decimal, sem virgula, sinal, milhar ou expoente."
            ENDIF
         ENDIF
      ENDFOR
      IF lnPonto = 1 OR (lnPonto > 0 AND (lnPonto = LEN(tcValor) OR LEN(tcValor) - lnPonto > 2))
         ERROR "Informe o valor parcial com ate duas casas decimais."
      ENDIF
      lnFimInteiro = IIF(lnPonto = 0, LEN(tcValor), lnPonto - 1)
      lnInicioInteiro = 1
      DO WHILE lnInicioInteiro < lnFimInteiro AND SUBSTR(tcValor, lnInicioInteiro, 1) == "0"
         lnInicioInteiro = lnInicioInteiro + 1
      ENDDO
      IF lnFimInteiro - lnInicioInteiro + 1 > 16
         ERROR "O valor parcial admite ate 16 digitos inteiros e duas casas decimais."
      ENDIF
   ENDPROC

   FUNCTION CodigoOAuthSeguro
      LPARAMETERS tcCodigo
      * INLIST aceita prefixos quando SET EXACT OFF; == exige o codigo integral.
      IF tcCodigo == "invalid_request" OR tcCodigo == "invalid_client" OR ;
         tcCodigo == "invalid_grant" OR tcCodigo == "unauthorized_client" OR ;
         tcCodigo == "unsupported_grant_type" OR tcCodigo == "invalid_scope"
         RETURN tcCodigo
      ENDIF
      RETURN ""
   ENDFUNC

   FUNCTION Texto
      LPARAMETERS tuValor
      IF ISNULL(tuValor)
         RETURN ""
      ENDIF
      IF INLIST(VARTYPE(tuValor), "C", "M")
         RETURN tuValor
      ENDIF
      ERROR "O retorno do servico nao contem o texto esperado."
   ENDFUNC
ENDDEFINE
