* AACBS - suporte dos exemplos. O main inclui PROGS no SET PATH.
* NEWOBJECT carrega estas classes sem alterar o SET PROCEDURE da aplicacao.

DEFINE CLASS AACBSContexto AS Custom
   ClientID = ""
   ClientSecret = ""
   Cnpj = ""
   Tiquete = ""
   TipoConsulta = 1 && 1=Debitos; 2=Creditos.
   UrlAssinada = ""
   UrlAssinadaExpiraEm = ""
   Diagnostico = .NULL.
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
            lcOperacao == "ConsultarCreditos" OR lcOperacao == "ConsultarSituacaoSolicitacao" OR ;
            lcOperacao == "ConsultarLinkDownload" OR lcOperacao == "BaixarArquivoRetorno"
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
      LOCAL loConfiguracao
      THIS.MarcarEtapa("VALIDAR_CAMPOS")
      IF tlExigirCredenciais
         IF EMPTY(ALLTRIM(THIS.Texto(toContexto.ClientID))) OR ;
            EMPTY(ALLTRIM(THIS.Texto(toContexto.ClientSecret)))
            ERROR "Informe o Client ID e o Client Secret do AACBS."
         ENDIF
      ENDIF
      loConfiguracao = THIS.Criar("Unimake.Business.DFe.Servicos.Configuracao")
      loConfiguracao.TipoDFe = 24 && AACBS.
      loConfiguracao.TipoAmbiente = 1 && Producao Beta.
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
