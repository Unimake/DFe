* Regressao nativa offline: apenas objetos VFP simulados, sem COM fiscal.
LPARAMETERS tcResultado
LOCAL loTeste, loErro
loTeste = CREATEOBJECT("AACBSTestes")
TRY
   loTeste.TestarConsultas()
   loTeste.TestarDownload()
   loTeste.TestarOAuth()
   loTeste.TestarValidacoes()
   loTeste.TestarInterface(tcResultado)
   loTeste.TestarEntradaInterativa()
   loTeste.TestarDiagnosticoSeguro()
   loTeste.TestarFormularioReal()
CATCH TO loErro
   loTeste.Log = loTeste.Log + "EXCECAO LOCAL: codigo=" + TRANSFORM(loErro.ErrorNo) + ;
      " linha=" + TRANSFORM(loErro.LineNo) + " procedimento=" + loErro.Procedure + CHR(13) + CHR(10)
   loTeste.Conferir(.F., "Excecao local inesperada no harness offline")
ENDTRY
loTeste.Log = loTeste.Log + "AACBS VFP offline: " + TRANSFORM(loTeste.Verificacoes) + ;
   " verificacoes; " + TRANSFORM(loTeste.Falhas) + " falhas." + CHR(13) + CHR(10)
=STRTOFILE(loTeste.Log, tcResultado)
RETURN loTeste.Falhas

DEFINE CLASS AACBSTestes AS Custom
   Verificacoes = 0
   Falhas = 0
   Log = ""

   PROCEDURE Conferir(tlCondicao, tcDescricao)
      THIS.Verificacoes = THIS.Verificacoes + 1
      IF VARTYPE(tlCondicao) <> "L" OR NOT tlCondicao
         THIS.Falhas = THIS.Falhas + 1
         THIS.Log = THIS.Log + "FALHOU: " + tcDescricao + CHR(13) + CHR(10)
      ENDIF
   ENDPROC

   FUNCTION Contexto()
      LOCAL loContexto
      loContexto = NEWOBJECT("AACBSContexto", "aacbscomum.prg")
      loContexto.ClientID = " CLIENTE-SINTETICO "
      loContexto.ClientSecret = " SEGREDO-SINTETICO "
      loContexto.Cnpj = "00000001"
      loContexto.Tiquete = "TIQUETE-ORIGINAL"
      loContexto.TipoConsulta = 2
      loContexto.UrlAssinada = "https://storage.example.test/a%2Fb?sig=TESTE%2F%3D&z=%2B&z=%20"
      loContexto.UrlAssinadaExpiraEm = "2099-12-01T10:11:12.123456789-03:00"
      RETURN loContexto
   ENDFUNC

   PROCEDURE ConferirChamada(toFabrica, tcServico)
      THIS.Conferir(toFabrica.Chamadas = 1, tcServico + ": uma unica execucao")
      THIS.Conferir(toFabrica.UltimoServico == "Unimake.Business.DFe.Servicos.AACBS." + tcServico, ;
         tcServico + ": ProgID do servico")
      THIS.Conferir(toFabrica.UltimoModelo.ProgID == "Unimake.Business.DFe.Xml.AACBS." + tcServico, ;
         tcServico + ": modelo correspondente")
      THIS.Conferir(toFabrica.UltimoModelo.Versao == "1.00", tcServico + ": versao XML")
      THIS.Conferir(toFabrica.UltimaConfiguracao.TipoDFe = 24, tcServico + ": TipoDFe AACBS")
      THIS.Conferir(toFabrica.UltimaConfiguracao.TipoAmbiente = 1, tcServico + ": Producao Beta")
      THIS.Conferir(NOT toFabrica.UltimaConfiguracao.HasProxy, tcServico + ": conexao direta explicita")
   ENDPROC

   PROCEDURE TestarConsultas()
      LOCAL loContexto, loFabrica, loResultado
      loContexto = THIS.Contexto()
      loFabrica = CREATEOBJECT("AACBSFabricaSimulada")
      loResultado = AACBSConsultarDebitos(loContexto, loFabrica)
      THIS.ConferirChamada(loFabrica, "ConsultarDebitos")
      THIS.Conferir(loFabrica.UltimoModelo.Cnpj == "00000001", "Debitos preserva zeros da base")
      THIS.Conferir(loFabrica.UltimoModelo.UrlRetorno == "", "Debitos nao inventa webhook")
      THIS.Conferir(loResultado.Tiquete == "TIQUETE-SINTETICO", "Debitos preserva tiquete retornado")
      THIS.Conferir(loFabrica.UltimaConfiguracao.ClientID == loContexto.ClientID, "ClientID nao aparado")
      THIS.Conferir(loFabrica.UltimaConfiguracao.ClientSecret == loContexto.ClientSecret, "ClientSecret nao aparado")

      loFabrica = CREATEOBJECT("AACBSFabricaSimulada")
      loResultado = AACBSConsultarCreditos(loContexto, loFabrica)
      THIS.ConferirChamada(loFabrica, "ConsultarCreditos")
      THIS.Conferir(loFabrica.UltimoModelo.Cnpj == loContexto.Cnpj, "Creditos preserva base")
      THIS.Conferir(loResultado.Tiquete == "TIQUETE-SINTETICO", "Creditos preserva tiquete retornado")

      loFabrica = CREATEOBJECT("AACBSFabricaSimulada")
      loResultado = AACBSConsultarSituacao(loContexto, loFabrica)
      THIS.ConferirChamada(loFabrica, "ConsultarSituacaoSolicitacao")
      THIS.Conferir(loResultado.Situacao = 2, "Situacao preserva EM_PROCESSAMENTO")
      THIS.Conferir(loFabrica.UltimoModelo.TiqueteSolicitacao == loContexto.Tiquete, "Situacao usa tiquete original")
      THIS.Conferir(loFabrica.UltimoModelo.Cnpj == "", "Situacao nao inventa CNPJ")

      loFabrica = CREATEOBJECT("AACBSFabricaSimulada")
      loResultado = AACBSConsultarLink(loContexto, loFabrica)
      THIS.ConferirChamada(loFabrica, "ConsultarLinkDownload")
      THIS.Conferir(loResultado.UrlAssinada == loContexto.UrlAssinada, "Link preserva query integral")
      THIS.Conferir(loResultado.UrlAssinadaExpiraEm == loContexto.UrlAssinadaExpiraEm, "Link preserva fracao e fuso")

      loFabrica = CREATEOBJECT("AACBSFabricaSimulada")
      loFabrica.Cenario = "fiscal"
      loResultado = AACBSConsultarCreditos(loContexto, loFabrica)
      THIS.Conferir(loResultado.HttpStatusCode = 403, "Erro fiscal preserva HTTP fiscal")
      THIS.Conferir("NEGADO-SINTETICO" $ loResultado.Xml, "Erro fiscal permanece XML")
      THIS.Conferir(loFabrica.Chamadas = 1, "Erro fiscal nao repete chamada")
   ENDPROC

   PROCEDURE TestarDownload()
      LOCAL loContexto, loFabrica, loResultado, lnFamilia
      loContexto = THIS.Contexto()
      loContexto.ClientID = ""
      loContexto.ClientSecret = ""
      loContexto.UrlAssinada = "https://storage.example.test/a%2Fb?sig=" + ;
         REPLICATE("a", 600) + "&z=%2B&z=%20&raw=+&tail=%3D"
      FOR lnFamilia = 1 TO 2
         loContexto.TipoConsulta = lnFamilia
         loFabrica = CREATEOBJECT("AACBSFabricaSimulada")
         loResultado = AACBSBaixarArquivo(loContexto, loFabrica)
         THIS.ConferirChamada(loFabrica, "BaixarArquivoRetorno")
         THIS.Conferir(LEN(loContexto.UrlAssinada) > 255, "Regressao usa URL maior que 255 caracteres")
         THIS.Conferir(loFabrica.UltimaConfiguracao.ClientID == "", "Download sem ClientID")
         THIS.Conferir(loFabrica.UltimaConfiguracao.ClientSecret == "", "Download sem ClientSecret")
         THIS.Conferir(loFabrica.UltimoModelo.UrlAssinada == loContexto.UrlAssinada, "URL longa integral no modelo")
         THIS.Conferir(loFabrica.UltimoModelo.UrlAssinadaExpiraEmField == loContexto.UrlAssinadaExpiraEm, ;
            "Expiracao integral com fracao e fuso")
         THIS.Conferir(loFabrica.UltimoModelo.TipoConsulta = lnFamilia, "Familia preservada no download")
         THIS.Conferir(loFabrica.UltimoModelo.Cnpj == loContexto.Cnpj, "Base preservada no download")
         THIS.Conferir("<apuracao />" $ loResultado.Xml, "Arquivo vazio permanece XML")
      ENDFOR
      loContexto.UrlAssinadaExpiraEm = ""
      loFabrica = CREATEOBJECT("AACBSFabricaSimulada")
      loResultado = AACBSBaixarArquivo(loContexto, loFabrica)
      THIS.Conferir(loFabrica.UltimoModelo.UrlAssinadaExpiraEmField == "", "Expiracao opcional ausente nao inventada")
   ENDPROC

   PROCEDURE TestarOAuth()
      LOCAL loContexto, loFabrica, loResultado, lnI, lcCodigos, lcCodigo, lcDesconhecidos
      loContexto = THIS.Contexto()
      loFabrica = CREATEOBJECT("AACBSFabricaSimulada")
      loResultado = AACBSAutenticar(loContexto, loFabrica)
      THIS.ConferirChamada(loFabrica, "Autenticar")
      THIS.Conferir(loResultado.TokenDisponivel, "Sucesso indica token utilizavel")
      THIS.Conferir(loResultado.HttpStatusCode = 200, "HTTP OAuth de sucesso preservado")
      THIS.Conferir(loResultado.Xml == "", "Sucesso nao expoe XML OAuth")
      THIS.Conferir(NOT PEMSTATUS(loResultado, "AccessToken", 5), "Resultado nao expoe propriedade do token")
      THIS.Conferir(NOT PEMSTATUS(loResultado, "ErrorDescription", 5) AND NOT PEMSTATUS(loResultado, "ErrorUri", 5), ;
         "Resultado nao expoe descricao ou URI OAuth")

      loFabrica = CREATEOBJECT("AACBSFabricaSimulada")
      loFabrica.Cenario = "cache"
      loResultado = AACBSAutenticar(loContexto, loFabrica)
      THIS.Conferir(loResultado.HttpStatusCode = 0, "Cache nao inventa HTTP remoto")
      THIS.Conferir(loResultado.TokenDisponivel, "Cache mantem token utilizavel")

      lcCodigos = "invalid_request,invalid_client,invalid_grant,unauthorized_client,unsupported_grant_type,invalid_scope"
      FOR lnI = 1 TO GETWORDCOUNT(lcCodigos, ",")
         lcCodigo = GETWORDNUM(lcCodigos, lnI, ",")
         loFabrica = CREATEOBJECT("AACBSFabricaSimulada")
         loFabrica.Cenario = "oauth"
         loFabrica.CodigoOAuth = lcCodigo
         loFabrica.HttpOAuth = IIF(lnI = 2, 400, 401)
         loResultado = AACBSAutenticar(loContexto, loFabrica)
         THIS.Conferir(loResultado.CodigoOAuth == lcCodigo, "Whitelist reconhece codigo OAuth")
         THIS.Conferir(loResultado.HttpStatusCode = loFabrica.HttpOAuth, "HTTP OAuth de erro preservado")
         THIS.Conferir(NOT loResultado.TokenDisponivel, "Erro OAuth nao indica token utilizavel")
         THIS.Conferir(loResultado.Xml == "", "Erro OAuth nao expoe corpo")
         THIS.Conferir(loFabrica.Chamadas = 1, "Erro OAuth nao repete chamada")
      ENDFOR
      loFabrica = CREATEOBJECT("AACBSFabricaSimulada")
      loFabrica.Cenario = "oauth"
      loFabrica.CodigoOAuth = "SENTINELA-CODIGO-REMOTO"
      loResultado = AACBSAutenticar(loContexto, loFabrica)
      THIS.Conferir(loResultado.CodigoOAuth == "", "Codigo OAuth desconhecido nao e exposto")
      THIS.Conferir(loResultado.HttpStatusCode = 400, "Codigo desconhecido preserva HTTP")
      THIS.Conferir(NOT loResultado.TokenDisponivel, "Codigo desconhecido mantem falha OAuth")
      THIS.Conferir(loResultado.Xml == "", "Sentinelas e token nao sao expostos no XML")
      * SET EXACT OFF e comum nos aplicativos VFP. Prefixos nao sao codigos validos.
      SET EXACT OFF
      lcDesconhecidos = "invalid_client_SENTINELA,invalid_client ,INVALID_CLIENT"
      FOR lnI = 1 TO GETWORDCOUNT(lcDesconhecidos, ",")
         loFabrica = CREATEOBJECT("AACBSFabricaSimulada")
         loFabrica.Cenario = "oauth"
         loFabrica.CodigoOAuth = GETWORDNUM(lcDesconhecidos, lnI, ",")
         loResultado = AACBSAutenticar(loContexto, loFabrica)
         THIS.Conferir(loResultado.CodigoOAuth == "", "Whitelist exige codigo completo e exato")
         THIS.Conferir(NOT loResultado.TokenDisponivel, "Codigo com sufixo ou caixa diferente mantem falha")
      ENDFOR
   ENDPROC

   PROCEDURE TestarValidacoes()
      LOCAL loContexto, loFabrica, loResultado, loErro, llCapturada, lnFamilia
      loContexto = THIS.Contexto()
      loContexto.Cnpj = "00000001000100"
      loFabrica = CREATEOBJECT("AACBSFabricaSimulada")
      llCapturada = .F.
      TRY
         loResultado = AACBSConsultarCreditos(loContexto, loFabrica)
      CATCH TO loErro
         llCapturada = .T.
      ENDTRY
      THIS.Conferir(llCapturada AND loFabrica.Criacoes = 0, "Base com 14 digitos rejeitada antes de COM")
      loContexto = THIS.Contexto()
      loContexto.Cnpj = "0000000X"
      loFabrica = CREATEOBJECT("AACBSFabricaSimulada")
      llCapturada = .F.
      TRY
         loResultado = AACBSConsultarDebitos(loContexto, loFabrica)
      CATCH TO loErro
         llCapturada = .T.
      ENDTRY
      THIS.Conferir(llCapturada AND loFabrica.Criacoes = 0, "Base nao numerica rejeitada antes de COM")
      FOR lnFamilia = 3 TO 4
         loContexto = THIS.Contexto()
         loContexto.TipoConsulta = lnFamilia
         loFabrica = CREATEOBJECT("AACBSFabricaSimulada")
         llCapturada = .F.
         TRY
            loResultado = AACBSBaixarArquivo(loContexto, loFabrica)
         CATCH TO loErro
            llCapturada = .T.
         ENDTRY
         THIS.Conferir(llCapturada AND loFabrica.Criacoes = 0, "Familia pendente rejeitada antes de COM")
      ENDFOR
      loContexto = THIS.Contexto()
      loContexto.ClientSecret = ""
      loFabrica = CREATEOBJECT("AACBSFabricaSimulada")
      llCapturada = .F.
      TRY
         loResultado = AACBSConsultarCreditos(loContexto, loFabrica)
      CATCH TO loErro
         llCapturada = .T.
      ENDTRY
      THIS.Conferir(llCapturada AND loFabrica.Criacoes = 0, "Credenciais ausentes nao iniciam COM")

      loContexto = THIS.Contexto()
      loFabrica = CREATEOBJECT("AACBSFabricaSimulada")
      loFabrica.Cenario = "falha"
      llCapturada = .F.
      TRY
         loResultado = AACBSConsultarCreditos(loContexto, loFabrica)
      CATCH TO loErro
         llCapturada = .T.
      ENDTRY
      THIS.Conferir(llCapturada, "Falha do servico propagada")
      THIS.Conferir(loFabrica.Chamadas = 1, "Falha do servico sem retentativa")
   ENDPROC

   PROCEDURE TestarInterface(tcResultado)
      LOCAL loPainel, loContexto, loFabrica, loLido, lcUrl, lcArquivo, lcEsperado
      loPainel = NEWOBJECT("AACBSPainel", "aacbsinterface.prg")
      THIS.Conferir(loPainel.txtClientSecret.PasswordChar == "*", "UI mascara ClientSecret")
      THIS.Conferir(loPainel.txtClientSecret.Value == "", "UI inicia sem segredo")
      THIS.Conferir(loPainel.txtRetorno.ReadOnly, "UI retorno somente leitura")
      THIS.Conferir(NOT loPainel.btnSalvar.Enabled, "UI salvar desabilitado sem XML")
      THIS.Conferir(loPainel.txtRetorno.Height > 0, "UI retorno com altura positiva")
      THIS.Conferir(loPainel.txtRetorno.Top + loPainel.txtRetorno.Height <= loPainel.Height, ;
         "UI retorno dentro dos limites do painel")
      THIS.Conferir(loPainel.btnSalvar.Top + loPainel.btnSalvar.Height <= loPainel.Height, ;
         "UI salvar dentro dos limites do painel")
      loContexto = THIS.Contexto()
      loPainel.txtClientID.Value = loContexto.ClientID
      loPainel.txtClientSecret.Value = loContexto.ClientSecret
      loPainel.txtCnpj.Value = loContexto.Cnpj
      loPainel.txtTiquete.Value = loContexto.Tiquete
      loPainel.cmbFamilia.ListIndex = 2
      lcUrl = "https://storage.example.test/a%2Fb?sig=" + REPLICATE("u", 600) + "&z=%2B&z=%20&raw=+"
      loPainel.txtUrl.Value = lcUrl
      loPainel.txtExpiracao.Value = loContexto.UrlAssinadaExpiraEm
      loLido = loPainel.LerContexto()
      THIS.Conferir(loLido.UrlAssinada == lcUrl, "UI le URL acima de 255 caracteres integralmente")
      THIS.Conferir(loLido.ClientID == loContexto.ClientID, "UI nao apara ClientID")
      THIS.Conferir(loLido.ClientSecret == loContexto.ClientSecret, "UI nao apara ClientSecret")
      THIS.Conferir(loLido.UrlAssinadaExpiraEm == loContexto.UrlAssinadaExpiraEm, "UI preserva expiracao integral")

      loPainel.txtCnpj.InteractiveChange()
      THIS.Conferir(loPainel.txtUrl.Value == "" AND loPainel.txtExpiracao.Value == "", "UI alterar base limpa link")
      loPainel.txtUrl.Value = lcUrl
      loPainel.txtTiquete.ProgrammaticChange()
      THIS.Conferir(loPainel.txtUrl.Value == "", "UI alterar tiquete limpa link")
      loPainel.txtUrl.Value = lcUrl
      loPainel.cmbFamilia.InteractiveChange()
      THIS.Conferir(loPainel.txtUrl.Value == "", "UI alterar familia limpa link")

      loFabrica = CREATEOBJECT("AACBSFabricaSimulada")
      loPainel.oFabrica = loFabrica
      loPainel.btnAutenticar.Click()
      THIS.Conferir(loFabrica.Chamadas = 1, "UI autenticar executa uma etapa")
      THIS.Conferir(loPainel.cUltimoXML == "" AND NOT loPainel.btnSalvar.Enabled, "UI OAuth nao permite salvar XML")
      THIS.Conferir(NOT "SENTINELA-TOKEN" $ loPainel.txtRetorno.Value, "UI nao mostra token")

      loFabrica = CREATEOBJECT("AACBSFabricaSimulada")
      loPainel.oFabrica = loFabrica
      loPainel.btnDebitos.Click()
      THIS.Conferir(loFabrica.Chamadas = 1, "UI debitos executa uma etapa")
      THIS.Conferir(loPainel.txtTiquete.Value == "TIQUETE-SINTETICO" AND loPainel.cmbFamilia.ListIndex = 1, ;
         "UI debitos atualiza tiquete e familia")
      loFabrica = CREATEOBJECT("AACBSFabricaSimulada")
      loPainel.oFabrica = loFabrica
      loPainel.btnCreditos.Click()
      THIS.Conferir(loFabrica.Chamadas = 1, "UI creditos executa uma etapa")
      THIS.Conferir(loPainel.cmbFamilia.ListIndex = 2, "UI creditos seleciona familia correta")
      loFabrica = CREATEOBJECT("AACBSFabricaSimulada")
      loPainel.oFabrica = loFabrica
      loPainel.btnSituacao.Click()
      THIS.Conferir(loFabrica.Chamadas = 1, "UI situacao nao faz polling")
      THIS.Conferir("EM_PROCESSAMENTO" $ loPainel.txtRetorno.Value, "UI interpreta situacao")
      loFabrica = CREATEOBJECT("AACBSFabricaSimulada")
      loPainel.oFabrica = loFabrica
      loPainel.btnLink.Click()
      THIS.Conferir(loFabrica.Chamadas = 1, "UI link executa uma etapa")
      THIS.Conferir(loPainel.txtUrl.Value == loContexto.UrlAssinada, "UI copia URL retornada")
      THIS.Conferir(loPainel.txtExpiracao.Value == loContexto.UrlAssinadaExpiraEm, "UI copia expiracao retornada")
      loFabrica = CREATEOBJECT("AACBSFabricaSimulada")
      loPainel.oFabrica = loFabrica
      loPainel.txtUrl.Value = lcUrl
      loPainel.btnBaixar.Click()
      THIS.Conferir(loFabrica.Chamadas = 1, "UI download executa uma etapa")
      THIS.Conferir(loFabrica.UltimoModelo.UrlAssinada == lcUrl, "UI download usa URL longa integral")
      THIS.Conferir(loPainel.btnSalvar.Enabled AND NOT EMPTY(loPainel.cUltimoXML), "UI permite salvar XML fiscal")

      lcArquivo = ADDBS(JUSTPATH(tcResultado)) + "xml-sintetico-utf8.xml"
      loPainel.cUltimoXML = "<ret><texto>a" + CHR(231) + CHR(227) + "o</texto></ret>"
      loPainel.GravarXML(lcArquivo)
      lcEsperado = "<ret><texto>a" + CHR(195) + CHR(167) + CHR(195) + CHR(163) + "o</texto></ret>"
      THIS.Conferir(FILETOSTR(lcArquivo) == lcEsperado, "UI grava XML sintetico em UTF-8 sem BOM")

      loFabrica = CREATEOBJECT("AACBSFabricaSimulada")
      loFabrica.Cenario = "falha"
      loPainel.oFabrica = loFabrica
      loPainel.btnCreditos.Click()
      THIS.Conferir(loFabrica.Chamadas = 1, "UI falha tecnica nao repete chamada")
      THIS.Conferir(NOT "SENTINELA-EXCECAO-SINTETICA" $ loPainel.txtRetorno.Value, "UI nao mostra excecao bruta")
      THIS.Conferir(NOT loPainel.btnSalvar.Enabled AND NOT loPainel.lExecutando, "UI falha restaura controles sem XML")
   ENDPROC

   PROCEDURE DigitarCampo(toControle, tcValor, toProximo)
      * Exercitar a entrada do usuario. Atribuir Value nao reproduz o padding do TextBox.
      toControle.Value = ""
      toControle.SetFocus()
      toControle.SelStart = 0
      toControle.SelLength = 0
      toControle.SelText = tcValor
      toProximo.SetFocus()
      DOEVENTS
   ENDPROC

   PROCEDURE ConferirTextoExato(tcRecebido, tcEsperado, tcDescricao)
      THIS.Conferir(LEN(tcRecebido) = LEN(tcEsperado), tcDescricao + ": comprimento integral")
      THIS.Conferir(tcRecebido == tcEsperado, tcDescricao + ": conteudo integral sem padding")
   ENDPROC

   PROCEDURE TestarEntradaInterativa()
      LOCAL loForm, loPainel, loContexto, loFabrica, lnCaso, lcID, lcSecret
      LOCAL lcCnpj, lcTiquete, lcExpiracao, lcUrl
      loForm = CREATEOBJECT("Form")
      loForm.Width = 1240
      loForm.Height = 850
      loForm.NewObject("painelAACBS", "AACBSPainel", "aacbsinterface.prg")
      loPainel = loForm.painelAACBS
      TRY
         loForm.Show()
         DOEVENTS
         THIS.Conferir(loPainel.txtClientSecret.PasswordChar == "*", ;
            "Entrada interativa mantem segredo mascarado")

         FOR lnCaso = 1 TO 4
            DO CASE
            CASE lnCaso = 1
               lcID = "CLIENTE+/:=CURTO"
               lcSecret = "SEGREDO+/:=CURTO"
            CASE lnCaso = 2
               lcID = REPLICATE("I", 300) + "+/:=FIM"
               lcSecret = REPLICATE("S", 400) + "+/:=FIM"
            CASE lnCaso = 3
               lcID = REPLICATE("Id", 600) + "+/:=FIM"
               lcSecret = REPLICATE("Se", 750) + "+/:=FIM"
            OTHERWISE
               lcID = "  CLIENTE+/:=ESPACO  "
               lcSecret = " SEGREDO+/:=ESPACO "
            ENDCASE
            THIS.DigitarCampo(loPainel.txtClientID, lcID, loPainel.txtClientSecret)
            THIS.DigitarCampo(loPainel.txtClientSecret, lcSecret, loPainel.btnAutenticar)
            loContexto = loPainel.LerContexto()
            THIS.ConferirTextoExato(loContexto.ClientID, lcID, "Entrada interativa ClientID")
            THIS.ConferirTextoExato(loContexto.ClientSecret, lcSecret, "Entrada interativa ClientSecret")
            loFabrica = CREATEOBJECT("AACBSFabricaSimulada")
            loPainel.oFabrica = loFabrica
            loPainel.btnAutenticar.Click()
            THIS.Conferir(loFabrica.Chamadas = 1, "Entrada interativa autentica uma unica vez")
            THIS.ConferirTextoExato(loFabrica.UltimaConfiguracao.ClientID, lcID, ;
               "ClientID digitado chega integral a configuracao OAuth")
            THIS.ConferirTextoExato(loFabrica.UltimaConfiguracao.ClientSecret, lcSecret, ;
               "ClientSecret digitado chega integral a configuracao OAuth")
            THIS.Conferir(loPainel.cUltimoXML == "" AND NOT loPainel.btnSalvar.Enabled, ;
               "Entrada interativa OAuth nao disponibiliza XML para gravacao")
         ENDFOR

         * Estes campos tambem eram TextBox: perder foco nao pode acrescentar espacos.
         lcCnpj = "00000001"
         lcTiquete = "TIQUETE-INTERATIVO+/:="
         lcExpiracao = "2099-12-01T10:11:12.123456789-03:00"
         lcUrl = "https://storage.example.test/a%2Fb?sig=" + REPLICATE("u", 1200) + "&z=%2B&z=%20&raw=+"
         THIS.DigitarCampo(loPainel.txtCnpj, lcCnpj, loPainel.txtTiquete)
         THIS.DigitarCampo(loPainel.txtTiquete, lcTiquete, loPainel.txtExpiracao)
         THIS.DigitarCampo(loPainel.txtExpiracao, lcExpiracao, loPainel.txtUrl)
         THIS.DigitarCampo(loPainel.txtUrl, lcUrl, loPainel.btnBaixar)
         loContexto = loPainel.LerContexto()
         THIS.ConferirTextoExato(loContexto.Cnpj, lcCnpj, "CNPJ digitado preserva oito digitos")
         THIS.ConferirTextoExato(loContexto.Tiquete, lcTiquete, "Tiquete digitado nao recebe padding")
         THIS.ConferirTextoExato(loContexto.UrlAssinadaExpiraEm, lcExpiracao, ;
            "Expiracao digitada preserva fracao e fuso")
         THIS.ConferirTextoExato(loContexto.UrlAssinada, lcUrl, "URL digitada preserva assinatura longa")

         loFabrica = CREATEOBJECT("AACBSFabricaSimulada")
         loPainel.oFabrica = loFabrica
         loPainel.btnCreditos.Click()
         THIS.Conferir(loFabrica.Chamadas = 1, "Creditos apos digitacao faz uma unica chamada")
         THIS.ConferirTextoExato(loFabrica.UltimoModelo.Cnpj, lcCnpj, "CNPJ digitado chega integral ao pedido")
         THIS.ConferirTextoExato(loFabrica.UltimaConfiguracao.ClientID, lcID, "Creditos preserva ClientID digitado")
         THIS.ConferirTextoExato(loFabrica.UltimaConfiguracao.ClientSecret, lcSecret, "Creditos preserva segredo digitado")

         * A abertura atualiza o tiquete. Digitar novamente exercita o contexto de retomada.
         THIS.DigitarCampo(loPainel.txtTiquete, lcTiquete, loPainel.btnSituacao)
         loFabrica = CREATEOBJECT("AACBSFabricaSimulada")
         loPainel.oFabrica = loFabrica
         loPainel.btnSituacao.Click()
         THIS.Conferir(loFabrica.Chamadas = 1, "Situacao apos digitacao nao faz polling")
         THIS.ConferirTextoExato(loFabrica.UltimoModelo.TiqueteSolicitacao, lcTiquete, ;
            "Situacao usa tiquete digitado sem padding")
         THIS.ConferirTextoExato(loFabrica.UltimaConfiguracao.ClientID, lcID, "Situacao preserva ClientID digitado")
         THIS.ConferirTextoExato(loFabrica.UltimaConfiguracao.ClientSecret, lcSecret, "Situacao preserva segredo digitado")

         loFabrica = CREATEOBJECT("AACBSFabricaSimulada")
         loPainel.oFabrica = loFabrica
         loPainel.btnLink.Click()
         THIS.Conferir(loFabrica.Chamadas = 1, "Link apos digitacao faz uma unica chamada")
         THIS.ConferirTextoExato(loFabrica.UltimoModelo.TiqueteSolicitacao, lcTiquete, ;
            "Link usa tiquete digitado sem padding")
         THIS.ConferirTextoExato(loFabrica.UltimaConfiguracao.ClientID, lcID, "Link preserva ClientID digitado")
         THIS.ConferirTextoExato(loFabrica.UltimaConfiguracao.ClientSecret, lcSecret, "Link preserva segredo digitado")

         * O download deve funcionar sem credenciais e com URL/expiracao digitadas.
         THIS.DigitarCampo(loPainel.txtClientID, "", loPainel.txtClientSecret)
         THIS.DigitarCampo(loPainel.txtClientSecret, "", loPainel.txtExpiracao)
         THIS.DigitarCampo(loPainel.txtExpiracao, lcExpiracao, loPainel.txtUrl)
         THIS.DigitarCampo(loPainel.txtUrl, lcUrl, loPainel.btnBaixar)
         loFabrica = CREATEOBJECT("AACBSFabricaSimulada")
         loPainel.oFabrica = loFabrica
         loPainel.btnBaixar.Click()
         THIS.Conferir(loFabrica.Chamadas = 1, "Download apos digitacao faz uma unica chamada")
         THIS.ConferirTextoExato(loFabrica.UltimoModelo.Cnpj, lcCnpj, "Download preserva CNPJ digitado")
         THIS.ConferirTextoExato(loFabrica.UltimoModelo.TiqueteSolicitacao, lcTiquete, "Download preserva tiquete digitado")
         THIS.ConferirTextoExato(loFabrica.UltimoModelo.UrlAssinada, lcUrl, "Download preserva URL digitada integral")
         THIS.ConferirTextoExato(loFabrica.UltimoModelo.UrlAssinadaExpiraEmField, lcExpiracao, ;
            "Download preserva expiracao digitada integral")
         THIS.Conferir(loFabrica.UltimaConfiguracao.ClientID == "" AND loFabrica.UltimaConfiguracao.ClientSecret == "", ;
            "Download digitado nao inclui credenciais OAuth")
         THIS.Conferir(loPainel.txtClientSecret.PasswordChar == "*", "Segredo permanece mascarado apos foco e execucoes")
      FINALLY
         loForm.Release()
      ENDTRY
   ENDPROC

   PROCEDURE TestarDiagnosticoSeguro()
      LOCAL ARRAY laCenarios[6], laEtapas[6], laHTTP[6], laChamadas[6], laCodigos[6]
      LOCAL lnCaso, loContexto, loDiagnostico, loFabrica, loResultado, loErro
      LOCAL llCapturada, lnCodigoOriginal, loForm, loPainel, lcResumo, loLegado
      LOCAL ARRAY laHTTPInvalidos[5]
      laCenarios[1] = "diag_criar_servico"
      laCenarios[2] = "diag_executar_429"
      laCenarios[3] = "diag_resultado_201"
      laCenarios[4] = "diag_xml_202"
      laCenarios[5] = "diag_auth_aux"
      laCenarios[6] = "diag_http_quebrado"
      laEtapas[1] = "CRIAR_SERVICO"
      laEtapas[2] = "EXECUTAR_SERVICO"
      laEtapas[3] = "LER_RESULTADO_TIPADO"
      laEtapas[4] = "LER_XML_RETORNO"
      laEtapas[5] = "EXECUTAR_SERVICO"
      laEtapas[6] = "EXECUTAR_SERVICO"
      laHTTP[1] = 0
      laHTTP[2] = 429
      laHTTP[3] = 201
      laHTTP[4] = 202
      laHTTP[5] = 0
      laHTTP[6] = 0
      laChamadas[1] = 0
      laChamadas[2] = 1
      laChamadas[3] = 1
      laChamadas[4] = 1
      laChamadas[5] = 1
      laChamadas[6] = 1
      laCodigos[1] = 1098
      laCodigos[2] = 1098
      laCodigos[3] = 1734
      laCodigos[4] = 1734
      laCodigos[5] = 1098
      laCodigos[6] = 1098

      FOR lnCaso = 1 TO ALEN(laCenarios)
         loContexto = THIS.Contexto()
         loDiagnostico = NEWOBJECT("AACBSDiagnostico", "aacbscomum.prg")
         loContexto.Diagnostico = loDiagnostico
         loFabrica = CREATEOBJECT("AACBSFabricaSimulada")
         loFabrica.Cenario = laCenarios[lnCaso]
         llCapturada = .F.
         lnCodigoOriginal = 0
         TRY
            loResultado = AACBSConsultarCreditos(loContexto, loFabrica)
         CATCH TO loErro
            llCapturada = .T.
            lnCodigoOriginal = loErro.ErrorNo
            IF loFabrica.CodigoOriginal > 0
               THIS.Conferir(loErro.ErrorNo = loFabrica.CodigoOriginal, "Helper propaga numero VFP original sem embrulhar")
               THIS.Conferir(loErro.Message == loFabrica.MensagemOriginal, "Helper propaga mensagem sintetica original sem substituir")
            ENDIF
         ENDTRY
         THIS.Conferir(llCapturada, "Diagnostico preserva falha original: " + laCenarios[lnCaso])
         THIS.Conferir(loDiagnostico.Etapa == laEtapas[lnCaso], "Diagnostico identifica fase: " + laCenarios[lnCaso])
         THIS.Conferir(loDiagnostico.HttpStatusCode = laHTTP[lnCaso], "Diagnostico preserva HTTP da mesma chamada: " + laCenarios[lnCaso])
         THIS.Conferir(loDiagnostico.CodigoVFP = lnCodigoOriginal, "Diagnostico registra codigo numerico original: " + laCenarios[lnCaso])
         THIS.Conferir(loFabrica.Chamadas = laChamadas[lnCaso], "Diagnostico nao repete chamada: " + laCenarios[lnCaso])
         IF laCenarios[lnCaso] == "diag_http_quebrado"
            * O getter HTTP falha com 1734, mas a operacao original falhou com 1098.
            THIS.Conferir(lnCodigoOriginal = 1098, "Falha ao ler HTTP nao substitui excecao original")
         ENDIF
         THIS.Conferir(NOT PEMSTATUS(loDiagnostico, "Xml", 5) AND ;
            NOT PEMSTATUS(loDiagnostico, "Servico", 5) AND ;
            NOT PEMSTATUS(loDiagnostico, "Configuracao", 5), "Diagnostico nao retenciona objetos ou corpo fiscal")
      ENDFOR

      * Reaproveitar observador nao pode reaproveitar status de outra operacao.
      loContexto = THIS.Contexto()
      loDiagnostico.HttpStatusCode = 201
      loDiagnostico.CodigoVFP = 1734
      loDiagnostico.Etapa = "SENTINELA-FASE-ANTERIOR"
      loContexto.Diagnostico = loDiagnostico
      loFabrica = CREATEOBJECT("AACBSFabricaSimulada")
      loFabrica.Cenario = "diag_auth_aux"
      TRY
         loResultado = AACBSConsultarCreditos(loContexto, loFabrica)
      CATCH TO loErro
      ENDTRY
      THIS.Conferir(loDiagnostico.HttpStatusCode = 0, "Observador reutilizado limpa HTTP anterior")
      THIS.Conferir(loDiagnostico.CodigoVFP = 1098, "Observador reutilizado registra codigo da falha atual")
      THIS.Conferir(loDiagnostico.Etapa == "EXECUTAR_SERVICO", "Observador reutilizado registra fase da chamada atual")

      * Contextos de integradores anteriores podem nao ter a propriedade opcional.
      loLegado = CREATEOBJECT("Empty")
      ADDPROPERTY(loLegado, "ClientID", loContexto.ClientID)
      ADDPROPERTY(loLegado, "ClientSecret", loContexto.ClientSecret)
      ADDPROPERTY(loLegado, "Cnpj", loContexto.Cnpj)
      loFabrica = CREATEOBJECT("AACBSFabricaSimulada")
      loResultado = AACBSConsultarCreditos(loLegado, loFabrica)
      THIS.Conferir(loResultado.Tiquete == "TIQUETE-SINTETICO" AND loFabrica.Chamadas = 1, ;
         "Contexto legado sem diagnostico continua executando uma vez")

      loContexto = THIS.Contexto()
      loContexto.Diagnostico = CREATEOBJECT("AACBSDiagnosticoQuebrado")
      loFabrica = CREATEOBJECT("AACBSFabricaSimulada")
      loResultado = AACBSConsultarCreditos(loContexto, loFabrica)
      THIS.Conferir(loResultado.Tiquete == "TIQUETE-SINTETICO" AND loFabrica.Chamadas = 1, ;
         "Falha ao escrever metadados opcionais nao impede a operacao")

      laHTTPInvalidos[1] = 99
      laHTTPInvalidos[2] = 600
      laHTTPInvalidos[3] = 200.5
      laHTTPInvalidos[4] = "201"
      laHTTPInvalidos[5] = .T.
      FOR lnCaso = 1 TO ALEN(laHTTPInvalidos)
         loContexto = THIS.Contexto()
         loDiagnostico = NEWOBJECT("AACBSDiagnostico", "aacbscomum.prg")
         loContexto.Diagnostico = loDiagnostico
         loFabrica = CREATEOBJECT("AACBSFabricaSimulada")
         loFabrica.Cenario = "diag_http_invalido"
         loFabrica.HttpDiagnostico = laHTTPInvalidos[lnCaso]
         TRY
            loResultado = AACBSConsultarCreditos(loContexto, loFabrica)
         CATCH TO loErro
         ENDTRY
         THIS.Conferir(loDiagnostico.HttpStatusCode = 0, "HTTP diagnostico exige inteiro numerico entre 100 e 599")
         THIS.Conferir(loFabrica.Chamadas = 1, "HTTP invalido nao provoca nova execucao")
      ENDFOR

      loForm = CREATEOBJECT("Form")
      loForm.Width = 1240
      loForm.Height = 850
      loForm.NewObject("painelAACBS", "AACBSPainel", "aacbsinterface.prg")
      loPainel = loForm.painelAACBS
      TRY
         loForm.Show()
         DOEVENTS
         loContexto = THIS.Contexto()
         loPainel.txtClientID.Value = loContexto.ClientID
         loPainel.txtClientSecret.Value = loContexto.ClientSecret
         loPainel.txtCnpj.Value = loContexto.Cnpj
         loPainel.txtTiquete.Value = loContexto.Tiquete
         FOR lnCaso = 1 TO ALEN(laCenarios)
            * Uma chamada anterior de debitos nao pode fornecer HTTP ao erro de creditos.
            loFabrica = CREATEOBJECT("AACBSFabricaSimulada")
            loPainel.oFabrica = loFabrica
            loPainel.btnDebitos.Click()
            THIS.Conferir(loFabrica.Chamadas = 1, "Diagnostico UI prepara debitos sem repetir")
            loFabrica = CREATEOBJECT("AACBSFabricaSimulada")
            loFabrica.Cenario = laCenarios[lnCaso]
            loPainel.oFabrica = loFabrica
            loPainel.btnCreditos.Click()
            lcResumo = loPainel.txtRetorno.Value
            THIS.Conferir(("Etapa: " + laEtapas[lnCaso] + CHR(13)) $ lcResumo, "UI exibe fase sanitizada: " + laCenarios[lnCaso])
            THIS.Conferir(("Codigo VFP: " + TRANSFORM(laCodigos[lnCaso]) + CHR(13)) $ lcResumo, ;
               "UI exibe somente codigo VFP numerico da falha atual")
            THIS.Conferir(loFabrica.Chamadas = laChamadas[lnCaso], "UI nao repete creditos apos falha")
            THIS.Conferir(NOT loPainel.btnSalvar.Enabled AND loPainel.cUltimoXML == "", "UI falha nao permite salvar corpo intermediario")
            THIS.Conferir(NOT "SENTINELA" $ lcResumo AND NOT "CLIENTE-SINTETICO" $ lcResumo AND ;
               NOT "SEGREDO-SINTETICO" $ lcResumo AND NOT "storage.example.test" $ lcResumo AND ;
               NOT "Authorization" $ lcResumo AND NOT "access_token" $ lcResumo, "UI diagnostico nao exibe dados ou erro bruto")
            IF laHTTP[lnCaso] > 0
               THIS.Conferir(("HTTP fiscal/download: " + TRANSFORM(laHTTP[lnCaso]) + CHR(13)) $ lcResumo, ;
                  "UI exibe HTTP conhecido da mesma chamada")
            ELSE
               THIS.Conferir("HTTP fiscal/download: nao informado" $ lcResumo AND ;
                  NOT "200" $ lcResumo AND NOT "401" $ lcResumo, "UI nao reutiliza HTTP anterior nem atribui HTTP OAuth ao fiscal")
            ENDIF
         ENDFOR

         loErro = CREATEOBJECT("Empty")
         ADDPROPERTY(loErro, "ErrorNo", 1098)
         ADDPROPERTY(loErro, "Message", "SENTINELA-EXCECAO-ARBITRARIA")
         ADDPROPERTY(loErro, "Details", "SENTINELA-DETALHE-ARBITRARIO")
         loDiagnostico = NEWOBJECT("AACBSDiagnostico", "aacbscomum.prg")
         loDiagnostico.Etapa = "EXECUTAR_SERVICO_SENTINELA-FASE"
         loDiagnostico.HttpStatusCode = "201"
         loPainel.MostrarFalhaSegura(loErro, loDiagnostico, "creditos")
         lcResumo = loPainel.txtRetorno.Value
         THIS.Conferir("Etapa: NAO_IDENTIFICADA" $ lcResumo, "UI nao aceita prefixo de fase da whitelist")
         THIS.Conferir("HTTP fiscal/download: nao informado" $ lcResumo, "UI nao interpreta texto como status HTTP")
         THIS.Conferir(NOT "SENTINELA" $ lcResumo, "UI nao exibe fase ou excecao arbitrarias")

         loErro.ErrorNo = "SENTINELA-CODIGO-ARBITRARIO"
         loDiagnostico.Etapa = "APRESENTAR_RESULTADO"
         loDiagnostico.HttpStatusCode = 201
         loDiagnostico.CodigoVFP = "SENTINELA-CODIGO-DIAGNOSTICO"
         loPainel.MostrarFalhaSegura(loErro, loDiagnostico, "creditos")
         lcResumo = loPainel.txtRetorno.Value
         THIS.Conferir("Etapa: APRESENTAR_RESULTADO" $ lcResumo, "UI permite fase local de apresentacao")
         THIS.Conferir(NOT "SENTINELA" $ lcResumo, "UI codigo VFP exige valor numerico")

         loErro.ErrorNo = 2071
         loDiagnostico.Etapa = "EXECUTAR_SERVICO"
         loDiagnostico.CodigoVFP = 1426
         loPainel.MostrarFalhaSegura(loErro, loDiagnostico, "creditos")
         THIS.Conferir(("Codigo VFP: 1426" + CHR(13)) $ loPainel.txtRetorno.Value, ;
            "UI prefere codigo original capturado ao codigo externo de rethrow")

         loFabrica = CREATEOBJECT("AACBSFabricaSimulada")
         loFabrica.Cenario = "diag_auth_aux"
         loPainel.oFabrica = loFabrica
         loPainel.btnAutenticar.Click()
         lcResumo = loPainel.txtRetorno.Value
         THIS.Conferir("HTTP autenticacao: nao informado" $ lcResumo AND ;
            NOT "HTTP fiscal/download:" $ lcResumo, "UI autenticar usa canal HTTP separado do fiscal")
         THIS.Conferir(loFabrica.Chamadas = 1, "UI falha da autenticacao explicita nao repete pedido")
      FINALLY
         loForm.Release()
      ENDTRY
   ENDPROC

   FUNCTION ContarBotoes(toContainer)
      LOCAL lnTotal, loControle
      lnTotal = 0
      IF PEMSTATUS(toContainer, "ControlCount", 5)
         FOR EACH loControle IN toContainer.Controls
            IF UPPER(loControle.BaseClass) == "COMMANDBUTTON"
               lnTotal = lnTotal + 1
            ENDIF
            lnTotal = lnTotal + THIS.ContarBotoes(loControle)
         ENDFOR
      ENDIF
      RETURN lnTotal
   ENDFUNC

   FUNCTION BotoesCabem(toContainer)
      LOCAL llCabem, loControle, lnWidth, lnHeight
      llCabem = .T.
      IF PEMSTATUS(toContainer, "ControlCount", 5)
         IF UPPER(toContainer.BaseClass) == "PAGE"
            lnWidth = toContainer.Parent.PageWidth
            lnHeight = toContainer.Parent.PageHeight
         ELSE
            lnWidth = toContainer.Width
            lnHeight = toContainer.Height
         ENDIF
         FOR EACH loControle IN toContainer.Controls
            IF UPPER(loControle.BaseClass) == "COMMANDBUTTON"
               llCabem = llCabem AND loControle.Left >= 0 AND loControle.Top >= 0 AND ;
                  loControle.Left + loControle.Width <= lnWidth AND ;
                  loControle.Top + loControle.Height <= lnHeight
            ENDIF
            llCabem = llCabem AND THIS.BotoesCabem(loControle)
         ENDFOR
      ENDIF
      RETURN llCabem
   ENDFUNC

   PROCEDURE TestarFormularioReal()
      LOCAL loForm, loPainel
      * Carregar o SCX real copiado. Init constroi a aba; nao executar main nem cliques legados.
      DO FORM Forms\formprincipal.scx NAME loForm LINKED NOSHOW
      TRY
         loForm.pgfDocumentos.ActivePage = 2
         loForm.Show()
         DOEVENTS
         THIS.Conferir(loForm.pgfDocumentos.PageCount = 2, "SCX possui abas de documentos e AACBS")
         THIS.Conferir(THIS.ContarBotoes(loForm.pgfDocumentos.pagDocumentos) = 61, "SCX preserva 61 botoes dos documentos anteriores")
         THIS.Conferir(THIS.BotoesCabem(loForm.pgfDocumentos.pagDocumentos), "SCX botoes antigos cabem na aba")
         loPainel = loForm.pgfDocumentos.pagAACBS.painelAACBS
         THIS.Log = THIS.Log + "SCX: Form=" + TRANSFORM(loForm.Width) + "x" + TRANSFORM(loForm.Height) + ;
            " Pagina=" + TRANSFORM(loForm.pgfDocumentos.PageWidth) + "x" + TRANSFORM(loForm.pgfDocumentos.PageHeight) + ;
            " Painel=" + TRANSFORM(loPainel.Width) + "x" + TRANSFORM(loPainel.Height) + ;
            " RetornoBottom=" + TRANSFORM(loPainel.txtRetorno.Top + loPainel.txtRetorno.Height) + ;
            " SalvarBottom=" + TRANSFORM(loPainel.btnSalvar.Top + loPainel.btnSalvar.Height) + CHR(13) + CHR(10)
         THIS.Conferir(THIS.ContarBotoes(loPainel) = 7, "SCX carrega sete botoes AACBS")
         THIS.Conferir(loPainel.Width = loForm.pgfDocumentos.PageWidth, "SCX painel acompanha largura da aba")
         THIS.Conferir(loPainel.Height = loForm.pgfDocumentos.PageHeight, "SCX painel acompanha altura da aba")
         THIS.Conferir(loPainel.Visible AND loPainel.txtRetorno.Visible AND loPainel.btnSalvar.Visible, "SCX controles visiveis apos ativar aba")
         THIS.Conferir(THIS.BotoesCabem(loPainel), "SCX botoes AACBS cabem no painel")
         THIS.Conferir(loPainel.txtRetorno.Height > 0, "SCX retorno inicia com altura positiva")
         THIS.Conferir(loPainel.txtRetorno.Top + loPainel.txtRetorno.Height <= loPainel.Height, "SCX retorno cabe na abertura inicial")
         THIS.Conferir(loPainel.btnSalvar.Top + loPainel.btnSalvar.Height <= loPainel.Height, "SCX botao salvar cabe na abertura inicial")
         THIS.Conferir(loPainel.txtRetorno.Left + loPainel.txtRetorno.Width <= loPainel.Width, "SCX retorno cabe horizontalmente")
         THIS.Conferir(loPainel.txtClientSecret.Value == "" AND loPainel.txtClientSecret.PasswordChar == "*", "SCX inicia segredo vazio e mascarado")
         THIS.Conferir(ISNULL(loPainel.oFabrica), "SCX construcao nao inicia objetos fiscais")
      FINALLY
         loForm.Release()
      ENDTRY
   ENDPROC
ENDDEFINE

DEFINE CLASS AACBSFabricaSimulada AS Custom
   Criacoes = 0
   Chamadas = 0
   UltimoServico = ""
   UltimoModelo = .NULL.
   UltimaConfiguracao = .NULL.
   Cenario = ""
   CodigoOAuth = "invalid_client"
   HttpOAuth = 400
   HttpDiagnostico = 0
   CodigoOriginal = 0
   MensagemOriginal = ""

   PROCEDURE DefinirErroEsperado(tcMensagem)
      LOCAL loErro
      * Captura somente uma sentinela local, para comparar o erro sem logar texto.
      TRY
         ERROR tcMensagem
      CATCH TO loErro
         THIS.CodigoOriginal = loErro.ErrorNo
         THIS.MensagemOriginal = loErro.Message
      ENDTRY
   ENDPROC

   FUNCTION Criar(tcProgID)
      LOCAL loObjeto
      THIS.Criacoes = THIS.Criacoes + 1
      DO CASE
      CASE tcProgID == "Unimake.Business.DFe.Servicos.Configuracao"
         loObjeto = CREATEOBJECT("AACBSConfiguracaoSimulada")
      CASE LEFT(tcProgID, 36) == "Unimake.Business.DFe.Servicos.AACBS."
         IF THIS.Cenario == "diag_criar_servico"
            THIS.DefinirErroEsperado("SENTINELA-CRIAR-SERVICO")
            ERROR "SENTINELA-CRIAR-SERVICO"
         ENDIF
         IF LEFT(THIS.Cenario, 5) == "diag_"
            loObjeto = CREATEOBJECT("AACBSServicoDiagnosticoSimulado", THIS, tcProgID)
         ELSE
            loObjeto = CREATEOBJECT("AACBSServicoSimulado", THIS, tcProgID)
         ENDIF
      CASE LEFT(tcProgID, 31) == "Unimake.Business.DFe.Xml.AACBS."
         loObjeto = CREATEOBJECT("AACBSModeloSimulado")
         loObjeto.ProgID = tcProgID
      OTHERWISE
         ERROR "ProgID nao previsto pelo teste offline."
      ENDCASE
      RETURN loObjeto
   ENDFUNC
ENDDEFINE

DEFINE CLASS AACBSConfiguracaoSimulada AS Custom
   TipoDFe = 0
   TipoAmbiente = 0
   HasProxy = .T.
   ClientID = ""
   ClientSecret = ""
ENDDEFINE

DEFINE CLASS AACBSModeloSimulado AS Custom
   ProgID = ""
   Versao = ""
   Cnpj = ""
   UrlRetorno = ""
   TiqueteSolicitacao = ""
   UrlAssinada = ""
   UrlAssinadaExpiraEmField = ""
   TipoConsulta = 0
ENDDEFINE

FUNCTION AACBSRetornoSintetico
   LOCAL loRetorno
   * Empty permite a propriedade OAuth Error; Custom ja possui o evento Error.
   loRetorno = CREATEOBJECT("Empty")
   ADDPROPERTY(loRetorno, "TiqueteSolicitacao", "TIQUETE-SINTETICO")
   ADDPROPERTY(loRetorno, "Situacao", 2)
   ADDPROPERTY(loRetorno, "UrlAssinada", "https://storage.example.test/a%2Fb?sig=TESTE%2F%3D&z=%2B&z=%20")
   ADDPROPERTY(loRetorno, "UrlAssinadaExpiraEmField", "2099-12-01T10:11:12.123456789-03:00")
   ADDPROPERTY(loRetorno, "Error", "")
   ADDPROPERTY(loRetorno, "AccessToken", "SENTINELA-TOKEN")
   ADDPROPERTY(loRetorno, "TokenType", "Bearer")
   ADDPROPERTY(loRetorno, "ErrorDescription", "SENTINELA-DESCRICAO-REMOTA")
   ADDPROPERTY(loRetorno, "ErrorUri", "SENTINELA-URI-REMOTA")
   RETURN loRetorno
ENDFUNC

DEFINE CLASS AACBSServicoSimulado AS Custom
   Fabrica = .NULL.
   ProgID = ""
   HttpStatusCode = 200
   Result = .NULL.
   RetornoWSString = ""
   cXmlFiscal = ""

   PROCEDURE Init(toFabrica, tcProgID)
      THIS.Fabrica = toFabrica
      THIS.ProgID = tcProgID
   ENDPROC

   PROCEDURE Executar(toModelo, toConfiguracao)
      THIS.Fabrica.Chamadas = THIS.Fabrica.Chamadas + 1
      THIS.Fabrica.UltimoServico = THIS.ProgID
      THIS.Fabrica.UltimoModelo = toModelo
      THIS.Fabrica.UltimaConfiguracao = toConfiguracao
      IF THIS.Fabrica.Cenario == "falha"
         ERROR "SENTINELA-EXCECAO-SINTETICA"
      ENDIF
      THIS.Result = AACBSRetornoSintetico()
      THIS.cXmlFiscal = "<retBaixarArquivoRetorno><retArquivoCreditos><apuracao /></retArquivoCreditos></retBaixarArquivoRetorno>"
      IF THIS.Fabrica.Cenario == "fiscal"
         THIS.HttpStatusCode = 403
         THIS.cXmlFiscal = "<retConsultarCreditos><codigoErro>NEGADO-SINTETICO</codigoErro></retConsultarCreditos>"
         THIS.Result.TiqueteSolicitacao = ""
      ENDIF
      IF ".Autenticar" $ THIS.ProgID
         IF THIS.Fabrica.Cenario == "cache"
            THIS.HttpStatusCode = 0
         ENDIF
         IF THIS.Fabrica.Cenario == "oauth"
            THIS.HttpStatusCode = THIS.Fabrica.HttpOAuth
            THIS.Result.Error = THIS.Fabrica.CodigoOAuth
         ENDIF
      ENDIF
   ENDPROC

   FUNCTION RetornoWSString_Access()
      IF ".Autenticar" $ THIS.ProgID
         ERROR "XML OAuth nao deve ser acessado pelo exemplo."
      ENDIF
      RETURN THIS.cXmlFiscal
   ENDFUNC
ENDDEFINE

* Falhas locais controladas: nao usa COM fiscal, HTTP real ou corpo remoto.
DEFINE CLASS AACBSServicoDiagnosticoSimulado AS Custom
   Fabrica = .NULL.
   ProgID = ""
   HttpStatusCode = 0
   Result = .NULL.
   RetornoWSString = ""
   nHttpFiscal = 0
   oResultado = .NULL.

   PROCEDURE Init(toFabrica, tcProgID)
      THIS.Fabrica = toFabrica
      THIS.ProgID = tcProgID
   ENDPROC

   PROCEDURE Executar(toModelo, toConfiguracao)
      THIS.Fabrica.Chamadas = THIS.Fabrica.Chamadas + 1
      THIS.Fabrica.UltimoServico = THIS.ProgID
      THIS.Fabrica.UltimoModelo = toModelo
      THIS.Fabrica.UltimaConfiguracao = toConfiguracao
      DO CASE
      CASE THIS.Fabrica.Cenario == "diag_executar_429"
         THIS.nHttpFiscal = 429
         THIS.Fabrica.DefinirErroEsperado("SENTINELA-EXCECAO-REMOTA-429")
         ERROR "SENTINELA-EXCECAO-REMOTA-429"
      CASE THIS.Fabrica.Cenario == "diag_auth_aux"
         * Apenas texto arbitrario cita OAuth401: nao e HTTP fiscal conhecido.
         THIS.Fabrica.DefinirErroEsperado("SENTINELA-OAUTH-AUXILIAR-401-access_token-Authorization")
         ERROR "SENTINELA-OAUTH-AUXILIAR-401-access_token-Authorization"
      CASE THIS.Fabrica.Cenario == "diag_http_quebrado"
         THIS.Fabrica.DefinirErroEsperado("SENTINELA-EXCECAO-ORIGINAL")
         ERROR "SENTINELA-EXCECAO-ORIGINAL"
      CASE THIS.Fabrica.Cenario == "diag_http_invalido"
         THIS.nHttpFiscal = THIS.Fabrica.HttpDiagnostico
         THIS.Fabrica.DefinirErroEsperado("SENTINELA-EXCECAO-HTTP-INVALIDO")
         ERROR "SENTINELA-EXCECAO-HTTP-INVALIDO"
      CASE THIS.Fabrica.Cenario == "diag_resultado_201"
         THIS.nHttpFiscal = 201
      CASE THIS.Fabrica.Cenario == "diag_xml_202"
         THIS.nHttpFiscal = 202
      ENDCASE
      THIS.oResultado = AACBSRetornoSintetico()
   ENDPROC

   FUNCTION HttpStatusCode_Access()
      IF THIS.Fabrica.Cenario == "diag_http_quebrado"
         ERROR 1734
      ENDIF
      RETURN THIS.nHttpFiscal
   ENDFUNC

   FUNCTION Result_Access()
      IF THIS.Fabrica.Cenario == "diag_resultado_201"
         ERROR 1734
      ENDIF
      RETURN THIS.oResultado
   ENDFUNC

   FUNCTION RetornoWSString_Access()
      IF THIS.Fabrica.Cenario == "diag_xml_202"
         ERROR 1734
      ENDIF
      RETURN "<retConsultarCreditos><codigoErro>SENTINELA-XML-REMOTO</codigoErro></retConsultarCreditos>"
   ENDFUNC
ENDDEFINE

DEFINE CLASS AACBSDiagnosticoQuebrado AS Custom
   Etapa = ""
   HttpStatusCode = 0
   CodigoVFP = 0

   PROCEDURE Etapa_Assign(tuValor)
      ERROR "SENTINELA-METADADO-FASE"
   ENDPROC
   PROCEDURE HttpStatusCode_Assign(tuValor)
      ERROR "SENTINELA-METADADO-HTTP"
   ENDPROC
   PROCEDURE CodigoVFP_Assign(tuValor)
      ERROR "SENTINELA-METADADO-CODIGO"
   ENDPROC
ENDDEFINE
