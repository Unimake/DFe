* Testes dos PRGs reais com fabrica COM e exibicao substituidas na compilacao.
* Nao usa registro COM, credenciais reais, rede ou arquivos fiscais.
#include "AACBS.ch"
#include "hbclass.ch"

Static aExecucoes := {}
Static cCenario := ""
Static cExibido := ""
Static nAssercoes := 0
Static aFalhas := {}

Function Main()
   Local aContexto, oChamada, oConfiguracao, oProtecao, oErro
   Local lProtegido := .F.

   * Sem a macro de substituicao, encerra antes de qualquer servico da DLL.
   Try
      oProtecao := CreateObject("AACBS.TESTE.OFFLINE")
      lProtegido := ValType(oProtecao) == "O"
   Catch oErro
      lProtegido := .F.
   End
   If !lProtegido
      OutStd("Teste nao compilado com a fabrica simulada. Execucao bloqueada." + Chr(13) + Chr(10))
      ErrorLevel(2)
      Return NIL
   Endif

   aContexto := ContextoTeste()
   oConfiguracao := AACBSCriarConfiguracao(aContexto, .T.)
   Conferir(oConfiguracao:TipoAmbiente == 1, "Ambiente Producao Beta")
   Conferir(!oConfiguracao:HasProxy, "Conexao direta explicita")
   Conferir(oConfiguracao:ClientID == aContexto[AACBS_CLIENT_ID], "Client ID preservado")
   Conferir(oConfiguracao:ClientSecret == aContexto[AACBS_CLIENT_SECRET], "Client Secret preservado")

   Reiniciar("")
   AACBSConsultarDebitos(aContexto)
   Conferir(Len(aExecucoes) == 1, "Debitos executa uma vez")
   oChamada := aExecucoes[1]
   Conferir(oChamada[1] == "Unimake.Business.DFe.Servicos.AACBS.ConsultarDebitos", "Servico debitos")
   Conferir(oChamada[2]:Cnpj == "00000001", "Base com zeros preservados")
   Conferir(oChamada[2]:UrlRetorno == "", "Sem webhook inventado")
   Conferir(aContexto[AACBS_TIPO] == 1, "Debitos atualiza familia")
   Conferir(aContexto[AACBS_TIQUETE] == "TIQUETE-SINTETICO", "Abertura preserva tiquete")
   Conferir(Empty(aContexto[AACBS_URL]) .and. Empty(aContexto[AACBS_EXPIRACAO]), "Abertura limpa link anterior")

   Reiniciar("")
   AACBSConsultarCreditos(aContexto)
   Conferir(Len(aExecucoes) == 1, "Creditos executa uma vez")
   Conferir(aExecucoes[1][1] == "Unimake.Business.DFe.Servicos.AACBS.ConsultarCreditos", "Servico creditos")
   Conferir(aContexto[AACBS_TIPO] == 2, "Creditos atualiza familia")

   Reiniciar("")
   AACBSConsultarSituacao(aContexto)
   Conferir(Len(aExecucoes) == 1, "Situacao sem polling")
   Conferir(aExecucoes[1][2]:TiqueteSolicitacao == aContexto[AACBS_TIQUETE], "Situacao usa tiquete original")
   Conferir(Empty(aExecucoes[1][2]:Cnpj), "Situacao nao inventa CNPJ no pedido")

   Reiniciar("")
   AACBSConsultarLink(aContexto)
   Conferir(Len(aExecucoes) == 1, "Link executa uma vez")
   Conferir(aContexto[AACBS_URL] == UrlTeste(), "Query assinada preservada integralmente")
   Conferir(aContexto[AACBS_EXPIRACAO] == ExpiracaoTeste(), "Expiracao preserva fracao e fuso")

   aContexto[AACBS_CLIENT_ID] := ""
   aContexto[AACBS_CLIENT_SECRET] := ""
   Reiniciar("")
   AACBSBaixarArquivo(aContexto)
   Conferir(Len(aExecucoes) == 1, "Download nao autentica")
   oChamada := aExecucoes[1]
   Conferir(oChamada[1] == "Unimake.Business.DFe.Servicos.AACBS.BaixarArquivoRetorno", "Servico download")
   Conferir(Empty(oChamada[3]:ClientID) .and. Empty(oChamada[3]:ClientSecret), "Download sem credenciais")
   Conferir(oChamada[2]:UrlAssinada == UrlTeste(), "Download preserva URL")
   Conferir(oChamada[2]:UrlAssinadaExpiraEmField == ExpiracaoTeste(), "Download copia expiracao")
   Conferir(oChamada[2]:TipoConsulta == 2, "Download preserva familia")
   Conferir(oChamada[2]:Cnpj == "00000001", "Download preserva base")
   Conferir("<apuracao />" $ aContexto[AACBS_XML], "Retorno vazio permanece XML")

   aContexto[AACBS_EXPIRACAO] := ""
   Reiniciar("")
   AACBSBaixarArquivo(aContexto)
   Conferir(Len(aExecucoes) == 1, "Download sem expiracao executa uma vez")
   Conferir(aExecucoes[1][2]:UrlAssinadaExpiraEmField == NIL, "Expiracao opcional nao e inventada")

   aContexto := ContextoTeste()
   Reiniciar("")
   AACBSAutenticar(aContexto)
   Conferir(Len(aExecucoes) == 1, "Autenticar executa uma vez")
   Conferir(Empty(aContexto[AACBS_XML]), "Autenticar nao permite salvar token")
   Conferir(!("SENTINELA" $ cExibido), "Autenticar nao exibe token ou segredo")
   Conferir("Token utilizavel: sim" $ cExibido, "Resumo informa token disponivel")

   Reiniciar("cache")
   AACBSAutenticar(aContexto)
   Conferir("nenhuma chamada HTTP" $ cExibido, "HTTP zero e apresentado como cache")
   Conferir(!("HTTP 0" $ cExibido), "Cache nao inventa status remoto")

   Reiniciar("oauth")
   AACBSAutenticar(aContexto)
   Conferir("invalid_client" $ cExibido, "Codigo OAuth conhecido disponivel")
   Conferir(!("SENTINELA" $ cExibido), "Descricao OAuth nao e exibida")

   Reiniciar("oauth-desconhecido")
   AACBSAutenticar(aContexto)
   Conferir(!("SENTINELA" $ cExibido), "Codigo arbitrario nao e exibido")
   Conferir(AACBSCodigoOAuth("INVALID_CLIENT") == "", "Whitelist OAuth exige codigo exato")

   Reiniciar("falha")
   AACBSConsultarCreditos(aContexto)
   Conferir(Len(aExecucoes) == 1, "Falha nao provoca repeticao")
   Conferir(!("SENTINELA" $ cExibido), "Excecao COM nao vaza mensagem remota")
   Conferir(Empty(aContexto[AACBS_XML]), "Falha nao deixa XML antigo para salvar")

   aContexto[AACBS_URL] := UrlTeste()
   aContexto[AACBS_EXPIRACAO] := ExpiracaoTeste()
   AACBSAtualizarContexto(aContexto, "00000002", 1, "OUTRO-TIQUETE")
   Conferir(Empty(aContexto[AACBS_URL]) .and. Empty(aContexto[AACBS_EXPIRACAO]), "Mudanca de contexto invalida link")
   aContexto[AACBS_TIQUETE] := "ABC"
   aContexto[AACBS_URL] := UrlTeste()
   aContexto[AACBS_EXPIRACAO] := ExpiracaoTeste()
   Set Exact Off
   AACBSAtualizarContexto(aContexto, "00000002", 1, "ABCD")
   Conferir(Empty(aContexto[AACBS_URL]) .and. Empty(aContexto[AACBS_EXPIRACAO]), "Tiquete com prefixo igual tambem invalida link")

   aContexto[AACBS_CNPJ] := "00000001000100"
   Reiniciar("")
   AACBSConsultarCreditos(aContexto)
   Conferir(Empty(aExecucoes), "Base de quatorze digitos rejeitada sem truncar")
   aContexto := ContextoTeste()
   aContexto[AACBS_TIPO] := 3
   Reiniciar("")
   AACBSBaixarArquivo(aContexto)
   Conferir(Empty(aExecucoes), "Familia pendente bloqueada sem executar")

   TestarEntradaURLLonga()
   TestarDiagnosticoSeguro()

   OutStd(Chr(13) + Chr(10) + "AACBS offline: " + LTrim(Str(nAssercoes)) + " verificacoes; " + LTrim(Str(Len(aFalhas))) + " falhas." + Chr(13) + Chr(10))
   AEval(aFalhas, {| cFalha | OutStd("FALHOU: " + cFalha + Chr(13) + Chr(10))})
   ErrorLevel(IIf(Empty(aFalhas), 0, 1))
Return NIL

Static Procedure TestarDiagnosticoSeguro()
   Local aCaso, aContexto
   Local aCasos := { ;
      { "falha-config", "Criacao/configuracao", 0 }, ;
      { "falha-modelo", "Criacao/preenchimento", 0 }, ;
      { "falha-servico", "Criacao do objeto COM do servico", 0 }, ;
      { "falha", "Executar da DLL", 1 }, ;
      { "falha-com", "Executar da DLL", 1 }, ;
      { "falha-retorno", "Leitura local do retorno", 1 }, ;
      { "falha-apresentacao", "Apresentacao local do retorno", 1 } }
   For Each aCaso In aCasos
      aContexto := ContextoTeste()
      Reiniciar(aCaso[1])
      AACBSConsultarDebitos(aContexto)
      Conferir(aCaso[2] $ cExibido, "Diagnostico informa etapa: " + aCaso[1])
      Conferir(Len(aExecucoes) == aCaso[3], "Diagnostico nao repete chamada: " + aCaso[1])
      Conferir(!("SENTINELA" $ cExibido), "Diagnostico nao expoe descricao/operacao/argumentos: " + aCaso[1])
      If aCaso[1] == "falha-retorno" .or. aCaso[1] == "falha-apresentacao"
         Conferir(!Empty(aContexto[AACBS_XML]), "Falha local preserva XML apos Executar: " + aCaso[1])
         Conferir("XML fiscal preservado" $ cExibido, "Diagnostico orienta recuperar retorno: " + aCaso[1])
      Else
         Conferir(Empty(aContexto[AACBS_XML]), "Falha anterior ao retorno nao preserva XML antigo: " + aCaso[1])
      Endif
   Next
   Conferir("SubCode=" $ cExibido, "Erro local apresenta codigo numerico")

   Reiniciar("")
   AACBSExibirFalha(ErroSintetico(), 4, .F., -2147352571)
   Conferir("GenCode=11" $ cExibido, "GenCode numerico preservado")
   Conferir("SubCode=1006" $ cExibido, "SubCode local preservado")
   Conferir("HRESULT=-2147352571" $ cExibido, "HRESULT negativo preservado integralmente")
   Conferir("OsCode=5" $ cExibido, "OsCode numerico preservado")
   Conferir(!("SENTINELA" $ cExibido), "Diagnostico ignora campos arbitrarios do erro")

   Reiniciar("")
   AACBSExibirFalha("SENTINELA-ERRO-SEM-OBJETO", 99, .F.)
   Conferir("Nao informada" $ cExibido, "Etapa desconhecida usa mensagem fixa")
   Conferir(!("SENTINELA" $ cExibido), "Break textual tambem e sanitizado")

   aContexto := ContextoTeste()
   Reiniciar("falha-retorno")
   AACBSAutenticar(aContexto)
   Conferir(Empty(aContexto[AACBS_XML]), "Falha na leitura de autenticacao nunca preserva XML com token")
   Conferir(!("SENTINELA" $ cExibido), "Falha na autenticacao nao expoe token")
Return

Static Function ErroSintetico()
   Local oErro := ErrorNew()
   oErro:GenCode := 11
   oErro:SubCode := 1006
   oErro:OsCode := 5
   oErro:Description := "SENTINELA-DESCRICAO-REMOTA"
   oErro:Operation := "SENTINELA-OPERACAO-REMOTA"
   oErro:Args := { "SENTINELA-SEGREDO", "SENTINELA-TOKEN" }
Return oErro

Static Procedure TestarEntradaURLLonga()
   Local cUrl := "https://storage.example.test/a%2Fb?signature=" + ;
      Replicate("Ab9%2F%2B%20", 45) + "&z=%2B&z=%20&raw=+&tail=%3D"
   Local cLida, aContexto := ContextoTeste()

   Reiniciar("")
   Conferir(Len(cUrl) > 255, "Regressao usa URL maior que o limite do ACCEPT")
   * O mesmo leitor da tela recebe teclas reais enfileiradas; Inkey nao e simulado.
   Keyboard(cUrl + Chr(13))
   cLida := AACBSLerUrlAssinada()
   Conferir(ValType(cLida) == "C", "Entrada longa retorna texto")
   If ValType(cLida) == "C"
      Conferir(cLida == cUrl, "Leitor preserva integralmente URL longa, escapes e parametros repetidos")
      Conferir(Empty(aExecucoes), "Leitura da URL nao executa servicos")
      aContexto[AACBS_URL] := cLida
      AACBSBaixarArquivo(aContexto)
      Conferir(Len(aExecucoes) == 1, "Retomada com URL longa executa um unico download")
      If Len(aExecucoes) == 1
         Conferir(aExecucoes[1][2]:UrlAssinada == cUrl, "Download recebe a URL longa sem truncar ou recodificar")
      Endif
   Endif

   Keyboard(cUrl + "X" + Chr(8) + Chr(13))
   cLida := AACBSLerUrlAssinada()
   Conferir(cLida == cUrl, "Backspace depois de 255 caracteres preserva o restante da URL")

   Keyboard(Chr(13))
   cLida := AACBSLerUrlAssinada()
   Conferir(cLida == "", "Enter sem texto permite limpar o link")

   Keyboard(Chr(27))
   cLida := AACBSLerUrlAssinada()
   Conferir(ValType(cLida) == "U", "Esc cancela a entrada sem produzir URL parcial")
Return

Static Function ContextoTeste()
   Local aContexto := AACBSNovoContexto()
   aContexto[AACBS_CLIENT_ID] := "CLIENTE-SINTETICO"
   aContexto[AACBS_CLIENT_SECRET] := "SENTINELA-SEGREDO"
   aContexto[AACBS_CNPJ] := "00000001"
   aContexto[AACBS_TIPO] := 2
   aContexto[AACBS_TIQUETE] := "TIQUETE-ANTERIOR"
   aContexto[AACBS_URL] := UrlTeste()
   aContexto[AACBS_EXPIRACAO] := ExpiracaoTeste()
   aContexto[AACBS_XML] := "XML-ANTERIOR"
Return aContexto

Static Procedure Reiniciar(cNovoCenario)
   aExecucoes := {}
   cExibido := ""
   cCenario := cNovoCenario
Return

Static Procedure Conferir(lCondicao, cDescricao)
   nAssercoes++
   If !lCondicao
      AAdd(aFalhas, cDescricao)
   Endif
Return

Static Function UrlTeste()
Return "https://storage.example.test/a%2Fb?signature=TESTE%2F%3D&z=%2B&z=%20"

Static Function ExpiracaoTeste()
Return "2099-12-01T10:11:12.123456789-03:00"

* Estas duas funcoes substituem chamadas por macros apenas no projeto de teste.
Function AACBSTesteObjeto(cProgId)
   If cProgId == "AACBS.TESTE.OFFLINE"
      Return AACBSObjetoFake():New(cProgId)
   Endif
   If Left(cProgId, Len("Unimake.Business.DFe.")) != "Unimake.Business.DFe."
      Break("Objeto externo nao permitido no teste offline")
   Endif
   If (cCenario == "falha-config" .and. cProgId == "Unimake.Business.DFe.Servicos.Configuracao") .or. ;
      (cCenario == "falha-modelo" .and. ".Xml.AACBS." $ cProgId) .or. ;
      (cCenario == "falha-servico" .and. ".Servicos.AACBS." $ cProgId)
      Break(ErroSintetico())
   Endif
Return AACBSObjetoFake():New(cProgId)

Function AACBSTesteMemoEdit(cTexto)
   cExibido += cTexto
Return cTexto

Function AACBSTesteOleError()
Return IIf(cCenario == "falha-com", -2147352571, 0)

Class AACBSObjetoFake
   Data ProgId
   Data TipoDFe
   Data TipoAmbiente
   Data HasProxy
   Data ClientID Init ""
   Data ClientSecret Init ""
   Data Versao
   Data Cnpj Init ""
   Data TipoConsulta
   Data TiqueteSolicitacao Init ""
   Data UrlRetorno
   Data UrlAssinada
   Data UrlAssinadaExpiraEmField
   Data HttpStatusCode Init 200
   Data RetornoWSString Init ""
   Data Result
   Data Error Init ""
   Data ErrorDescription Init "SENTINELA-DESCRICAO"
   Data ErrorUri Init "https://example.test/SENTINELA-URI"
   Data AccessToken Init "SENTINELA-TOKEN"
   Data TokenType Init "Bearer"
   Method New(cProgId) Constructor
   Method Executar(oEnvio, oConfiguracao)
   Method Invoke(cMetodo, oEnvio, oConfiguracao)
EndClass

Method New(cProgId) Class AACBSObjetoFake
   ::ProgId := cProgId
Return Self

Method Invoke(cMetodo, oEnvio, oConfiguracao) Class AACBSObjetoFake
   Conferir(cMetodo == "Executar", "Despacho COM usa somente o metodo Executar")
   If cCenario == "falha-com"
      AAdd(aExecucoes, {::ProgId, oEnvio, oConfiguracao})
      Return NIL // Como Invoke real: falha informada por OleError, sem excecao.
   Endif
Return ::Executar(oEnvio, oConfiguracao)

Method Executar(oEnvio, oConfiguracao) Class AACBSObjetoFake
   Local oErro
   AAdd(aExecucoes, {::ProgId, oEnvio, oConfiguracao})
   Conferir(oEnvio:ProgId == StrTran(::ProgId, ".Servicos.", ".Xml."), "Modelo XML corresponde ao servico COM")
   If cCenario == "falha"
      oErro := ErroSintetico()
      Break(oErro)
   Endif
   ::Result := AACBSObjetoFake():New("retorno")
   ::Result:TiqueteSolicitacao := "TIQUETE-SINTETICO"
   ::Result:UrlAssinada := UrlTeste()
   ::Result:UrlAssinadaExpiraEmField := ExpiracaoTeste()
   ::RetornoWSString := '<retBaixarArquivoRetorno><retArquivoCreditos><apuracao /></retArquivoCreditos></retBaixarArquivoRetorno>'
   If "Autenticar" $ ::ProgId
      ::RetornoWSString := "SENTINELA-XML-TOKEN"
      If cCenario == "cache"
         ::HttpStatusCode := 0
      ElseIf cCenario == "oauth" .or. cCenario == "oauth-desconhecido"
         ::HttpStatusCode := 400
         ::Result:Error := IIf(cCenario == "oauth", "invalid_client", "SENTINELA-CODIGO")
      Endif
   Endif
   If cCenario == "falha-retorno"
      * Result sem os membros tipados simula uma falha local de leitura COM.
      ::Result := ErrorNew()
   ElseIf cCenario == "falha-apresentacao"
      ::HttpStatusCode := "SENTINELA-STATUS-INCOMPATIVEL"
   Endif
Return NIL
