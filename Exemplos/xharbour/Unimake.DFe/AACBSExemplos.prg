* AACBS - Menu de exemplos COM, no mesmo padrao console do projeto.
#include "AACBS.ch"
#IfNdef __XHARBOUR__
   #xcommand TRY => BEGIN SEQUENCE WITH {| oErr | Break( oErr ) }
   #xcommand CATCH [<!oErr!>] => RECOVER [USING <oErr>] <-oErr->
#endif

Function AACBSNovoContexto()
Return { "", "", "", 1, "", "", "", "" }

Function AACBSExemplos()
   Local aContexto := AACBSNovoContexto()
   Local nOpcao
   Local aOpcoes := { ;
      "Configurar Client ID e Client Secret (somente em memoria)", ;
      "Informar/retomar contexto: base, familia, tiquete e link", ;
      "Autenticar (opcional; as consultas ja autenticam na DLL)", ;
      "1. Solicitar debitos", ;
      "1. Solicitar creditos", ;
      "2. Consultar situacao do tiquete", ;
      "3. Consultar link e expiracao", ;
      "4. Baixar arquivo de retorno", ;
      "Visualizar ultimo XML fiscal", ;
      "Salvar ultimo XML fiscal em UTF-8", ;
      "Voltar ao menu principal" }

   Do While .T.
      Cls
      @ 0, 1 Say "AACBS - Apuracao Assistida da CBS | Producao Beta"
      @ 1, 1 Say "Consultas incrementais. Cada escolha executa uma etapa, sem polling."
      nOpcao := AChoice(3, 1, Min(16, MaxRow() - 3), MaxCol() - 1, aOpcoes)
      If LastKey() == 27 .or. nOpcao == 11
         Exit
      Endif
      Do Case
      Case nOpcao == 1
         AACBSConfigurarAcesso(aContexto)
      Case nOpcao == 2
         AACBSInformarContexto(aContexto)
      Case nOpcao == 3
         AACBSAutenticar(aContexto)
      Case nOpcao == 4
         AACBSConsultarDebitos(aContexto)
      Case nOpcao == 5
         AACBSConsultarCreditos(aContexto)
      Case nOpcao == 6
         AACBSConsultarSituacao(aContexto)
      Case nOpcao == 7
         AACBSConsultarLink(aContexto)
      Case nOpcao == 8
         AACBSBaixarArquivo(aContexto)
      Case nOpcao == 9
         AACBSExibirResumo(aContexto[AACBS_XML])
      Case nOpcao == 10
         AACBSSalvarXML(aContexto)
      Endcase
   Enddo
   * Ao sair, nenhuma credencial ou contexto e persistido pelo exemplo.
   AFill(aContexto, NIL)
Return NIL

Static Function AACBSConfigurarAcesso(aContexto)
   Local cID := "", cSegredo
   Cls
   ? "AACBS - Credenciais da Producao Beta. Sem certificado digital."
   ? "Digite o novo par completo. Nada sera gravado em disco."
   Accept "Client ID: " To cID
   ? "Client Secret (mascarado; Esc cancela): "
   cSegredo := AACBSLerSegredo()
   If ValType(cSegredo) != "C"
      Return NIL
   Endif
   If Empty(cID) .or. Empty(cSegredo)
      AACBSExibirResumo("Informe ambos os valores. A configuracao anterior foi mantida.")
      Return NIL
   Endif
   * Nao normalizar, aparar ou imprimir os valores das credenciais.
   aContexto[AACBS_CLIENT_ID] := cID
   aContexto[AACBS_CLIENT_SECRET] := cSegredo
   AACBSExibirResumo("Credenciais atualizadas somente na memoria deste processo.")
Return NIL

Static Function AACBSLerSegredo()
   Local cSegredo := "", nTecla, nLinha := Row(), nColuna := Col()
   Local nLargura := Max(1, MaxCol() - nColuna)
   Do While .T.
      @ nLinha, nColuna Say PadR(Replicate("*", Min(Len(cSegredo), nLargura)), nLargura)
      nTecla := Inkey(0)
      Do Case
      Case nTecla == 27
         Return NIL
      Case nTecla == 13
         Exit
      Case nTecla == 8
         cSegredo := Left(cSegredo, Max(0, Len(cSegredo) - 1))
      Case nTecla >= 32 .and. nTecla <= 255
         cSegredo += Chr(nTecla)
      Endcase
   Enddo
Return cSegredo

Static Function AACBSInformarContexto(aContexto)
   Local cCnpj := "", cTipo := "", cTiquete := "", cUrl := "", cExpira := ""
   Cls
   ? "Base da matriz: exatamente 8 digitos, preservando zeros."
   ? "Familia: 1=Debitos, 2=Creditos. Tiquete pode ficar vazio para abrir consulta."
   ? "Ao retomar, copie os dados da mesma solicitacao. Nada sera chamado agora."
   Accept "CNPJ base: " To cCnpj
   Accept "Familia (1 ou 2): " To cTipo
   If !AACBSBaseValida(cCnpj) .or. !(cTipo == "1" .or. cTipo == "2")
      AACBSExibirResumo("Contexto invalido. Informe base de 8 digitos e familia 1 ou 2.")
      Return NIL
   Endif
   Accept "Tiquete (opcional na abertura): " To cTiquete
   ? "Link e expiracao sao opcionais nesta tela; a consulta de link os preenche."
   ? "Para colar uma URL assinada, preserve a query completa."
   cUrl := AACBSLerUrlAssinada()
   If ValType(cUrl) != "C"
      Return NIL
   Endif
   If !Empty(cUrl)
      Accept "Expiracao original ISO 8601, se informada (Enter omite): " To cExpira
   Endif
   AACBSAtualizarContexto(aContexto, cCnpj, Val(cTipo), cTiquete)
   aContexto[AACBS_URL] := cUrl
   aContexto[AACBS_EXPIRACAO] := cExpira
Return NIL

Function AACBSLerUrlAssinada()
   Local cUrl := "", nTecla, nLinha, nColuna, nLargura
   ? "URL assinada (Enter confirma/limpa; Esc cancela): "
   nLinha := Row()
   nColuna := Col()
   nLargura := Max(1, MaxCol() - nColuna)
   Do While .T.
      * Apenas a janela visivel e limitada; a string guarda todos os caracteres.
      @ nLinha, nColuna Say PadR(Right(cUrl, nLargura), nLargura)
      SetPos(nLinha, nColuna + Min(Len(cUrl), nLargura))
      nTecla := Inkey(0)
      Do Case
      Case nTecla == 27
         Return NIL
      Case nTecla == 13
         Exit
      Case nTecla == 8
         cUrl := Left(cUrl, Max(0, Len(cUrl) - 1))
      Case nTecla >= 32 .and. nTecla <= 255
         cUrl += Chr(nTecla)
      Endcase
   Enddo
   * Nao aparar, recodificar ou remontar a query de uma URL assinada.
Return cUrl

Function AACBSAtualizarContexto(aContexto, cCnpj, nTipo, cTiquete)
   If !(aContexto[AACBS_CNPJ] == cCnpj) .or. aContexto[AACBS_TIPO] != nTipo .or. ;
      !(aContexto[AACBS_TIQUETE] == cTiquete)
      aContexto[AACBS_URL] := ""
      aContexto[AACBS_EXPIRACAO] := ""
      aContexto[AACBS_XML] := ""
   Endif
   aContexto[AACBS_CNPJ] := cCnpj
   aContexto[AACBS_TIPO] := nTipo
   aContexto[AACBS_TIQUETE] := cTiquete
Return NIL

Function AACBSBaseValida(cBase)
   Local nI
   If ValType(cBase) != "C"
      Return .F.
   Endif
   If Len(cBase) != 8
      Return .F.
   Endif
   For nI := 1 To Len(cBase)
      If !(SubStr(cBase, nI, 1) $ "0123456789")
         Return .F.
      Endif
   Next
Return .T.

Function AACBSValidarContexto(aContexto, lDownload)
   If !AACBSBaseValida(aContexto[AACBS_CNPJ])
      AACBSExibirResumo("Informe o CNPJ base da matriz com exatamente 8 digitos. Nao use 14 digitos.")
      Return .F.
   Endif
   If !(aContexto[AACBS_TIPO] == 1 .or. aContexto[AACBS_TIPO] == 2)
      AACBSExibirResumo("Este exemplo contempla arquivos de debitos ou creditos.")
      Return .F.
   Endif
   If lDownload
      If Empty(aContexto[AACBS_TIQUETE]) .or. Empty(aContexto[AACBS_URL])
         AACBSExibirResumo("Para baixar, informe o tiquete e a URL assinada da mesma solicitacao.")
         Return .F.
      Endif
   Endif
Return .T.

Function AACBSCriarConfiguracao(aContexto, lExigirCredenciais)
   Local oConfiguracao
   If lExigirCredenciais
      If Empty(aContexto[AACBS_CLIENT_ID]) .or. Empty(aContexto[AACBS_CLIENT_SECRET])
         AACBSExibirResumo("Configure o Client ID e o Client Secret antes desta operacao.")
         Return NIL
      Endif
   Endif
   oConfiguracao := CreateObject("Unimake.Business.DFe.Servicos.Configuracao")
   oConfiguracao:TipoDFe := 24 // TipoDFe.AACBS
   oConfiguracao:TipoAmbiente := 1 // Producao Beta; sem rota Restrita qualificada neste exemplo.
   oConfiguracao:HasProxy := .F. // Conexao direta. Configure o proxy da DLL se necessario.
   If lExigirCredenciais
      oConfiguracao:ClientID := aContexto[AACBS_CLIENT_ID]
      oConfiguracao:ClientSecret := aContexto[AACBS_CLIENT_SECRET]
   Endif
Return oConfiguracao

Function AACBSCodigoOAuth(cCodigo)
   If ValType(cCodigo) != "C"
      Return ""
   Endif
   Do Case
   Case cCodigo == "invalid_request" .or. cCodigo == "invalid_client" .or. ;
        cCodigo == "invalid_grant" .or. cCodigo == "unauthorized_client" .or. ;
        cCodigo == "unsupported_grant_type" .or. cCodigo == "invalid_scope"
      Return cCodigo
   Endcase
Return ""

Function AACBSExibirRetorno(oServico, aContexto, cTitulo)
   Local cNL := Chr(13) + Chr(10)
   aContexto[AACBS_XML] := oServico:RetornoWSString
   AACBSExibirResumo(cTitulo + cNL + "HTTP fiscal/download: " + ;
      LTrim(Str(oServico:HttpStatusCode)) + cNL + ;
      "Confira os erros de negocio no XML. Lista de apuracao vazia pode ser valida." + ;
      cNL + cNL + aContexto[AACBS_XML])
Return NIL

Function AACBSExibirResumo(cResumo)
   Cls
   @ 0, 1 Say "AACBS - Retorno local. Esc encerra a visualizacao."
   @ 1, 1 Say "XML fiscal e URL assinada sao dados privados; nao os publique em logs."
   If Empty(cResumo)
      cResumo := "Nenhum XML fiscal disponivel. O XML de autenticacao nao e exibido ou salvo."
   Endif
   // Somente leitura, sem gravacao automatica e sem qualquer request adicional.
   MemoEdit(cResumo, 3, 0, MaxRow() - 2, MaxCol(), .F.)
Return NIL

Function AACBSExecutar(oServico, oXml, oConfiguracao)
   * Invoke explicito faz somente DISPATCH_METHOD. O envio pela mensagem dinamica
   * tenta PROPERTYGET e interface padrao depois de uma falha e pode mascarar o HRESULT.
   * Invoke nao lanca a falha COM: conferir OleError imediatamente, antes de outro COM.
   oServico:Invoke("Executar", oXml, oConfiguracao)
Return OleError()

Function AACBSExibirFalha(oErro, nEtapa, lXMLPreservado, nHRESULT)
   Local cEtapa := "Nao informada", cCodigos := "", cNL := Chr(13) + Chr(10)
   Local nCodigo
   Do Case
   Case nEtapa == 1
      cEtapa := "Criacao/configuracao do objeto COM de acesso"
   Case nEtapa == 2
      cEtapa := "Criacao/preenchimento do modelo XML COM"
   Case nEtapa == 3
      cEtapa := "Criacao do objeto COM do servico"
   Case nEtapa == 4
      cEtapa := "Executar da DLL (preparacao, autenticacao ou operacao)"
   Case nEtapa == 5
      cEtapa := "Leitura local do retorno apos Executar"
   Case nEtapa == 6
      cEtapa := "Apresentacao local do retorno apos Executar"
   Endcase
   * So ler os campos numericos do erro. Nem todos os erros sao objetos xHarbour.
   If ValType(oErro) == "O"
      Try
         nCodigo := oErro:GenCode
         If ValType(nCodigo) == "N"
            cCodigos += " GenCode=" + LTrim(Str(nCodigo, 20, 0))
         Endif
         nCodigo := oErro:SubCode
         If ValType(nCodigo) == "N"
            cCodigos += " SubCode=" + LTrim(Str(nCodigo, 20, 0))
         Endif
         nCodigo := oErro:OsCode
         If ValType(nCodigo) == "N"
            cCodigos += " OsCode=" + LTrim(Str(nCodigo, 20, 0))
         Endif
      Catch
         * A leitura do diagnostico nao pode esconder a falha original.
      End
   Endif
   If Empty(cCodigos)
      cCodigos := " Nao disponiveis."
   Endif
   If ValType(nHRESULT) == "N"
      If nHRESULT != 0
         cCodigos += " HRESULT=" + LTrim(Str(nHRESULT, 20, 0))
      Endif
   Endif
   * Nao exibir oErro:Description/Operation ou ThrowHelper:GetMessage(): podem conter dados remotos.
   AACBSExibirResumo("Etapa: " + cEtapa + cNL + "Codigos locais:" + cCodigos + cNL + ;
      IIf(lXMLPreservado == .T., "XML fiscal preservado em memoria; use Visualizar/Salvar ultimo XML fiscal." + cNL, "") + ;
      "Nao foi possivel concluir a operacao. Confira os campos, a instalacao COM, " + ;
      "o ambiente e o acesso a rede. Uma falha tecnica nao confirma credencial invalida. " + ;
      "Nao houve repeticao automatica. Confira o tiquete existente antes de abrir nova consulta.")
Return NIL

Static Function AACBSSalvarXML(aContexto)
   Local cArquivo := "", oStream := NIL, oErro
   If Empty(aContexto[AACBS_XML])
      AACBSExibirResumo("Nenhum XML fiscal disponivel para salvar.")
      Return NIL
   Endif
   Cls
   ? "Escolha um caminho privado completo. O arquivo nao pode existir."
   ? "O XML de link contem uma URL assinada sensivel."
   Accept "Arquivo XML: " To cArquivo
   If Empty(cArquivo)
      Return NIL
   Endif
   Try
      // Stream texto evita gravar bytes ANSI com declaracao XML UTF-8.
      oStream := CreateObject("ADODB.Stream")
      oStream:Type := 2 // adTypeText
      oStream:Charset := "utf-8"
      oStream:Open()
      oStream:WriteText(aContexto[AACBS_XML])
      oStream:SaveToFile(cArquivo, 1) // adSaveCreateNotExist: nunca sobrescrever silenciosamente.
      oStream:Close()
      oStream := NIL
      AACBSExibirResumo("XML fiscal salvo no arquivo escolhido em UTF-8.")
   Catch oErro
      If ValType(oStream) == "O"
         Try
            oStream:Close()
         Catch
         End
      Endif
      AACBSExibirResumo("Nao foi possivel gravar o XML. Confira caminho, permissao e arquivo ja existente.")
   End
Return NIL
