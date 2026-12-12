* AACBS - Menu de exemplos COM, no mesmo padrao console do projeto.
#include "AACBS.ch"
#IfNdef __XHARBOUR__
   #xcommand TRY => BEGIN SEQUENCE WITH {| oErr | Break( oErr ) }
   #xcommand CATCH [<!oErr!>] => RECOVER [USING <oErr>] <-oErr->
#endif

Function AACBSNovoContexto()
Return { "", "", "", 1, "", "", "", "", {}, {}, "PAGAMENTO_TOTAL", "", "", 1 }

Function AACBSExemplos()
   Local aContexto := AACBSNovoContexto()
   Local nOpcao
   Local aOpcoes := { ;
      "Configurar Client ID e Client Secret (somente em memoria)", ;
      "Informar/retomar contexto: base, familia, tiquete e link", ;
      "Autenticar (opcional; as consultas ja autenticam na DLL)", ;
      "1. Solicitar debitos", ;
      "1. Solicitar creditos", ;
      "1. Solicitar pagamentos", ;
      "1. Solicitar recolhimentos", ;
      "1. Solicitar DARF RAD (adquirente)", ;
      "1. Solicitar DARF PCONT (contribuinte)", ;
      "2. Consultar situacao do tiquete", ;
      "3. Consultar link e expiracao", ;
      "4. Baixar arquivo de retorno", ;
      "Visualizar ultimo XML fiscal", ;
      "Salvar ultimo XML fiscal em UTF-8", ;
      "Selecionar ambiente: Producao ou Producao Restrita (Piloto)", ;
      "Voltar ao menu principal" }

   Do While .T.
      Cls
      @ 0, 1 Say "AACBS | " + AACBSNomeAmbiente(aContexto[AACBS_AMBIENTE])
      @ 1, 1 Say "Cada escolha executa uma etapa. DARFs exigem confirmacao, sem polling."
      nOpcao := AChoice(3, 1, Min(2 + Len(aOpcoes), MaxRow() - 3), MaxCol() - 1, aOpcoes)
      If LastKey() == 27 .or. nOpcao == Len(aOpcoes)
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
         AACBSConsultarPagamentos(aContexto)
      Case nOpcao == 7
         AACBSConsultarRecolhimentos(aContexto)
      Case nOpcao == 8
         If AACBSInformarDarf(aContexto, .T.)
            AACBSGerarDarfAdquirente(aContexto)
         Endif
      Case nOpcao == 9
         If AACBSInformarDarf(aContexto, .F.)
            AACBSGerarDarfContribuinte(aContexto)
         Endif
      Case nOpcao == 10
         AACBSConsultarSituacao(aContexto)
      Case nOpcao == 11
         AACBSConsultarLink(aContexto)
      Case nOpcao == 12
         AACBSBaixarArquivo(aContexto)
      Case nOpcao == 13
         AACBSExibirResumo(aContexto[AACBS_XML])
      Case nOpcao == 14
         AACBSSalvarXML(aContexto)
      Case nOpcao == 15
         AACBSSelecionarAmbiente(aContexto)
      Endcase
   Enddo
   * Ao sair, nenhuma credencial ou contexto e persistido pelo exemplo.
   AFill(aContexto, NIL)
Return NIL

Function AACBSNomeAmbiente(nAmbiente)
Return IIf(nAmbiente == 1, "Producao (1)", IIf(nAmbiente == 2, "Producao Restrita (Piloto) (2)", "Ambiente invalido"))

Function AACBSDefinirAmbiente(aContexto, nAmbiente)
   If AScan({1, 2}, nAmbiente) == 0
      Return .F.
   Endif
   If aContexto[AACBS_AMBIENTE] != nAmbiente
      AACBSLimparAbertura(aContexto, aContexto[AACBS_TIPO])
      aContexto[AACBS_AMBIENTE] := nAmbiente
   Endif
Return .T.

Static Function AACBSSelecionarAmbiente(aContexto)
   Local nAmbiente
   Cls
   ? "Selecione o ambiente original do tiquete. Trocar limpa tiquete, link e ultimo retorno."
   nAmbiente := AChoice(3, 1, 4, MaxCol() - 1, {"Producao (1)", "Producao Restrita (Piloto) (2)"})
   If LastKey() != 27
      AACBSDefinirAmbiente(aContexto, nAmbiente)
   Endif
Return NIL

Static Function AACBSConfigurarAcesso(aContexto)
   Local cID := "", cSegredo
   Cls
   ? "AACBS - " + AACBSNomeAmbiente(aContexto[AACBS_AMBIENTE]) + ". Sem certificado digital."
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
   Local cCnpj := "", cTipo := "", cTiquete := "", cUrl := "", cExpira := "", nTipo
   Cls
   ? "Base da matriz: exatamente 8 digitos, preservando zeros."
   ? "Familia: 1=Debitos, 2=Creditos, 3=Pagamentos, 4=Recolhimentos, 5=RAD, 6=PCONT."
   ? "Ambiente: " + AACBSNomeAmbiente(aContexto[AACBS_AMBIENTE])
   ? "Ao retomar, selecione antes o ambiente original. Nada sera chamado agora."
   Accept "CNPJ base: " To cCnpj
   Accept "Familia (1 a 6): " To cTipo
   nTipo := AScan({"1", "2", "3", "4", "5", "6"}, {| cFamilia | cFamilia == cTipo })
   If !AACBSBaseValida(cCnpj) .or. nTipo == 0
      AACBSExibirResumo("Contexto invalido. Informe base de 8 digitos e familia de 1 a 6.")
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
   AACBSAtualizarContexto(aContexto, cCnpj, nTipo, cTiquete)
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
   If AScan({1, 2, 3, 4, 5, 6}, aContexto[AACBS_TIPO]) == 0
      AACBSExibirResumo("Selecione uma familia AACBS de 1 a 6.")
      Return .F.
   Endif
   If lDownload
      If Empty(aContexto[AACBS_TIQUETE]) .or. Empty(aContexto[AACBS_URL])
         AACBSExibirResumo("Para baixar, informe o tiquete e a URL assinada da mesma solicitacao.")
         Return .F.
      Endif
   Endif
Return .T.

* Parametros sao textos/arrays em memoria. Nao converter dinheiro com Val().
Static Function AACBSInformarDarf(aContexto, lAdquirente)
   Local aPedido := AClone(aContexto), cOpcao := "", cItem := ""
   Local nI
   Cls
   ? IIf(lAdquirente, "AACBS - Parametros de DARF RAD", "AACBS - Parametros de DARF PCONT")
   ? "CNPJ base atual: " + aContexto[AACBS_CNPJ]
   ? "A abertura sera confirmada em seguida. Nenhum pagamento sera efetuado."
   If lAdquirente
      aPedido[AACBS_CHAVES] := {}
      aPedido[AACBS_VALORES_PARCIAIS] := {}
      ? "Informe de 1 a 99 chaves distintas, na ordem desejada (44 caracteres)."
      Do While Len(aPedido[AACBS_CHAVES]) < 99
         Accept "Chave DFE (Enter encerra a lista): " To cItem
         If Empty(cItem)
            Exit
         Endif
         AAdd(aPedido[AACBS_CHAVES], cItem)
      Enddo
   Else
      Accept "Periodo de apuracao (MM/AAAA): " To cItem
      aPedido[AACBS_PA] := cItem
   Endif
   Accept "Opcao global: T=TOTAL, P=PARCIAL (Enter cancela): " To cOpcao
   Do Case
   Case cOpcao == "T" .or. cOpcao == "t"
      aPedido[AACBS_OPCAO_PAGAMENTO] := "PAGAMENTO_TOTAL"
   Case cOpcao == "P" .or. cOpcao == "p"
      aPedido[AACBS_OPCAO_PAGAMENTO] := "PAGAMENTO_PARCIAL"
      ? "Valores textuais com ponto decimal, ate 2 casas; sem arredondamento."
      If lAdquirente
         For nI := 1 To Len(aPedido[AACBS_CHAVES])
            ? "Chave " + LTrim(Str(nI)) + ": " + aPedido[AACBS_CHAVES][nI]
            Accept "Valor parcial desta chave: " To cItem
            AAdd(aPedido[AACBS_VALORES_PARCIAIS], cItem)
         Next
      Else
         Accept "Valor parcial: " To cItem
         aPedido[AACBS_VALOR_PARCIAL] := cItem
      Endif
   Otherwise
      Return .F.
   Endcase
   If !AACBSValidarDarf(aPedido, lAdquirente)
      Return .F.
   Endif
   aContexto[AACBS_CHAVES] := aPedido[AACBS_CHAVES]
   aContexto[AACBS_VALORES_PARCIAIS] := aPedido[AACBS_VALORES_PARCIAIS]
   aContexto[AACBS_OPCAO_PAGAMENTO] := aPedido[AACBS_OPCAO_PAGAMENTO]
   aContexto[AACBS_PA] := aPedido[AACBS_PA]
   aContexto[AACBS_VALOR_PARCIAL] := aPedido[AACBS_VALOR_PARCIAL]
Return .T.

Function AACBSValidarValorParcial(cValor)
   Local nI, nPonto := 0, cInteiro
   If ValType(cValor) != "C"
      Return .F.
   Endif
   If Empty(cValor)
      Return .F.
   Endif
   For nI := 1 To Len(cValor)
      If SubStr(cValor, nI, 1) == "."
         If nPonto != 0
            Return .F.
         Endif
         nPonto := nI
      ElseIf !(SubStr(cValor, nI, 1) $ "0123456789")
         Return .F.
      Endif
   Next
   If nPonto != 0
      If nPonto == 1 .or. Len(cValor) - nPonto < 1 .or. Len(cValor) - nPonto > 2
         Return .F.
      Endif
      cInteiro := Left(cValor, nPonto - 1)
   Else
      cInteiro := cValor
   Endif
   Do While Len(cInteiro) > 1 .and. Left(cInteiro, 1) == "0"
      cInteiro := SubStr(cInteiro, 2)
   Enddo
Return Len(cInteiro) <= 16

Function AACBSValidarDarf(aContexto, lAdquirente)
   Local nI, nJ, cPa
   If !AACBSBaseValida(aContexto[AACBS_CNPJ])
      AACBSExibirResumo("Informe o CNPJ base da matriz com exatamente 8 digitos.")
      Return .F.
   Endif
   If ValType(aContexto[AACBS_OPCAO_PAGAMENTO]) != "C"
      AACBSExibirResumo("Opcao global deve ser PAGAMENTO_TOTAL ou PAGAMENTO_PARCIAL.")
      Return .F.
   Endif
   If !(aContexto[AACBS_OPCAO_PAGAMENTO] == "PAGAMENTO_TOTAL" .or. ;
        aContexto[AACBS_OPCAO_PAGAMENTO] == "PAGAMENTO_PARCIAL")
      AACBSExibirResumo("Opcao global deve ser PAGAMENTO_TOTAL ou PAGAMENTO_PARCIAL.")
      Return .F.
   Endif
   If lAdquirente
      If ValType(aContexto[AACBS_CHAVES]) != "A"
         AACBSExibirResumo("RAD exige uma lista de chaves DFE.")
         Return .F.
      Endif
      If Len(aContexto[AACBS_CHAVES]) < 1 .or. Len(aContexto[AACBS_CHAVES]) > 99
         AACBSExibirResumo("RAD exige de 1 a 99 chaves DFE.")
         Return .F.
      Endif
      For nI := 1 To Len(aContexto[AACBS_CHAVES])
         If ValType(aContexto[AACBS_CHAVES][nI]) != "C"
            AACBSExibirResumo("Cada chave DFE deve ser um texto de 44 caracteres.")
            Return .F.
         Endif
         If Len(aContexto[AACBS_CHAVES][nI]) != 44
            AACBSExibirResumo("Cada chave DFE deve ter exatamente 44 caracteres.")
            Return .F.
         Endif
         For nJ := 1 To nI - 1
            If aContexto[AACBS_CHAVES][nI] == aContexto[AACBS_CHAVES][nJ]
               AACBSExibirResumo("Nao repita chaves DFE no mesmo pedido RAD.")
               Return .F.
            Endif
         Next
      Next
      If aContexto[AACBS_OPCAO_PAGAMENTO] == "PAGAMENTO_PARCIAL"
         If ValType(aContexto[AACBS_VALORES_PARCIAIS]) != "A"
            AACBSExibirResumo("RAD parcial exige uma lista de valores textuais.")
            Return .F.
         Endif
         If Len(aContexto[AACBS_VALORES_PARCIAIS]) != Len(aContexto[AACBS_CHAVES])
            AACBSExibirResumo("Informe exatamente um valor parcial por chave, na mesma ordem.")
            Return .F.
         Endif
         For nI := 1 To Len(aContexto[AACBS_VALORES_PARCIAIS])
            If !AACBSValidarValorParcial(aContexto[AACBS_VALORES_PARCIAIS][nI])
               AACBSExibirResumo("Valor parcial invalido: use texto nao negativo, ponto, ate 16 inteiros e 2 casas.")
               Return .F.
            Endif
         Next
      Endif
   Else
      cPa := aContexto[AACBS_PA]
      If ValType(cPa) != "C"
         AACBSExibirResumo("PA deve ser um texto MM/AAAA com mes valido.")
         Return .F.
      Endif
      If Len(cPa) != 7 .or. SubStr(cPa, 3, 1) != "/"
         AACBSExibirResumo("PA deve estar no formato MM/AAAA com mes valido.")
         Return .F.
      Endif
      For nI := 1 To Len(cPa)
         If nI != 3 .and. !(SubStr(cPa, nI, 1) $ "0123456789")
            AACBSExibirResumo("PA deve estar no formato MM/AAAA com mes valido.")
            Return .F.
         Endif
      Next
      If Left(cPa, 2) < "01" .or. Left(cPa, 2) > "12"
         AACBSExibirResumo("PA deve estar no formato MM/AAAA com mes valido.")
         Return .F.
      Endif
      If aContexto[AACBS_OPCAO_PAGAMENTO] == "PAGAMENTO_PARCIAL"
         If !AACBSValidarValorParcial(aContexto[AACBS_VALOR_PARCIAL])
            AACBSExibirResumo("Valor parcial invalido: use texto nao negativo, ponto, ate 16 inteiros e 2 casas.")
            Return .F.
         Endif
      Endif
   Endif
Return .T.

Function AACBSConfirmarDarf(aContexto, cOperacao)
   Local nI, nTecla
   Cls
   ? "CONFIRMAR ABERTURA DE DARF " + cOperacao + " | " + AACBSNomeAmbiente(aContexto[AACBS_AMBIENTE])
   ? "CNPJ base: " + aContexto[AACBS_CNPJ]
   ? "Opcao global: " + aContexto[AACBS_OPCAO_PAGAMENTO]
   If cOperacao == "RAD"
      For nI := 1 To Len(aContexto[AACBS_CHAVES])
         ? LTrim(Str(nI)) + ": " + aContexto[AACBS_CHAVES][nI]
         If aContexto[AACBS_OPCAO_PAGAMENTO] == "PAGAMENTO_PARCIAL"
            ? "Valor parcial: " + aContexto[AACBS_VALORES_PARCIAIS][nI]
         Endif
         * Mantem lotes grandes revisaveis em um console pequeno.
         If nI % 5 == 0 .and. nI < Len(aContexto[AACBS_CHAVES])
            ? "Enter continua a revisao; qualquer outra tecla cancela."
            If Inkey(0) != 13
               Return .F.
            Endif
            Cls
         Endif
      Next
   Else
      ? "PA: " + aContexto[AACBS_PA]
      If aContexto[AACBS_OPCAO_PAGAMENTO] == "PAGAMENTO_PARCIAL"
         ? "Valor parcial: " + aContexto[AACBS_VALOR_PARCIAL]
      Endif
   Endif
   ? "Abrir solicitacao real? S=SIM, qualquer outra tecla=NAO (padrao)."
   ? "Sem pagamento automatico. Se o resultado for incerto, reconciliar antes de repetir."
   nTecla := Inkey(0)
Return nTecla == Asc("S") .or. nTecla == Asc("s")

Function AACBSConsultarPorBase(aContexto, nTipo, cOperacao, cFamilia)
   Local oConfiguracao, oXml, oServico, oRetorno, oErro
   Local nEtapa := 1, nHRESULT := 0

   AACBSLimparAbertura(aContexto, nTipo)
   If !AACBSValidarContexto(aContexto, .F.)
      Return NIL
   Endif
   Try
      oConfiguracao := AACBSCriarConfiguracao(aContexto, .T.)
      If ValType(oConfiguracao) == "O"
         nEtapa := 2
         oXml := CreateObject("Unimake.Business.DFe.Xml.AACBS." + cOperacao)
         oXml:Versao := "1.00"
         oXml:Cnpj := aContexto[AACBS_CNPJ]
         oXml:UrlRetorno := ""
         nEtapa := 3
         oServico := CreateObject("Unimake.Business.DFe.Servicos.AACBS." + cOperacao)
         nEtapa := 4
         nHRESULT := AACBSExecutar(oServico, oXml, oConfiguracao)
         If nHRESULT != 0
            Break(nHRESULT)
         Endif
         nEtapa := 5
         aContexto[AACBS_XML] := oServico:RetornoWSString
         oRetorno := oServico:Result
         If ValType(oRetorno:TiqueteSolicitacao) == "C"
            aContexto[AACBS_TIQUETE] := oRetorno:TiqueteSolicitacao
         Endif
         nEtapa := 6
         AACBSExibirRetorno(oServico, aContexto, "Abertura de " + cFamilia + ": guarde o tiquete, a base e a familia.")
      Endif
   Catch oErro
      AACBSExibirFalha(oErro, nEtapa, !Empty(aContexto[AACBS_XML]), nHRESULT)
   End
Return NIL

Function AACBSLimparAbertura(aContexto, nTipo)
   aContexto[AACBS_TIPO] := nTipo
   aContexto[AACBS_TIQUETE] := ""
   aContexto[AACBS_URL] := ""
   aContexto[AACBS_EXPIRACAO] := ""
   aContexto[AACBS_XML] := ""
Return NIL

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
   If AScan({1, 2}, aContexto[AACBS_AMBIENTE]) == 0
      Break(ErrorNew("AACBS", 0, 0, "Escolha o ambiente AACBS 1 ou 2."))
   Endif
   oConfiguracao:TipoAmbiente := aContexto[AACBS_AMBIENTE]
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
      "Confira o recibo, o resultado final e os erros de negocio no XML." + ;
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
      "Nao houve repeticao automatica. Reconcilie uma abertura inconclusiva antes de reenviar. " + ;
      "Um tiquete de outra solicitacao nao identifica esta tentativa.")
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
