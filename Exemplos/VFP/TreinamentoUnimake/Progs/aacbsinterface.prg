* Painel AACBS da tela de treinamento. Nenhum servico e chamado no Init.
DEFINE CLASS AACBSPainel AS Container
    Width = 1200
    Height = 800
    BorderWidth = 0
    * O formulario ativa a ancora depois de ajustar o tamanho real da pagina.
    Anchor = 0
    cUltimoXML = ""
    lExecutando = .F.
    oFabrica = .NULL.

    PROCEDURE Init
        This.Montar()
        This.DefinirMinimoFormulario()
    ENDPROC

    PROCEDURE Montar
        This.Controle("lblAmbiente", "Label", ;
            "AACBS - selecione o ambiente da solicitacao.", ;
            12, 8, 460, 28)
        This.Controle("cmbAmbiente", "AACBSAmbiente", "", 500, 8, This.Width - 524, 26)
        This.cmbAmbiente.AddItem("Producao (1)")
        This.cmbAmbiente.AddItem("Producao Restrita (Piloto) (2)")
        This.cmbAmbiente.ListIndex = 1
        This.Controle("lblClientID", "Label", "Client ID:", 12, 42, 140, 23)
        This.Controle("txtClientID", "AACBSTexto", "", 160, 38, This.Width - 184, 26)
        This.Controle("lblClientSecret", "Label", "Client Secret:", 12, 74, 140, 23)
        This.Controle("txtClientSecret", "AACBSTexto", "", 160, 70, This.Width - 184, 26)
        This.txtClientSecret.PasswordChar = "*"
        This.Controle("lblCnpj", "Label", "CNPJ base (8 digitos):", 12, 106, 145, 23)
        This.Controle("txtCnpj", "AACBSTextoContexto", "", 160, 102, 150, 26)
        This.Controle("lblFamilia", "Label", "Familia do arquivo:", 330, 106, 140, 23)
        This.Controle("cmbFamilia", "AACBSFamilia", "", 478, 102, 280, 26)
        This.cmbFamilia.AddItem("Debitos (1)")
        This.cmbFamilia.AddItem("Creditos (2)")
        This.cmbFamilia.AddItem("Pagamentos (3)")
        This.cmbFamilia.AddItem("Recolhimentos (4)")
        This.cmbFamilia.AddItem("DARF adquirente - RAD (5)")
        This.cmbFamilia.AddItem("DARF contribuinte - PCONT (6)")
        This.cmbFamilia.ListIndex = 1

        This.Controle("lblRAD", "Label", "DARF adquirente (RAD)", 12, 138, 320, 20)
        This.lblRAD.FontBold = .T.
        This.Controle("lblOpcaoRAD", "Label", "Opcao de pagamento:", 12, 166, 150, 23)
        This.Controle("cmbOpcaoRAD", "AACBSOpcaoPagamento", "", 174, 162, 160, 26)
        This.cmbOpcaoRAD.AddItem("Total")
        This.cmbOpcaoRAD.AddItem("Parcial")
        This.cmbOpcaoRAD.ListIndex = 1
        This.Controle("lblChavesDFE", "Label", "Chaves DFE (uma por linha):", 12, 194, 360, 20)
        This.Controle("txtChavesDFE", "EditBox", "", 12, 216, 380, 66)
        This.txtChavesDFE.Value = ""
        This.txtChavesDFE.MaxLength = 0
        This.Controle("lblValoresParciais", "Label", "Parciais por linha:", 404, 194, 190, 20)
        This.Controle("txtValoresParciais", "EditBox", "", 404, 216, 190, 66)
        This.txtValoresParciais.Value = ""
        This.txtValoresParciais.MaxLength = 0
        This.Botao("btnDarfAdquirente", "1. Gerar DARF adquirente (RAD)", "darfadquirente", 12, 290, 300)

        This.Controle("lblPCONT", "Label", "DARF contribuinte (PCONT)", 606, 138, 320, 20)
        This.lblPCONT.FontBold = .T.
        This.Controle("lblOpcaoPCONT", "Label", "Opcao de pagamento:", 606, 166, 150, 23)
        This.Controle("cmbOpcaoPCONT", "AACBSOpcaoPagamento", "", 768, 162, 160, 26)
        This.cmbOpcaoPCONT.AddItem("Total")
        This.cmbOpcaoPCONT.AddItem("Parcial")
        This.cmbOpcaoPCONT.ListIndex = 1
        This.Controle("lblPa", "Label", "PA (MM/AAAA):", 606, 202, 150, 23)
        This.Controle("txtPa", "AACBSTexto", "", 768, 198, 160, 26)
        This.Controle("lblValorParcial", "Label", "Valor parcial (texto):", 606, 238, 150, 23)
        This.Controle("txtValorParcial", "AACBSTexto", "", 768, 234, 200, 26)
        This.Botao("btnDarfContribuinte", "1. Gerar DARF contribuinte (PCONT)", "darfcontribuinte", 606, 290, 320)
        This.Botao("btnAutenticar", "Testar autenticacao", "autenticar", 12, 332, 166)
        This.Botao("btnDebitos", "1. Solicitar debitos", "debitos", 188, 332, 166)
        This.Botao("btnCreditos", "1. Solicitar creditos", "creditos", 364, 332, 166)
        This.Botao("btnPagamentos", "1. Solicitar pagamentos", "pagamentos", 540, 332, 166)
        This.Botao("btnRecolhimentos", "1. Solicitar recolhimentos", "recolhimentos", 716, 332, 166)

        This.Controle("lblTiquete", "Label", "Tiquete original:", 12, 376, 140, 23)
        This.Controle("txtTiquete", "AACBSTextoContexto", "", 160, 372, This.Width - 184, 26)
        This.Controle("lblUrl", "Label", "URL assinada:", 12, 410, 140, 23)
        * EditBox sem campo Character vinculado: preserva URLs acima de 255 caracteres.
        This.Controle("txtUrl", "EditBox", "", 160, 406, This.Width - 184, 42)
        This.txtUrl.Value = ""
        This.txtUrl.MaxLength = 0
        This.Controle("lblExpiracao", "Label", "Expiracao (opcional):", 12, 460, 145, 23)
        This.Controle("txtExpiracao", "AACBSTexto", "", 160, 456, This.Width - 184, 26)
        This.Controle("lblLink", "Label", ;
            "Valores com ponto decimal, sem milhar. RAD parcial: um valor por chave, na mesma ordem. Download retorna XML, sem credenciais OAuth.", ;
            12, 490, This.Width - 24, 28)
        This.Botao("btnSituacao", "2. Consultar situacao", "situacao", 12, 524, 200)
        This.Botao("btnLink", "3. Consultar link", "link", 224, 524, 200)
        This.Botao("btnBaixar", "4. Baixar XML", "baixar", 436, 524, 200)
        This.Controle("lblOrientacao", "Label", ;
            "Guarde CNPJ base, familia e tiquete. Gerar DARF abre uma solicitacao; nao efetua pagamento. Consulte situacao, link e XML manualmente, sem polling ou repeticao automatica.", ;
            12, 566, This.Width - 24, 34)
        This.Controle("lblRetorno", "Label", "XML fiscal / resumo seguro de autenticacao:", 12, 612, 590, 23)
        This.Botao("btnSalvar", "Salvar XML de retorno...", "salvar", This.Width - 248, 604, 224)
        This.btnSalvar.Enabled = .F.
        This.Controle("txtRetorno", "EditBox", "", 12, 644, This.Width - 36, This.Height - 656)
        This.txtRetorno.Value = ""
        This.txtRetorno.ReadOnly = .T.
        This.txtRetorno.MaxLength = 0
        This.txtRetorno.FontName = "Consolas"
        This.AjustarLayout()
        This.Visible = .T.
    ENDPROC

    PROCEDURE Resize
        IF PEMSTATUS(This, "txtRetorno", 5)
            This.AjustarLayout()
        ENDIF
    ENDPROC

    PROCEDURE DefinirMinimoFormulario
        LOCAL loHost, lnAreaWidth, lnAreaHeight
        * NEWOBJECT sem formulario continua valido; nao altera o SCX em disco.
        TRY
            loHost = This.Parent
            DO WHILE VARTYPE(m.loHost) == "O"
                IF UPPER(m.loHost.BaseClass) == "FORM"
                    lnAreaWidth = This.Width
                    lnAreaHeight = This.Height
                    IF UPPER(This.Parent.BaseClass) == "PAGE"
                        lnAreaWidth = This.Parent.Parent.PageWidth
                        lnAreaHeight = This.Parent.Parent.PageHeight
                    ENDIF
                    loHost.MinWidth = MAX(m.loHost.MinWidth, 940, m.loHost.Width - m.lnAreaWidth + 900)
                    loHost.MinHeight = MAX(m.loHost.MinHeight, 750, m.loHost.Height - m.lnAreaHeight + 700)
                    EXIT
                ENDIF
                loHost = m.loHost.Parent
            ENDDO
        CATCH
            * O painel tambem pode ser inspecionado sozinho pelo harness offline.
        ENDTRY
    ENDPROC

    PROCEDURE AjustarLayout
        LOCAL lnColuna, lnDireita, lnChaves, lnValores
        * Mantem os controles publicos no painel, inclusive na abertura do SCX real.
        lnColuna = INT((This.Width - 36) / 2)
        lnDireita = 24 + m.lnColuna
        lnChaves = INT(m.lnColuna * 0.65)
        lnValores = m.lnColuna - m.lnChaves - 12
        This.lblAmbiente.Width = 460
        This.cmbAmbiente.Width = This.Width - 524
        This.txtClientID.Width = This.Width - 184
        This.txtClientSecret.Width = This.Width - 184
        This.cmbFamilia.Width = MIN(320, This.Width - This.cmbFamilia.Left - 24)
        This.lblRAD.Width = m.lnColuna
        This.lblChavesDFE.Width = m.lnChaves
        This.txtChavesDFE.Width = m.lnChaves
        This.lblValoresParciais.Left = 24 + m.lnChaves
        This.lblValoresParciais.Width = m.lnValores
        This.txtValoresParciais.Left = This.lblValoresParciais.Left
        This.txtValoresParciais.Width = m.lnValores
        This.btnDarfAdquirente.Width = MIN(320, m.lnColuna)
        This.lblPCONT.Left = m.lnDireita
        This.lblPCONT.Width = m.lnColuna
        This.lblOpcaoPCONT.Left = m.lnDireita
        This.cmbOpcaoPCONT.Left = m.lnDireita + 162
        This.lblPa.Left = m.lnDireita
        This.txtPa.Left = m.lnDireita + 162
        This.lblValorParcial.Left = m.lnDireita
        This.txtValorParcial.Left = m.lnDireita + 162
        This.txtValorParcial.Width = MIN(200, m.lnColuna - 162)
        This.btnDarfContribuinte.Left = m.lnDireita
        This.btnDarfContribuinte.Width = MIN(340, m.lnColuna)
        This.txtTiquete.Width = This.Width - 184
        This.txtUrl.Width = This.Width - 184
        This.txtExpiracao.Width = This.Width - 184
        This.lblLink.Width = This.Width - 24
        This.lblOrientacao.Width = This.Width - 24
        This.lblRetorno.Width = MAX(200, This.Width - 284)
        This.btnSalvar.Left = This.Width - 248
        This.txtRetorno.Width = This.Width - 36
        This.txtRetorno.Height = MAX(1, This.Height - This.txtRetorno.Top - 12)
    ENDPROC

    PROCEDURE Controle(tcNome, tcClasse, tcLegenda, tnLeft, tnTop, tnWidth, tnHeight)
        LOCAL loControle
        This.AddObject(m.tcNome, m.tcClasse)
        loControle = GETPEM(This, m.tcNome)
        loControle.Left = m.tnLeft
        loControle.Top = m.tnTop
        loControle.Width = m.tnWidth
        loControle.Height = m.tnHeight
        loControle.FontName = "Tahoma"
        loControle.FontSize = 9
        IF PEMSTATUS(m.loControle, "Caption", 5)
            loControle.Caption = m.tcLegenda
        ENDIF
        loControle.Visible = .T.
    ENDPROC

    PROCEDURE Botao(tcNome, tcLegenda, tcOperacao, tnLeft, tnTop, tnWidth)
        LOCAL loBotao
        This.Controle(m.tcNome, "AACBSBotao", m.tcLegenda, m.tnLeft, m.tnTop, m.tnWidth, 32)
        loBotao = GETPEM(This, m.tcNome)
        loBotao.cOperacao = m.tcOperacao
    ENDPROC

    PROCEDURE LerContexto(tcOperacao)
        LOCAL loContexto, lcOperacao
        loContexto = NEWOBJECT("AACBSContexto", "aacbscomum.prg")
        loContexto.TipoAmbiente = This.cmbAmbiente.ListIndex
        loContexto.ClientID = This.txtClientID.Value
        loContexto.ClientSecret = This.txtClientSecret.Value
        loContexto.Cnpj = This.txtCnpj.Value
        loContexto.Tiquete = This.txtTiquete.Value
        * O combo segue a ordem do enum COM. Sem selecao, ListIndex vale zero.
        loContexto.TipoConsulta = This.cmbFamilia.ListIndex
        loContexto.UrlAssinada = This.txtUrl.Value
        loContexto.UrlAssinadaExpiraEm = This.txtExpiracao.Value
        loContexto.ChavesDFE = This.ColecaoLinhas(This.txtChavesDFE.Value)
        loContexto.ValoresParciais = This.ColecaoLinhas(This.txtValoresParciais.Value)
        loContexto.Pa = This.txtPa.Value
        loContexto.ValorParcial = This.txtValorParcial.Value
        lcOperacao = ""
        IF INLIST(VARTYPE(m.tcOperacao), "C", "M")
            lcOperacao = m.tcOperacao
        ENDIF
        * Sem operacao explicita, a familia permite inspecionar o contexto na UI.
        IF EMPTY(m.lcOperacao)
            IF loContexto.TipoConsulta = 5
                lcOperacao = "darfadquirente"
            ENDIF
            IF loContexto.TipoConsulta = 6
                lcOperacao = "darfcontribuinte"
            ENDIF
        ENDIF
        DO CASE
        CASE m.lcOperacao == "darfadquirente"
            loContexto.OpcaoPagamento = This.OpcaoPagamento(This.cmbOpcaoRAD.ListIndex)
        CASE m.lcOperacao == "darfcontribuinte"
            loContexto.OpcaoPagamento = This.OpcaoPagamento(This.cmbOpcaoPCONT.ListIndex)
        ENDCASE
        RETURN m.loContexto
    ENDPROC

    FUNCTION OpcaoPagamento(tnIndice)
        DO CASE
        CASE m.tnIndice = 1
            RETURN "PAGAMENTO_TOTAL"
        CASE m.tnIndice = 2
            RETURN "PAGAMENTO_PARCIAL"
        ENDCASE
        RETURN ""
    ENDFUNC

    FUNCTION ColecaoLinhas(tcTexto)
        LOCAL loLinhas, lcRestante, lnQuebra
        loLinhas = CREATEOBJECT("Collection")
        lcRestante = STRTRAN(STRTRAN(m.tcTexto, CHR(13) + CHR(10), CHR(10)), CHR(13), CHR(10))
        * Nenhuma conversao numerica ou trim; a validacao rejeita entradas incorretas.
        DO WHILE LEN(m.lcRestante) > 0
            lnQuebra = AT(CHR(10), m.lcRestante)
            IF m.lnQuebra = 0
                loLinhas.Add(m.lcRestante)
                EXIT
            ENDIF
            loLinhas.Add(LEFT(m.lcRestante, m.lnQuebra - 1))
            lcRestante = SUBSTR(m.lcRestante, m.lnQuebra + 1)
        ENDDO
        RETURN m.loLinhas
    ENDFUNC

    FUNCTION ConfirmarGeracao(tcOperacao)
        LOCAL lcFamilia, luConfirmacao
        * A fabrica simulada decide sem dialogo e nunca cai no caminho COM real.
        IF VARTYPE(This.oFabrica) == "O"
            IF NOT PEMSTATUS(This.oFabrica, "ConfirmarGeracao", 5)
                RETURN .F.
            ENDIF
            luConfirmacao = .F.
            TRY
                luConfirmacao = This.oFabrica.ConfirmarGeracao(m.tcOperacao)
            CATCH
                * Uma falha na confirmacao nao autoriza a abertura.
                luConfirmacao = .F.
            ENDTRY
            IF VARTYPE(m.luConfirmacao) == "L"
                RETURN m.luConfirmacao
            ENDIF
            RETURN .F.
        ENDIF
        lcFamilia = IIF(m.tcOperacao == "darfadquirente", "adquirente (RAD)", "contribuinte (PCONT)")
        RETURN MESSAGEBOX("Confirmar a abertura de uma solicitacao de geracao de DARF " + m.lcFamilia + " em " + This.cmbAmbiente.DisplayValue + "?" + ;
            CHR(13) + CHR(10) + "Esta acao pode criar uma solicitacao remota. Em falha tecnica, reconcilie antes de reenviar.", ;
            292, "AACBS - confirmar geracao de DARF") = 6 && Sim/Nao; padrao Nao.
    ENDFUNC

    PROCEDURE AmbienteAlterado
        IF PEMSTATUS(This, "txtTiquete", 5)
            This.txtTiquete.Value = ""
            This.LimparLink()
            This.cUltimoXML = ""
            This.txtRetorno.Value = ""
            This.btnSalvar.Enabled = .F.
        ENDIF
    ENDPROC

    PROCEDURE LimparLink
        IF PEMSTATUS(This, "txtUrl", 5)
            This.txtUrl.Value = ""
            This.txtExpiracao.Value = ""
        ENDIF
    ENDPROC

    FUNCTION FamiliaDaAbertura(tcOperacao)
        DO CASE
        CASE m.tcOperacao == "debitos"
            RETURN 1
        CASE m.tcOperacao == "creditos"
            RETURN 2
        CASE m.tcOperacao == "pagamentos"
            RETURN 3
        CASE m.tcOperacao == "recolhimentos"
            RETURN 4
        CASE m.tcOperacao == "darfadquirente"
            RETURN 5
        CASE m.tcOperacao == "darfcontribuinte"
            RETURN 6
        ENDCASE
        RETURN 0
    ENDFUNC

    PROCEDURE Executar(tcOperacao)
        LOCAL loContexto, loRetorno, loErro, loDiagnostico, lnMouse, lnFamilia
        IF This.lExecutando
            RETURN
        ENDIF
        IF m.tcOperacao == "salvar"
            This.SalvarXML()
            RETURN
        ENDIF
        lnFamilia = This.FamiliaDaAbertura(m.tcOperacao)
        IF INLIST(m.lnFamilia, 5, 6)
            IF NOT This.ConfirmarGeracao(m.tcOperacao)
                RETURN
            ENDIF
        ENDIF
        This.lExecutando = .T.
        This.cUltimoXML = ""
        lnMouse = This.MousePointer
        This.SetAll("Enabled", .F.)
        This.MousePointer = 11
        This.txtRetorno.Value = "Executando somente a operacao solicitada..."
        loDiagnostico = .NULL.
        TRY
            loDiagnostico = NEWOBJECT("AACBSDiagnostico", "aacbscomum.prg")
            IF m.lnFamilia > 0
                * Um tiquete anterior nao identifica esta abertura.
                This.txtTiquete.Value = ""
                This.LimparLink()
            ENDIF
            loContexto = This.LerContexto(m.tcOperacao)
            loContexto.Diagnostico = m.loDiagnostico
            IF m.tcOperacao == "link"
                This.LimparLink()
            ENDIF
            DO CASE
            CASE m.tcOperacao == "autenticar"
                loRetorno = AACBSAutenticar(m.loContexto, This.oFabrica)
            CASE m.tcOperacao == "debitos"
                loRetorno = AACBSConsultarDebitos(m.loContexto, This.oFabrica)
            CASE m.tcOperacao == "creditos"
                loRetorno = AACBSConsultarCreditos(m.loContexto, This.oFabrica)
            CASE m.tcOperacao == "pagamentos"
                loRetorno = AACBSConsultarPagamentos(m.loContexto, This.oFabrica)
            CASE m.tcOperacao == "recolhimentos"
                loRetorno = AACBSConsultarRecolhimentos(m.loContexto, This.oFabrica)
            CASE m.tcOperacao == "darfadquirente"
                loRetorno = AACBSGerarDarfAdquirente(m.loContexto, This.oFabrica)
            CASE m.tcOperacao == "darfcontribuinte"
                loRetorno = AACBSGerarDarfContribuinte(m.loContexto, This.oFabrica)
            CASE m.tcOperacao == "situacao"
                loRetorno = AACBSConsultarSituacao(m.loContexto, This.oFabrica)
            CASE m.tcOperacao == "link"
                loRetorno = AACBSConsultarLink(m.loContexto, This.oFabrica)
            CASE m.tcOperacao == "baixar"
                loRetorno = AACBSBaixarArquivo(m.loContexto, This.oFabrica)
            OTHERWISE
                ERROR "Operacao AACBS desconhecida."
            ENDCASE
            loDiagnostico.Etapa = "APRESENTAR_RESULTADO"
            This.MostrarResultado(m.loRetorno, m.tcOperacao)
        CATCH TO loErro
            This.MostrarFalhaSegura(m.loErro, m.loDiagnostico, m.tcOperacao)
        FINALLY
            This.MousePointer = m.lnMouse
            This.lExecutando = .F.
            This.SetAll("Enabled", .T.)
            This.btnSalvar.Enabled = NOT EMPTY(This.cUltimoXML)
        ENDTRY
    ENDPROC

    PROCEDURE MostrarFalhaSegura(toErro, toDiagnostico, tcOperacao)
        LOCAL lcEtapa, lcHTTP, lcCodigo, lcRotuloHTTP, lcNL, luEtapa, luHTTP, luCodigo, luOriginal
        lcNL = CHR(13) + CHR(10)
        lcEtapa = "PREPARAR_CHAMADA"
        lcHTTP = "nao informado"
        lcCodigo = "nao informado"
        * Somente o numero local. Message, Details e ThrowHelper nao sao lidos.
        TRY
            luCodigo = m.toErro.ErrorNo
            IF INLIST(VARTYPE(m.luCodigo), "N", "I")
                IF BETWEEN(m.luCodigo, 1, 2147483647) AND m.luCodigo = INT(m.luCodigo)
                    lcCodigo = TRANSFORM(m.luCodigo)
                ENDIF
            ENDIF
        CATCH
        ENDTRY
        TRY
            IF VARTYPE(m.toDiagnostico) == "O"
                luEtapa = m.toDiagnostico.Etapa
                lcEtapa = "NAO_IDENTIFICADA"
                IF INLIST(VARTYPE(m.luEtapa), "C", "M")
                    IF m.luEtapa == "PREPARAR_CHAMADA" OR m.luEtapa == "VALIDAR_CAMPOS" OR ;
                        m.luEtapa == "CRIAR_CONFIGURACAO" OR m.luEtapa == "CRIAR_MODELO" OR ;
                        m.luEtapa == "CRIAR_SERVICO" OR m.luEtapa == "EXECUTAR_SERVICO" OR ;
                        m.luEtapa == "LER_XML_RETORNO" OR m.luEtapa == "LER_RESULTADO_TIPADO" OR ;
                        m.luEtapa == "APRESENTAR_RESULTADO"
                        lcEtapa = m.luEtapa
                    ENDIF
                ENDIF
                luHTTP = m.toDiagnostico.HttpStatusCode
                IF INLIST(VARTYPE(m.luHTTP), "N", "I")
                    IF BETWEEN(m.luHTTP, 100, 599) AND m.luHTTP = INT(m.luHTTP)
                        lcHTTP = TRANSFORM(m.luHTTP)
                    ENDIF
                ENDIF
                * Preferir o codigo capturado junto a falha, antes do rethrow.
                luOriginal = m.toDiagnostico.CodigoVFP
                IF INLIST(VARTYPE(m.luOriginal), "N", "I")
                    IF BETWEEN(m.luOriginal, 1, 2147483647) AND m.luOriginal = INT(m.luOriginal)
                        lcCodigo = TRANSFORM(m.luOriginal)
                    ELSE
                        IF INLIST(VARTYPE(m.luCodigo), "N", "I")
                            IF BETWEEN(m.luCodigo, 1, 2147483647) AND m.luCodigo = INT(m.luCodigo)
                                toDiagnostico.CodigoVFP = m.luCodigo
                            ENDIF
                        ENDIF
                    ENDIF
                ENDIF
            ENDIF
        CATCH
            * O diagnostico opcional nao deve ocultar a falha original.
        ENDTRY
        lcRotuloHTTP = IIF(m.tcOperacao == "autenticar", "HTTP autenticacao: ", "HTTP fiscal/download: ")
        This.txtRetorno.Value = "Nao foi possivel concluir a operacao." + m.lcNL + ;
            "Etapa: " + m.lcEtapa + m.lcNL + ;
            "Codigo VFP: " + m.lcCodigo + m.lcNL + ;
            m.lcRotuloHTTP + m.lcHTTP + m.lcNL + ;
            "A etapa indica onde ocorreu a falha local; nao confirma se houve envio ou processamento remoto. " + ;
            "Uma falha tecnica nao confirma credencial invalida. Nenhuma repeticao automatica foi realizada."
        IF This.FamiliaDaAbertura(m.tcOperacao) > 0
            This.txtRetorno.Value = This.txtRetorno.Value + m.lcNL + ;
                "A abertura pode ter sido processada. Um tiquete de outra solicitacao nao identifica esta tentativa. " + ;
                "Reconcilie o pedido antes de reenviar."
        ENDIF
    ENDPROC

    PROCEDURE MostrarResultado(toRetorno, tcOperacao)
        LOCAL lcResumo, lcCodigo, lcSituacao, lcOrientacao, lnFamilia
        IF m.tcOperacao == "autenticar"
            IF m.toRetorno.HttpStatusCode = 0
                lcResumo = "Token reutilizado do cache; nenhuma chamada HTTP."
            ELSE
                lcResumo = "Autenticacao: HTTP " + TRANSFORM(m.toRetorno.HttpStatusCode)
            ENDIF
            lcCodigo = m.toRetorno.CodigoOAuth
            IF EMPTY(m.lcCodigo)
                lcCodigo = "nao informado/reconhecido"
            ENDIF
            This.txtRetorno.Value = m.lcResumo + CHR(13) + CHR(10) + ;
                "Codigo OAuth: " + m.lcCodigo + CHR(13) + CHR(10) + ;
                "Token utilizavel: " + IIF(m.toRetorno.TokenDisponivel, "sim", "nao") + CHR(13) + CHR(10) + ;
                "Token e XML de autenticacao nao sao exibidos nem salvos."
            RETURN
        ENDIF
        lnFamilia = This.FamiliaDaAbertura(m.tcOperacao)
        IF m.lnFamilia > 0 AND NOT EMPTY(m.toRetorno.Tiquete)
            This.txtTiquete.Value = m.toRetorno.Tiquete
            This.cmbFamilia.ListIndex = m.lnFamilia
        ENDIF
        IF m.tcOperacao == "link"
            This.txtUrl.Value = m.toRetorno.UrlAssinada
            This.txtExpiracao.Value = m.toRetorno.UrlAssinadaExpiraEm
        ENDIF
        lcSituacao = ""
        IF m.tcOperacao == "situacao"
            DO CASE
            CASE m.toRetorno.Situacao = 1
                lcSituacao = "PENDENTE"
            CASE m.toRetorno.Situacao = 2
                lcSituacao = "EM_PROCESSAMENTO"
            CASE m.toRetorno.Situacao = 3
                lcSituacao = "CONCLUIDA"
            CASE m.toRetorno.Situacao = 4
                lcSituacao = "ERRO"
            CASE m.toRetorno.Situacao = 5
                lcSituacao = "EXPIRADA"
            OTHERWISE
                lcSituacao = "nao informada; confira o XML"
            ENDCASE
            lcSituacao = "Situacao: " + m.lcSituacao + "; consulte o link quando CONCLUIDA." + CHR(13) + CHR(10)
        ENDIF
        lcOrientacao = "Confira os erros de negocio no XML. Apuracao vazia pode ser valida."
        IF m.tcOperacao == "darfadquirente" OR m.tcOperacao == "darfcontribuinte"
            lcOrientacao = "Confira os erros de negocio no XML. O tiquete identifica a solicitacao; " + ;
                "consulte a situacao manualmente. Ele nao comprova geracao ou pagamento do DARF."
        ENDIF
        This.cUltimoXML = m.toRetorno.Xml
        This.txtRetorno.Value = "HTTP fiscal/download: " + TRANSFORM(m.toRetorno.HttpStatusCode) + CHR(13) + CHR(10) + ;
            m.lcSituacao + m.lcOrientacao + CHR(13) + CHR(10) + ;
            CHR(13) + CHR(10) + m.toRetorno.Xml
    ENDPROC

    PROCEDURE SalvarXML
        LOCAL lcArquivo, loErro
        IF EMPTY(This.cUltimoXML)
            RETURN
        ENDIF
        lcArquivo = PUTFILE("Salvar XML fiscal em local privado", "retorno-aacbs.xml", "xml")
        IF EMPTY(m.lcArquivo)
            RETURN
        ENDIF
        IF FILE(m.lcArquivo) AND MESSAGEBOX("Substituir o arquivo escolhido?", 36, "AACBS") <> 6
            RETURN
        ENDIF
        TRY
            This.GravarXML(m.lcArquivo)
        CATCH TO loErro
            MESSAGEBOX("Nao foi possivel gravar o XML no local escolhido.", 16, "AACBS")
        ENDTRY
    ENDPROC

    PROCEDURE GravarXML(tcArquivo)
        * Strings VFP usam a pagina de codigo local; STRCONV 9 grava UTF-8 sem BOM.
        =STRTOFILE(STRCONV(This.cUltimoXML, 9), m.tcArquivo, 0)
    ENDPROC
ENDDEFINE

* TextBox preenche/trunca entradas interativas conforme a largura do campo.
* EditBox preserva o texto integral e tambem suporta PasswordChar no VFP 9.
DEFINE CLASS AACBSTexto AS EditBox
    Value = ""
    MaxLength = 0
    ScrollBars = 0
ENDDEFINE

DEFINE CLASS AACBSTextoContexto AS AACBSTexto
    PROCEDURE InteractiveChange
        This.Parent.LimparLink()
    ENDPROC
    PROCEDURE ProgrammaticChange
        This.Parent.LimparLink()
    ENDPROC
ENDDEFINE

DEFINE CLASS AACBSAmbiente AS ComboBox
    Style = 2
    PROCEDURE InteractiveChange
        This.Parent.AmbienteAlterado()
    ENDPROC
    PROCEDURE ProgrammaticChange
        This.Parent.AmbienteAlterado()
    ENDPROC
ENDDEFINE

DEFINE CLASS AACBSFamilia AS ComboBox
    Style = 2
    PROCEDURE InteractiveChange
        This.Parent.LimparLink()
    ENDPROC
    PROCEDURE ProgrammaticChange
        This.Parent.LimparLink()
    ENDPROC
ENDDEFINE

DEFINE CLASS AACBSOpcaoPagamento AS ComboBox
    Style = 2
ENDDEFINE

DEFINE CLASS AACBSBotao AS CommandButton
    cOperacao = ""
    PROCEDURE Click
        This.Parent.Executar(This.cOperacao)
    ENDPROC
ENDDEFINE
