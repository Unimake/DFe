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
    ENDPROC

    PROCEDURE Montar
        This.Controle("lblAmbiente", "Label", ;
            "AACBS - Producao Beta (ambiente 1). Cada botao executa uma etapa. Consultas incrementais podem retornar arquivo vazio.", ;
            12, 10, This.Width - 24, 34)
        This.lblAmbiente.Anchor = 11
        This.Controle("lblClientID", "Label", "Client ID:", 12, 54, 140, 23)
        This.Controle("txtClientID", "AACBSTexto", "", 160, 50, This.Width - 184, 26)
        This.txtClientID.Anchor = 11
        This.Controle("lblClientSecret", "Label", "Client Secret:", 12, 86, 140, 23)
        This.Controle("txtClientSecret", "AACBSTexto", "", 160, 82, This.Width - 184, 26)
        This.txtClientSecret.PasswordChar = "*"
        This.txtClientSecret.Anchor = 11
        This.Controle("lblCnpj", "Label", "CNPJ base (8 digitos):", 12, 122, 145, 23)
        This.Controle("txtCnpj", "AACBSTextoContexto", "", 160, 118, 150, 26)
        This.Controle("lblFamilia", "Label", "Familia do arquivo:", 340, 122, 140, 23)
        This.Controle("cmbFamilia", "AACBSFamilia", "", 490, 118, 190, 26)
        This.cmbFamilia.AddItem("Debitos")
        This.cmbFamilia.AddItem("Creditos")
        This.cmbFamilia.ListIndex = 1
        This.Controle("lblTiquete", "Label", "Tiquete original:", 12, 158, 140, 23)
        This.Controle("txtTiquete", "AACBSTextoContexto", "", 160, 154, This.Width - 184, 26)
        This.txtTiquete.Anchor = 11
        This.Controle("lblUrl", "Label", "URL assinada:", 12, 194, 140, 23)
        * EditBox sem campo Character vinculado: preserva URLs acima de 255 caracteres.
        This.Controle("txtUrl", "EditBox", "", 160, 190, This.Width - 184, 50)
        This.txtUrl.Value = ""
        This.txtUrl.MaxLength = 0
        This.txtUrl.Anchor = 11
        This.Controle("lblExpiracao", "Label", "Expiracao (opcional):", 12, 254, 145, 23)
        This.Controle("txtExpiracao", "AACBSTexto", "", 160, 250, This.Width - 184, 26)
        This.txtExpiracao.Anchor = 11
        This.Controle("lblLink", "Label", ;
            "Copie a expiracao completa se vier no link. Download usa a URL assinada, sem credenciais OAuth.", ;
            12, 282, This.Width - 24, 26)
        This.lblLink.Anchor = 11
        This.Botao("btnAutenticar", "Testar autenticacao", "autenticar", 12, 314, 200)
        This.Botao("btnDebitos", "1. Solicitar debitos", "debitos", 224, 314, 200)
        This.Botao("btnCreditos", "1. Solicitar creditos", "creditos", 436, 314, 200)
        This.Botao("btnSituacao", "2. Consultar situacao", "situacao", 12, 356, 200)
        This.Botao("btnLink", "3. Consultar link", "link", 224, 356, 200)
        This.Botao("btnBaixar", "4. Baixar arquivo", "baixar", 436, 356, 200)
        This.Controle("lblOrientacao", "Label", ;
            "Credenciais somente em memoria. A DLL autentica as consultas. Guarde base, familia e tiquete; nao ha polling ou repeticao automatica.", ;
            12, 402, This.Width - 24, 34)
        This.lblOrientacao.Anchor = 11
        This.Controle("lblRetorno", "Label", "XML fiscal / resumo seguro de autenticacao:", 12, 450, 590, 23)
        This.Botao("btnSalvar", "Salvar XML de retorno...", "salvar", This.Width - 248, 442, 224)
        This.btnSalvar.Anchor = 9
        This.btnSalvar.Enabled = .F.
        This.Controle("txtRetorno", "EditBox", "", 12, 486, This.Width - 36, This.Height - 498)
        This.txtRetorno.Value = ""
        This.txtRetorno.ReadOnly = .T.
        This.txtRetorno.MaxLength = 0
        This.txtRetorno.FontName = "Consolas"
        This.txtRetorno.Anchor = 15
        This.Visible = .T.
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

    PROCEDURE LerContexto
        LOCAL loContexto
        loContexto = NEWOBJECT("AACBSContexto", "aacbscomum.prg")
        loContexto.ClientID = This.txtClientID.Value
        loContexto.ClientSecret = This.txtClientSecret.Value
        loContexto.Cnpj = This.txtCnpj.Value
        loContexto.Tiquete = This.txtTiquete.Value
        loContexto.TipoConsulta = This.cmbFamilia.ListIndex
        loContexto.UrlAssinada = This.txtUrl.Value
        loContexto.UrlAssinadaExpiraEm = This.txtExpiracao.Value
        RETURN m.loContexto
    ENDPROC

    PROCEDURE LimparLink
        IF PEMSTATUS(This, "txtUrl", 5)
            This.txtUrl.Value = ""
            This.txtExpiracao.Value = ""
        ENDIF
    ENDPROC

    PROCEDURE Executar(tcOperacao)
        LOCAL loContexto, loRetorno, loErro, loDiagnostico, lnMouse
        IF This.lExecutando
            RETURN
        ENDIF
        IF m.tcOperacao == "salvar"
            This.SalvarXML()
            RETURN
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
            loContexto = This.LerContexto()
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
        IF m.tcOperacao == "debitos" OR m.tcOperacao == "creditos"
            This.txtRetorno.Value = This.txtRetorno.Value + m.lcNL + ;
                "A abertura pode ter sido processada. Um tiquete de outra solicitacao que permaneceu na tela nao identifica esta tentativa. " + ;
                "Reconcilie o pedido antes de reenviar."
        ENDIF
    ENDPROC

    PROCEDURE MostrarResultado(toRetorno, tcOperacao)
        LOCAL lcResumo, lcCodigo, lcSituacao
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
        IF INLIST(m.tcOperacao, "debitos", "creditos") AND NOT EMPTY(m.toRetorno.Tiquete)
            This.txtTiquete.Value = m.toRetorno.Tiquete
            This.cmbFamilia.ListIndex = IIF(m.tcOperacao == "debitos", 1, 2)
            This.LimparLink()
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
        This.cUltimoXML = m.toRetorno.Xml
        This.txtRetorno.Value = "HTTP fiscal/download: " + TRANSFORM(m.toRetorno.HttpStatusCode) + CHR(13) + CHR(10) + ;
            m.lcSituacao + "Confira os erros de negocio no XML. Apuracao vazia pode ser valida." + CHR(13) + CHR(10) + ;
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

DEFINE CLASS AACBSFamilia AS ComboBox
    Style = 2
    PROCEDURE InteractiveChange
        This.Parent.LimparLink()
    ENDPROC
    PROCEDURE ProgrammaticChange
        This.Parent.LimparLink()
    ENDPROC
ENDDEFINE

DEFINE CLASS AACBSBotao AS CommandButton
    cOperacao = ""
    PROCEDURE Click
        This.Parent.Executar(This.cOperacao)
    ENDPROC
ENDDEFINE
