Attribute VB_Name = "modAACBSOffline"
Option Explicit
Option Compare Text

Private mVerificacoes As Long
Private mFalhas As Long
Private mLog As String
Private mUltimoNumero As Long
Private mUltimaFonte As String
Private mUltimaDescricao As String
Private mFase As String
Private mCaminhoProgresso As String

Public Sub Main()
    Dim caminho As String
    Dim arquivo As Integer
    Dim numero As Long
    caminho = Command$
    If Len(caminho) >= 2 Then
        If Left$(caminho, 1) = Chr$(34) And Right$(caminho, 1) = Chr$(34) Then
            caminho = Mid$(caminho, 2, Len(caminho) - 2)
        End If
    End If
    If Len(caminho) = 0 Then caminho = App.Path & "\resultado.log"
    mCaminhoProgresso = caminho & ".progresso.log"
    On Error GoTo FalhaInesperada
    MarcarFase "CONSULTAS": TestarConsultas
    MarcarFase "DARF": TestarDARFs
    MarcarFase "DOWNLOAD": TestarDownload
    MarcarFase "AUTENTICACAO": TestarAutenticacao
    MarcarFase "VALIDACAO": TestarValidacao
    MarcarFase "DIAGNOSTICO": TestarDiagnostico
    MarcarFase "INTERFACE": TestarInterface caminho
    GoTo Gravar
FalhaInesperada:
    numero = Err.Number
    mFalhas = mFalhas + 1
    mLog = mLog & "FALHOU: excecao local inesperada; fase=" & mFase & "; numero=" & CStr(numero) & vbCrLf
Gravar:
    On Error Resume Next
    Unload frmAACBSTeste
    On Error GoTo 0
    mLog = mLog & "AACBS VB6 offline: " & CStr(mVerificacoes) & " verificacoes; " & CStr(mFalhas) & " falhas." & vbCrLf
    arquivo = FreeFile
    Open caminho For Output As #arquivo
    Print #arquivo, mLog;
    Close #arquivo
End Sub

Private Sub Conferir(ByVal condicao As Boolean, ByVal descricao As String)
    mVerificacoes = mVerificacoes + 1
    If Not condicao Then
        mFalhas = mFalhas + 1
        mLog = mLog & "FALHOU: " & descricao & vbCrLf
    End If
End Sub

Private Sub ConferirTexto(ByVal recebido As String, ByVal esperado As String, ByVal descricao As String)
    Conferir Len(recebido) = Len(esperado), descricao & ": comprimento"
    Conferir StrComp(recebido, esperado, vbBinaryCompare) = 0, descricao & ": conteudo"
End Sub

Private Function Contexto() As CAACBSContexto
    Dim c As CAACBSContexto
    Set c = New CAACBSContexto
    c.ClientID = " CLIENTE-SINTETICO "
    c.ClientSecret = " SEGREDO-SINTETICO "
    c.Cnpj = "00000001"
    c.Tiquete = "TIQUETE-ORIGINAL"
    c.TipoConsulta = 2
    c.UrlAssinada = "https://storage.example.test/a%2Fb?sig=SINTETICO%2F%3D&z=%2B&z=%20"
    c.UrlAssinadaExpiraEm = "2099-12-02T10:11:12.123456789-03:00"
    Set Contexto = c
End Function

Private Function Invocar(ByVal operacao As String, ByVal c As CAACBSContexto, ByVal f As CFabricaAACBSTeste) As CAACBSResultado
    Select Case operacao
        Case "Autenticar": Set Invocar = AACBSAutenticar(c, f)
        Case "ConsultarDebitos": Set Invocar = AACBSConsultarDebitos(c, f)
        Case "ConsultarCreditos": Set Invocar = AACBSConsultarCreditos(c, f)
        Case "ConsultarPagamentos": Set Invocar = AACBSConsultarPagamentos(c, f)
        Case "ConsultarRecolhimentos": Set Invocar = AACBSConsultarRecolhimentos(c, f)
        Case "ConsultarSituacaoSolicitacao": Set Invocar = AACBSConsultarSituacao(c, f)
        Case "ConsultarLinkDownload": Set Invocar = AACBSConsultarLink(c, f)
        Case "BaixarArquivoRetorno": Set Invocar = AACBSBaixarArquivo(c, f)
        Case "GerarDarfAdquirente": Set Invocar = AACBSGerarDarfAdquirente(c, f)
        Case "GerarDarfContribuinte": Set Invocar = AACBSGerarDarfContribuinte(c, f)
        Case Else: Err.Raise 5, "AACBS.TESTE", "Operacao de teste inexistente."
    End Select
End Function

Private Function Falhar(ByVal operacao As String, ByVal c As CAACBSContexto, ByVal f As CFabricaAACBSTeste) As Long
    Dim r As CAACBSResultado
    mUltimoNumero = 0
    mUltimaFonte = ""
    mUltimaDescricao = ""
    On Error GoTo Capturada
    Set r = Invocar(operacao, c, f)
    Exit Function
Capturada:
    mUltimoNumero = Err.Number
    mUltimaFonte = Err.Source
    mUltimaDescricao = Err.Description
    Falhar = mUltimoNumero
    Err.Clear
End Function

Private Sub ConferirChamada(ByVal f As CFabricaAACBSTeste, ByVal operacao As String)
    Conferir f.Chamadas = 1, operacao & ": uma unica execucao"
    ConferirTexto f.UltimoProgID, "Unimake.Business.DFe.Servicos.AACBS." & operacao, operacao & ": ProgID servico"
    ConferirTexto f.UltimoModelo.ProgID, "Unimake.Business.DFe.Xml.AACBS." & operacao, operacao & ": ProgID modelo"
    ConferirTexto f.UltimoModelo.Versao, "1.00", operacao & ": versao"
    Conferir f.UltimaConfiguracao.TipoDFe = 24, operacao & ": TipoDFe"
    Conferir f.UltimaConfiguracao.TipoAmbiente = 1, operacao & ": Producao Beta"
    Conferir Not f.UltimaConfiguracao.HasProxy, operacao & ": conexao direta"
End Sub

Private Sub TestarConsultas()
    Dim c As CAACBSContexto
    Dim r As CAACBSResultado
    Dim f As CFabricaAACBSTeste
    Dim nomes As Variant
    Dim nome As Variant
    Set c = Contexto()
    nomes = Array("ConsultarDebitos", "ConsultarCreditos", "ConsultarSituacaoSolicitacao", "ConsultarLinkDownload")
    For Each nome In nomes
        Set f = New CFabricaAACBSTeste
        Set r = Invocar(CStr(nome), c, f)
        ConferirChamada f, CStr(nome)
        ConferirTexto f.UltimaConfiguracao.ClientID, c.ClientID, "Credencial ID integral"
        ConferirTexto f.UltimaConfiguracao.ClientSecret, c.ClientSecret, "Credencial segredo integral"
        If CStr(nome) = "ConsultarDebitos" Or CStr(nome) = "ConsultarCreditos" Then
            ConferirTexto f.UltimoModelo.Cnpj, "00000001", "Base com zeros iniciais"
            ConferirTexto f.UltimoModelo.UrlRetorno, "", "Sem webhook inventado"
            ConferirTexto r.Tiquete, "TIQUETE-SINTETICO", "Tiquete retornado"
        Else
            ConferirTexto f.UltimoModelo.TiqueteSolicitacao, c.Tiquete, "Tiquete original"
        End If
        If CStr(nome) = "ConsultarSituacaoSolicitacao" Then Conferir r.Situacao = 2, "Situacao tipada"
        If CStr(nome) = "ConsultarLinkDownload" Then
            ConferirTexto r.UrlAssinada, c.UrlAssinada, "Link integral"
            ConferirTexto r.UrlAssinadaExpiraEm, c.UrlAssinadaExpiraEm, "Expiracao integral"
        End If
    Next nome
    Set f = New CFabricaAACBSTeste
    f.Cenario = "fiscal"
    Set r = AACBSConsultarCreditos(c, f)
    Conferir r.HttpStatusCode = 403, "Erro fiscal preserva HTTP"
    ConferirTexto r.Tiquete, "", "Erro fiscal nao inventa tiquete"
    Conferir InStr(1, r.Xml, "NEGADO-SINTETICO", vbBinaryCompare) > 0, "Erro fiscal permanece no XML"
    Conferir f.Chamadas = 1, "Erro fiscal sem retentativa"
End Sub

Private Sub TestarDownload()
    Dim c As CAACBSContexto
    Dim r As CAACBSResultado
    Dim f As CFabricaAACBSTeste
    Dim familia As Variant
    Dim textoLongo As String
    Set c = Contexto()
    textoLongo = "https://storage.example.test/a%2Fb?sig=" & String$(1400, "x") & "&z=%2B&z=%20&raw=+"
    c.UrlAssinada = textoLongo
    c.ClientID = ""
    c.ClientSecret = ""
    For Each familia In Array(1, 2, 5, 6)
        c.TipoConsulta = familia
        Set f = New CFabricaAACBSTeste
        Set r = AACBSBaixarArquivo(c, f)
        ConferirChamada f, "BaixarArquivoRetorno"
        ConferirTexto f.UltimaConfiguracao.ClientID, "", "Download sem ClientID"
        ConferirTexto f.UltimaConfiguracao.ClientSecret, "", "Download sem ClientSecret"
        ConferirTexto f.UltimoModelo.Cnpj, c.Cnpj, "Download base original"
        ConferirTexto f.UltimoModelo.TiqueteSolicitacao, c.Tiquete, "Download tiquete original"
        ConferirTexto f.UltimoModelo.UrlAssinada, textoLongo, "Download URL acima de 1024 caracteres"
        Conferir f.UltimoModelo.TipoConsulta = familia, "Download familia original"
        ConferirTexto f.UltimoModelo.UrlAssinadaExpiraEmField, c.UrlAssinadaExpiraEm, "Download fracao e fuso integrais"
        If familia = 1 Or familia = 2 Then
            Conferir InStr(1, r.Xml, "apuracao", vbBinaryCompare) > 0, "Download vazio preserva XML"
        Else
            Conferir InStr(1, r.Xml, "darf", vbBinaryCompare) > 0, "Download DARF preserva guia no XML"
            Conferir InStr(1, r.Xml, "informacoesPagamento", vbBinaryCompare) > 0, "Download DARF preserva informacoesPagamento"
            Conferir InStr(1, r.Xml, "apuracao", vbBinaryCompare) = 0, "Download DARF nao exige apuracao"
        End If
    Next familia
    c.UrlAssinadaExpiraEm = ""
    Set f = New CFabricaAACBSTeste
    Set r = AACBSBaixarArquivo(c, f)
    ConferirTexto f.UltimoModelo.UrlAssinadaExpiraEmField, "", "Expiracao opcional sem data inventada"
    c.Tiquete = "TIQUETE-" & ChrW$(&H4E2D) & ChrW$(&HE7)
    c.UrlAssinada = "https://storage.example.test/" & ChrW$(&H4E2D) & "?sig=" & String$(1400, "x") & "%2F%3D"
    Set f = New CFabricaAACBSTeste
    Set r = AACBSBaixarArquivo(c, f)
    ConferirTexto f.UltimoModelo.TiqueteSolicitacao, c.Tiquete, "BSTR Unicode preservado"
    ConferirTexto f.UltimoModelo.UrlAssinada, c.UrlAssinada, "BSTR Unicode e URL longa preservados"
End Sub

Private Sub TestarAutenticacao()
    Dim c As CAACBSContexto
    Dim r As CAACBSResultado
    Dim f As CFabricaAACBSTeste
    Dim codigos As Variant
    Dim codigo As Variant
    Dim status As Variant
    Set c = Contexto()
    Set f = New CFabricaAACBSTeste
    Set r = AACBSAutenticar(c, f)
    ConferirChamada f, "Autenticar"
    Conferir r.HttpStatusCode = 200, "HTTP OAuth de sucesso"
    Conferir r.TokenDisponivel, "Token utilizavel"
    ConferirTexto r.Xml, "", "XML OAuth nao disponibilizado"
    ConferirTexto r.CodigoOAuth, "", "OAuth sucesso sem erro inventado"
    Set f = New CFabricaAACBSTeste
    f.Cenario = "cache"
    Set r = AACBSAutenticar(c, f)
    Conferir r.HttpStatusCode = 0 And r.TokenDisponivel, "Cache sem HTTP remoto inventado"
    codigos = Array("invalid_request", "invalid_client", "invalid_grant", "unauthorized_client", "unsupported_grant_type", "invalid_scope")
    For Each status In Array(400, 401)
        For Each codigo In codigos
            Set f = New CFabricaAACBSTeste
            f.Cenario = "oauth"
            f.HttpOAuth = CLng(status)
            f.CodigoOAuth = CStr(codigo)
            Set r = AACBSAutenticar(c, f)
            ConferirTexto r.CodigoOAuth, CStr(codigo), "Whitelist OAuth exata"
            Conferir r.HttpStatusCode = CLng(status), "HTTP OAuth de erro"
            Conferir Not r.TokenDisponivel, "OAuth erro sem token utilizavel"
            ConferirTexto r.Xml, "", "OAuth erro sem corpo bruto"
        Next codigo
    Next status
    For Each codigo In Array("invalid_client_SENTINELA", "INVALID_CLIENT", "SENTINELA-ERRO", "invalid_client ")
        Set f = New CFabricaAACBSTeste
        f.Cenario = "oauth"
        f.CodigoOAuth = CStr(codigo)
        Set r = AACBSAutenticar(c, f)
        ConferirTexto r.CodigoOAuth, "", "OAuth desconhecido nao exposto"
        Conferir Not r.TokenDisponivel, "OAuth desconhecido sem token utilizavel"
        ConferirTexto r.Xml, "", "OAuth desconhecido sem XML"
    Next codigo
End Sub

Private Sub TestarValidacao()
    Dim c As CAACBSContexto
    Dim f As CFabricaAACBSTeste
    Dim valor As Variant
    Dim n As Long
    For Each valor In Array("00000001000100", "1234A678", " 0000001", "")
        Set c = Contexto()
        c.Cnpj = CStr(valor)
        Set f = New CFabricaAACBSTeste
        n = Falhar("ConsultarCreditos", c, f)
        Conferir n <> 0, "Base invalida rejeitada"
        Conferir f.Chamadas = 0, "Base invalida sem transporte"
    Next valor
    For Each valor In Array(-1, 0, 7)
        Set c = Contexto()
        c.TipoConsulta = CLng(valor)
        Set f = New CFabricaAACBSTeste
        n = Falhar("BaixarArquivoRetorno", c, f)
        Conferir n <> 0 And f.Chamadas = 0, "Familia invalida sem transporte"
    Next valor
    Set c = Contexto()
    c.ClientSecret = ""
    Set f = New CFabricaAACBSTeste
    n = Falhar("ConsultarCreditos", c, f)
    Conferir n <> 0 And f.Chamadas = 0, "Credencial ausente sem transporte"
    Set c = Contexto()
    c.Tiquete = ""
    Set f = New CFabricaAACBSTeste
    n = Falhar("ConsultarSituacaoSolicitacao", c, f)
    Conferir n <> 0 And f.Chamadas = 0, "Tiquete ausente sem transporte"
    Set c = Contexto()
    c.UrlAssinada = ""
    Set f = New CFabricaAACBSTeste
    n = Falhar("BaixarArquivoRetorno", c, f)
    Conferir n <> 0 And f.Chamadas = 0, "URL ausente sem transporte"
End Sub

Private Sub TestarDiagnostico()
    Dim c As CAACBSContexto
    Dim d As CAACBSDiagnostico
    Dim f As CFabricaAACBSTeste
    Dim r As CAACBSResultado
    Dim cenarios As Variant
    Dim fases As Variant
    Dim http As Variant
    Dim i As Long
    Dim n As Long
    cenarios = Array("criar_configuracao", "criar_modelo", "criar_servico", "executar_429", "resultado_201", "xml_202", "auth_aux", "http_quebrado", "html", "json_invalido")
    fases = Array("CRIAR_CONFIGURACAO", "CRIAR_MODELO", "CRIAR_SERVICO", "EXECUTAR_SERVICO", "LER_RESULTADO_TIPADO", "LER_XML_RETORNO", "EXECUTAR_SERVICO", "EXECUTAR_SERVICO", "EXECUTAR_SERVICO", "EXECUTAR_SERVICO")
    http = Array(0, 0, 0, 429, 201, 202, 0, 0, 400, 400)
    For i = 0 To UBound(cenarios)
        Set c = Contexto()
        Set d = New CAACBSDiagnostico
        Set c.Diagnostico = d
        Set f = New CFabricaAACBSTeste
        f.Cenario = CStr(cenarios(i))
        n = Falhar("ConsultarCreditos", c, f)
        Conferir n = vbObjectError + 9101, "Erro original numerico preservado"
        ConferirTexto mUltimaFonte, "AACBS.FONTE-SINTETICA", "Fonte original preservada"
        ConferirTexto mUltimaDescricao, "SENTINELA-ERRO-ORIGINAL", "Descricao sintetica original preservada"
        ConferirTexto d.Etapa, CStr(fases(i)), "Fase original preservada"
        Conferir d.HttpStatusCode = CLng(http(i)), "HTTP pertence a chamada"
        Conferir d.CodigoVB6 = vbObjectError + 9101, "Diagnostico preserva HRESULT negativo"
        If Left$(CStr(cenarios(i)), 6) = "criar_" Then
            Conferir f.Chamadas = 0, "Falha criacao sem execucao"
        Else
            Conferir f.Chamadas = 1, "Falha sem retentativa"
        End If
    Next i
    Set c = Contexto()
    Set d = New CAACBSDiagnostico
    d.HttpStatusCode = 201
    d.CodigoVB6 = 123
    Set c.Diagnostico = d
    Set f = New CFabricaAACBSTeste
    f.Cenario = "auth_aux"
    n = Falhar("ConsultarCreditos", c, f)
    Conferir d.HttpStatusCode = 0, "Diagnostico reiniciado sem HTTP anterior"
    Conferir d.CodigoVB6 = vbObjectError + 9101, "Diagnostico reiniciado com erro atual"
    For Each http In Array(99, 600, 200.5, "201", True)
        Set c = Contexto()
        Set d = New CAACBSDiagnostico
        Set c.Diagnostico = d
        Set f = New CFabricaAACBSTeste
        f.Cenario = "http_invalido"
        f.HttpInvalido = http
        n = Falhar("ConsultarCreditos", c, f)
        Conferir d.HttpStatusCode = 0 And f.Chamadas = 1, "HTTP diagnostico exige inteiro numerico valido"
    Next http
End Sub

Private Sub TestarInterface(ByVal caminho As String)
    Dim painel As ctlAACBS
    Dim f As CFabricaAACBSTeste
    Dim campo As Object
    Dim tamanhos As Variant
    Dim tamanho As Variant
    Dim id As String, segredo As String, url As String, expiracao As String
    Dim texto As String, arquivoXML As String
    Dim i As Long, nome As Variant, dimensao As Variant
    Load frmAACBSTeste
    ' Evitar cobrir a janela do usuario; usar controles VB6 reais e seus eventos.
    frmAACBSTeste.Move -30000, -30000
    frmAACBSTeste.Show
    Set painel = frmAACBSTeste.ComponenteAACBS
    Set campo = painel.ControleParaTeste("txtClientSecret")
    ConferirTexto campo.Text, "", "UI inicia sem segredo"
    ConferirTexto campo.PasswordChar, "*", "UI mascara o segredo"
    Conferir campo.MaxLength = 0, "UI segredo sem limite artificial"
    Set campo = painel.ControleParaTeste("txtClientID")
    Conferir campo.MaxLength = 0, "UI ClientID sem limite artificial"
    Set campo = painel.ControleParaTeste("txtUrl")
    Conferir campo.MaxLength = 0, "UI URL sem limite artificial"
    Set campo = painel.ControleParaTeste("txtRetorno")
    Conferir campo.Locked, "UI retorno somente leitura"
    Set campo = painel.ControleParaTeste("cmdSalvar")
    Conferir Not campo.Enabled, "UI sem XML inicial para salvar"
    For Each dimensao In Array(Array(10380, 8700), Array(11580, 10800), Array(14640, 11520))
        frmAACBSTeste.ComponenteAACBS.Move 120, 120, CLng(dimensao(0)), CLng(dimensao(1))
        DoEvents
        For Each nome In Array("txtClientID", "txtClientSecret", "txtCnpj", "txtTiquete", "cmbAmbiente", "cmbFamilia", "txtUrl", "txtExpiracao", "txtRetorno", "cmdAutenticar", "cmdDebitos", "cmdCreditos", "cmdPagamentos", "cmdRecolhimentos", "cmdSituacao", "cmdLink", "cmdBaixar", "cmdSalvar", "txtChavesDFE", "txtValoresParciais", "cmbOpcaoRAD", "cmbOpcaoPCONT", "txtPaPCONT", "txtValorPCONT", "cmdDarfAdquirente", "cmdDarfContribuinte")
            Set campo = painel.ControleParaTeste(CStr(nome))
            Conferir campo.Visible, "UI controle visivel " & CStr(nome)
            Conferir campo.Left >= 0 And campo.Top >= 0, "UI escala preserva origem " & CStr(nome)
            Conferir campo.Left + campo.Width <= CLng(dimensao(0)), "UI escala preserva largura " & CStr(nome)
            Conferir campo.Top + campo.Height <= CLng(dimensao(1)), "UI escala preserva altura " & CStr(nome)
        Next nome
        ConferirNaoSobrepostos painel, "txtChavesDFE", "txtPaPCONT"
        ConferirNaoSobrepostos painel, "txtValoresParciais", "txtValorPCONT"
        ConferirNaoSobrepostos painel, "cmdDarfAdquirente", "cmdDarfContribuinte"
        ConferirNaoSobrepostos painel, "cmdCreditos", "cmdPagamentos"
        ConferirNaoSobrepostos painel, "cmdPagamentos", "cmbOpcaoPCONT"
        ConferirNaoSobrepostos painel, "cmdRecolhimentos", "cmdSituacao"
        ConferirNaoSobrepostos painel, "cmdRecolhimentos", "cmdLink"
        ConferirNaoSobrepostos painel, "cmdBaixar", "lblLimite"
        ConferirNaoSobrepostos painel, "txtChavesDFE", "txtRetorno"
    Next dimensao
    MarcarFase "INTERFACE_ENTRADA"
    For Each tamanho In Array(40, 400, 1500)
        id = " ID +/:=" & String$(CLng(tamanho), "i") & " "
        segredo = " SEGREDO +/:=" & String$(CLng(tamanho), "s") & " "
        Digitar painel, "txtClientID", id, "txtClientSecret"
        Digitar painel, "txtClientSecret", segredo, "txtCnpj"
        Set f = New CFabricaAACBSTeste
        Set painel.FabricaTeste = f
        Clicar painel, "cmdAutenticar"
        Conferir f.Chamadas = 1, "UI autenticacao uma unica execucao"
        ConferirTexto f.UltimaConfiguracao.ClientID, id, "UI edicao interativa preserva ClientID"
        ConferirTexto f.UltimaConfiguracao.ClientSecret, segredo, "UI edicao interativa preserva segredo"
        ConferirTexto painel.UltimoXML, "", "UI autenticacao nunca disponibiliza XML"
        Set campo = painel.ControleParaTeste("cmdSalvar")
        Conferir Not campo.Enabled, "UI autenticacao nao habilita salvar"
        ConferirInterfaceSegura painel, id, segredo
    Next tamanho
    Conferir FalharGravacao(painel, caminho & ".oauth.xml") = 5, "UI autenticacao nao pode ser salva"
    Conferir Len(Dir$(caminho & ".oauth.xml")) = 0, "UI nao cria arquivo de autenticacao"
    Set f = New CFabricaAACBSTeste
    f.Cenario = "oauth"
    f.CodigoOAuth = "SENTINELA-ERRO-OAUTH-NAO-PADRAO"
    Set painel.FabricaTeste = f
    Clicar painel, "cmdAutenticar"
    Conferir f.Chamadas = 1, "UI erro OAuth sem retentativa"
    ConferirInterfaceSegura painel, id, segredo
    Set campo = painel.ControleParaTeste("txtRetorno")
    Conferir InStr(1, campo.Text, "400", vbBinaryCompare) > 0, "UI erro OAuth preserva HTTP400"
    Conferir InStr(1, campo.Text, "Codigo OAuth:", vbBinaryCompare) = 0, "UI OAuth desconhecido sem codigo inventado"
    Set f = New CFabricaAACBSTeste
    f.Cenario = "html"
    Set painel.FabricaTeste = f
    Clicar painel, "cmdAutenticar"
    Conferir f.Chamadas = 1, "UI resposta tecnica OAuth sem retentativa"
    ConferirInterfaceSegura painel, id, segredo
    Set campo = painel.ControleParaTeste("txtRetorno")
    Conferir InStr(1, campo.Text, "HTTP autenticacao: 400", vbBinaryCompare) > 0, "UI status tecnico pertence a autenticacao"
    Conferir InStr(1, campo.Text, "HTTP fiscal/download", vbBinaryCompare) = 0, "UI nao atribui status OAuth ao fiscal"
    Conferir InStr(1, campo.Text, "invalid_client", vbBinaryCompare) = 0, "UI resposta tecnica nao inventa invalid_client"

    Digitar painel, "txtCnpj", "00000001", "txtTiquete"
    Set f = New CFabricaAACBSTeste
    Set painel.FabricaTeste = f
    Clicar painel, "cmdDebitos"
    ConferirChamada f, "ConsultarDebitos"
    ConferirTexto f.UltimoModelo.Cnpj, "00000001", "UI debitos preserva zeros"
    Set campo = painel.ControleParaTeste("txtTiquete")
    ConferirTexto campo.Text, "TIQUETE-SINTETICO", "UI apresenta tiquete para retomada"
    Set f = New CFabricaAACBSTeste
    Set painel.FabricaTeste = f
    Clicar painel, "cmdCreditos"
    ConferirChamada f, "ConsultarCreditos"
    Digitar painel, "txtTiquete", "TIQUETE-ORIGINAL", "txtCnpj"
    Set f = New CFabricaAACBSTeste
    Set painel.FabricaTeste = f
    Clicar painel, "cmdSituacao"
    ConferirChamada f, "ConsultarSituacaoSolicitacao"
    ConferirTexto f.UltimoModelo.TiqueteSolicitacao, "TIQUETE-ORIGINAL", "UI consulta tiquete informado"
    Set f = New CFabricaAACBSTeste
    Set painel.FabricaTeste = f
    Clicar painel, "cmdLink"
    ConferirChamada f, "ConsultarLinkDownload"
    Set campo = painel.ControleParaTeste("txtUrl")
    ConferirTexto campo.Text, "https://storage.example.test/a%2Fb?sig=SINTETICO%2F%3D&z=%2B&z=%20", "UI recebe link literal"
    Set campo = painel.ControleParaTeste("txtExpiracao")
    ConferirTexto campo.Text, "2099-12-02T10:11:12.123456789-03:00", "UI recebe expiracao literal"

    ' Download independente de autenticacao: o contexto e preenchido primeiro.
    Digitar painel, "txtClientID", "", "txtClientSecret"
    Digitar painel, "txtClientSecret", "", "txtCnpj"
    Digitar painel, "txtCnpj", "00000001", "txtTiquete"
    Digitar painel, "txtTiquete", "TIQUETE-DOWNLOAD", "txtUrl"
    Set campo = painel.ControleParaTeste("cmbFamilia")
    campo.ListIndex = 1
    url = "https://storage.example.test/a%2Fb?sig=" & String$(1500, "u") & "&x=%2B&x=%20&raw=+"
    expiracao = "2099-12-02T10:11:12.123456789-03:00"
    Digitar painel, "txtUrl", url, "txtExpiracao"
    Digitar painel, "txtExpiracao", expiracao, "txtCnpj"
    Set f = New CFabricaAACBSTeste
    Set painel.FabricaTeste = f
    Clicar painel, "cmdBaixar"
    ConferirChamada f, "BaixarArquivoRetorno"
    ConferirTexto f.UltimoModelo.UrlAssinada, url, "UI URL digitada acima de 1024 intacta"
    ConferirTexto f.UltimoModelo.UrlAssinadaExpiraEmField, expiracao, "UI expiracao fracionaria intacta"
    Conferir f.UltimoModelo.TipoConsulta = 2, "UI familia creditos no download"
    ConferirTexto f.UltimaConfiguracao.ClientSecret, "", "UI download sem credenciais"
    Digitar painel, "txtTiquete", "TIQUETE-OUTRO", "txtCnpj"
    Set campo = painel.ControleParaTeste("txtUrl")
    ConferirTexto campo.Text, "", "UI trocar tiquete invalida URL anterior"
    Set campo = painel.ControleParaTeste("txtExpiracao")
    ConferirTexto campo.Text, "", "UI trocar tiquete invalida expiracao anterior"

    Digitar painel, "txtClientID", "ID-SINTETICO", "txtClientSecret"
    Digitar painel, "txtClientSecret", "SEGREDO-SINTETICO", "txtCnpj"
    Set f = New CFabricaAACBSTeste
    f.Cenario = "executar_429"
    Set painel.FabricaTeste = f
    Clicar painel, "cmdCreditos"
    Conferir f.Chamadas = 1, "UI falha sem retentativa"
    Set campo = painel.ControleParaTeste("txtRetorno")
    texto = campo.Text
    Conferir InStr(1, texto, "429", vbBinaryCompare) > 0, "UI diagnostico exibe HTTP original"
    Conferir InStr(1, texto, "EXECUTAR_SERVICO", vbBinaryCompare) > 0, "UI diagnostico exibe fase original"
    Conferir InStr(1, texto, CStr(vbObjectError + 9101), vbBinaryCompare) > 0, "UI diagnostico exibe HRESULT original"
    ConferirInterfaceSegura painel, "ID-SINTETICO", "SEGREDO-SINTETICO"
    ConferirTexto painel.UltimoXML, "", "UI falha nao reutiliza XML anterior"
    Set f = New CFabricaAACBSTeste
    f.Cenario = "auth_aux"
    Set painel.FabricaTeste = f
    Clicar painel, "cmdCreditos"
    Set campo = painel.ControleParaTeste("txtRetorno")
    Conferir InStr(1, campo.Text, "429", vbBinaryCompare) = 0, "UI nao reutiliza status de outra chamada"
    Conferir InStr(1, campo.Text, "HTTP fiscal/download", vbBinaryCompare) = 0, "UI autenticacao auxiliar sem HTTP fiscal inventado"

    MarcarFase "INTERFACE_PAGAMENTOS_RECOLHIMENTOS"
    TestarInterfaceAmbientes painel
    TestarInterfacePagamentosRecolhimentos painel

    MarcarFase "INTERFACE_DARF"
    TestarInterfaceDARFs painel

    Set f = New CFabricaAACBSTeste
    f.Cenario = "unicode_xml"
    Set painel.FabricaTeste = f
    Clicar painel, "cmdCreditos"
    arquivoXML = caminho & ".xml"
    painel.GravarXML arquivoXML
    ConferirUTF8 arquivoXML
    Unload frmAACBSTeste
End Sub

Private Function FalharGravacao(ByVal painel As ctlAACBS, ByVal caminho As String) As Long
    On Error GoTo Capturar
    painel.GravarXML caminho
    Exit Function
Capturar:
    FalharGravacao = Err.Number
    Err.Clear
End Function

Private Sub Digitar(ByVal painel As ctlAACBS, ByVal nome As String, ByVal valor As String, ByVal proximo As String)
    Dim campo As Object, seguinte As Object
    Set campo = painel.ControleParaTeste(nome)
    Set seguinte = painel.ControleParaTeste(proximo)
    campo.SetFocus
    campo.SelStart = 0
    campo.SelLength = Len(campo.Text)
    campo.SelText = valor
    seguinte.SetFocus
    DoEvents
    ConferirTexto campo.Text, valor, "Entrada interativa " & nome
End Sub

Private Sub Clicar(ByVal painel As ctlAACBS, ByVal nome As String)
    Dim botao As Object
    Set botao = painel.ControleParaTeste(nome)
    botao.Value = True
    DoEvents
End Sub

Private Sub ConferirInterfaceSegura(ByVal painel As ctlAACBS, ByVal id As String, ByVal segredo As String)
    Dim campo As Object, texto As String
    Set campo = painel.ControleParaTeste("txtRetorno")
    texto = campo.Text
    Conferir InStr(1, texto, id, vbBinaryCompare) = 0, "UI nao exibe ClientID"
    Conferir InStr(1, texto, segredo, vbBinaryCompare) = 0, "UI nao exibe segredo"
    Conferir InStr(1, texto, "SENTINELA-TOKEN", vbBinaryCompare) = 0, "UI nao exibe token"
    Conferir InStr(1, texto, "SENTINELA-ERRO", vbBinaryCompare) = 0, "UI nao exibe erro bruto"
    Conferir InStr(1, texto, "SENTINELA-DESCRICAO", vbBinaryCompare) = 0, "UI nao exibe descricao OAuth"
    Conferir InStr(1, texto, "SENTINELA-URI", vbBinaryCompare) = 0, "UI nao exibe URI OAuth"
    Conferir InStr(1, texto, "AACBS.FONTE-SINTETICA", vbBinaryCompare) = 0, "UI nao exibe Source da excecao"
End Sub

Private Sub ConferirUTF8(ByVal caminho As String)
    Dim arquivo As Integer, dados() As Byte
    Dim prefixo As String, sufixo As String
    Dim meio As Variant, i As Long, inicio As Long
    prefixo = "<retConsultarCreditos><mensagem>a"
    sufixo = "</mensagem></retConsultarCreditos>"
    ' UTF8 esperado para c-cedilha, a-til, o, espaco e ideograma U+4E2D.
    meio = Array(195, 167, 195, 163, 111, 32, 228, 184, 173)
    arquivo = FreeFile
    Open caminho For Binary Access Read As #arquivo
    ReDim dados(0 To LOF(arquivo) - 1)
    Get #arquivo, , dados
    Close #arquivo
    Conferir UBound(dados) + 1 = Len(prefixo) + 9 + Len(sufixo), "Arquivo XML UTF8 sem BOM: tamanho"
    For i = 1 To Len(prefixo)
        Conferir dados(i - 1) = AscW(Mid$(prefixo, i, 1)), "Arquivo XML prefixo ASCII sem BOM"
    Next i
    inicio = Len(prefixo)
    For i = 0 To UBound(meio)
        Conferir dados(inicio + i) = CByte(meio(i)), "Arquivo XML bytes UTF8 Unicode"
    Next i
    inicio = inicio + 9
    For i = 1 To Len(sufixo)
        Conferir dados(inicio + i - 1) = AscW(Mid$(sufixo, i, 1)), "Arquivo XML sufixo integral"
    Next i
End Sub

Private Function ContextoDarf() As CAACBSContexto
    Dim c As CAACBSContexto
    Set c = Contexto()
    c.OpcaoPagamento = "PAGAMENTO_TOTAL"
    c.Pa = "12/2099"
    c.ChavesDFE.Add String$(43, "0") & "1"
    c.ChavesDFE.Add String$(43, "0") & "2"
    Set ContextoDarf = c
End Function

Private Sub TestarDARFs()
    Dim c As CAACBSContexto, f As CFabricaAACBSTeste
    Dim r As CAACBSResultado, d As CAACBSDiagnostico
    Dim nome As Variant, valor As Variant, i As Long, j As Long, n As Long
    For Each nome In Array("GerarDarfAdquirente", "GerarDarfContribuinte")
        Set c = ContextoDarf()
        ' Residuos de parcial devem ser omitidos no pagamento total.
        c.ValoresParciais.Add "RESIDUO-INVALIDO"
        c.ValorParcial = "RESIDUO-INVALIDO"
        Set f = New CFabricaAACBSTeste
        Set r = Invocar(CStr(nome), c, f)
        ConferirChamada f, CStr(nome)
        ConferirTexto f.UltimoModelo.Cnpj, "00000001", "DARF base8 integral"
        ConferirTexto f.UltimoModelo.OpcaoPagamento, "PAGAMENTO_TOTAL", "DARF opcao total global"
        ConferirTexto f.UltimoModelo.UrlRetorno, "", "DARF sem webhook inventado"
        ConferirTexto f.UltimaConfiguracao.ClientID, c.ClientID, "DARF ClientID integral"
        ConferirTexto f.UltimaConfiguracao.ClientSecret, c.ClientSecret, "DARF segredo integral"
        Conferir r.HttpStatusCode = 201, "DARF abertura HTTP201"
        ConferirTexto r.Tiquete, "TIQUETE-SINTETICO", "DARF abertura devolve tiquete"
        Conferir InStr(1, r.Xml, "tEASegundos", vbBinaryCompare) > 0, "DARF preserva estimativa no recibo XML"
        Conferir InStr(1, r.Xml, "<darf", vbBinaryCompare) = 0, "DARF abertura nao devolve guia"
        Conferir f.UltimoModelo.ValoresParciais.Count = 0, "RAD total omite lista parcial residual"
        Conferir f.UltimoModelo.GravacoesValorParcial = 0, "PCONT total omite valor escalar residual"
        If CStr(nome) = "GerarDarfAdquirente" Then
            Conferir f.UltimoModelo.ChavesDFE.Count = 2, "RAD total envia duas chaves"
            ConferirTexto CStr(f.UltimoModelo.ChavesDFE(1)), String$(43, "0") & "1", "RAD primeira chave na ordem"
            ConferirTexto CStr(f.UltimoModelo.ChavesDFE(2)), String$(43, "0") & "2", "RAD segunda chave na ordem"
        Else
            ConferirTexto f.UltimoModelo.Pa, "12/2099", "PCONT periodo literal"
            Conferir f.UltimoModelo.ChavesDFE.Count = 0, "PCONT sem lista de chaves RAD"
        End If
        For Each valor In Array("00000001000100", "1234A678", " 0000001", "")
            Set c = ContextoDarf()
            c.Cnpj = CStr(valor)
            Set f = New CFabricaAACBSTeste
            n = Falhar(CStr(nome), c, f)
            Conferir n <> 0 And f.Chamadas = 0, "DARF base invalida bloqueada localmente"
        Next valor
        For Each valor In Array("", "PAGAMENTO_total", "PAGAMENTO_TOTAL ", "OUTRA")
            Set c = ContextoDarf()
            c.OpcaoPagamento = CStr(valor)
            Set f = New CFabricaAACBSTeste
            n = Falhar(CStr(nome), c, f)
            Conferir n <> 0 And f.Chamadas = 0, "DARF opcao invalida nao transportada"
        Next valor
        Set c = ContextoDarf()
        Set d = New CAACBSDiagnostico
        Set c.Diagnostico = d
        Set f = New CFabricaAACBSTeste
        f.Cenario = "executar_429"
        n = Falhar(CStr(nome), c, f)
        Conferir n = vbObjectError + 9101, "DARF preserva erro original"
        Conferir d.HttpStatusCode = 429, "DARF preserva HTTP original"
        ConferirTexto d.Etapa, "EXECUTAR_SERVICO", "DARF preserva etapa original"
        ConferirTexto mUltimaDescricao, "SENTINELA-ERRO-ORIGINAL", "DARF erro original nao substituido"
        Conferir f.Chamadas = 1, "DARF nao repete abertura com HTTP429"
    Next nome

    For Each valor In Array("0", "0.00", "9999999999999999.99", "00000000000000000000001.20")
        Set c = ContextoDarf()
        c.OpcaoPagamento = "PAGAMENTO_PARCIAL"
        c.ValoresParciais.Add CStr(valor)
        c.ValoresParciais.Add "1.23"
        c.ValorParcial = CStr(valor)
        For Each nome In Array("GerarDarfAdquirente", "GerarDarfContribuinte")
            Set f = New CFabricaAACBSTeste
            Set r = Invocar(CStr(nome), c, f)
            Conferir f.Chamadas = 1, "DARF parcial executa uma vez"
            ConferirTexto f.UltimoModelo.OpcaoPagamento, "PAGAMENTO_PARCIAL", "DARF parcial opcao integral"
            If CStr(nome) = "GerarDarfAdquirente" Then
                Conferir f.UltimoModelo.ValoresParciais.Count = 2, "RAD um valor por chave"
                ConferirTexto CStr(f.UltimoModelo.ValoresParciais(1)), CStr(valor), "RAD valor BSTR preciso sem arredondar"
                ConferirTexto CStr(f.UltimoModelo.ValoresParciais(2)), "1.23", "RAD segunda parcela mantem ordem"
            Else
                ConferirTexto CStr(f.UltimoModelo.ValorDarfParcialField), CStr(valor), "PCONT valor BSTR preciso sem arredondar"
                Conferir f.UltimoModelo.GravacoesValorParcial = 1, "PCONT uma atribuicao escalar"
                Conferir f.UltimoModelo.ValoresParciais.Count = 0, "PCONT sem array de parcelas RAD"
            End If
        Next nome
    Next valor
    For Each valor In Array("", "-1", "+1", "1,23", "1.001", "1e2", " 1.00", "1.00 ", "10000000000000000", ".10", "1.", "NaN")
        For Each nome In Array("GerarDarfAdquirente", "GerarDarfContribuinte")
            Set c = ContextoDarf()
            c.OpcaoPagamento = "PAGAMENTO_PARCIAL"
            c.ValoresParciais.Add CStr(valor)
            c.ValoresParciais.Add "1.00"
            c.ValorParcial = CStr(valor)
            Set f = New CFabricaAACBSTeste
            n = Falhar(CStr(nome), c, f)
            Conferir n <> 0 And f.Chamadas = 0, "DARF parcial invalido sem transporte ou arredondamento"
        Next nome
    Next valor
    For Each valor In Array(1.23, 1, True, Null, Empty)
        Set c = ContextoDarf()
        c.OpcaoPagamento = "PAGAMENTO_PARCIAL"
        c.ValoresParciais.Add valor
        c.ValoresParciais.Add "1.00"
        Set f = New CFabricaAACBSTeste
        n = Falhar("GerarDarfAdquirente", c, f)
        Conferir n <> 0 And f.Chamadas = 0, "RAD rejeita Variant nao textual antes de conversao"
    Next valor
    For i = 0 To 3
        If i <> 2 Then
            Set c = ContextoDarf()
            c.OpcaoPagamento = "PAGAMENTO_PARCIAL"
            For j = 1 To i
                c.ValoresParciais.Add "1.00"
            Next j
            Set f = New CFabricaAACBSTeste
            n = Falhar("GerarDarfAdquirente", c, f)
            Conferir n <> 0 And f.Chamadas = 0, "RAD cardinalidade parcial diferente das chaves bloqueada"
        End If
    Next i
    Set c = ContextoDarf()
    Set c.ChavesDFE = New Collection
    Set f = New CFabricaAACBSTeste
    n = Falhar("GerarDarfAdquirente", c, f)
    Conferir n <> 0 And f.Chamadas = 0, "RAD zero chaves bloqueado"
    For i = 1 To 99
        c.ChavesDFE.Add String$(41, "0") & Format$(i, "000")
    Next i
    Set f = New CFabricaAACBSTeste
    Set r = AACBSGerarDarfAdquirente(c, f)
    Conferir f.Chamadas = 1 And f.UltimoModelo.ChavesDFE.Count = 99, "RAD permite lote de99chaves"
    c.ChavesDFE.Add String$(41, "0") & "100"
    Set f = New CFabricaAACBSTeste
    n = Falhar("GerarDarfAdquirente", c, f)
    Conferir n <> 0 And f.Chamadas = 0, "RAD centesima chave bloqueada"
    Set c = ContextoDarf()
    Set c.ChavesDFE = New Collection
    c.ChavesDFE.Add String$(43, "0") & ChrW$(&H4E2D)
    Set f = New CFabricaAACBSTeste
    Set r = AACBSGerarDarfAdquirente(c, f)
    ConferirTexto CStr(f.UltimoModelo.ChavesDFE(1)), CStr(c.ChavesDFE(1)), "RAD BSTR chave nao e convertido em numero"

    For Each valor In Array(123, True, Null, Empty)
        Set c = ContextoDarf()
        Set c.ChavesDFE = New Collection
        c.ChavesDFE.Add valor
        Set f = New CFabricaAACBSTeste
        n = Falhar("GerarDarfAdquirente", c, f)
        Conferir n <> 0 And f.Chamadas = 0, "RAD chave numerica ou nula nao convertida silenciosamente"
    Next valor
    Set c = ContextoDarf()
    Set c.ChavesDFE = Nothing
    Set f = New CFabricaAACBSTeste
    n = Falhar("GerarDarfAdquirente", c, f)
    Conferir n <> 0 And f.Chamadas = 0, "RAD colecao nula sem transporte"
    Set c = ContextoDarf()
    c.OpcaoPagamento = "PAGAMENTO_PARCIAL"
    Set c.ValoresParciais = Nothing
    Set f = New CFabricaAACBSTeste
    n = Falhar("GerarDarfAdquirente", c, f)
    Conferir n <> 0 And f.Chamadas = 0, "RAD parcelas nulas sem transporte"

    Set c = Contexto()
    c.TipoConsulta = 5
    Set f = New CFabricaAACBSTeste
    f.Cenario = "darf_negado"
    Set r = AACBSBaixarArquivo(c, f)
    Conferir r.HttpStatusCode = 200, "DARF erro negocio pode ter HTTP200"
    Conferir InStr(1, r.Xml, "<cdRetorno>DADOS_DE_ENTRADA_INVALIDOS</cdRetorno>", vbBinaryCompare) > 0, "DARF erro negocio preserva cdRetorno"
    Conferir InStr(1, r.Xml, "CAMPO-SINTETICO", vbBinaryCompare) > 0, "DARF erro negocio preserva dadosInvalidos textual"
    ConferirTexto r.Tiquete, "", "Download nao inventa novo tiquete"
    Conferir f.Chamadas = 1, "DARF erro negocio nao abre ou repete pedido"
End Sub
Private Sub TestarInterfaceAmbientes(ByVal painel As ctlAACBS)
    Dim campo As Object, f As CFabricaAACBSTeste, nome As Variant
    Set campo = painel.ControleParaTeste("cmbAmbiente")
    Conferir campo.ListCount = 2 And campo.ListIndex = 0, "Ambientes explicitos; padrao historico Producao"
    campo.ListIndex = 1
    Digitar painel, "txtClientID", "CLIENTE-SINTETICO", "txtClientSecret"
    Digitar painel, "txtClientSecret", "SEGREDO-SINTETICO", "txtCnpj"
    Digitar painel, "txtCnpj", "00000001", "txtTiquete"
    For Each nome In Array("cmdCreditos", "cmdSituacao", "cmdLink", "cmdBaixar")
        Set f = New CFabricaAACBSTeste
        Set painel.FabricaTeste = f
        Clicar painel, CStr(nome)
        Conferir f.Chamadas = 1, "Piloto executa uma etapa por clique"
        Conferir f.UltimaConfiguracao.TipoAmbiente = 2, "Piloto acompanha as quatro etapas"
    Next nome
    Set campo = painel.ControleParaTeste("cmbAmbiente")
    campo.ListIndex = 0
    For Each nome In Array("txtTiquete", "txtUrl", "txtExpiracao", "txtRetorno")
        Set campo = painel.ControleParaTeste(CStr(nome))
        ConferirTexto campo.Text, "", "Troca de ambiente limpa " & CStr(nome)
    Next nome
    ConferirTexto painel.UltimoXML, "", "Troca de ambiente limpa XML para salvar"
    Set campo = painel.ControleParaTeste("cmdSalvar")
    Conferir Not campo.Enabled, "Troca de ambiente desabilita salvar"
End Sub

Private Sub TestarInterfacePagamentosRecolhimentos(ByVal painel As ctlAACBS)
    Const CnpjBase As String = "00000001"
    Const ID As String = "ID-SINTETICO"
    Const Segredo As String = "SEGREDO-SINTETICO"
    Dim f As CFabricaAACBSTeste
    Dim Campo As Object, Familia As Object
    Dim Nome As Variant, Ni As Variant, Tipo As Long
    Dim Operacao As String, Botao As String, Tiquete As String, Url As String, Expiracao As String
    Set Familia = painel.ControleParaTeste("cmbFamilia")
    Digitar painel, "txtClientID", ID, "txtClientSecret"
    Digitar painel, "txtClientSecret", Segredo, "txtCnpj"
    Digitar painel, "txtCnpj", CnpjBase, "txtTiquete"
    Tipo = 3
    For Each Nome In Array("Pagamentos", "Recolhimentos")
        Operacao = "Consultar" & CStr(Nome)
        Botao = "cmd" & CStr(Nome)
        Tiquete = "TIQUETE-" & Operacao
        For Each Ni In Array(CnpjBase, CnpjBase & "000100")
            Familia.ListIndex = 1
            Digitar painel, "txtTiquete", "TIQUETE-ANTERIOR", "txtUrl"
            Digitar painel, "txtUrl", "https://example.test/ANTERIOR?sig=TESTE", "txtExpiracao"
            Digitar painel, "txtExpiracao", "2099-12-01T10:11:12Z", "txtCnpj"
            Set f = New CFabricaAACBSTeste
            Set painel.FabricaTeste = f
            Clicar painel, Botao
            ConferirChamada f, Operacao
            Conferir f.Criacoes = 3 And f.ContagemConfirmacoes = 0, "Consulta cria apenas configuracao, modelo e servico"
            ConferirTexto f.UltimoModelo.Cnpj, CnpjBase, "Abertura envia base de 8 digitos com zeros"
            ConferirTexto f.UltimoModelo.UrlRetorno, "", "Abertura sem webhook"
            ConferirTexto f.UltimaConfiguracao.ClientID, ID, "Abertura envia ClientID"
            ConferirTexto f.UltimaConfiguracao.ClientSecret, Segredo, "Abertura envia segredo"
            Conferir Familia.ListIndex = Tipo - 1, "Abertura seleciona a familia correta"
            Set Campo = painel.ControleParaTeste("txtTiquete")
            ConferirTexto Campo.Text, Tiquete, "Abertura substitui tiquete anterior"
            Set Campo = painel.ControleParaTeste("txtUrl")
            ConferirTexto Campo.Text, "", "Abertura limpa link anterior"
            Set Campo = painel.ControleParaTeste("txtExpiracao")
            ConferirTexto Campo.Text, "", "Abertura limpa expiracao anterior"
            ConferirTexto painel.UltimoXML, f.UltimoServico.RetornoWSString, "Abertura preserva XML do recibo"

            Set f = New CFabricaAACBSTeste
            Set painel.FabricaTeste = f
            Clicar painel, "cmdBaixar"
            Conferir f.Criacoes = 0, "Download sem link da nova abertura e bloqueado"

            Set f = New CFabricaAACBSTeste
            f.Cenario = "concluida"
            Set painel.FabricaTeste = f
            Clicar painel, "cmdSituacao"
            ConferirChamada f, "ConsultarSituacaoSolicitacao"
            ConferirTexto f.UltimoModelo.TiqueteSolicitacao, Tiquete, "Situacao usa tiquete da nova abertura"
            Conferir InStr(1, painel.UltimoXML, "CONCLUIDA", vbBinaryCompare) > 0, "Situacao preserva XML concluido"

            Set f = New CFabricaAACBSTeste
            Set painel.FabricaTeste = f
            Clicar painel, "cmdLink"
            ConferirChamada f, "ConsultarLinkDownload"
            ConferirTexto f.UltimoModelo.TiqueteSolicitacao, Tiquete, "Link usa tiquete da nova abertura"
            Set Campo = painel.ControleParaTeste("txtUrl")
            Url = Campo.Text
            Set Campo = painel.ControleParaTeste("txtExpiracao")
            Expiracao = Campo.Text
            Conferir Len(Url) > 0 And Len(Expiracao) > 0, "Link devolve URL e expiracao"

            Set f = New CFabricaAACBSTeste
            f.NiArquivo = CStr(Ni)
            Set painel.FabricaTeste = f
            Clicar painel, "cmdBaixar"
            ConferirChamada f, "BaixarArquivoRetorno"
            Conferir f.UltimoModelo.TipoConsulta = Tipo, "Download usa familia da abertura"
            ConferirTexto f.UltimoModelo.Cnpj, CnpjBase, "Download preserva base sem substituir pelo NI"
            ConferirTexto f.UltimoModelo.TiqueteSolicitacao, Tiquete, "Download preserva tiquete"
            ConferirTexto f.UltimoModelo.UrlAssinada, Url, "Download preserva URL assinada"
            ConferirTexto f.UltimoModelo.UrlAssinadaExpiraEmField, Expiracao, "Download preserva expiracao"
            ConferirTexto f.UltimaConfiguracao.ClientID, "", "Download omite ClientID mesmo preenchido na tela"
            ConferirTexto f.UltimaConfiguracao.ClientSecret, "", "Download omite segredo mesmo preenchido na tela"
            ConferirTexto painel.UltimoXML, f.UltimoServico.RetornoWSString, "Download preserva XML integral"
            Conferir InStr(1, painel.UltimoXML, "<retArquivo" & CStr(Nome) & " ", vbBinaryCompare) > 0, "XML contem a familia solicitada"
            Conferir InStr(1, painel.UltimoXML, "<ni>" & CStr(Ni) & "</ni>", vbBinaryCompare) > 0, "XML preserva NI completo com zeros"
            ConferirInterfaceSegura painel, ID, Segredo
        Next Ni

        Set f = New CFabricaAACBSTeste
        f.Cenario = "executar_429"
        Set painel.FabricaTeste = f
        Clicar painel, Botao
        Conferir f.Chamadas = 1, "Falha da abertura sem repetir ou encadear"
        Set Campo = painel.ControleParaTeste("txtTiquete")
        ConferirTexto Campo.Text, "", "Falha da abertura invalida tiquete anterior"
        Set Campo = painel.ControleParaTeste("txtUrl")
        ConferirTexto Campo.Text, "", "Falha da abertura invalida link anterior"
        Set Campo = painel.ControleParaTeste("txtExpiracao")
        ConferirTexto Campo.Text, "", "Falha da abertura invalida expiracao anterior"
        ConferirTexto painel.UltimoXML, "", "Falha da abertura invalida XML anterior"
        ConferirInterfaceSegura painel, ID, Segredo

        Digitar painel, "txtCnpj", CnpjBase & "000100", "txtTiquete"
        Set f = New CFabricaAACBSTeste
        Set painel.FabricaTeste = f
        Clicar painel, Botao
        Conferir f.Criacoes = 0, "CNPJ de 14 digitos rejeitado sem truncar ou criar objetos"
        Digitar painel, "txtCnpj", CnpjBase, "txtTiquete"
        Tipo = Tipo + 1
    Next Nome
End Sub

Private Sub TestarInterfaceDARFs(ByVal painel As ctlAACBS)
    Dim f As CFabricaAACBSTeste
    Dim campo As Object, outro As Object
    Dim nome As Variant, operacao As String, anterior As String
    Dim familia As Variant, i As Long, xml As String
    Dim chave1 As String, chave2 As String
    chave1 = String$(43, "0") & "1"
    chave2 = String$(43, "0") & "2"
    Digitar painel, "txtClientID", "ID-SINTETICO", "txtClientSecret"
    Digitar painel, "txtClientSecret", "SEGREDO-SINTETICO", "txtCnpj"
    Digitar painel, "txtCnpj", "00000001", "txtTiquete"
    Set campo = painel.ControleParaTeste("cmbFamilia")
    Conferir campo.ListCount = 6, "UI seis familias"
    MarcarFase "INTERFACE_FAMILIAS"
    familiasUI painel
    Set campo = painel.ControleParaTeste("cmbOpcaoRAD")
    Conferir campo.ListIndex = 0, "UI RAD inicia pagamento total"
    Set campo = painel.ControleParaTeste("txtValoresParciais")
    Conferir Not campo.Enabled, "UI total RAD desabilita valores parciais"
    Set campo = painel.ControleParaTeste("cmbOpcaoPCONT")
    Conferir campo.ListIndex = 0, "UI PCONT inicia pagamento total"
    Set campo = painel.ControleParaTeste("txtValorPCONT")
    Conferir Not campo.Enabled, "UI total PCONT desabilita valor parcial"
    Digitar painel, "txtChavesDFE", chave1 & vbCrLf & chave2, "txtPaPCONT"
    Digitar painel, "txtPaPCONT", "12/2099", "txtCnpj"
    Set campo = painel.ControleParaTeste("txtChavesDFE")
    Conferir campo.MultiLine And campo.MaxLength = 0, "UI lote RAD sem truncar chaves multilinha"
    Set campo = painel.ControleParaTeste("txtValoresParciais")
    Conferir campo.MultiLine And campo.MaxLength = 0, "UI parcelas RAD sem truncar valores multilinha"
    MarcarFase "INTERFACE_DARF_CONFIRMACAO"
    For Each nome In Array("cmdDarfAdquirente", "cmdDarfContribuinte")
        If CStr(nome) = "cmdDarfAdquirente" Then
            operacao = "GerarDarfAdquirente"
        Else
            operacao = "GerarDarfContribuinte"
        End If
        Set f = New CFabricaAACBSTeste
        Set painel.FabricaTeste = f
        Clicar painel, "cmdDebitos"
        anterior = painel.UltimoXML
        Digitar painel, "txtTiquete", "TICKET-ANTERIOR", "txtUrl"
        Digitar painel, "txtUrl", "https://example.test/anterior?sig=SINTETICO", "txtExpiracao"
        Digitar painel, "txtExpiracao", "2099-12-31T01:02:03.123-03:00", "txtCnpj"
        Set f = New CFabricaAACBSTeste
        Set painel.FabricaTeste = f
        Clicar painel, CStr(nome)
        Conferir f.ContagemConfirmacoes = 1, "UI DARF exige uma confirmacao"
        ConferirTexto f.OperacaoConfirmada, operacao, "UI confirma operacao exata"
        Conferir f.Criacoes = 0 And f.Chamadas = 0, "UI cancelar DARF nao cria COM ou executa"
        Set campo = painel.ControleParaTeste("txtTiquete")
        ConferirTexto campo.Text, "TICKET-ANTERIOR", "UI cancelar preserva tiquete"
        Set campo = painel.ControleParaTeste("txtUrl")
        ConferirTexto campo.Text, "https://example.test/anterior?sig=SINTETICO", "UI cancelar preserva URL"
        Set campo = painel.ControleParaTeste("txtExpiracao")
        ConferirTexto campo.Text, "2099-12-31T01:02:03.123-03:00", "UI cancelar preserva expiracao"
        ConferirTexto painel.UltimoXML, anterior, "UI cancelar preserva XML"
        Set f = New CFabricaAACBSTeste
        f.AprovacaoDarfs = True
        Set painel.FabricaTeste = f
        Clicar painel, CStr(nome)
        Conferir f.ContagemConfirmacoes = 1, "UI DARF confirmado uma vez"
        ConferirChamada f, operacao
        ConferirTexto f.UltimoModelo.OpcaoPagamento, "PAGAMENTO_TOTAL", "UI DARF total"
        Set campo = painel.ControleParaTeste("txtTiquete")
        ConferirTexto campo.Text, "TIQUETE-SINTETICO", "UI DARF recibo substitui tiquete"
        Set campo = painel.ControleParaTeste("txtUrl")
        ConferirTexto campo.Text, "", "UI DARF abertura elimina URL anterior"
        Set campo = painel.ControleParaTeste("txtExpiracao")
        ConferirTexto campo.Text, "", "UI DARF abertura elimina expiracao anterior"
        Conferir InStr(1, painel.UltimoXML, "tEASegundos", vbBinaryCompare) > 0, "UI DARF preserva estimativa no XML"
        Set campo = painel.ControleParaTeste("cmbFamilia")
        If CStr(nome) = "cmdDarfAdquirente" Then
            Conferir campo.ListIndex = 4, "UI abertura RAD seleciona familia5"
        Else
            Conferir campo.ListIndex = 5, "UI abertura PCONT seleciona familia6"
        End If
        Digitar painel, "txtUrl", "https://example.test/anterior?sig=SINTETICO", "txtExpiracao"
        Digitar painel, "txtExpiracao", "2099-12-31T01:02:03.123-03:00", "txtCnpj"
        Set f = New CFabricaAACBSTeste
        f.AprovacaoDarfs = True
        f.Cenario = "executar_429"
        Set painel.FabricaTeste = f
        Clicar painel, CStr(nome)
        Conferir f.Chamadas = 1, "UI falha DARF nao repete"
        Set campo = painel.ControleParaTeste("txtTiquete")
        ConferirTexto campo.Text, "", "UI DARF falho nao reaproveita tiquete"
        Set campo = painel.ControleParaTeste("txtUrl")
        ConferirTexto campo.Text, "", "UI DARF falho nao reaproveita URL"
        Set campo = painel.ControleParaTeste("txtExpiracao")
        ConferirTexto campo.Text, "", "UI DARF falho nao reaproveita expiracao"
        Set campo = painel.ControleParaTeste("txtRetorno")
        Conferir InStr(1, campo.Text, "429", vbBinaryCompare) > 0, "UI DARF falho preserva HTTP"
        Conferir InStr(1, campo.Text, "EXECUTAR_SERVICO", vbBinaryCompare) > 0, "UI DARF falho preserva etapa"
        ConferirInterfaceSegura painel, "ID-SINTETICO", "SEGREDO-SINTETICO"
    Next nome
    Set campo = painel.ControleParaTeste("cmbOpcaoRAD")
    campo.ListIndex = 1
    MarcarFase "INTERFACE_DARF_PARCIAL"
    Digitar painel, "txtValoresParciais", "9999999999999999.99" & vbCrLf & "0", "txtCnpj"
    Set f = New CFabricaAACBSTeste
    f.AprovacaoDarfs = True
    Set painel.FabricaTeste = f
    Clicar painel, "cmdDarfAdquirente"
    ConferirChamada f, "GerarDarfAdquirente"
    ConferirTexto CStr(f.UltimoModelo.ValoresParciais(1)), "9999999999999999.99", "UI RAD maximo16.2 sem arredondar"
    ConferirTexto CStr(f.UltimoModelo.ValoresParciais(2)), "0", "UI RAD parcial zero permitido"
    Set campo = painel.ControleParaTeste("cmbOpcaoPCONT")
    campo.ListIndex = 1
    Digitar painel, "txtValorPCONT", "9999999999999999.99", "txtCnpj"
    Set f = New CFabricaAACBSTeste
    f.AprovacaoDarfs = True
    Set painel.FabricaTeste = f
    Clicar painel, "cmdDarfContribuinte"
    ConferirChamada f, "GerarDarfContribuinte"
    ConferirTexto CStr(f.UltimoModelo.ValorDarfParcialField), "9999999999999999.99", "UI PCONT maximo16.2 sem arredondar"
    ConferirTexto f.UltimoModelo.Pa, "12/2099", "UI PCONT periodo preservado"
    ' Nao ocultar linhas vazias internas: cardinalidade precisa continuar visivel.
    Digitar painel, "txtValoresParciais", "1.00" & vbCrLf & vbCrLf & "2.00", "txtCnpj"
    Set f = New CFabricaAACBSTeste
    f.AprovacaoDarfs = True
    Set painel.FabricaTeste = f
    Clicar painel, "cmdDarfAdquirente"
    Conferir f.Chamadas = 0, "UI RAD linha vazia interna nao removida silenciosamente"
    Set campo = painel.ControleParaTeste("cmbOpcaoRAD")
    campo.ListIndex = 0
    Set campo = painel.ControleParaTeste("cmbOpcaoPCONT")
    campo.ListIndex = 0
End Sub

Private Sub familiasUI(ByVal painel As ctlAACBS)
    Dim campo As Object, f As CFabricaAACBSTeste
    Dim familias As Variant, i As Long
    familias = Array(1, 2, 3, 4, 5, 6)
    For i = 0 To UBound(familias)
        Set campo = painel.ControleParaTeste("cmbFamilia")
        campo.ListIndex = i
        Digitar painel, "txtTiquete", "TIQUETE-FAMILIA", "txtUrl"
        Digitar painel, "txtUrl", "https://storage.example.test/a%2Fb?sig=" & String$(1500, "x"), "txtExpiracao"
        Digitar painel, "txtExpiracao", "2099-12-31T01:02:03.123-03:00", "txtCnpj"
        Set f = New CFabricaAACBSTeste
        Set painel.FabricaTeste = f
        Clicar painel, "cmdBaixar"
        ConferirChamada f, "BaixarArquivoRetorno"
        Conferir f.UltimoModelo.TipoConsulta = CLng(familias(i)), "UI familia mapeada explicitamente"
        Conferir Len(f.UltimoModelo.UrlAssinada) > 255, "UI familia preserva URL longa"
    Next i
End Sub
Private Sub ConferirNaoSobrepostos(ByVal painel As ctlAACBS, ByVal nomeA As String, ByVal nomeB As String)
    Dim a As Object, b As Object
    Set a = painel.ControleParaTeste(nomeA)
    Set b = painel.ControleParaTeste(nomeB)
    Conferir a.Left + a.Width <= b.Left Or b.Left + b.Width <= a.Left Or _
             a.Top + a.Height <= b.Top Or b.Top + b.Height <= a.Top, _
             "UI campos nao se sobrepoem " & nomeA & " e " & nomeB
End Sub
Private Sub MarcarFase(ByVal Fase As String)
    Dim arquivo As Integer
    mFase = Fase
    ' Apenas etapa/contagem sintetica para localizar uma interrupcao do teste.
    arquivo = FreeFile
    Open mCaminhoProgresso For Append As #arquivo
    Print #arquivo, Fase & ": " & CStr(mVerificacoes) & " verificacoes"
    Close #arquivo
End Sub