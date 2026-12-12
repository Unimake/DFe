VERSION 1.0 CLASS
BEGIN
  MultiUse = -1  'True
END
Attribute VB_Name = "CAACBSExemplo"
Attribute VB_GlobalNameSpace = False
Attribute VB_Creatable = False
Attribute VB_PredeclaredId = False
Attribute VB_Exposed = False
Option Explicit
Option Compare Binary

Private mFabrica As Object
Private mDiagnostico As CAACBSDiagnostico

Public Sub Inicializar(ByVal Contexto As CAACBSContexto, Optional ByVal Fabrica As Object = Nothing)
    If Contexto Is Nothing Then
        Err.Raise 5, "AACBS.Inicializar", "Informe o contexto da solicitacao AACBS."
    End If
    Set mFabrica = Fabrica
    Set mDiagnostico = Contexto.Diagnostico
    If Not mDiagnostico Is Nothing Then
        mDiagnostico.Etapa = "PREPARAR_CHAMADA"
        mDiagnostico.HttpStatusCode = 0
        mDiagnostico.CodigoVB6 = 0
    End If
End Sub

Public Sub MarcarEtapa(ByVal Etapa As String)
    On Error GoTo Ignorar
    If mDiagnostico Is Nothing Then Exit Sub
    Select Case Etapa
        Case "PREPARAR_CHAMADA", "VALIDAR_CAMPOS", "CRIAR_CONFIGURACAO", _
             "CRIAR_MODELO", "CRIAR_SERVICO", "EXECUTAR_SERVICO", _
             "LER_XML_RETORNO", "LER_RESULTADO_TIPADO"
            mDiagnostico.Etapa = Etapa
    End Select
Ignorar:
End Sub

Private Sub RegistrarCodigo(ByVal Numero As Long)
    On Error GoTo Ignorar
    If Not mDiagnostico Is Nothing Then mDiagnostico.CodigoVB6 = Numero
Ignorar:
End Sub

Private Sub RegistrarHttp(ByVal Servico As Object)
    Dim Valor As Variant
    On Error GoTo Ignorar
    If mDiagnostico Is Nothing Then Exit Sub
    If Servico Is Nothing Then Exit Sub
    Valor = Servico.HttpStatusCode
    ' Nao converter texto ou Boolean em HTTP; zero nao e resposta recebida.
    Select Case VarType(Valor)
        Case vbByte, vbInteger, vbLong, vbSingle, vbDouble, vbCurrency, vbDecimal
            If Valor < 100 Then Exit Sub
            If Valor > 599 Then Exit Sub
            If Valor <> Fix(Valor) Then Exit Sub
            mDiagnostico.HttpStatusCode = CLng(Valor)
    End Select
Ignorar:
End Sub

Public Function Criar(ByVal ProgID As String) As Object
    Dim Numero As Long, Fonte As String, Descricao As String
    Dim ArquivoAjuda As String, ContextoAjuda As Long
    On Error GoTo Falha
    If StrComp(ProgID, "Unimake.Business.DFe.Servicos.Configuracao", vbBinaryCompare) = 0 Then
        MarcarEtapa "CRIAR_CONFIGURACAO"
    ElseIf Left$(ProgID, 31) = "Unimake.Business.DFe.Xml.AACBS." Then
        MarcarEtapa "CRIAR_MODELO"
    ElseIf Left$(ProgID, 36) = "Unimake.Business.DFe.Servicos.AACBS." Then
        MarcarEtapa "CRIAR_SERVICO"
    End If
    If mFabrica Is Nothing Then
        Set Criar = CreateObject(ProgID)
    Else
        Set Criar = mFabrica.Criar(ProgID)
    End If
    Exit Function
Falha:
    Numero = Err.Number
    Fonte = Err.Source
    Descricao = Err.Description
    ArquivoAjuda = Err.HelpFile
    ContextoAjuda = Err.HelpContext
    RegistrarCodigo Numero
    ' Preservar a excecao existente; nunca registrar seus textos no diagnostico.
    Err.Raise Numero, Fonte, Descricao, ArquivoAjuda, ContextoAjuda
End Function

Public Function CriarConfiguracao(ByVal Contexto As CAACBSContexto, ByVal ExigirCredenciais As Boolean) As Object
    Dim Configuracao As Object
    MarcarEtapa "VALIDAR_CAMPOS"
    If ExigirCredenciais Then
        If Len(Trim$(Contexto.ClientID)) = 0 Then
            Err.Raise 5, "AACBS.Configuracao", "Informe o Client ID do AACBS."
        End If
        If Len(Trim$(Contexto.ClientSecret)) = 0 Then
            Err.Raise 5, "AACBS.Configuracao", "Informe o Client Secret do AACBS."
        End If
    End If
    Set Configuracao = Criar("Unimake.Business.DFe.Servicos.Configuracao")
    Configuracao.TipoDFe = 24 ' AACBS.
    If Contexto.TipoAmbiente <> 1 And Contexto.TipoAmbiente <> 2 Then
        Err.Raise 5, "AACBS.Configuracao", "Escolha Producao (1) ou Producao Restrita (Piloto) (2)."
    End If
    Configuracao.TipoAmbiente = Contexto.TipoAmbiente
    Configuracao.HasProxy = False ' Conexao direta.
    If ExigirCredenciais Then
        ' Validar ausencia sem alterar o par entregue pelo consumidor.
        Configuracao.ClientID = Contexto.ClientID
        Configuracao.ClientSecret = Contexto.ClientSecret
    End If
    Set CriarConfiguracao = Configuracao
End Function

Public Sub ValidarBase(ByVal Cnpj As String)
    Dim Indice As Long, Digito As Long
    MarcarEtapa "VALIDAR_CAMPOS"
    If Len(Cnpj) <> 8 Then
        Err.Raise 5, "AACBS.ValidarBase", "Informe o CNPJ base da matriz com exatamente oito digitos."
    End If
    For Indice = 1 To Len(Cnpj)
        Digito = AscW(Mid$(Cnpj, Indice, 1))
        If Digito < 48 Or Digito > 57 Then
            Err.Raise 5, "AACBS.ValidarBase", "O CNPJ base deve conter somente oito digitos."
        End If
    Next Indice
End Sub

Public Sub ValidarTiquete(ByVal Tiquete As String)
    MarcarEtapa "VALIDAR_CAMPOS"
    If Len(Trim$(Tiquete)) = 0 Then
        Err.Raise 5, "AACBS.ValidarTiquete", "Informe o tiquete da solicitacao original."
    End If
End Sub

Public Sub ValidarOpcaoPagamento(ByVal Opcao As String)
    MarcarEtapa "VALIDAR_CAMPOS"
    If Opcao <> "PAGAMENTO_TOTAL" And Opcao <> "PAGAMENTO_PARCIAL" Then
        Err.Raise 5, "AACBS.ValidarOpcaoPagamento", "Informe PAGAMENTO_TOTAL ou PAGAMENTO_PARCIAL."
    End If
End Sub

' Subconjunto de entrada do exemplo: texto ASCII sem sinal, com ponto decimal,
' ate 16 inteiros significativos e duas casas textuais. Nunca arredondar.
Public Sub ValidarValorParcial(ByVal Valor As Variant)
    Dim TextoValor As String, Indice As Long, Digito As Long
    Dim Fracao As Boolean, Inteiros As Long, Decimais As Long
    Dim Significativos As Long, TemSignificativo As Boolean
    MarcarEtapa "VALIDAR_CAMPOS"
    ' Checar o tipo ANTES de qualquer conversao, inclusive em Collections.
    If VarType(Valor) <> vbString Then GoTo Invalido
    TextoValor = CStr(Valor)
    If Len(TextoValor) = 0 Then GoTo Invalido
    For Indice = 1 To Len(TextoValor)
        Digito = AscW(Mid$(TextoValor, Indice, 1))
        If Digito = 46 Then
            If Fracao Or Inteiros = 0 Then GoTo Invalido
            Fracao = True
        Else
            If Digito < 48 Or Digito > 57 Then GoTo Invalido
            If Fracao Then
                Decimais = Decimais + 1
                If Decimais > 2 Then GoTo Invalido
            Else
                Inteiros = Inteiros + 1
                If Digito <> 48 Then TemSignificativo = True
                If TemSignificativo Then Significativos = Significativos + 1
                If Significativos > 16 Then GoTo Invalido
            End If
        End If
    Next Indice
    If Fracao And Decimais = 0 Then GoTo Invalido
    Exit Sub
Invalido:
    Err.Raise 5, "AACBS.ValidarValorParcial", "Informe o valor como texto, com ponto, ate 16 inteiros e duas casas decimais, sem separador de milhar."
End Sub

Public Function ExecutarServico(ByVal ProgID As String, ByVal Modelo As Object, ByVal Configuracao As Object) As Object
    Dim Servico As Object
    Dim Numero As Long, Fonte As String, Descricao As String
    Dim ArquivoAjuda As String, ContextoAjuda As Long
    On Error GoTo Falha
    Set Servico = Criar(ProgID)
    MarcarEtapa "EXECUTAR_SERVICO"
    ' Exatamente uma execucao. A DLL cuida de autenticacao e transporte.
    Servico.Executar Modelo, Configuracao
    RegistrarHttp Servico
    Set ExecutarServico = Servico
    Exit Function
Falha:
    Numero = Err.Number
    Fonte = Err.Source
    Descricao = Err.Description
    ArquivoAjuda = Err.HelpFile
    ContextoAjuda = Err.HelpContext
    RegistrarHttp Servico
    RegistrarCodigo Numero
    Err.Raise Numero, Fonte, Descricao, ArquivoAjuda, ContextoAjuda
End Function

Public Function ConsultarPorBase(ByVal Operacao As String, ByVal Contexto As CAACBSContexto) As CAACBSResultado
    Dim Configuracao As Object, Modelo As Object, Servico As Object, Retorno As Object
    Dim Resultado As CAACBSResultado
    ValidarBase Contexto.Cnpj
    Set Configuracao = CriarConfiguracao(Contexto, True)
    Set Modelo = Criar("Unimake.Business.DFe.Xml.AACBS." & Operacao)
    Modelo.Versao = "1.00"
    Modelo.Cnpj = Contexto.Cnpj
    Modelo.UrlRetorno = "" ' Sem webhook neste exemplo.
    Set Servico = ExecutarServico("Unimake.Business.DFe.Servicos.AACBS." & Operacao, Modelo, Configuracao)
    Set Resultado = RetornoFiscal(Servico)
    Set Retorno = LerResultado(Servico)
    Resultado.Tiquete = Texto(Retorno.TiqueteSolicitacao)
    Set ConsultarPorBase = Resultado
End Function

Public Function LerResultado(ByVal Servico As Object) As Object
    Dim Numero As Long, Fonte As String, Descricao As String
    Dim ArquivoAjuda As String, ContextoAjuda As Long
    On Error GoTo Falha
    MarcarEtapa "LER_RESULTADO_TIPADO"
    Set LerResultado = Servico.Result
    Exit Function
Falha:
    Numero = Err.Number
    Fonte = Err.Source
    Descricao = Err.Description
    ArquivoAjuda = Err.HelpFile
    ContextoAjuda = Err.HelpContext
    RegistrarCodigo Numero
    Err.Raise Numero, Fonte, Descricao, ArquivoAjuda, ContextoAjuda
End Function

Public Function RetornoFiscal(ByVal Servico As Object) As CAACBSResultado
    Dim Resultado As CAACBSResultado
    Dim Numero As Long, Fonte As String, Descricao As String
    Dim ArquivoAjuda As String, ContextoAjuda As Long
    On Error GoTo Falha
    MarcarEtapa "LER_XML_RETORNO"
    Set Resultado = New CAACBSResultado
    Resultado.HttpStatusCode = CLng(Servico.HttpStatusCode)
    Resultado.Xml = Texto(Servico.RetornoWSString)
    Set RetornoFiscal = Resultado
    Exit Function
Falha:
    Numero = Err.Number
    Fonte = Err.Source
    Descricao = Err.Description
    ArquivoAjuda = Err.HelpFile
    ContextoAjuda = Err.HelpContext
    RegistrarCodigo Numero
    Err.Raise Numero, Fonte, Descricao, ArquivoAjuda, ContextoAjuda
End Function

Public Function Texto(ByVal Valor As Variant) As String
    If IsNull(Valor) Then Exit Function
    If IsEmpty(Valor) Then Exit Function
    If VarType(Valor) <> vbString Then
        Err.Raise 5, "AACBS.Texto", "O retorno do servico nao contem o texto esperado."
    End If
    Texto = CStr(Valor)
End Function

Public Function CodigoOAuthSeguro(ByVal Codigo As String) As String
    If StrComp(Codigo, "invalid_request", vbBinaryCompare) = 0 Or _
       StrComp(Codigo, "invalid_client", vbBinaryCompare) = 0 Or _
       StrComp(Codigo, "invalid_grant", vbBinaryCompare) = 0 Or _
       StrComp(Codigo, "unauthorized_client", vbBinaryCompare) = 0 Or _
       StrComp(Codigo, "unsupported_grant_type", vbBinaryCompare) = 0 Or _
       StrComp(Codigo, "invalid_scope", vbBinaryCompare) = 0 Then
        CodigoOAuthSeguro = Codigo
    End If
End Function
