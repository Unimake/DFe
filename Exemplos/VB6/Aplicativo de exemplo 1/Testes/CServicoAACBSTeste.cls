VERSION 1.0 CLASS
BEGIN
  MultiUse = -1  'True
END
Attribute VB_Name = "CServicoAACBSTeste"
Attribute VB_GlobalNameSpace = False
Attribute VB_Creatable = False
Attribute VB_PredeclaredId = False
Attribute VB_Exposed = False
Option Explicit

Public Fabrica As CFabricaAACBSTeste
Public ProgID As String
Private mHTTP As Variant
Private mRetorno As CRetornoAACBSTeste
Private mXML As String

Public Sub Executar(ByVal modelo As Object, ByVal configuracao As Object)
    Fabrica.Chamadas = Fabrica.Chamadas + 1
    Fabrica.UltimoProgID = ProgID
    Set Fabrica.UltimoModelo = modelo
    Set Fabrica.UltimaConfiguracao = configuracao
    Set mRetorno = New CRetornoAACBSTeste
    mHTTP = 201
    mXML = "<retConsultarCreditos><tiqueteSolicitacao>TIQUETE-SINTETICO</tiqueteSolicitacao></retConsultarCreditos>"
    If InStr(1, ProgID, ".Autenticar", vbBinaryCompare) > 0 Then
        mHTTP = 200
        If Fabrica.Cenario = "oauth" Then
            mHTTP = Fabrica.HttpOAuth
            mRetorno.OAuthError = Fabrica.CodigoOAuth
        ElseIf Fabrica.Cenario = "cache" Then
            mHTTP = 0
        End If
    ElseIf InStr(1, ProgID, ".ConsultarSituacaoSolicitacao", vbBinaryCompare) > 0 Then
        mHTTP = 200
        mXML = "<retConsultarSituacaoSolicitacao><situacao>EM_PROCESSAMENTO</situacao></retConsultarSituacaoSolicitacao>"
    ElseIf InStr(1, ProgID, ".ConsultarLinkDownload", vbBinaryCompare) > 0 Then
        mHTTP = 200
        mXML = "<retConsultarLinkDownload />"
    ElseIf InStr(1, ProgID, ".BaixarArquivoRetorno", vbBinaryCompare) > 0 Then
        mHTTP = 200
        mXML = "<retBaixarArquivoRetorno><retArquivoCreditos><apuracao /></retArquivoCreditos></retBaixarArquivoRetorno>"
    End If

    Select Case Fabrica.Cenario
        Case "fiscal"
            mHTTP = 403
            mRetorno.TiqueteSolicitacao = Null
            mXML = "<retConsultarCreditos><codigoErro>NEGADO-SINTETICO</codigoErro></retConsultarCreditos>"
        Case "executar_429"
            mHTTP = 429
            FalharOriginal
        Case "auth_aux", "html", "json_invalido"
            mHTTP = 0
            If Fabrica.Cenario <> "auth_aux" Then mHTTP = 400
            FalharOriginal
        Case "http_quebrado"
            mHTTP = 0
            FalharOriginal
        Case "http_invalido"
            mHTTP = Fabrica.HttpInvalido
            FalharOriginal
        Case "resultado_201"
            mHTTP = 201
        Case "xml_202"
            mHTTP = 202
        Case "unicode_xml"
            mXML = "<retConsultarCreditos><mensagem>a" & ChrW$(&HE7) & ChrW$(&HE3) & "o " & ChrW$(&H4E2D) & "</mensagem></retConsultarCreditos>"
    End Select
End Sub

Private Sub FalharOriginal()
    Err.Raise vbObjectError + 9101, "AACBS.FONTE-SINTETICA", "SENTINELA-ERRO-ORIGINAL"
End Sub

Public Property Get HttpStatusCode() As Variant
    If Fabrica.Cenario = "http_quebrado" Then
        Err.Raise vbObjectError + 9102, "AACBS.GETTER-SINTETICO", "SENTINELA-GETTER-HTTP"
    End If
    HttpStatusCode = mHTTP
End Property

Public Property Get Result() As Object
    If Fabrica.Cenario = "resultado_201" Then FalharOriginal
    Set Result = mRetorno
End Property

Public Property Get RetornoWSString() As String
    If InStr(1, ProgID, ".Autenticar", vbBinaryCompare) > 0 Then
        Err.Raise vbObjectError + 9103, "AACBS.TESTE", "XML de autenticacao nao deve ser lido."
    End If
    If Fabrica.Cenario = "xml_202" Then FalharOriginal
    RetornoWSString = mXML
End Property
