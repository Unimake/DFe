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
    Dim Operacao As String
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
    ElseIf InStr(1, ProgID, ".ConsultarPagamentos", vbBinaryCompare) > 0 Or _
           InStr(1, ProgID, ".ConsultarRecolhimentos", vbBinaryCompare) > 0 Then
        Operacao = Mid$(ProgID, InStrRev(ProgID, ".") + 1)
        mRetorno.TiqueteSolicitacao = "TIQUETE-" & Operacao
        mXML = "<ret" & Operacao & "><tiqueteSolicitacao>" & mRetorno.TiqueteSolicitacao & _
               "</tiqueteSolicitacao><tEASegundos>0</tEASegundos></ret" & Operacao & ">"
    ElseIf InStr(1, ProgID, ".GerarDarfAdquirente", vbBinaryCompare) > 0 Then
        mXML = "<retGerarDarfAdquirente><tiqueteSolicitacao>TIQUETE-SINTETICO</tiqueteSolicitacao><tEASegundos>14405</tEASegundos></retGerarDarfAdquirente>"
    ElseIf InStr(1, ProgID, ".GerarDarfContribuinte", vbBinaryCompare) > 0 Then
        mXML = "<retGerarDarfContribuinte><tiqueteSolicitacao>TIQUETE-SINTETICO</tiqueteSolicitacao><tEASegundos>-1</tEASegundos></retGerarDarfContribuinte>"
    ElseIf InStr(1, ProgID, ".ConsultarSituacaoSolicitacao", vbBinaryCompare) > 0 Then
        mHTTP = 200
        mXML = "<retConsultarSituacaoSolicitacao><situacao>EM_PROCESSAMENTO</situacao></retConsultarSituacaoSolicitacao>"
        If Fabrica.Cenario = "concluida" Then
            mRetorno.Situacao = 3
            mXML = Replace(mXML, "EM_PROCESSAMENTO", "CONCLUIDA")
        End If
    ElseIf InStr(1, ProgID, ".ConsultarLinkDownload", vbBinaryCompare) > 0 Then
        mHTTP = 200
        mXML = "<retConsultarLinkDownload />"
    ElseIf InStr(1, ProgID, ".BaixarArquivoRetorno", vbBinaryCompare) > 0 Then
        mHTTP = 200
        Select Case modelo.TipoConsulta
            Case 1: mXML = "<retBaixarArquivoRetorno><retArquivoDebitos><apuracao /></retArquivoDebitos></retBaixarArquivoRetorno>"
            Case 2: mXML = "<retBaixarArquivoRetorno><retArquivoCreditos><apuracao /></retArquivoCreditos></retBaixarArquivoRetorno>"
            Case 3: mXML = ArquivoConsulta("retArquivoPagamentos", modelo.TiqueteSolicitacao)
            Case 4: mXML = ArquivoConsulta("retArquivoRecolhimentos", modelo.TiqueteSolicitacao)
            Case 5: mXML = "<retBaixarArquivoRetorno><retArquivoDarfAdquirente><cdRetorno>DARF_GERADO</cdRetorno><darf><chavePIX>PIX-SINTETICO</chavePIX><codigoBarras>00000000000000000001</codigoBarras><linkDarfPDF>https://example.test/darf.pdf</linkDarfPDF></darf><informacoesPagamento><dataVencimento>2099-12-31</dataVencimento><valorDarfPrincipal>1.23</valorDarfPrincipal><valorDarfMulta>0</valorDarfMulta><valorDarfJuros>0</valorDarfJuros><valorDarfTotal>1.23</valorDarfTotal></informacoesPagamento></retArquivoDarfAdquirente></retBaixarArquivoRetorno>"
            Case 6: mXML = "<retBaixarArquivoRetorno><retArquivoDarfContribuinte><cdRetorno>DARF_GERADO</cdRetorno><darf><chavePIX>PIX-SINTETICO</chavePIX><codigoBarras>00000000000000000001</codigoBarras><linkDarfPDF>https://example.test/darf.pdf</linkDarfPDF></darf><informacoesPagamento><dataVencimento>2099-12-31</dataVencimento><valorDarfPrincipal>1.23</valorDarfPrincipal><valorDarfMulta>0</valorDarfMulta><valorDarfJuros>0</valorDarfJuros><valorDarfTotal>1.23</valorDarfTotal></informacoesPagamento></retArquivoDarfContribuinte></retBaixarArquivoRetorno>"
            Case Else: Err.Raise 5, "AACBS.TESTE", "Familia nao prevista no transporte simulado."
        End Select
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
        Case "darf_negado"
            mHTTP = 200
            mXML = "<retBaixarArquivoRetorno><retArquivoDarfAdquirente><cdRetorno>DADOS_DE_ENTRADA_INVALIDOS</cdRetorno><mensagem>NEGADO-SINTETICO</mensagem><dadosInvalidos><item>CAMPO-SINTETICO</item></dadosInvalidos></retArquivoDarfAdquirente></retBaixarArquivoRetorno>"
        Case "unicode_xml"
            mXML = "<retConsultarCreditos><mensagem>a" & ChrW$(&HE7) & ChrW$(&HE3) & "o " & ChrW$(&H4E2D) & "</mensagem></retConsultarCreditos>"
    End Select
End Sub

Private Function ArquivoConsulta(ByVal Raiz As String, ByVal Tiquete As String) As String
    ArquivoConsulta = "<retBaixarArquivoRetorno xmlns=""http://www.unimake.com.br/dfe/aacbs"" versao=""1.00"">" & _
        "<" & Raiz & " versao=""1.00""><tiqueteSolicitacao>" & Tiquete & "</tiqueteSolicitacao>" & _
        "<ni>" & Fabrica.NiArquivo & "</ni><niConsumidor>00000001000100</niConsumidor>" & _
        "<geradoEm>2099-12-01T10:11:12.123456789-03:00</geradoEm><apuracao /></" & Raiz & "></retBaixarArquivoRetorno>"
End Function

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
