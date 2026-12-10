VERSION 1.0 CLASS
BEGIN
  MultiUse = -1  'True
END
Attribute VB_Name = "CModeloAACBSTeste"
Attribute VB_GlobalNameSpace = False
Attribute VB_Creatable = False
Attribute VB_PredeclaredId = False
Attribute VB_Exposed = False
Option Explicit

Public ProgID As String
Public Versao As String
Public Cnpj As String
Public UrlRetorno As String
Public TiqueteSolicitacao As String
Public TipoConsulta As Long
Public UrlAssinada As String
Public UrlAssinadaExpiraEmField As String

Public OpcaoPagamento As String
Public Pa As String
Public ChavesDFE As Collection
Public ValoresParciais As Collection
Public GravacoesValorParcial As Long
Private mValorParcial As String

Private Sub Class_Initialize()
    Set ChavesDFE = New Collection
    Set ValoresParciais = New Collection
End Sub

Public Sub AddChaveDFE(ByVal Valor As Variant)
    If ProgID <> "Unimake.Business.DFe.Xml.AACBS.GerarDarfAdquirente" Then
        Err.Raise 5, "AACBS.TESTE", "Colecao de chaves exclusiva do RAD."
    End If
    If VarType(Valor) <> vbString Then Err.Raise 5, "AACBS.TESTE", "Chave deve chegar como BSTR."
    ChavesDFE.Add Valor
End Sub

Public Sub AddValorDarfParcial(ByVal Valor As Variant)
    If ProgID <> "Unimake.Business.DFe.Xml.AACBS.GerarDarfAdquirente" Then
        Err.Raise 5, "AACBS.TESTE", "Colecao de valores exclusiva do RAD."
    End If
    If VarType(Valor) <> vbString Then Err.Raise 5, "AACBS.TESTE", "Valor deve chegar como BSTR."
    ValoresParciais.Add Valor
End Sub

Public Property Let ValorDarfParcialField(ByVal Valor As Variant)
    If ProgID <> "Unimake.Business.DFe.Xml.AACBS.GerarDarfContribuinte" Then
        Err.Raise 5, "AACBS.TESTE", "Valor escalar exclusivo do PCONT."
    End If
    If VarType(Valor) <> vbString Then Err.Raise 5, "AACBS.TESTE", "Valor escalar deve chegar como BSTR."
    GravacoesValorParcial = GravacoesValorParcial + 1
    mValorParcial = Valor
End Property

Public Property Get ValorDarfParcialField() As Variant
    ValorDarfParcialField = mValorParcial
End Property