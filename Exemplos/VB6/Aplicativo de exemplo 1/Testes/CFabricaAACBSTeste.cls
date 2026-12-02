VERSION 1.0 CLASS
BEGIN
  MultiUse = -1  'True
END
Attribute VB_Name = "CFabricaAACBSTeste"
Attribute VB_GlobalNameSpace = False
Attribute VB_Creatable = False
Attribute VB_PredeclaredId = False
Attribute VB_Exposed = False
Option Explicit

Public Criacoes As Long
Public Chamadas As Long
Public Cenario As String
Public CodigoOAuth As String
Public HttpOAuth As Long
Public HttpInvalido As Variant
Public UltimoProgID As String
Public UltimoModelo As Object
Public UltimaConfiguracao As Object
Public UltimoServico As CServicoAACBSTeste

Private Sub Class_Initialize()
    CodigoOAuth = "invalid_client"
    HttpOAuth = 400
End Sub

Public Function Criar(ByVal ProgID As String) As Object
    Dim modelo As CModeloAACBSTeste
    Dim servico As CServicoAACBSTeste
    Dim configuracao As CConfiguracaoAACBSTeste
    Criacoes = Criacoes + 1
    If ProgID = "Unimake.Business.DFe.Servicos.Configuracao" Then
        If Cenario = "criar_configuracao" Then
            Err.Raise vbObjectError + 9101, "AACBS.FONTE-SINTETICA", "SENTINELA-ERRO-ORIGINAL"
        End If
        Set configuracao = New CConfiguracaoAACBSTeste
        Set Criar = configuracao
    ElseIf Left$(ProgID, 36) = "Unimake.Business.DFe.Servicos.AACBS." Then
        If Cenario = "criar_servico" Then
            Err.Raise vbObjectError + 9101, "AACBS.FONTE-SINTETICA", "SENTINELA-ERRO-ORIGINAL"
        End If
        Set servico = New CServicoAACBSTeste
        Set servico.Fabrica = Me
        servico.ProgID = ProgID
        Set UltimoServico = servico
        Set Criar = servico
    ElseIf Left$(ProgID, 31) = "Unimake.Business.DFe.Xml.AACBS." Then
        If Cenario = "criar_modelo" Then
            Err.Raise vbObjectError + 9101, "AACBS.FONTE-SINTETICA", "SENTINELA-ERRO-ORIGINAL"
        End If
        Set modelo = New CModeloAACBSTeste
        modelo.ProgID = ProgID
        Set Criar = modelo
    Else
        Err.Raise vbObjectError + 9100, "AACBS.TESTE", "ProgID nao previsto no teste."
    End If
End Function
