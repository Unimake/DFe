VERSION 5.00
Object = "{F9043C88-F6F2-101A-A3C9-08002B2F49FB}#1.2#0"; "COMDLG32.OCX"
Begin VB.UserControl ctlAACBS
   ClientHeight    =   10800
   ClientLeft      =   0
   ClientTop       =   0
   ClientWidth     =   11580
   ScaleHeight     =   10800
   ScaleWidth      =   11580
   Begin MSComDlg.CommonDialog dlgSalvarXML
      Left            =   9840
      Top             =   120
      _ExtentX        =   847
      _ExtentY        =   847
      _Version        =   393216
   End
   Begin VB.Label lblTitulo
      Caption         =   "AACBS - Apuracao Assistida da CBS | Producao Beta"
      Height          =   360
      Left            =   240
      Top             =   180
      Width           =   10860
   End
   Begin VB.Label lblClientID
      Caption         =   "Client ID:"
      Height          =   300
      Left            =   240
      Top             =   810
      Width           =   1680
   End
   Begin VB.TextBox txtClientID
      Height          =   360
      Left            =   2000
      MaxLength       =   0
      TabIndex        =   0
      Top             =   780
      Width           =   9340
   End
   Begin VB.Label lblClientSecret
      Caption         =   "Client Secret:"
      Height          =   300
      Left            =   240
      Top             =   1290
      Width           =   1680
   End
   Begin VB.TextBox txtClientSecret
      Height          =   360
      Left            =   2000
      MaxLength       =   0
      PasswordChar    =   "*"
      TabIndex        =   1
      Top             =   1260
      Width           =   9340
   End
   Begin VB.Label lblCnpj
      Caption         =   "CNPJ base (8 digitos):"
      Height          =   300
      Left            =   240
      Top             =   1770
      Width           =   1680
   End
   Begin VB.TextBox txtCnpj
      Height          =   360
      Left            =   2000
      MaxLength       =   0
      TabIndex        =   2
      Top             =   1740
      Width           =   1800
   End
   Begin VB.Label lblFamilia
      Caption         =   "Arquivo de:"
      Height          =   300
      Left            =   4200
      Top             =   1770
      Width           =   1440
   End
   Begin VB.ComboBox cmbFamilia
      Height          =   315
      Left            =   6000
      Style           =   2
      TabIndex        =   3
      Top             =   1740
      Width           =   2400
   End
   Begin VB.Label lblTiquete
      Caption         =   "Tiquete original:"
      Height          =   300
      Left            =   240
      Top             =   2280
      Width           =   1680
   End
   Begin VB.TextBox txtTiquete
      Height          =   360
      Left            =   2000
      MaxLength       =   0
      TabIndex        =   4
      Top             =   2250
      Width           =   9340
   End
   Begin VB.Label lblUrl
      Caption         =   "URL assinada:"
      Height          =   300
      Left            =   240
      Top             =   2820
      Width           =   1680
   End
   Begin VB.TextBox txtUrl
      Height          =   660
      Left            =   2000
      MaxLength       =   0
      MultiLine       =   -1
      ScrollBars      =   2
      TabIndex        =   5
      Top             =   2790
      Width           =   9340
   End
   Begin VB.Label lblExpiracao
      Caption         =   "Expiracao (opcional):"
      Height          =   300
      Left            =   240
      Top             =   3660
      Width           =   1680
   End
   Begin VB.TextBox txtExpiracao
      Height          =   360
      Left            =   2000
      MaxLength       =   0
      TabIndex        =   6
      Top             =   3630
      Width           =   9340
   End
   Begin VB.Label lblFluxo
      Caption         =   "Copie a URL e a expiracao do mesmo retorno. Se houver urlAssinadaExpiraEm, preserve-a no download, incluindo fracao e fuso. Cada botao executa somente uma etapa."
      Height          =   420
      Left            =   240
      Top             =   4080
      Width           =   11100
   End
   Begin VB.CommandButton cmdAutenticar
      Caption         =   "Testar autenticacao"
      Height          =   420
      Left            =   240
      TabIndex        =   7
      Top             =   4560
      Width           =   2400
   End
   Begin VB.CommandButton cmdDebitos
      Caption         =   "1. Solicitar debitos"
      Height          =   420
      Left            =   2820
      TabIndex        =   8
      Top             =   4560
      Width           =   2400
   End
   Begin VB.CommandButton cmdCreditos
      Caption         =   "1. Solicitar creditos"
      Height          =   420
      Left            =   5400
      TabIndex        =   9
      Top             =   4560
      Width           =   2400
   End
   Begin VB.CommandButton cmdSituacao
      Caption         =   "2. Consultar situacao"
      Height          =   420
      Left            =   240
      TabIndex        =   10
      Top             =   5100
      Width           =   2400
   End
   Begin VB.CommandButton cmdLink
      Caption         =   "3. Consultar link"
      Height          =   420
      Left            =   2820
      TabIndex        =   11
      Top             =   5100
      Width           =   2400
   End
   Begin VB.CommandButton cmdBaixar
      Caption         =   "4. Baixar arquivo"
      Height          =   420
      Left            =   5400
      TabIndex        =   12
      Top             =   5100
      Width           =   2400
   End
   Begin VB.Label lblLimite
      Caption         =   "Aberturas: ate 4 por API/dia/credencial. Guarde o tiquete e consulte-o depois; nao abra outro pedido para acompanhar. Nao ha espera ou repeticao automatica. Credenciais ficam somente em memoria."
      Height          =   540
      Left            =   240
      Top             =   5700
      Width           =   11100
   End
   Begin VB.Label lblRetorno
      Caption         =   "Resultado da etapa / XML fiscal:"
      Height          =   300
      Left            =   240
      Top             =   6360
      Width           =   7200
   End
   Begin VB.CommandButton cmdSalvar
      Caption         =   "Salvar XML fiscal..."
      Enabled         =   0
      Height          =   420
      Left            =   8340
      TabIndex        =   13
      Top             =   6300
      Width           =   3000
   End
   Begin VB.TextBox txtRetorno
      Height          =   3660
      Left            =   240
      Locked          =   -1
      MaxLength       =   0
      MultiLine       =   -1
      ScrollBars      =   3
      TabIndex        =   14
      Top             =   6900
      Width           =   11100
   End
End
Attribute VB_Name = "ctlAACBS"
Attribute VB_GlobalNameSpace = False
Attribute VB_Creatable = True
Attribute VB_PredeclaredId = False
Attribute VB_Exposed = False
Option Explicit
Option Compare Binary

Private mFabrica As Object
Private mXML As String
Private mExecutando As Boolean
Private mAtualizando As Boolean

' Usado somente pelo harness offline; a tela normal utiliza CreateObject.
Public Property Set FabricaTeste(ByVal Valor As Object)
    Set mFabrica = Valor
End Property

Friend Function ControleParaTeste(ByVal Nome As String) As Object
    Set ControleParaTeste = UserControl.Controls(Nome)
End Function

Public Property Get UltimoXML() As String
    UltimoXML = mXML
End Property

Private Sub UserControl_InitProperties()
    InicializarTela
End Sub

Private Sub UserControl_ReadProperties(PropBag As PropertyBag)
    ' Nao persistir credenciais, token, URL assinada ou XML no formulario.
    InicializarTela
End Sub

Private Sub InicializarTela()
    mAtualizando = True
    cmbFamilia.Clear
    cmbFamilia.AddItem "Debitos"
    cmbFamilia.AddItem "Creditos"
    cmbFamilia.ListIndex = 0
    txtClientID.Text = ""
    txtClientSecret.Text = ""
    txtCnpj.Text = ""
    txtTiquete.Text = ""
    txtUrl.Text = ""
    txtExpiracao.Text = ""
    txtRetorno.Text = ""
    mXML = ""
    mAtualizando = False
    HabilitarTela True
    UserControl_Resize
End Sub

Private Sub UserControl_Resize()
    Dim Largura As Single, Altura As Single
    Largura = UserControl.ScaleWidth
    Altura = UserControl.ScaleHeight
    If Largura < 10300 Or Altura < 8100 Then Exit Sub
    lblTitulo.Width = Largura - 480
    txtClientID.Width = Largura - 2240
    txtClientSecret.Width = Largura - 2240
    txtTiquete.Width = Largura - 2240
    txtUrl.Width = Largura - 2240
    txtExpiracao.Width = Largura - 2240
    lblFluxo.Width = Largura - 480
    lblLimite.Width = Largura - 480
    cmdSalvar.Left = Largura - cmdSalvar.Width - 240
    txtRetorno.Width = Largura - 480
    txtRetorno.Height = Altura - txtRetorno.Top - 240
End Sub

Private Sub InvalidarLink()
    If mAtualizando Then Exit Sub
    txtUrl.Text = ""
    txtExpiracao.Text = ""
End Sub

Private Sub txtCnpj_Change()
    InvalidarLink
End Sub

Private Sub txtTiquete_Change()
    InvalidarLink
End Sub

Private Sub cmbFamilia_Click()
    InvalidarLink
End Sub

Private Sub HabilitarTela(ByVal Habilitar As Boolean)
    txtClientID.Enabled = Habilitar
    txtClientSecret.Enabled = Habilitar
    txtCnpj.Enabled = Habilitar
    txtTiquete.Enabled = Habilitar
    cmbFamilia.Enabled = Habilitar
    txtUrl.Enabled = Habilitar
    txtExpiracao.Enabled = Habilitar
    cmdAutenticar.Enabled = Habilitar
    cmdDebitos.Enabled = Habilitar
    cmdCreditos.Enabled = Habilitar
    cmdSituacao.Enabled = Habilitar
    cmdLink.Enabled = Habilitar
    cmdBaixar.Enabled = Habilitar
    cmdSalvar.Enabled = Habilitar And (Len(mXML) > 0)
End Sub

Private Function ContextoAtual(ByVal Diagnostico As CAACBSDiagnostico) As CAACBSContexto
    Dim Contexto As CAACBSContexto
    Set Contexto = New CAACBSContexto
    Contexto.ClientID = txtClientID.Text
    Contexto.ClientSecret = txtClientSecret.Text
    Contexto.Cnpj = txtCnpj.Text
    Contexto.Tiquete = txtTiquete.Text
    Contexto.TipoConsulta = cmbFamilia.ListIndex + 1
    Contexto.UrlAssinada = txtUrl.Text
    Contexto.UrlAssinadaExpiraEm = txtExpiracao.Text
    Set Contexto.Diagnostico = Diagnostico
    Set ContextoAtual = Contexto
End Function

Public Sub ExecutarAACBS(ByVal Operacao As String)
    Dim Contexto As CAACBSContexto, Diagnostico As CAACBSDiagnostico
    Dim Resultado As CAACBSResultado
    Dim Numero As Long, Texto As String
    If mExecutando Then Exit Sub
    mExecutando = True
    mXML = ""
    On Error GoTo Falha
    Set Diagnostico = New CAACBSDiagnostico
    Diagnostico.Etapa = "PREPARAR_CHAMADA"
    HabilitarTela False
    txtRetorno.Text = "Executando uma unica etapa..."
    Set Contexto = ContextoAtual(Diagnostico)
    Select Case Operacao
        Case "Autenticar"
            Set Resultado = AACBSAutenticar(Contexto, mFabrica)
        Case "ConsultarDebitos"
            Set Resultado = AACBSConsultarDebitos(Contexto, mFabrica)
        Case "ConsultarCreditos"
            Set Resultado = AACBSConsultarCreditos(Contexto, mFabrica)
        Case "ConsultarSituacaoSolicitacao"
            Set Resultado = AACBSConsultarSituacao(Contexto, mFabrica)
        Case "ConsultarLinkDownload"
            Set Resultado = AACBSConsultarLink(Contexto, mFabrica)
        Case "BaixarArquivoRetorno"
            Set Resultado = AACBSBaixarArquivo(Contexto, mFabrica)
        Case Else
            Err.Raise 5, "AACBS.Interface", "Operacao AACBS nao contemplada."
    End Select
    If Operacao = "Autenticar" Then
        Texto = "Autenticacao: " & TextoHTTP(Resultado.HttpStatusCode) & vbCrLf
        If Len(Resultado.CodigoOAuth) > 0 Then Texto = Texto & "Codigo OAuth: " & Resultado.CodigoOAuth & vbCrLf
        Texto = Texto & "Token utilizavel: "
        If Resultado.TokenDisponivel Then
            Texto = Texto & "sim"
        Else
            Texto = Texto & "nao"
        End If
        txtRetorno.Text = Texto & vbCrLf & "Token e XML de autenticacao nao sao exibidos nem salvos."
    Else
        mXML = Resultado.Xml
        If Len(Resultado.Tiquete) > 0 Then
            mAtualizando = True
            If Operacao = "ConsultarDebitos" Then cmbFamilia.ListIndex = 0
            If Operacao = "ConsultarCreditos" Then cmbFamilia.ListIndex = 1
            txtTiquete.Text = Resultado.Tiquete
            txtUrl.Text = ""
            txtExpiracao.Text = ""
            mAtualizando = False
        End If
        If Operacao = "ConsultarLinkDownload" Then
            txtUrl.Text = Resultado.UrlAssinada
            txtExpiracao.Text = Resultado.UrlAssinadaExpiraEm
        End If
        Texto = TextoHTTP(Resultado.HttpStatusCode)
        If Operacao = "ConsultarSituacaoSolicitacao" Then
            Texto = Texto & vbCrLf & "Situacao (codigo do contrato): " & CStr(Resultado.Situacao)
        End If
        txtRetorno.Text = Texto & vbCrLf & vbCrLf & mXML
    End If
Finalizar:
    Set Contexto = Nothing
    Set Resultado = Nothing
    mAtualizando = False
    mExecutando = False
    HabilitarTela True
    Exit Sub
Falha:
    Numero = Err.Number
    ' Capturar antes de qualquer leitura auxiliar. Nunca exibir Description/Source.
    Texto = "Nao foi possivel concluir a operacao." & vbCrLf
    If Not Diagnostico Is Nothing Then
        If Diagnostico.CodigoVB6 <> 0 Then Numero = Diagnostico.CodigoVB6
        Texto = Texto & "Etapa: " & Diagnostico.Etapa & vbCrLf
        If Diagnostico.HttpStatusCode >= 100 And Diagnostico.HttpStatusCode <= 599 Then
            If Operacao = "Autenticar" Then
                Texto = Texto & "HTTP autenticacao: " & CStr(Diagnostico.HttpStatusCode) & vbCrLf
            Else
                Texto = Texto & "HTTP fiscal/download: " & CStr(Diagnostico.HttpStatusCode) & vbCrLf
            End If
        End If
    End If
    Texto = Texto & "Codigo VB6: " & CStr(Numero) & vbCrLf
    Texto = Texto & "A etapa indica onde ocorreu a falha local; nao confirma envio ou processamento remoto. Uma falha tecnica nao confirma credencial invalida. Nenhuma repeticao automatica foi realizada."
    If Operacao = "ConsultarDebitos" Or Operacao = "ConsultarCreditos" Then
        Texto = Texto & vbCrLf & "A abertura pode ter sido processada. Um tiquete de outra solicitacao que permaneceu na tela nao identifica esta tentativa. Reconcilie o pedido antes de reenviar."
    End If
    mXML = ""
    txtRetorno.Text = Texto
    Resume Finalizar
End Sub

Private Function TextoHTTP(ByVal Codigo As Long) As String
    If Codigo >= 100 And Codigo <= 599 Then
        TextoHTTP = "HTTP " & CStr(Codigo)
    Else
        TextoHTTP = "Sem nova resposta HTTP (possivel uso do cache da DLL)."
    End If
End Function

Private Sub cmdAutenticar_Click()
    ExecutarAACBS "Autenticar"
End Sub

Private Sub cmdDebitos_Click()
    ExecutarAACBS "ConsultarDebitos"
End Sub

Private Sub cmdCreditos_Click()
    ExecutarAACBS "ConsultarCreditos"
End Sub

Private Sub cmdSituacao_Click()
    ExecutarAACBS "ConsultarSituacaoSolicitacao"
End Sub

Private Sub cmdLink_Click()
    ExecutarAACBS "ConsultarLinkDownload"
End Sub

Private Sub cmdBaixar_Click()
    ExecutarAACBS "BaixarArquivoRetorno"
End Sub

Private Sub cmdSalvar_Click()
    Dim Numero As Long
    On Error GoTo Falha
    dlgSalvarXML.CancelError = True
    dlgSalvarXML.Filter = "Arquivo XML (*.xml)|*.xml"
    dlgSalvarXML.DefaultExt = "xml"
    dlgSalvarXML.DialogTitle = "Salvar retorno fiscal AACBS (dados privados)"
    dlgSalvarXML.FileName = "ret-aacbs.xml"
    dlgSalvarXML.Flags = &H2 Or &H800 Or &H8 ' Confirmar sobrescrita, caminho existente, manter diretorio.
    dlgSalvarXML.ShowSave
    If Len(dlgSalvarXML.FileName) > 0 Then GravarXML dlgSalvarXML.FileName
    Exit Sub
Falha:
    Numero = Err.Number
    If Numero <> 32755 Then MsgBox "Nao foi possivel salvar o XML fiscal. Verifique o caminho e as permissoes.", vbExclamation, "AACBS"
End Sub

' Salva apenas o XML fiscal da ultima etapa; nunca o retorno da autenticacao.
Public Sub GravarXML(ByVal Caminho As String)
    Dim Texto As Object, Binario As Object
    Dim Numero As Long
    If Len(mXML) = 0 Then Err.Raise 5, "AACBS.GravarXML", "Nao ha XML fiscal para salvar."
    On Error GoTo Falha
    Set Texto = CreateObject("ADODB.Stream")
    Texto.Type = 2
    Texto.Charset = "utf-8"
    Texto.Open
    Texto.WriteText mXML
    Texto.Position = 0
    Texto.Type = 1
    Texto.Position = 3 ' Remover somente o BOM produzido pelo ADODB.Stream.
    Set Binario = CreateObject("ADODB.Stream")
    Binario.Type = 1
    Binario.Open
    Texto.CopyTo Binario
    Binario.SaveToFile Caminho, 2
    Binario.Close
    Texto.Close
    Exit Sub
Falha:
    Numero = Err.Number
    On Error Resume Next
    If Not Binario Is Nothing Then Binario.Close
    If Not Texto Is Nothing Then Texto.Close
    On Error GoTo 0
    Err.Raise Numero, "AACBS.GravarXML", "Nao foi possivel salvar o XML fiscal."
End Sub
