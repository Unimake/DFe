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
      Caption         =   "AACBS - Apuracao Assistida da CBS"
      Height          =   360
      Left            =   240
      Top             =   180
      Width           =   11100
   End
   Begin VB.ComboBox cmbAmbiente
      Height          =   315
      Left            =   6000
      Style           =   2
      TabIndex        =   30
      Top             =   180
      Width           =   5100
   End
   Begin VB.Label lblClientID
      Caption         =   "Client ID:"
      Height          =   300
      Left            =   240
      Top             =   630
      Width           =   1260
   End
   Begin VB.TextBox txtClientID
      Height          =   360
      Left            =   1560
      MaxLength       =   0
      TabIndex        =   0
      Top             =   600
      Width           =   4110
   End
   Begin VB.Label lblClientSecret
      Caption         =   "Client Secret:"
      Height          =   300
      Left            =   240
      Top             =   1050
      Width           =   1260
   End
   Begin VB.TextBox txtClientSecret
      Height          =   360
      Left            =   1560
      MaxLength       =   0
      PasswordChar    =   "*"
      TabIndex        =   1
      Top             =   1020
      Width           =   4110
   End
   Begin VB.Label lblCnpj
      Caption         =   "CNPJ base (8):"
      Height          =   300
      Left            =   240
      Top             =   1470
      Width           =   1260
   End
   Begin VB.TextBox txtCnpj
      Height          =   360
      Left            =   1560
      MaxLength       =   0
      TabIndex        =   2
      Top             =   1440
      Width           =   1800
   End
   Begin VB.Label lblFamilia
      Caption         =   "Arquivo de:"
      Height          =   300
      Left            =   240
      Top             =   1890
      Width           =   1260
   End
   Begin VB.ComboBox cmbFamilia
      Height          =   315
      Left            =   1560
      Style           =   2
      TabIndex        =   3
      Top             =   1860
      Width           =   4110
   End
   Begin VB.Label lblTiquete
      Caption         =   "Tiquete original:"
      Height          =   300
      Left            =   240
      Top             =   2310
      Width           =   1260
   End
   Begin VB.TextBox txtTiquete
      Height          =   360
      Left            =   1560
      MaxLength       =   0
      TabIndex        =   4
      Top             =   2280
      Width           =   4110
   End
   Begin VB.Label lblUrl
      Caption         =   "URL assinada:"
      Height          =   300
      Left            =   240
      Top             =   2730
      Width           =   1260
   End
   Begin VB.TextBox txtUrl
      Height          =   660
      Left            =   1560
      MaxLength       =   0
      MultiLine       =   -1
      ScrollBars      =   3
      TabIndex        =   5
      Top             =   2700
      Width           =   4110
   End
   Begin VB.Label lblExpiracao
      Caption         =   "Expira (opcional):"
      Height          =   300
      Left            =   240
      Top             =   3510
      Width           =   1260
   End
   Begin VB.TextBox txtExpiracao
      Height          =   360
      Left            =   1560
      MaxLength       =   0
      TabIndex        =   6
      Top             =   3480
      Width           =   4110
   End
   Begin VB.Label lblFluxo
      Caption         =   "Copie URL e expiracao do mesmo retorno, sem alterar fracao/fuso. Guarde familia, base, ambiente e tiquete. Cada botao executa uma etapa; a aplicacao controla a retomada."
      Height          =   600
      Left            =   240
      Top             =   3960
      Width           =   5430
   End
   Begin VB.Label lblRAD
      Caption         =   "RAD - DARF do adquirente (1 a 99 DF-e)"
      Height          =   300
      Left            =   5910
      Top             =   600
      Width           =   5430
   End
   Begin VB.Label lblOpcaoRAD
      Caption         =   "Opcao do lote:"
      Height          =   300
      Left            =   5910
      Top             =   1050
      Width           =   1380
   End
   Begin VB.ComboBox cmbOpcaoRAD
      Height          =   315
      Left            =   7410
      Style           =   2
      TabIndex        =   7
      Top             =   1020
      Width           =   3930
   End
   Begin VB.Label lblChavesDFE
      Caption         =   "Chaves DF-e: uma por linha, na ordem do lote"
      Height          =   300
      Left            =   5910
      Top             =   1440
      Width           =   5430
   End
   Begin VB.TextBox txtChavesDFE
      Height          =   810
      Left            =   5910
      MaxLength       =   0
      MultiLine       =   -1
      ScrollBars      =   3
      TabIndex        =   8
      Top             =   1770
      Width           =   5430
   End
   Begin VB.Label lblValoresParciais
      Caption         =   "Parcial RAD: um valor por chave, na mesma ordem"
      Height          =   300
      Left            =   5910
      Top             =   2700
      Width           =   5430
   End
   Begin VB.TextBox txtValoresParciais
      Height          =   660
      Left            =   5910
      MaxLength       =   0
      MultiLine       =   -1
      ScrollBars      =   3
      TabIndex        =   9
      Top             =   3030
      Width           =   5430
   End
   Begin VB.Label lblPCONT
      Caption         =   "PCONT - DARF do contribuinte por periodo"
      Height          =   300
      Left            =   5910
      Top             =   3900
      Width           =   5430
   End
   Begin VB.Label lblPaPCONT
      Caption         =   "PA (MM/AAAA):"
      Height          =   300
      Left            =   5910
      Top             =   4350
      Width           =   1380
   End
   Begin VB.TextBox txtPaPCONT
      Height          =   360
      Left            =   7410
      MaxLength       =   0
      TabIndex        =   10
      Top             =   4320
      Width           =   1800
   End
   Begin VB.Label lblOpcaoPCONT
      Caption         =   "Opcao PCONT:"
      Height          =   300
      Left            =   5910
      Top             =   4770
      Width           =   1380
   End
   Begin VB.ComboBox cmbOpcaoPCONT
      Height          =   315
      Left            =   7410
      Style           =   2
      TabIndex        =   11
      Top             =   4740
      Width           =   3930
   End
   Begin VB.Label lblValorPCONT
      Caption         =   "Valor parcial:"
      Height          =   300
      Left            =   5910
      Top             =   5190
      Width           =   1380
   End
   Begin VB.TextBox txtValorPCONT
      Height          =   360
      Left            =   7410
      MaxLength       =   0
      TabIndex        =   12
      Top             =   5160
      Width           =   3930
   End
   Begin VB.CommandButton cmdAutenticar
      Caption         =   "Testar autenticacao"
      Height          =   420
      Left            =   240
      TabIndex        =   13
      Top             =   4620
      Width           =   2655
   End
   Begin VB.CommandButton cmdDebitos
      Caption         =   "1. Solicitar debitos"
      Height          =   420
      Left            =   3015
      TabIndex        =   14
      Top             =   4620
      Width           =   2655
   End
   Begin VB.CommandButton cmdCreditos
      Caption         =   "1. Solicitar creditos"
      Height          =   420
      Left            =   240
      TabIndex        =   15
      Top             =   5100
      Width           =   2655
   End
   Begin VB.CommandButton cmdPagamentos
      Caption         =   "1. Solicitar pagamentos"
      Height          =   420
      Left            =   3015
      TabIndex        =   16
      Top             =   5100
      Width           =   2655
   End
   Begin VB.CommandButton cmdRecolhimentos
      Caption         =   "1. Solicitar recolhimentos"
      Height          =   420
      Left            =   240
      TabIndex        =   17
      Top             =   5580
      Width           =   2655
   End
   Begin VB.CommandButton cmdSituacao
      Caption         =   "2. Consultar situacao"
      Height          =   420
      Left            =   3015
      TabIndex        =   18
      Top             =   5580
      Width           =   2655
   End
   Begin VB.CommandButton cmdDarfAdquirente
      Caption         =   "1. Solicitar DARF RAD"
      Height          =   420
      Left            =   5910
      TabIndex        =   19
      Top             =   5580
      Width           =   2655
   End
   Begin VB.CommandButton cmdDarfContribuinte
      Caption         =   "1. Solicitar DARF PCONT"
      Height          =   420
      Left            =   8685
      TabIndex        =   20
      Top             =   5580
      Width           =   2655
   End
   Begin VB.CommandButton cmdLink
      Caption         =   "3. Consultar link"
      Height          =   420
      Left            =   240
      TabIndex        =   21
      Top             =   6060
      Width           =   2655
   End
   Begin VB.CommandButton cmdBaixar
      Caption         =   "4. Baixar arquivo"
      Height          =   420
      Left            =   3015
      TabIndex        =   22
      Top             =   6060
      Width           =   2655
   End
   Begin VB.Label lblLimite
      Caption         =   "Consultas: ate 4 aberturas por API/dia/credencial. DARF exige cenario proprio e confirmacao. Use ponto decimal, ate 16 inteiros e 2 casas, sem arredondar. Nao ha espera/repeticao automatica. Credenciais somente em memoria. Nao ha pagamento ou abertura de PDF."
      Height          =   600
      Left            =   240
      Top             =   6660
      Width           =   11100
   End
   Begin VB.Label lblRetorno
      Caption         =   "Resultado da etapa / XML fiscal:"
      Height          =   300
      Left            =   240
      Top             =   7380
      Width           =   7800
   End
   Begin VB.CommandButton cmdSalvar
      Caption         =   "Salvar XML fiscal..."
      Enabled         =   0
      Height          =   420
      Left            =   8340
      TabIndex        =   23
      Top             =   7320
      Width           =   3000
   End
   Begin VB.TextBox txtRetorno
      Height          =   2700
      Left            =   240
      MaxLength       =   0
      Locked          =   -1
      MultiLine       =   -1
      ScrollBars      =   3
      TabIndex        =   24
      Top             =   7860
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
    cmbAmbiente.Clear
    cmbAmbiente.AddItem "Producao (1)"
    cmbAmbiente.AddItem "Producao Restrita (Piloto) (2)"
    cmbAmbiente.ListIndex = 0
    cmbFamilia.Clear
    cmbFamilia.AddItem "Debitos"
    cmbFamilia.AddItem "Creditos"
    cmbFamilia.AddItem "Pagamentos"
    cmbFamilia.AddItem "Recolhimentos"
    cmbFamilia.AddItem "DARF RAD (adquirente)"
    cmbFamilia.AddItem "DARF PCONT (contribuinte)"
    cmbOpcaoRAD.Clear
    cmbOpcaoRAD.AddItem "PAGAMENTO_TOTAL"
    cmbOpcaoRAD.AddItem "PAGAMENTO_PARCIAL"
    cmbOpcaoRAD.ListIndex = 0
    cmbOpcaoPCONT.Clear
    cmbOpcaoPCONT.AddItem "PAGAMENTO_TOTAL"
    cmbOpcaoPCONT.AddItem "PAGAMENTO_PARCIAL"
    cmbOpcaoPCONT.ListIndex = 0
    txtChavesDFE.Text = ""
    txtValoresParciais.Text = ""
    txtPaPCONT.Text = ""
    txtValorPCONT.Text = ""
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
    Dim Largura As Single, Altura As Single, Coluna As Single, Direita As Single, Botao As Single
    Largura = UserControl.ScaleWidth
    Altura = UserControl.ScaleHeight
    If Largura < 10300 Or Altura < 8640 Then Exit Sub
    Coluna = (Largura - 720) / 2
    Direita = Coluna + 480
    Botao = (Coluna - 120) / 2
    lblTitulo.Width = Coluna
    cmbAmbiente.Move Direita, 180, Coluna
    txtClientID.Width = Coluna - 1320
    txtClientSecret.Width = Coluna - 1320
    cmbFamilia.Width = Coluna - 1320
    txtTiquete.Width = Coluna - 1320
    txtUrl.Width = Coluna - 1320
    txtExpiracao.Width = Coluna - 1320
    lblFluxo.Width = Coluna
    lblRAD.Move Direita, 600, Coluna
    lblOpcaoRAD.Move Direita, 1050, 1380
    cmbOpcaoRAD.Move Direita + 1500, 1020, Coluna - 1500
    lblChavesDFE.Move Direita, 1440, Coluna
    txtChavesDFE.Move Direita, 1770, Coluna
    lblValoresParciais.Move Direita, 2700, Coluna
    txtValoresParciais.Move Direita, 3030, Coluna
    lblPCONT.Move Direita, 3900, Coluna
    lblPaPCONT.Move Direita, 4350, 1380
    txtPaPCONT.Move Direita + 1500, 4320, 1800
    lblOpcaoPCONT.Move Direita, 4770, 1380
    cmbOpcaoPCONT.Move Direita + 1500, 4740, Coluna - 1500
    lblValorPCONT.Move Direita, 5190, 1380
    txtValorPCONT.Move Direita + 1500, 5160, Coluna - 1500
    cmdAutenticar.Move 240, 4620, Botao
    cmdDebitos.Move 360 + Botao, 4620, Botao
    cmdCreditos.Move 240, 5100, Botao
    cmdPagamentos.Move 360 + Botao, 5100, Botao
    cmdRecolhimentos.Move 240, 5580, Botao
    cmdSituacao.Move 360 + Botao, 5580, Botao
    cmdLink.Move 240, 6060, Botao
    cmdBaixar.Move 360 + Botao, 6060, Botao
    cmdDarfAdquirente.Move Direita, 5580, Botao
    cmdDarfContribuinte.Move Direita + Botao + 120, 5580, Botao
    lblLimite.Width = Largura - 480
    cmdSalvar.Left = Largura - cmdSalvar.Width - 240
    lblRetorno.Width = cmdSalvar.Left - 480
    txtRetorno.Width = Largura - 480
    txtRetorno.Height = Altura - txtRetorno.Top - 240
End Sub

Private Sub cmbAmbiente_Click()
    If mAtualizando Then Exit Sub
    txtTiquete.Text = ""
    InvalidarLink
    mXML = ""
    txtRetorno.Text = ""
    cmdSalvar.Enabled = False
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
    cmbAmbiente.Enabled = Habilitar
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
    cmdPagamentos.Enabled = Habilitar
    cmdRecolhimentos.Enabled = Habilitar
    cmdSituacao.Enabled = Habilitar
    cmdLink.Enabled = Habilitar
    cmdBaixar.Enabled = Habilitar
    cmdDarfAdquirente.Enabled = Habilitar
    cmdDarfContribuinte.Enabled = Habilitar
    txtChavesDFE.Enabled = Habilitar
    cmbOpcaoRAD.Enabled = Habilitar
    cmbOpcaoPCONT.Enabled = Habilitar
    txtPaPCONT.Enabled = Habilitar
    txtValoresParciais.Enabled = Habilitar And (cmbOpcaoRAD.ListIndex = 1)
    txtValorPCONT.Enabled = Habilitar And (cmbOpcaoPCONT.ListIndex = 1)
    cmdSalvar.Enabled = Habilitar And (Len(mXML) > 0)
End Sub

Private Function ContextoAtual(ByVal Diagnostico As CAACBSDiagnostico) As CAACBSContexto
    Dim Contexto As CAACBSContexto
    Set Contexto = New CAACBSContexto
    Contexto.TipoAmbiente = cmbAmbiente.ListIndex + 1
    Contexto.ClientID = txtClientID.Text
    Contexto.ClientSecret = txtClientSecret.Text
    Contexto.Cnpj = txtCnpj.Text
    Contexto.Tiquete = txtTiquete.Text
    Select Case cmbFamilia.ListIndex
        Case 0: Contexto.TipoConsulta = 1 ' Debitos.
        Case 1: Contexto.TipoConsulta = 2 ' Creditos.
        Case 2: Contexto.TipoConsulta = 3 ' Pagamentos.
        Case 3: Contexto.TipoConsulta = 4 ' Recolhimentos.
        Case 4: Contexto.TipoConsulta = 5 ' DarfAdquirente.
        Case 5: Contexto.TipoConsulta = 6 ' DarfContribuinte.
        Case Else: Err.Raise 5, "AACBS.Interface", "Selecione a familia do arquivo."
    End Select
    Contexto.UrlAssinada = txtUrl.Text
    Contexto.UrlAssinadaExpiraEm = txtExpiracao.Text
    Set Contexto.Diagnostico = Diagnostico
    Set ContextoAtual = Contexto
End Function

Public Sub ExecutarAACBS(ByVal Operacao As String)
    Dim Contexto As CAACBSContexto, Diagnostico As CAACBSDiagnostico
    Dim Resultado As CAACBSResultado
    Dim Numero As Long, Texto As String, Iniciada As Boolean
    If mExecutando Then Exit Sub
    On Error GoTo Falha
    Set Diagnostico = New CAACBSDiagnostico
    Diagnostico.Etapa = "PREPARAR_CHAMADA"
    Set Contexto = ContextoAtual(Diagnostico)
    If Operacao = "GerarDarfAdquirente" Or Operacao = "GerarDarfContribuinte" Then
        PreencherParametrosDarf Contexto, Operacao
        If Not ConfirmarGeracao(Operacao, Contexto) Then Exit Sub
    End If
    mExecutando = True
    Iniciada = True
    mXML = ""
    HabilitarTela False
    txtRetorno.Text = "Executando uma unica etapa..."
    If EhAbertura(Operacao) Then LimparAcompanhamento Contexto, Operacao
    Select Case Operacao
        Case "Autenticar"
            Set Resultado = AACBSAutenticar(Contexto, mFabrica)
        Case "ConsultarDebitos"
            Set Resultado = AACBSConsultarDebitos(Contexto, mFabrica)
        Case "ConsultarCreditos"
            Set Resultado = AACBSConsultarCreditos(Contexto, mFabrica)
        Case "ConsultarPagamentos"
            Set Resultado = AACBSConsultarPagamentos(Contexto, mFabrica)
        Case "ConsultarRecolhimentos"
            Set Resultado = AACBSConsultarRecolhimentos(Contexto, mFabrica)
        Case "GerarDarfAdquirente"
            Set Resultado = AACBSGerarDarfAdquirente(Contexto, mFabrica)
        Case "GerarDarfContribuinte"
            Set Resultado = AACBSGerarDarfContribuinte(Contexto, mFabrica)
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
        If Operacao = "GerarDarfAdquirente" Or Operacao = "GerarDarfContribuinte" Then
            Texto = Texto & vbCrLf & "Recibo da abertura; nao e a guia final. Guarde o tiquete e retome por situacao, link e download."
        End If
        If Operacao = "BaixarArquivoRetorno" And (Contexto.TipoConsulta = 5 Or Contexto.TipoConsulta = 6) Then
            Texto = Texto & vbCrLf & "HTTP 200 nao confirma DARF gerado. Confira cdRetorno e os grupos do arquivo; RAD pode omitir grupos de sucesso. Nenhum PDF ou pagamento foi acionado."
        End If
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
    If Iniciada And EhAbertura(Operacao) Then
        Texto = Texto & vbCrLf & "A abertura pode ter sido processada. Um tiquete de outra solicitacao nao identifica esta tentativa. Reconcilie o pedido antes de reenviar."
    End If
    If Iniciada Then mXML = ""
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

Private Sub cmbOpcaoRAD_Click()
    If Not mAtualizando Then HabilitarTela Not mExecutando
End Sub

Private Sub cmbOpcaoPCONT_Click()
    If Not mAtualizando Then HabilitarTela Not mExecutando
End Sub

Private Function OpcaoSelecionada(ByVal Lista As ComboBox) As String
    Select Case Lista.ListIndex
        Case 0: OpcaoSelecionada = "PAGAMENTO_TOTAL"
        Case 1: OpcaoSelecionada = "PAGAMENTO_PARCIAL"
        Case Else: Err.Raise 5, "AACBS.Interface", "Selecione a opcao de pagamento."
    End Select
End Function

' Nao recortar ou filtrar linhas: itens vazios internos devem falhar na validacao.
' Uma quebra final de colagem e aceita, sem produzir uma chave/valor adicional.
Private Function LerLinhas(ByVal Texto As String) As Collection
    Dim Linhas As Variant, Itens As Collection, Indice As Long, Ultimo As Long
    Set Itens = New Collection
    If Len(Texto) > 0 Then
        Texto = Replace(Texto, vbCrLf, vbLf)
        Texto = Replace(Texto, vbCr, vbLf)
        Linhas = Split(Texto, vbLf)
        Ultimo = UBound(Linhas)
        If Linhas(Ultimo) = "" Then Ultimo = Ultimo - 1
        For Indice = 0 To Ultimo
            Itens.Add CStr(Linhas(Indice))
        Next Indice
    End If
    Set LerLinhas = Itens
End Function

Private Sub PreencherParametrosDarf(ByVal Contexto As CAACBSContexto, ByVal Operacao As String)
    If Operacao = "GerarDarfAdquirente" Then
        Contexto.OpcaoPagamento = OpcaoSelecionada(cmbOpcaoRAD)
        Set Contexto.ChavesDFE = LerLinhas(txtChavesDFE.Text)
        If Contexto.OpcaoPagamento = "PAGAMENTO_PARCIAL" Then
            Set Contexto.ValoresParciais = LerLinhas(txtValoresParciais.Text)
        End If
    Else
        Contexto.OpcaoPagamento = OpcaoSelecionada(cmbOpcaoPCONT)
        Contexto.Pa = txtPaPCONT.Text
        If Contexto.OpcaoPagamento = "PAGAMENTO_PARCIAL" Then
            Contexto.ValorParcial = txtValorPCONT.Text
        End If
    End If
End Sub

Private Function ConfirmarGeracao(ByVal Operacao As String, ByVal Contexto As CAACBSContexto) As Boolean
    Dim Mensagem As String
    If Not mFabrica Is Nothing Then
        ConfirmarGeracao = mFabrica.ConfirmarGeracao(Operacao, Contexto)
        Exit Function
    End If
    Mensagem = "Abrir solicitacao de DARF em " & cmbAmbiente.Text & "." & vbCrLf & _
               "CNPJ base: " & Contexto.Cnpj & vbCrLf & _
               "Opcao: " & Contexto.OpcaoPagamento & vbCrLf
    If Operacao = "GerarDarfAdquirente" Then
        Mensagem = Mensagem & "RAD: " & CStr(Contexto.ChavesDFE.Count) & " chave(s)." & vbCrLf & _
                   "Confira todas as chaves e, no parcial, os valores na mesma ordem nos campos da tela."
    Else
        Mensagem = Mensagem & "PCONT: periodo " & Contexto.Pa & vbCrLf
        If Contexto.OpcaoPagamento = "PAGAMENTO_PARCIAL" Then Mensagem = Mensagem & "Valor parcial: " & Contexto.ValorParcial & vbCrLf
    End If
    Mensagem = Mensagem & vbCrLf & "Confirma este cenario e seus parametros para uma unica abertura?"
    ConfirmarGeracao = (MsgBox(Mensagem, vbYesNo Or vbExclamation Or vbDefaultButton2, "AACBS - confirmar DARF") = vbYes)
End Function

Private Function EhAbertura(ByVal Operacao As String) As Boolean
    Select Case Operacao
        Case "ConsultarDebitos", "ConsultarCreditos", "ConsultarPagamentos", "ConsultarRecolhimentos", _
             "GerarDarfAdquirente", "GerarDarfContribuinte"
            EhAbertura = True
    End Select
End Function

Private Sub LimparAcompanhamento(ByVal Contexto As CAACBSContexto, ByVal Operacao As String)
    mAtualizando = True
    Select Case Operacao
        Case "ConsultarDebitos": cmbFamilia.ListIndex = 0: Contexto.TipoConsulta = 1
        Case "ConsultarCreditos": cmbFamilia.ListIndex = 1: Contexto.TipoConsulta = 2
        Case "ConsultarPagamentos": cmbFamilia.ListIndex = 2: Contexto.TipoConsulta = 3
        Case "ConsultarRecolhimentos": cmbFamilia.ListIndex = 3: Contexto.TipoConsulta = 4
        Case "GerarDarfAdquirente": cmbFamilia.ListIndex = 4: Contexto.TipoConsulta = 5
        Case "GerarDarfContribuinte": cmbFamilia.ListIndex = 5: Contexto.TipoConsulta = 6
    End Select
    txtTiquete.Text = ""
    txtUrl.Text = ""
    txtExpiracao.Text = ""
    Contexto.Tiquete = ""
    Contexto.UrlAssinada = ""
    Contexto.UrlAssinadaExpiraEm = ""
    mAtualizando = False
End Sub

Private Sub cmdDarfAdquirente_Click()
    ExecutarAACBS "GerarDarfAdquirente"
End Sub

Private Sub cmdDarfContribuinte_Click()
    ExecutarAACBS "GerarDarfContribuinte"
End Sub

Private Sub cmdAutenticar_Click()
    ExecutarAACBS "Autenticar"
End Sub

Private Sub cmdDebitos_Click()
    ExecutarAACBS "ConsultarDebitos"
End Sub

Private Sub cmdCreditos_Click()
    ExecutarAACBS "ConsultarCreditos"
End Sub

Private Sub cmdPagamentos_Click()
    ExecutarAACBS "ConsultarPagamentos"
End Sub

Private Sub cmdRecolhimentos_Click()
    ExecutarAACBS "ConsultarRecolhimentos"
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
