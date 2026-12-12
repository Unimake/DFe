VERSION 1.0 CLASS
BEGIN
  MultiUse = -1  'True
END
Attribute VB_Name = "CAACBSContexto"
Attribute VB_GlobalNameSpace = False
Attribute VB_Creatable = False
Attribute VB_PredeclaredId = False
Attribute VB_Exposed = False
Option Explicit
Option Compare Binary

' Dados de cada pedido. Credenciais somente em memoria.
Public ClientID As String
Public ClientSecret As String
Public Cnpj As String
Public Tiquete As String
Public TipoAmbiente As Long
Public TipoConsulta As Long
Public UrlAssinada As String
Public UrlAssinadaExpiraEm As String
Public Diagnostico As CAACBSDiagnostico
Public ChavesDFE As Collection
Public ValoresParciais As Collection
Public OpcaoPagamento As String
Public Pa As String
Public ValorParcial As String

Private Sub Class_Initialize()
    TipoAmbiente = 1 ' Producao; 2 = Producao Restrita (Piloto).
    TipoConsulta = 1 ' Debitos.
    Set ChavesDFE = New Collection
    Set ValoresParciais = New Collection
    OpcaoPagamento = "PAGAMENTO_TOTAL"
End Sub
