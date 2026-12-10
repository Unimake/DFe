VERSION 1.0 CLASS
BEGIN
  MultiUse = -1  'True
END
Attribute VB_Name = "CRetornoAACBSTeste"
Attribute VB_GlobalNameSpace = False
Attribute VB_Creatable = False
Attribute VB_PredeclaredId = False
Attribute VB_Exposed = False
Option Explicit

Public TiqueteSolicitacao As Variant
Public TEASegundosField As String
Public TEASegundos As Long
Public Situacao As Long
Public UrlAssinada As Variant
Public UrlAssinadaExpiraEmField As Variant
Public OAuthError As Variant
Public AccessToken As Variant
Public TokenType As Variant
Public ErrorDescription As Variant
Public ErrorUri As Variant

Private Sub Class_Initialize()
    TiqueteSolicitacao = "TIQUETE-SINTETICO"
    TEASegundos = 14405
    TEASegundosField = "14405"
    Situacao = 2
    UrlAssinada = "https://storage.example.test/a%2Fb?sig=SINTETICO%2F%3D&z=%2B&z=%20"
    UrlAssinadaExpiraEmField = "2099-12-02T10:11:12.123456789-03:00"
    OAuthError = ""
    AccessToken = "SENTINELA-TOKEN"
    TokenType = "Bearer"
    ErrorDescription = "SENTINELA-DESCRICAO-OAUTH"
    ErrorUri = "SENTINELA-URI-OAUTH"
End Sub

Public Property Get Error() As Variant
    Error = OAuthError
End Property
