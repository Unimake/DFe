VERSION 1.0 CLASS
BEGIN
  MultiUse = -1  'True
END
Attribute VB_Name = "CAACBSResultado"
Attribute VB_GlobalNameSpace = False
Attribute VB_Creatable = False
Attribute VB_PredeclaredId = False
Attribute VB_Exposed = False
Option Explicit
Option Compare Binary

' Resultado do exemplo. Nunca contem access_token ou XML de autenticacao.
Public HttpStatusCode As Long
Public Xml As String
Public Tiquete As String
Public Situacao As Long
Public UrlAssinada As String
Public UrlAssinadaExpiraEm As String
Public CodigoOAuth As String
Public TokenDisponivel As Boolean
