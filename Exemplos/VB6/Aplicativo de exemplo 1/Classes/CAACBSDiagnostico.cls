VERSION 1.0 CLASS
BEGIN
  MultiUse = -1  'True
END
Attribute VB_Name = "CAACBSDiagnostico"
Attribute VB_GlobalNameSpace = False
Attribute VB_Creatable = False
Attribute VB_PredeclaredId = False
Attribute VB_Exposed = False
Option Explicit
Option Compare Binary

' Apenas fase e numeros. Nao reter servico, XML, URL ou credenciais.
Public Etapa As String
Public HttpStatusCode As Long
Public CodigoVB6 As Long

Private Sub Class_Initialize()
    Etapa = "PREPARAR_CHAMADA"
End Sub
