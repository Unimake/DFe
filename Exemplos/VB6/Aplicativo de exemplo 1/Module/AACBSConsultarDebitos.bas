Attribute VB_Name = "modAACBSConsultarDebitos"
Option Explicit

' Abre somente uma solicitacao e devolve seu tiquete para a retomada.
Public Function AACBSConsultarDebitos(ByVal Contexto As CAACBSContexto, Optional ByVal Fabrica As Object = Nothing) As CAACBSResultado
    Dim Exemplo As CAACBSExemplo
    Set Exemplo = New CAACBSExemplo
    Exemplo.Inicializar Contexto, Fabrica
    Set AACBSConsultarDebitos = Exemplo.ConsultarPorBase("ConsultarDebitos", Contexto)
End Function
