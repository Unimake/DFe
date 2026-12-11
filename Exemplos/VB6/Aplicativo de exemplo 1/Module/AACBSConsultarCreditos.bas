Attribute VB_Name = "modAACBSConsultarCreditos"
Option Explicit

' Abre somente uma solicitacao e devolve seu tiquete para a retomada.
Public Function AACBSConsultarCreditos(ByVal Contexto As CAACBSContexto, Optional ByVal Fabrica As Object = Nothing) As CAACBSResultado
    Dim Exemplo As CAACBSExemplo
    Set Exemplo = New CAACBSExemplo
    Exemplo.Inicializar Contexto, Fabrica
    Set AACBSConsultarCreditos = Exemplo.ConsultarPorBase("ConsultarCreditos", Contexto)
End Function
