Attribute VB_Name = "modAACBSConsultarPagamentos"
Option Explicit

' Abre somente uma solicitacao e devolve seu tiquete para a retomada.
Public Function AACBSConsultarPagamentos(ByVal Contexto As CAACBSContexto, Optional ByVal Fabrica As Object = Nothing) As CAACBSResultado
    Dim Exemplo As CAACBSExemplo
    Set Exemplo = New CAACBSExemplo
    Exemplo.Inicializar Contexto, Fabrica
    Set AACBSConsultarPagamentos = Exemplo.ConsultarPorBase("ConsultarPagamentos", Contexto)
End Function
