Attribute VB_Name = "modAACBSConsultarRecolhimentos"
Option Explicit

' Abre somente uma solicitacao e devolve seu tiquete para a retomada.
Public Function AACBSConsultarRecolhimentos(ByVal Contexto As CAACBSContexto, Optional ByVal Fabrica As Object = Nothing) As CAACBSResultado
    Dim Exemplo As CAACBSExemplo
    Set Exemplo = New CAACBSExemplo
    Exemplo.Inicializar Contexto, Fabrica
    Set AACBSConsultarRecolhimentos = Exemplo.ConsultarPorBase("ConsultarRecolhimentos", Contexto)
End Function
