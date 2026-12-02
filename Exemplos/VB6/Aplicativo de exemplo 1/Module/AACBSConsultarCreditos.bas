Attribute VB_Name = "modAACBSConsultarCreditos"
Option Explicit

' Abrir somente uma solicitacao e preservar seu tiquete para a retomada.
Public Function AACBSConsultarCreditos(ByVal Contexto As CAACBSContexto, Optional ByVal Fabrica As Object = Nothing) As CAACBSResultado
    Dim Exemplo As CAACBSExemplo, Resultado As CAACBSResultado
    Dim Configuracao As Object, Modelo As Object, Servico As Object, Retorno As Object
    Set Exemplo = New CAACBSExemplo
    Exemplo.Inicializar Contexto, Fabrica
    Exemplo.ValidarBase Contexto.Cnpj
    Set Configuracao = Exemplo.CriarConfiguracao(Contexto, True)
    Set Modelo = Exemplo.Criar("Unimake.Business.DFe.Xml.AACBS.ConsultarCreditos")
    Modelo.Versao = "1.00"
    Modelo.Cnpj = Contexto.Cnpj
    Modelo.UrlRetorno = "" ' Sem webhook neste exemplo.
    Set Servico = Exemplo.ExecutarServico("Unimake.Business.DFe.Servicos.AACBS.ConsultarCreditos", Modelo, Configuracao)
    Set Resultado = Exemplo.RetornoFiscal(Servico)
    Set Retorno = Exemplo.LerResultado(Servico)
    Resultado.Tiquete = Exemplo.Texto(Retorno.TiqueteSolicitacao)
    Set AACBSConsultarCreditos = Resultado
End Function
