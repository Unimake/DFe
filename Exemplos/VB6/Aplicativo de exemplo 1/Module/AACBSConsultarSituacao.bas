Attribute VB_Name = "modAACBSConsultarSituacao"
Option Explicit

' Uma consulta por chamada, sem polling ou espera automatica.
Public Function AACBSConsultarSituacao(ByVal Contexto As CAACBSContexto, Optional ByVal Fabrica As Object = Nothing) As CAACBSResultado
    Dim Exemplo As CAACBSExemplo, Resultado As CAACBSResultado
    Dim Configuracao As Object, Modelo As Object, Servico As Object, Retorno As Object
    Set Exemplo = New CAACBSExemplo
    Exemplo.Inicializar Contexto, Fabrica
    Exemplo.ValidarTiquete Contexto.Tiquete
    Set Configuracao = Exemplo.CriarConfiguracao(Contexto, True)
    Set Modelo = Exemplo.Criar("Unimake.Business.DFe.Xml.AACBS.ConsultarSituacaoSolicitacao")
    Modelo.Versao = "1.00"
    Modelo.TiqueteSolicitacao = Contexto.Tiquete
    Set Servico = Exemplo.ExecutarServico("Unimake.Business.DFe.Servicos.AACBS.ConsultarSituacaoSolicitacao", Modelo, Configuracao)
    Set Resultado = Exemplo.RetornoFiscal(Servico)
    Set Retorno = Exemplo.LerResultado(Servico)
    Resultado.Situacao = CLng(Retorno.Situacao)
    Set AACBSConsultarSituacao = Resultado
End Function
