Attribute VB_Name = "modAACBSConsultarLink"
Option Explicit

' Obter URL e expiracao do tiquete existente, sem modificar a assinatura.
Public Function AACBSConsultarLink(ByVal Contexto As CAACBSContexto, Optional ByVal Fabrica As Object = Nothing) As CAACBSResultado
    Dim Exemplo As CAACBSExemplo, Resultado As CAACBSResultado
    Dim Configuracao As Object, Modelo As Object, Servico As Object, Retorno As Object
    Set Exemplo = New CAACBSExemplo
    Exemplo.Inicializar Contexto, Fabrica
    Exemplo.ValidarTiquete Contexto.Tiquete
    Set Configuracao = Exemplo.CriarConfiguracao(Contexto, True)
    Set Modelo = Exemplo.Criar("Unimake.Business.DFe.Xml.AACBS.ConsultarLinkDownload")
    Modelo.Versao = "1.00"
    Modelo.TiqueteSolicitacao = Contexto.Tiquete
    Set Servico = Exemplo.ExecutarServico("Unimake.Business.DFe.Servicos.AACBS.ConsultarLinkDownload", Modelo, Configuracao)
    Set Resultado = Exemplo.RetornoFiscal(Servico)
    Set Retorno = Exemplo.LerResultado(Servico)
    Resultado.UrlAssinada = Exemplo.Texto(Retorno.UrlAssinada)
    Resultado.UrlAssinadaExpiraEm = Exemplo.Texto(Retorno.UrlAssinadaExpiraEmField)
    Set AACBSConsultarLink = Resultado
End Function
