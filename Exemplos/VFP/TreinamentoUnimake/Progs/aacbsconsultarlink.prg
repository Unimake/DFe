* Obtem a URL assinada e a expiracao do tiquete ja existente.
FUNCTION AACBSConsultarLink
   LPARAMETERS toContexto, toFabrica
   LOCAL loExemplo, loConfiguracao, loXml, loServico, loRetorno, loResultado
   loExemplo = NEWOBJECT("AACBSExemplo", "aacbscomum.prg", "", toFabrica, toContexto)
   loExemplo.ValidarTiquete(toContexto.Tiquete)
   loConfiguracao = loExemplo.CriarConfiguracao(toContexto, .T.)
   loXml = loExemplo.Criar("Unimake.Business.DFe.Xml.AACBS.ConsultarLinkDownload")
   loXml.Versao = "1.00"
   loXml.TiqueteSolicitacao = toContexto.Tiquete
   loServico = loExemplo.ExecutarServico("Unimake.Business.DFe.Servicos.AACBS.ConsultarLinkDownload", loXml, loConfiguracao)
   loResultado = loExemplo.RetornoFiscal(loServico)
   loRetorno = loExemplo.LerResultado(loServico)
   * Nao aparar nem recodificar a query assinada ou a fracao/fuso da expiracao.
   loResultado.UrlAssinada = loExemplo.Texto(loRetorno.UrlAssinada)
   loResultado.UrlAssinadaExpiraEm = loExemplo.Texto(loRetorno.UrlAssinadaExpiraEmField)
   RETURN loResultado
ENDFUNC
