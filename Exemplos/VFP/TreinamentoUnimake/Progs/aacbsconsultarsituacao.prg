* Consulta somente este tiquete. A aplicacao decide quando retomar, sem polling.
FUNCTION AACBSConsultarSituacao
   LPARAMETERS toContexto, toFabrica
   LOCAL loExemplo, loConfiguracao, loXml, loServico, loRetorno, loResultado
   loExemplo = NEWOBJECT("AACBSExemplo", "aacbscomum.prg", "", toFabrica, toContexto)
   loExemplo.ValidarTiquete(toContexto.Tiquete)
   loConfiguracao = loExemplo.CriarConfiguracao(toContexto, .T.)
   loXml = loExemplo.Criar("Unimake.Business.DFe.Xml.AACBS.ConsultarSituacaoSolicitacao")
   loXml.Versao = "1.00"
   loXml.TiqueteSolicitacao = toContexto.Tiquete
   loServico = loExemplo.ExecutarServico("Unimake.Business.DFe.Servicos.AACBS.ConsultarSituacaoSolicitacao", loXml, loConfiguracao)
   loResultado = loExemplo.RetornoFiscal(loServico)
   loRetorno = loExemplo.LerResultado(loServico)
   loResultado.Situacao = loRetorno.Situacao
   RETURN loResultado
ENDFUNC
