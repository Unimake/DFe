* Abre uma solicitacao de creditos; o arquivo sera obtido em outra etapa.
FUNCTION AACBSConsultarCreditos
   LPARAMETERS toContexto, toFabrica
   LOCAL loExemplo, loConfiguracao, loXml, loServico, loRetorno, loResultado
   loExemplo = NEWOBJECT("AACBSExemplo", "aacbscomum.prg", "", toFabrica, toContexto)
   loExemplo.ValidarBase(toContexto.Cnpj)
   loConfiguracao = loExemplo.CriarConfiguracao(toContexto, .T.)
   loXml = loExemplo.Criar("Unimake.Business.DFe.Xml.AACBS.ConsultarCreditos")
   loXml.Versao = "1.00"
   loXml.Cnpj = toContexto.Cnpj
   loXml.UrlRetorno = ""
   loServico = loExemplo.ExecutarServico("Unimake.Business.DFe.Servicos.AACBS.ConsultarCreditos", loXml, loConfiguracao)
   loResultado = loExemplo.RetornoFiscal(loServico)
   loRetorno = loExemplo.LerResultado(loServico)
   loResultado.Tiquete = loExemplo.Texto(loRetorno.TiqueteSolicitacao)
   RETURN loResultado
ENDFUNC
