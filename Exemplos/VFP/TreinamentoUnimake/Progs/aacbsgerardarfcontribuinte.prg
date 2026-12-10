* PCONT: abre a solicitacao de DARF por periodo de apuracao.
FUNCTION AACBSGerarDarfContribuinte
   LPARAMETERS toContexto, toFabrica
   LOCAL loExemplo, loConfiguracao, loXml, loServico, loRetorno, loResultado
   loExemplo = NEWOBJECT("AACBSExemplo", "aacbscomum.prg", "", toFabrica, toContexto)
   loExemplo.ValidarBase(toContexto.Cnpj)
   loExemplo.ValidarOpcaoPagamento(toContexto.OpcaoPagamento)
   IF toContexto.OpcaoPagamento == "PAGAMENTO_PARCIAL"
      loExemplo.ValidarValorParcial(toContexto.ValorParcial)
   ENDIF
   loConfiguracao = loExemplo.CriarConfiguracao(toContexto, .T.)
   loXml = loExemplo.Criar("Unimake.Business.DFe.Xml.AACBS.GerarDarfContribuinte")
   loXml.Versao = "1.00"
   loXml.Cnpj = toContexto.Cnpj
   loXml.UrlRetorno = ""
   loXml.Pa = toContexto.Pa && MM/yyyy; a DLL valida o periodo.
   loXml.OpcaoPagamento = toContexto.OpcaoPagamento
   IF toContexto.OpcaoPagamento == "PAGAMENTO_PARCIAL"
      loXml.ValorDarfParcialField = toContexto.ValorParcial
   ENDIF
   loServico = loExemplo.ExecutarServico("Unimake.Business.DFe.Servicos.AACBS.GerarDarfContribuinte", loXml, loConfiguracao)
   loResultado = loExemplo.RetornoFiscal(loServico)
   loRetorno = loExemplo.LerResultado(loServico)
   loResultado.Tiquete = loExemplo.Texto(loRetorno.TiqueteSolicitacao)
   * Nao consultar situacao/link/download aqui nem baixar o PDF da guia.
   RETURN loResultado
ENDFUNC
