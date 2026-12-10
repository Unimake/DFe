* RAD: abre a solicitacao do adquirente. O resultado final vem pelo download.
FUNCTION AACBSGerarDarfAdquirente
   LPARAMETERS toContexto, toFabrica
   LOCAL loExemplo, loConfiguracao, loXml, loServico, loRetorno, loResultado, lnIndice
   loExemplo = NEWOBJECT("AACBSExemplo", "aacbscomum.prg", "", toFabrica, toContexto)
   loExemplo.ValidarBase(toContexto.Cnpj)
   loExemplo.ValidarOpcaoPagamento(toContexto.OpcaoPagamento)
   IF VARTYPE(toContexto.ChavesDFE) <> "O"
      ERROR "Informe as chaves RAD em uma Collection de textos."
   ENDIF
   IF NOT BETWEEN(toContexto.ChavesDFE.Count, 1, 99)
      ERROR "Informe de 1 a 99 chaves DF-e no RAD."
   ENDIF
   * A DLL valida tamanho/duplicidade das chaves e o restante do contrato fiscal.
   FOR lnIndice = 1 TO toContexto.ChavesDFE.Count
      IF NOT INLIST(VARTYPE(toContexto.ChavesDFE.Item(lnIndice)), "C", "M")
         ERROR "Informe cada chave DF-e como texto."
      ENDIF
   ENDFOR
   IF toContexto.OpcaoPagamento == "PAGAMENTO_PARCIAL"
      IF VARTYPE(toContexto.ValoresParciais) <> "O"
         ERROR "Informe os valores parciais RAD em uma Collection de textos."
      ENDIF
      IF toContexto.ValoresParciais.Count <> toContexto.ChavesDFE.Count
         ERROR "Informe um valor parcial para cada chave, na mesma ordem."
      ENDIF
      FOR lnIndice = 1 TO toContexto.ValoresParciais.Count
         loExemplo.ValidarValorParcial(toContexto.ValoresParciais.Item(lnIndice))
      ENDFOR
   ENDIF
   loConfiguracao = loExemplo.CriarConfiguracao(toContexto, .T.)
   loXml = loExemplo.Criar("Unimake.Business.DFe.Xml.AACBS.GerarDarfAdquirente")
   loXml.Versao = "1.00"
   loXml.Cnpj = toContexto.Cnpj
   loXml.UrlRetorno = ""
   loXml.OpcaoPagamento = toContexto.OpcaoPagamento
   FOR lnIndice = 1 TO toContexto.ChavesDFE.Count
      loXml.AddChaveDFE(toContexto.ChavesDFE.Item(lnIndice))
   ENDFOR
   IF toContexto.OpcaoPagamento == "PAGAMENTO_PARCIAL"
      FOR lnIndice = 1 TO toContexto.ValoresParciais.Count
         * String invariavel, inclusive zero, sem converter para ponto flutuante.
         loXml.AddValorDarfParcial(toContexto.ValoresParciais.Item(lnIndice))
      ENDFOR
   ENDIF
   loServico = loExemplo.ExecutarServico("Unimake.Business.DFe.Servicos.AACBS.GerarDarfAdquirente", loXml, loConfiguracao)
   loResultado = loExemplo.RetornoFiscal(loServico)
   loRetorno = loExemplo.LerResultado(loServico)
   loResultado.Tiquete = loExemplo.Texto(loRetorno.TiqueteSolicitacao)
   * HTTP 201 confirma somente a abertura; guarde o recibo e retome o mesmo tiquete.
   RETURN loResultado
ENDFUNC
