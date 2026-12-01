* Diagnostico opcional. As consultas ja autenticam automaticamente na DLL.
FUNCTION AACBSAutenticar
   LPARAMETERS toContexto, toFabrica
   LOCAL loExemplo, loConfiguracao, loXml, loServico, loRetorno, loResultado, lcErro
   loExemplo = NEWOBJECT("AACBSExemplo", "aacbscomum.prg", "", toFabrica, toContexto)
   loResultado = loExemplo.NovoResultado()
   loConfiguracao = loExemplo.CriarConfiguracao(toContexto, .T.)
   loXml = loExemplo.Criar("Unimake.Business.DFe.Xml.AACBS.Autenticar")
   loXml.Versao = "1.00"
   loServico = loExemplo.ExecutarServico("Unimake.Business.DFe.Servicos.AACBS.Autenticar", loXml, loConfiguracao)
   loRetorno = loExemplo.LerResultado(loServico)

   * Nao ler RetornoWSString, ErrorDescription ou ErrorUri nesta operacao.
   * O token so participa da verificacao local; nao integra o objeto devolvido.
   lcErro = loExemplo.Texto(loRetorno.Error)
   loResultado.HttpStatusCode = loServico.HttpStatusCode
   loResultado.CodigoOAuth = loExemplo.CodigoOAuthSeguro(lcErro)
   loResultado.TokenDisponivel = (LEN(lcErro) = 0) AND ;
      NOT EMPTY(ALLTRIM(loExemplo.Texto(loRetorno.AccessToken))) AND ;
      UPPER(loExemplo.Texto(loRetorno.TokenType)) == "BEARER"
   * HTTP zero pode indicar token reutilizado do cache, sem request HTTP.
   RETURN loResultado
ENDFUNC
