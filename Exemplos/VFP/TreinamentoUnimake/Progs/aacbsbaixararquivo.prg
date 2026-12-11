* Faz somente o download. A URL assinada dispensa credenciais OAuth.
FUNCTION AACBSBaixarArquivo
   LPARAMETERS toContexto, toFabrica
   LOCAL loExemplo, loConfiguracao, loXml, loServico
   loExemplo = NEWOBJECT("AACBSExemplo", "aacbscomum.prg", "", toFabrica, toContexto)
   loExemplo.ValidarBase(toContexto.Cnpj)
   loExemplo.ValidarTiquete(toContexto.Tiquete)
   IF NOT INLIST(toContexto.TipoConsulta, 1, 2, 3, 4, 5, 6)
      ERROR "Escolha a familia da solicitacao original (1 a 6)."
   ENDIF
   IF EMPTY(ALLTRIM(loExemplo.Texto(toContexto.UrlAssinada)))
      ERROR "Informe a URL assinada da solicitacao."
   ENDIF
   * Nao enviar ClientID/ClientSecret para o armazenamento do arquivo.
   loConfiguracao = loExemplo.CriarConfiguracao(toContexto, .F.)
   loXml = loExemplo.Criar("Unimake.Business.DFe.Xml.AACBS.BaixarArquivoRetorno")
   loXml.Versao = "1.00"
   loXml.TipoConsulta = toContexto.TipoConsulta
   loXml.Cnpj = toContexto.Cnpj
   loXml.TiqueteSolicitacao = toContexto.Tiquete
   loXml.UrlAssinada = toContexto.UrlAssinada
   * Opcional: copiar somente se o link retornou uma expiracao.
   IF LEN(loExemplo.Texto(toContexto.UrlAssinadaExpiraEm)) > 0
      loXml.UrlAssinadaExpiraEmField = toContexto.UrlAssinadaExpiraEm
   ENDIF
   loServico = loExemplo.ExecutarServico("Unimake.Business.DFe.Servicos.AACBS.BaixarArquivoRetorno", loXml, loConfiguracao)
   RETURN loExemplo.RetornoFiscal(loServico)
ENDFUNC
