* AACBS - Baixa o arquivo pela URL assinada, sem enviar credenciais ao storage.
#include "AACBS.ch"
#IfNdef __XHARBOUR__
   #xcommand TRY => BEGIN SEQUENCE WITH {| oErr | Break( oErr ) }
   #xcommand CATCH [<!oErr!>] => RECOVER [USING <oErr>] <-oErr->
#endif

Function AACBSBaixarArquivo(aContexto)
   Local oConfiguracao, oXml, oServico, oErro

   aContexto[AACBS_XML] := ""
   If !AACBSValidarContexto(aContexto, .T.)
      Return NIL
   Endif
   Try
      oConfiguracao := AACBSCriarConfiguracao(aContexto, .F.)
      If ValType(oConfiguracao) == "O"
      oXml := CreateObject("Unimake.Business.DFe.Xml.AACBS.BaixarArquivoRetorno")
      oXml:Versao := "1.00"
      oXml:TipoConsulta := aContexto[AACBS_TIPO]
      oXml:Cnpj := aContexto[AACBS_CNPJ]
      oXml:TiqueteSolicitacao := aContexto[AACBS_TIQUETE]
      oXml:UrlAssinada := aContexto[AACBS_URL]
      * Opcional: copie a expiracao se ela veio no retorno do link. Nao invente data.
      If !Empty(aContexto[AACBS_EXPIRACAO])
         oXml:UrlAssinadaExpiraEmField := aContexto[AACBS_EXPIRACAO]
      Endif
      oServico := CreateObject("Unimake.Business.DFe.Servicos.AACBS.BaixarArquivoRetorno")
      oServico:Executar(oXml, oConfiguracao)
      AACBSExibirRetorno(oServico, aContexto, "Arquivo convertido para XML. Uma lista vazia pode ser valida.")
      Endif
   Catch oErro
      AACBSExibirFalha()
   End
Return NIL
