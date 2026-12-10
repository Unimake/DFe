* AACBS - Baixa o arquivo pela URL assinada, sem enviar credenciais ao storage.
#include "AACBS.ch"
#IfNdef __XHARBOUR__
   #xcommand TRY => BEGIN SEQUENCE WITH {| oErr | Break( oErr ) }
   #xcommand CATCH [<!oErr!>] => RECOVER [USING <oErr>] <-oErr->
#endif

Function AACBSBaixarArquivo(aContexto)
   Local oConfiguracao, oXml, oServico, oErro
   Local nEtapa := 1, nHRESULT := 0

   aContexto[AACBS_XML] := ""
   If !AACBSValidarContexto(aContexto, .T.)
      Return NIL
   Endif
   Try
      oConfiguracao := AACBSCriarConfiguracao(aContexto, .F.)
      If ValType(oConfiguracao) == "O"
      nEtapa := 2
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
      nEtapa := 3
      oServico := CreateObject("Unimake.Business.DFe.Servicos.AACBS.BaixarArquivoRetorno")
      nEtapa := 4
      nHRESULT := AACBSExecutar(oServico, oXml, oConfiguracao)
      If nHRESULT != 0
         Break(nHRESULT)
      Endif
      nEtapa := 5
      * Preservar o XML antes de ler Result: uma falha local nao desfaz a chamada.
      aContexto[AACBS_XML] := oServico:RetornoWSString
      nEtapa := 6
      AACBSExibirRetorno(oServico, aContexto, "Arquivo convertido para XML. Confira a familia e o resultado final, inclusive cdRetorno nos DARFs.")
      Endif
   Catch oErro
      AACBSExibirFalha(oErro, nEtapa, !Empty(aContexto[AACBS_XML]), nHRESULT)
   End
Return NIL
