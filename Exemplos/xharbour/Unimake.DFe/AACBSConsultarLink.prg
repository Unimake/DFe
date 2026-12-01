* AACBS - Copia integralmente a URL assinada e a expiracao retornadas.
#include "AACBS.ch"
#IfNdef __XHARBOUR__
   #xcommand TRY => BEGIN SEQUENCE WITH {| oErr | Break( oErr ) }
   #xcommand CATCH [<!oErr!>] => RECOVER [USING <oErr>] <-oErr->
#endif

Function AACBSConsultarLink(aContexto)
   Local oConfiguracao, oXml, oServico, oRetorno, oErro
   Local nEtapa := 1, nHRESULT := 0

   aContexto[AACBS_XML] := ""
   aContexto[AACBS_URL] := ""
   aContexto[AACBS_EXPIRACAO] := ""
   If Empty(aContexto[AACBS_TIQUETE])
      AACBSExibirResumo("Informe o tiquete da solicitacao original.")
      Return NIL
   Endif
   Try
      oConfiguracao := AACBSCriarConfiguracao(aContexto, .T.)
      If ValType(oConfiguracao) == "O"
      nEtapa := 2
      oXml := CreateObject("Unimake.Business.DFe.Xml.AACBS.ConsultarLinkDownload")
      oXml:Versao := "1.00"
      oXml:TiqueteSolicitacao := aContexto[AACBS_TIQUETE]
      nEtapa := 3
      oServico := CreateObject("Unimake.Business.DFe.Servicos.AACBS.ConsultarLinkDownload")
      nEtapa := 4
      nHRESULT := AACBSExecutar(oServico, oXml, oConfiguracao)
      If nHRESULT != 0
         Break(nHRESULT)
      Endif
      nEtapa := 5
      * Preservar o XML antes de ler Result: uma falha local nao desfaz a chamada.
      aContexto[AACBS_XML] := oServico:RetornoWSString
      oRetorno := oServico:Result

      If ValType(oRetorno:UrlAssinada) == "C"
         aContexto[AACBS_URL] := oRetorno:UrlAssinada
      Endif
      If ValType(oRetorno:UrlAssinadaExpiraEmField) == "C"
         aContexto[AACBS_EXPIRACAO] := oRetorno:UrlAssinadaExpiraEmField
      Endif
      nEtapa := 6
      AACBSExibirRetorno(oServico, aContexto, "Link e expiracao copiados para o download. A URL e sensivel.")
      Endif
   Catch oErro
      AACBSExibirFalha(oErro, nEtapa, !Empty(aContexto[AACBS_XML]), nHRESULT)
   End
Return NIL
