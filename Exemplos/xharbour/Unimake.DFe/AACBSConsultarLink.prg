* AACBS - Copia integralmente a URL assinada e a expiracao retornadas.
#include "AACBS.ch"
#IfNdef __XHARBOUR__
   #xcommand TRY => BEGIN SEQUENCE WITH {| oErr | Break( oErr ) }
   #xcommand CATCH [<!oErr!>] => RECOVER [USING <oErr>] <-oErr->
#endif

Function AACBSConsultarLink(aContexto)
   Local oConfiguracao, oXml, oServico, oRetorno, oErro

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
      oXml := CreateObject("Unimake.Business.DFe.Xml.AACBS.ConsultarLinkDownload")
      oXml:Versao := "1.00"
      oXml:TiqueteSolicitacao := aContexto[AACBS_TIQUETE]
      oServico := CreateObject("Unimake.Business.DFe.Servicos.AACBS.ConsultarLinkDownload")
      oServico:Executar(oXml, oConfiguracao)
      oRetorno := oServico:Result

      If ValType(oRetorno:UrlAssinada) == "C"
         aContexto[AACBS_URL] := oRetorno:UrlAssinada
      Endif
      If ValType(oRetorno:UrlAssinadaExpiraEmField) == "C"
         aContexto[AACBS_EXPIRACAO] := oRetorno:UrlAssinadaExpiraEmField
      Endif
      AACBSExibirRetorno(oServico, aContexto, "Link e expiracao copiados para o download. A URL e sensivel.")
      Endif
   Catch oErro
      AACBSExibirFalha()
   End
Return NIL
