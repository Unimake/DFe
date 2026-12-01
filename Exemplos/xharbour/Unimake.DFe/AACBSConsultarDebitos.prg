* AACBS - Abre uma solicitacao de debitos. A resposta contem o tiquete.
#include "AACBS.ch"
#IfNdef __XHARBOUR__
   #xcommand TRY => BEGIN SEQUENCE WITH {| oErr | Break( oErr ) }
   #xcommand CATCH [<!oErr!>] => RECOVER [USING <oErr>] <-oErr->
#endif

Function AACBSConsultarDebitos(aContexto)
   Local oConfiguracao, oXml, oServico, oRetorno, oErro

   aContexto[AACBS_XML] := ""
   If !AACBSValidarContexto(aContexto, .F.)
      Return NIL
   Endif
   Try
      oConfiguracao := AACBSCriarConfiguracao(aContexto, .T.)
      If ValType(oConfiguracao) == "O"
      oXml := CreateObject("Unimake.Business.DFe.Xml.AACBS.ConsultarDebitos")
      oXml:Versao := "1.00"
      oXml:Cnpj := aContexto[AACBS_CNPJ]
      oXml:UrlRetorno := ""
      oServico := CreateObject("Unimake.Business.DFe.Servicos.AACBS.ConsultarDebitos")
      oServico:Executar(oXml, oConfiguracao)
      oRetorno := oServico:Result

      If !Empty(oRetorno:TiqueteSolicitacao)
         aContexto[AACBS_TIQUETE] := oRetorno:TiqueteSolicitacao
         aContexto[AACBS_TIPO] := 1 // TipoConsultaAACBS.Debitos
         aContexto[AACBS_URL] := ""
         aContexto[AACBS_EXPIRACAO] := ""
      Endif
      AACBSExibirRetorno(oServico, aContexto, "Abertura de debitos: guarde o tiquete, a base e a familia.")
      Endif
   Catch oErro
      AACBSExibirFalha()
   End
Return NIL
