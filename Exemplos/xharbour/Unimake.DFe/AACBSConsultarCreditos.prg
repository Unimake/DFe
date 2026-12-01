* AACBS - Abre uma solicitacao de creditos. Nao baixa o arquivo nesta chamada.
#include "AACBS.ch"
#IfNdef __XHARBOUR__
   #xcommand TRY => BEGIN SEQUENCE WITH {| oErr | Break( oErr ) }
   #xcommand CATCH [<!oErr!>] => RECOVER [USING <oErr>] <-oErr->
#endif

Function AACBSConsultarCreditos(aContexto)
   Local oConfiguracao, oXml, oServico, oRetorno, oErro
   Local nEtapa := 1, nHRESULT := 0

   aContexto[AACBS_XML] := ""
   If !AACBSValidarContexto(aContexto, .F.)
      Return NIL
   Endif
   Try
      oConfiguracao := AACBSCriarConfiguracao(aContexto, .T.)
      If ValType(oConfiguracao) == "O"
      nEtapa := 2
      oXml := CreateObject("Unimake.Business.DFe.Xml.AACBS.ConsultarCreditos")
      oXml:Versao := "1.00"
      oXml:Cnpj := aContexto[AACBS_CNPJ]
      oXml:UrlRetorno := ""
      nEtapa := 3
      oServico := CreateObject("Unimake.Business.DFe.Servicos.AACBS.ConsultarCreditos")
      nEtapa := 4
      nHRESULT := AACBSExecutar(oServico, oXml, oConfiguracao)
      If nHRESULT != 0
         Break(nHRESULT)
      Endif
      nEtapa := 5
      * Preservar o XML antes de ler Result: uma falha local nao desfaz a chamada.
      aContexto[AACBS_XML] := oServico:RetornoWSString
      oRetorno := oServico:Result

      If !Empty(oRetorno:TiqueteSolicitacao)
         aContexto[AACBS_TIQUETE] := oRetorno:TiqueteSolicitacao
         aContexto[AACBS_TIPO] := 2 // TipoConsultaAACBS.Creditos
         aContexto[AACBS_URL] := ""
         aContexto[AACBS_EXPIRACAO] := ""
      Endif
      nEtapa := 6
      AACBSExibirRetorno(oServico, aContexto, "Abertura de creditos: guarde o tiquete, a base e a familia.")
      Endif
   Catch oErro
      AACBSExibirFalha(oErro, nEtapa, !Empty(aContexto[AACBS_XML]), nHRESULT)
   End
Return NIL
