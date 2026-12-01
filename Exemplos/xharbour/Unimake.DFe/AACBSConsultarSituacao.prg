* AACBS - A aplicacao decide quando consultar de novo. Nao ha polling.
#include "AACBS.ch"
#IfNdef __XHARBOUR__
   #xcommand TRY => BEGIN SEQUENCE WITH {| oErr | Break( oErr ) }
   #xcommand CATCH [<!oErr!>] => RECOVER [USING <oErr>] <-oErr->
#endif

Function AACBSConsultarSituacao(aContexto)
   Local oConfiguracao, oXml, oServico, oErro
   Local nEtapa := 1, nHRESULT := 0

   aContexto[AACBS_XML] := ""
   If Empty(aContexto[AACBS_TIQUETE])
      AACBSExibirResumo("Informe o tiquete da solicitacao original.")
      Return NIL
   Endif
   Try
      oConfiguracao := AACBSCriarConfiguracao(aContexto, .T.)
      If ValType(oConfiguracao) == "O"
      nEtapa := 2
      oXml := CreateObject("Unimake.Business.DFe.Xml.AACBS.ConsultarSituacaoSolicitacao")
      oXml:Versao := "1.00"
      oXml:TiqueteSolicitacao := aContexto[AACBS_TIQUETE]
      nEtapa := 3
      oServico := CreateObject("Unimake.Business.DFe.Servicos.AACBS.ConsultarSituacaoSolicitacao")
      nEtapa := 4
      nHRESULT := AACBSExecutar(oServico, oXml, oConfiguracao)
      If nHRESULT != 0
         Break(nHRESULT)
      Endif
      nEtapa := 5
      * Preservar o XML antes de ler Result: uma falha local nao desfaz a chamada.
      aContexto[AACBS_XML] := oServico:RetornoWSString
      nEtapa := 6
      AACBSExibirRetorno(oServico, aContexto, "Situacao: consulte o link somente quando CONCLUIDA.")
      Endif
   Catch oErro
      AACBSExibirFalha(oErro, nEtapa, !Empty(aContexto[AACBS_XML]), nHRESULT)
   End
Return NIL
