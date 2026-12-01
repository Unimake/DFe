* AACBS - A aplicacao decide quando consultar de novo. Nao ha polling.
#include "AACBS.ch"
#IfNdef __XHARBOUR__
   #xcommand TRY => BEGIN SEQUENCE WITH {| oErr | Break( oErr ) }
   #xcommand CATCH [<!oErr!>] => RECOVER [USING <oErr>] <-oErr->
#endif

Function AACBSConsultarSituacao(aContexto)
   Local oConfiguracao, oXml, oServico, oErro

   aContexto[AACBS_XML] := ""
   If Empty(aContexto[AACBS_TIQUETE])
      AACBSExibirResumo("Informe o tiquete da solicitacao original.")
      Return NIL
   Endif
   Try
      oConfiguracao := AACBSCriarConfiguracao(aContexto, .T.)
      If ValType(oConfiguracao) == "O"
      oXml := CreateObject("Unimake.Business.DFe.Xml.AACBS.ConsultarSituacaoSolicitacao")
      oXml:Versao := "1.00"
      oXml:TiqueteSolicitacao := aContexto[AACBS_TIQUETE]
      oServico := CreateObject("Unimake.Business.DFe.Servicos.AACBS.ConsultarSituacaoSolicitacao")
      oServico:Executar(oXml, oConfiguracao)
      AACBSExibirRetorno(oServico, aContexto, "Situacao: consulte o link somente quando CONCLUIDA.")
      Endif
   Catch oErro
      AACBSExibirFalha()
   End
Return NIL
