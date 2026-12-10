* AACBS - Abre PCONT assincrono. O retorno imediato e recibo, nao o DARF final.
#include "AACBS.ch"
#IfNdef __XHARBOUR__
   #xcommand TRY => BEGIN SEQUENCE WITH {| oErr | Break( oErr ) }
   #xcommand CATCH [<!oErr!>] => RECOVER [USING <oErr>] <-oErr->
#endif

Function AACBSGerarDarfContribuinte(aContexto)
   Local oConfiguracao, oXml, oServico, oRetorno, oErro
   Local nEtapa := 1, nHRESULT := 0

   If !AACBSValidarDarf(aContexto, .F.)
      Return NIL
   Endif
   If !AACBSConfirmarDarf(aContexto, "PCONT")
      Return NIL
   Endif
   AACBSLimparAbertura(aContexto, 6) // TipoConsultaAACBS.DarfContribuinte
   Try
      oConfiguracao := AACBSCriarConfiguracao(aContexto, .T.)
      If ValType(oConfiguracao) == "O"
         nEtapa := 2
         oXml := CreateObject("Unimake.Business.DFe.Xml.AACBS.GerarDarfContribuinte")
         oXml:Versao := "1.00"
         oXml:Cnpj := aContexto[AACBS_CNPJ]
         oXml:UrlRetorno := ""
         oXml:Pa := aContexto[AACBS_PA]
         oXml:OpcaoPagamento := aContexto[AACBS_OPCAO_PAGAMENTO]
         If aContexto[AACBS_OPCAO_PAGAMENTO] == "PAGAMENTO_PARCIAL"
            oXml:ValorDarfParcialField := aContexto[AACBS_VALOR_PARCIAL]
         Endif
         nEtapa := 3
         oServico := CreateObject("Unimake.Business.DFe.Servicos.AACBS.GerarDarfContribuinte")
         nEtapa := 4
         nHRESULT := AACBSExecutar(oServico, oXml, oConfiguracao)
         If nHRESULT != 0
            Break(nHRESULT)
         Endif
         nEtapa := 5
         aContexto[AACBS_XML] := oServico:RetornoWSString
         oRetorno := oServico:Result
         If !Empty(oRetorno:TiqueteSolicitacao)
            aContexto[AACBS_TIQUETE] := oRetorno:TiqueteSolicitacao
         Endif
         nEtapa := 6
         AACBSExibirRetorno(oServico, aContexto, ;
            "Recibo PCONT: guarde o tiquete e tEASegundos. Proximas etapas sao manuais: situacao, link e download familia 6.")
      Endif
   Catch oErro
      AACBSExibirFalha(oErro, nEtapa, !Empty(aContexto[AACBS_XML]), nHRESULT)
   End
Return NIL
