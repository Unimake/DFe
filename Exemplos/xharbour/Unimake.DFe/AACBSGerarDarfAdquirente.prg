* AACBS - Abre RAD assincrono. O retorno imediato e recibo, nao o DARF final.
#include "AACBS.ch"
#IfNdef __XHARBOUR__
   #xcommand TRY => BEGIN SEQUENCE WITH {| oErr | Break( oErr ) }
   #xcommand CATCH [<!oErr!>] => RECOVER [USING <oErr>] <-oErr->
#endif

Function AACBSGerarDarfAdquirente(aContexto)
   Local oConfiguracao, oXml, oServico, oRetorno, oErro, nI
   Local nEtapa := 1, nHRESULT := 0

   If !AACBSValidarDarf(aContexto, .T.)
      Return NIL
   Endif
   If !AACBSConfirmarDarf(aContexto, "RAD")
      Return NIL
   Endif
   * Tiquete de outra abertura nao pode identificar uma tentativa inconclusiva.
   AACBSLimparAbertura(aContexto, 5) // TipoConsultaAACBS.DarfAdquirente
   Try
      oConfiguracao := AACBSCriarConfiguracao(aContexto, .T.)
      If ValType(oConfiguracao) == "O"
         nEtapa := 2
         oXml := CreateObject("Unimake.Business.DFe.Xml.AACBS.GerarDarfAdquirente")
         oXml:Versao := "1.00"
         oXml:Cnpj := aContexto[AACBS_CNPJ]
         oXml:UrlRetorno := ""
         oXml:OpcaoPagamento := aContexto[AACBS_OPCAO_PAGAMENTO]
         For nI := 1 To Len(aContexto[AACBS_CHAVES])
            * Checar OleError antes de outro acesso COM, tambem ao preencher listas.
            oXml:Invoke("AddChaveDFE", aContexto[AACBS_CHAVES][nI])
            nHRESULT := OleError()
            If nHRESULT != 0
               Break(nHRESULT)
            Endif
         Next
         If aContexto[AACBS_OPCAO_PAGAMENTO] == "PAGAMENTO_PARCIAL"
            For nI := 1 To Len(aContexto[AACBS_VALORES_PARCIAIS])
               * Enviar a string diretamente a DLL: nunca usar Val()/Double.
               oXml:Invoke("AddValorDarfParcial", aContexto[AACBS_VALORES_PARCIAIS][nI])
               nHRESULT := OleError()
               If nHRESULT != 0
                  Break(nHRESULT)
               Endif
            Next
         Endif
         nEtapa := 3
         oServico := CreateObject("Unimake.Business.DFe.Servicos.AACBS.GerarDarfAdquirente")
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
            "Recibo RAD: guarde o tiquete e tEASegundos. Proximas etapas sao manuais: situacao, link e download familia 5.")
      Endif
   Catch oErro
      AACBSExibirFalha(oErro, nEtapa, !Empty(aContexto[AACBS_XML]), nHRESULT)
   End
Return NIL
