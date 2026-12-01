* AACBS - Autenticacao explicita opcional. As consultas ja autenticam na DLL.
#include "AACBS.ch"
#IfNdef __XHARBOUR__
   #xcommand TRY => BEGIN SEQUENCE WITH {| oErr | Break( oErr ) }
   #xcommand CATCH [<!oErr!>] => RECOVER [USING <oErr>] <-oErr->
#endif

Function AACBSAutenticar(aContexto)
   Local oConfiguracao, oXml, oServico, oRetorno, oErro
   Local nEtapa := 1, nHRESULT := 0
   Local cResumo, cCodigo, lToken := .F.

   aContexto[AACBS_XML] := ""
   Try
      oConfiguracao := AACBSCriarConfiguracao(aContexto, .T.)
      If ValType(oConfiguracao) == "O"

         nEtapa := 2

         oXml := CreateObject("Unimake.Business.DFe.Xml.AACBS.Autenticar")
         oXml:Versao := "1.00"
         nEtapa := 3
         oServico := CreateObject("Unimake.Business.DFe.Servicos.AACBS.Autenticar")
         nEtapa := 4
         nHRESULT := AACBSExecutar(oServico, oXml, oConfiguracao)
         If nHRESULT != 0
            Break(nHRESULT)
         Endif
         nEtapa := 5
         oRetorno := oServico:Result

         * Nunca exibir/gravar RetornoWSString, AccessToken ou descricoes OAuth remotas.
         If Empty(oRetorno:Error) .and. ValType(oRetorno:AccessToken) == "C"
            If ValType(oRetorno:TokenType) == "C"
               lToken := !Empty(oRetorno:AccessToken) .and. Upper(oRetorno:TokenType) == "BEARER"
            Endif
         Endif
         cCodigo := AACBSCodigoOAuth(oRetorno:Error)
         If oServico:HttpStatusCode == 0
            cResumo := "Token reutilizado do cache; nenhuma chamada HTTP."
         Else
            cResumo := "Autenticacao: HTTP " + LTrim(Str(oServico:HttpStatusCode))
         Endif
         cResumo += Chr(13) + Chr(10) + "Codigo OAuth: "
         cResumo += IIf(Empty(cCodigo), "nao informado/reconhecido", cCodigo)
         cResumo += Chr(13) + Chr(10) + "Token utilizavel: " + IIf(lToken, "sim", "nao")
         cResumo += Chr(13) + Chr(10) + "O token nao e exibido nem salvo."
         nEtapa := 6
         AACBSExibirResumo(cResumo)
      Endif
   Catch oErro
      AACBSExibirFalha(oErro, nEtapa, !Empty(aContexto[AACBS_XML]), nHRESULT)
   End
Return NIL
