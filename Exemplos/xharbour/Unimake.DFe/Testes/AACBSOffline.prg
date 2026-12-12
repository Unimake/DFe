* Testes dos PRGs reais com fabrica COM e exibicao substituidas na compilacao.
* Nao usa registro COM, credenciais reais, rede ou arquivos fiscais.
#include "AACBS.ch"
#include "hbclass.ch"

Static aExecucoes := {}
Static aObjetos := {}
Static cUltimoMetodo := ""
Static cCenario := ""
Static cExibido := ""
Static nAssercoes := 0
Static aFalhas := {}

Function Main()
   Local aContexto, oChamada, oConfiguracao, oProtecao, oErro
   Local lProtegido := .F.

   * Erro nao tratado deve falhar o processo; nunca abrir o dialogo modal padrao.
   ErrorBlock({| oFatal | AACBSTesteErroFatal(oFatal)})
   Checkpoint("Inicio do harness")
   * Sem a macro de substituicao, encerra antes de qualquer servico da DLL.
   Try
      oProtecao := CreateObject("AACBS.TESTE.OFFLINE")
      lProtegido := ValType(oProtecao) == "O"
   Catch oErro
      lProtegido := .F.
   End
   If !lProtegido
      OutStd("Teste nao compilado com a fabrica simulada. Execucao bloqueada." + Chr(13) + Chr(10))
      ErrorLevel(2)
      Return NIL
   Endif
   Checkpoint("Fabrica simulada validada")

   aContexto := AACBSNovoContexto()
   Conferir(Len(aContexto) == 14, "Contexto preserva slots anteriores e acrescenta ambiente explicito")
   Conferir(aContexto[AACBS_TIPO] == 1, "Familia inicial permanece debitos")
   Conferir(ValType(aContexto[AACBS_CHAVES]) == "A" .and. Empty(aContexto[AACBS_CHAVES]), "Contexto inicia lista de chaves vazia")
   Conferir(ValType(aContexto[AACBS_VALORES_PARCIAIS]) == "A" .and. Empty(aContexto[AACBS_VALORES_PARCIAIS]), "Contexto inicia lista de valores vazia")
   Conferir(aContexto[AACBS_OPCAO_PAGAMENTO] == "PAGAMENTO_TOTAL", "Contexto inicia pagamento total")
   Conferir(aContexto[AACBS_PA] == "" .and. aContexto[AACBS_VALOR_PARCIAL] == "", "Contexto inicia PA e valor parcial como texto vazio")
   aContexto := ContextoTeste()
   Conferir(aContexto[AACBS_AMBIENTE] == 1, "Padrao historico continua Producao")
   aContexto[AACBS_XML] := "RETORNO-ANTERIOR"
   Conferir(AACBSDefinirAmbiente(aContexto, 2), "Seleciona Producao Restrita explicitamente")
   Conferir(Empty(aContexto[AACBS_TIQUETE]) .and. Empty(aContexto[AACBS_URL]) .and. ;
      Empty(aContexto[AACBS_EXPIRACAO]) .and. Empty(aContexto[AACBS_XML]), "Troca limpa contexto remoto")
   oConfiguracao := AACBSCriarConfiguracao(aContexto, .F.)
   Conferir(oConfiguracao:TipoAmbiente == 2, "Download preserva ambiente sem OAuth")
   Conferir(!AACBSDefinirAmbiente(aContexto, 0) .and. aContexto[AACBS_AMBIENTE] == 2, "Ambiente invalido nao redireciona")
   aContexto := ContextoTeste()
   oConfiguracao := AACBSCriarConfiguracao(aContexto, .T.)
   Conferir(oConfiguracao:TipoAmbiente == 1, "Ambiente Producao Beta")
   Conferir(!oConfiguracao:HasProxy, "Conexao direta explicita")
   Conferir(oConfiguracao:ClientID == aContexto[AACBS_CLIENT_ID], "Client ID preservado")
   Conferir(oConfiguracao:ClientSecret == aContexto[AACBS_CLIENT_SECRET], "Client Secret preservado")

   AACBSDefinirAmbiente(aContexto, 2)
   Reiniciar("")
   AACBSConsultarDebitos(aContexto)
   Conferir(Len(aExecucoes) == 1, "Debitos executa uma vez")
   oChamada := aExecucoes[1]
   Conferir(oChamada[1] == "Unimake.Business.DFe.Servicos.AACBS.ConsultarDebitos", "Servico debitos")
   Conferir(oChamada[2]:Cnpj == "00000001", "Base com zeros preservados")
   Conferir(oChamada[2]:UrlRetorno == "", "Sem webhook inventado")
   Conferir(aContexto[AACBS_TIPO] == 1, "Debitos atualiza familia")
   Conferir(aContexto[AACBS_TIQUETE] == "TIQUETE-SINTETICO", "Abertura preserva tiquete")
   Conferir(Empty(aContexto[AACBS_URL]) .and. Empty(aContexto[AACBS_EXPIRACAO]), "Abertura limpa link anterior")

   Reiniciar("")
   AACBSConsultarCreditos(aContexto)
   Conferir(Len(aExecucoes) == 1, "Creditos executa uma vez")
   Conferir(aExecucoes[1][3]:TipoAmbiente == 2, "Abertura usa Piloto")
   Conferir(aExecucoes[1][1] == "Unimake.Business.DFe.Servicos.AACBS.ConsultarCreditos", "Servico creditos")
   Conferir(aContexto[AACBS_TIPO] == 2, "Creditos atualiza familia")

   Reiniciar("")
   AACBSConsultarSituacao(aContexto)
   Conferir(Len(aExecucoes) == 1, "Situacao sem polling")
   Conferir(aExecucoes[1][3]:TipoAmbiente == 2, "Situacao usa Piloto")
   Conferir(aExecucoes[1][2]:TiqueteSolicitacao == aContexto[AACBS_TIQUETE], "Situacao usa tiquete original")
   Conferir(Empty(aExecucoes[1][2]:Cnpj), "Situacao nao inventa CNPJ no pedido")

   Reiniciar("")
   AACBSConsultarLink(aContexto)
   Conferir(Len(aExecucoes) == 1, "Link executa uma vez")
   Conferir(aExecucoes[1][3]:TipoAmbiente == 2, "Link usa Piloto")
   Conferir(aContexto[AACBS_URL] == UrlTeste(), "Query assinada preservada integralmente")
   Conferir(aContexto[AACBS_EXPIRACAO] == ExpiracaoTeste(), "Expiracao preserva fracao e fuso")

   aContexto[AACBS_CLIENT_ID] := ""
   aContexto[AACBS_CLIENT_SECRET] := ""
   Reiniciar("")
   AACBSBaixarArquivo(aContexto)
   Conferir(Len(aExecucoes) == 1, "Download nao autentica")
   Conferir(aExecucoes[1][3]:TipoAmbiente == 2, "Download usa Piloto")
   oChamada := aExecucoes[1]
   Conferir(oChamada[1] == "Unimake.Business.DFe.Servicos.AACBS.BaixarArquivoRetorno", "Servico download")
   Conferir(Empty(oChamada[3]:ClientID) .and. Empty(oChamada[3]:ClientSecret), "Download sem credenciais")
   Conferir(oChamada[2]:UrlAssinada == UrlTeste(), "Download preserva URL")
   Conferir(oChamada[2]:UrlAssinadaExpiraEmField == ExpiracaoTeste(), "Download copia expiracao")
   Conferir(oChamada[2]:TipoConsulta == 2, "Download preserva familia")
   Conferir(oChamada[2]:Cnpj == "00000001", "Download preserva base")
   Conferir("<apuracao />" $ aContexto[AACBS_XML], "Retorno vazio permanece XML")

   aContexto[AACBS_EXPIRACAO] := ""
   Reiniciar("")
   AACBSBaixarArquivo(aContexto)
   Conferir(Len(aExecucoes) == 1, "Download sem expiracao executa uma vez")
   Conferir(aExecucoes[1][2]:UrlAssinadaExpiraEmField == NIL, "Expiracao opcional nao e inventada")

   aContexto := ContextoTeste()
   Reiniciar("")
   AACBSAutenticar(aContexto)
   Conferir(Len(aExecucoes) == 1, "Autenticar executa uma vez")
   Conferir(Empty(aContexto[AACBS_XML]), "Autenticar nao permite salvar token")
   Conferir(!("SENTINELA" $ cExibido), "Autenticar nao exibe token ou segredo")
   Conferir("Token utilizavel: sim" $ cExibido, "Resumo informa token disponivel")

   Reiniciar("cache")
   AACBSAutenticar(aContexto)
   Conferir("nenhuma chamada HTTP" $ cExibido, "HTTP zero e apresentado como cache")
   Conferir(!("HTTP 0" $ cExibido), "Cache nao inventa status remoto")

   Reiniciar("oauth")
   AACBSAutenticar(aContexto)
   Conferir("invalid_client" $ cExibido, "Codigo OAuth conhecido disponivel")
   Conferir(!("SENTINELA" $ cExibido), "Descricao OAuth nao e exibida")

   Reiniciar("oauth-desconhecido")
   AACBSAutenticar(aContexto)
   Conferir(!("SENTINELA" $ cExibido), "Codigo arbitrario nao e exibido")
   Conferir(AACBSCodigoOAuth("INVALID_CLIENT") == "", "Whitelist OAuth exige codigo exato")

   Reiniciar("falha")
   AACBSConsultarCreditos(aContexto)
   Conferir(Len(aExecucoes) == 1, "Falha nao provoca repeticao")
   Conferir(!("SENTINELA" $ cExibido), "Excecao COM nao vaza mensagem remota")
   Conferir(Empty(aContexto[AACBS_XML]), "Falha nao deixa XML antigo para salvar")

   aContexto[AACBS_URL] := UrlTeste()
   aContexto[AACBS_EXPIRACAO] := ExpiracaoTeste()
   AACBSAtualizarContexto(aContexto, "00000002", 1, "OUTRO-TIQUETE")
   Conferir(Empty(aContexto[AACBS_URL]) .and. Empty(aContexto[AACBS_EXPIRACAO]), "Mudanca de contexto invalida link")
   aContexto[AACBS_TIQUETE] := "ABC"
   aContexto[AACBS_URL] := UrlTeste()
   aContexto[AACBS_EXPIRACAO] := ExpiracaoTeste()
   Set Exact Off
   AACBSAtualizarContexto(aContexto, "00000002", 1, "ABCD")
   Conferir(Empty(aContexto[AACBS_URL]) .and. Empty(aContexto[AACBS_EXPIRACAO]), "Tiquete com prefixo igual tambem invalida link")

   aContexto[AACBS_CNPJ] := "00000001000100"
   Reiniciar("")
   AACBSConsultarCreditos(aContexto)
   Conferir(Empty(aExecucoes), "Base de quatorze digitos rejeitada sem truncar")
   aContexto := ContextoTeste()
   aContexto[AACBS_TIPO] := 7
   Reiniciar("")
   AACBSBaixarArquivo(aContexto)
   Conferir(Empty(aExecucoes), "Familia desconhecida bloqueada sem executar")

   Checkpoint("Ciclo de pagamentos e recolhimentos")
   TestarPagamentosRecolhimentos()

   Checkpoint("Consultas anteriores concluidas; entrada de URL longa")
   TestarEntradaURLLonga()
   Checkpoint("Diagnostico seguro anterior")
   TestarDiagnosticoSeguro()
   Checkpoint("Aberturas DARF")
   TestarAberturasDarf()
   Checkpoint("Validacao de entradas DARF")
   TestarEntradasDarf()
   Checkpoint("Confirmacao DARF")
   TestarConfirmacaoDarf()
   Checkpoint("Diagnostico DARF")
   TestarDiagnosticoDarf()
   Checkpoint("Continuidade DARF")
   TestarContinuidadeDarf()

   OutStd(Chr(13) + Chr(10) + "AACBS offline: " + LTrim(Str(nAssercoes)) + " verificacoes; " + LTrim(Str(Len(aFalhas))) + " falhas." + Chr(13) + Chr(10))
   AEval(aFalhas, {| cFalha | OutStd("FALHOU: " + cFalha + Chr(13) + Chr(10))})
   ErrorLevel(IIf(Empty(aFalhas), 0, 1))
Return NIL

Static Procedure Checkpoint(cTexto)
   OutStd("CHECKPOINT: " + cTexto + Chr(13) + Chr(10))
Return

Function AACBSTesteErroFatal(oErro)
   Local nI, cCodigo := "", cNL := Chr(13) + Chr(10)
   If ValType(oErro) == "O"
      If ValType(oErro:GenCode) == "N"
         cCodigo += " GenCode=" + LTrim(Str(oErro:GenCode, 20, 0))
      Endif
      If ValType(oErro:SubCode) == "N"
         cCodigo += " SubCode=" + LTrim(Str(oErro:SubCode, 20, 0))
      Endif
   Endif
   OutStd("ERRO FATAL NO HARNESS OFFLINE:" + cCodigo + cNL)
   For nI := 1 To 12
      If Empty(ProcName(nI))
         Exit
      Endif
      OutStd("PILHA: " + ProcName(nI) + ":" + LTrim(Str(ProcLine(nI))) + cNL)
   Next
   ErrorLevel(3)
   Quit
Return .F.

Static Procedure TestarAberturasDarf()
   Local lAdquirente, cOpcao, aContexto, oXml, cOperacao, nFamilia
   For Each lAdquirente In { .T., .F. }
      cOperacao := OperacaoDarf(lAdquirente)
      nFamilia := IIf(lAdquirente, 5, 6)
      For Each cOpcao In { "PAGAMENTO_TOTAL", "PAGAMENTO_PARCIAL" }
         aContexto := ContextoDarf(cOpcao)
         If cOpcao == "PAGAMENTO_TOTAL"
            * Residuos de outra escolha nao podem chegar ao modelo em pagamento total.
            aContexto[AACBS_VALORES_PARCIAIS] := { "RESIDUO-INVALIDO", 12.34 }
            aContexto[AACBS_VALOR_PARCIAL] := "RESIDUO-INVALIDO"
         Endif
         Reiniciar("")
         ExecutarDarfTeste(aContexto, lAdquirente)
         Conferir(Len(aExecucoes) == 1, cOperacao + " abre uma vez, sem acompanhar ou baixar")
         If Len(aExecucoes) == 1
            Conferir(aExecucoes[1][1] == "Unimake.Business.DFe.Servicos.AACBS." + cOperacao, "ProgId do servico " + cOperacao)
            oXml := aExecucoes[1][2]
            Conferir(oXml:Versao == "1.00", cOperacao + " usa versao 1.00")
            Conferir(oXml:Cnpj == "00000001", cOperacao + " preserva base textual com zeros")
            Conferir(oXml:UrlRetorno == "", cOperacao + " nao inventa webhook")
            Conferir(oXml:OpcaoPagamento == cOpcao, cOperacao + " envia opcao global exata")
            If lAdquirente
               Conferir(Len(oXml:ChaveDFE) == 2, "RAD envia todas as chaves")
               If Len(oXml:ChaveDFE) == 2
                  Conferir(oXml:ChaveDFE[1] == ChaveTeste(2) .and. oXml:ChaveDFE[2] == ChaveTeste(1), "RAD preserva ordem das chaves")
               Endif
               If cOpcao == "PAGAMENTO_PARCIAL"
                  Conferir(Len(oXml:ValorDarfParcial) == 2, "RAD envia um valor por chave")
                  If Len(oXml:ValorDarfParcial) == 2
                     Conferir(oXml:ValorDarfParcial[1] == "0", "RAD preserva zero textual")
                     Conferir(oXml:ValorDarfParcial[2] == "9999999999999999.99", "RAD preserva precisao decimal maxima sem conversao")
                  Endif
               Else
                  Conferir(Empty(oXml:ValorDarfParcial), "RAD total ignora lista parcial residual")
               Endif
            Else
               Conferir(oXml:Pa == "02/2028", "PCONT preserva PA como MM/AAAA")
               If cOpcao == "PAGAMENTO_PARCIAL"
                  Conferir(oXml:ValorDarfParcialField == "0", "PCONT preserva zero textual pelo Field COM")
               Else
                  Conferir(oXml:ValorDarfParcialField == NIL, "PCONT total omite valor parcial residual")
               Endif
            Endif
         Endif
         Conferir(aContexto[AACBS_TIPO] == nFamilia, cOperacao + " associa recibo a familia correta")
         Conferir(aContexto[AACBS_TIQUETE] == "TIQUETE-SINTETICO", cOperacao + " preserva recibo assincrono")
         Conferir(Empty(aContexto[AACBS_URL]) .and. Empty(aContexto[AACBS_EXPIRACAO]), cOperacao + " invalida link de solicitacao anterior")
         Conferir("<ret" + cOperacao + ">" $ aContexto[AACBS_XML], cOperacao + " preserva XML de recibo")
         Conferir(!("<darf>" $ aContexto[AACBS_XML]), cOperacao + " nao apresenta recibo como guia pronta")
      Next

      aContexto := ContextoDarf("PAGAMENTO_PARCIAL")
      aContexto[AACBS_VALOR_PARCIAL] := "9999999999999999.99"
      Reiniciar("")
      ExecutarDarfTeste(aContexto, lAdquirente)
      If !lAdquirente .and. Len(aExecucoes) == 1
         Conferir(aExecucoes[1][2]:ValorDarfParcialField == "9999999999999999.99", "PCONT preserva valor maximo em string sem Currency/float")
      Endif

      aContexto := ContextoDarf("PAGAMENTO_TOTAL")
      Reiniciar("erro-darf")
      ExecutarDarfTeste(aContexto, lAdquirente)
      Conferir(Len(aExecucoes) == 1, cOperacao + " nao repete erro de negocio")
      Conferir("DADOS_DE_ENTRADA_INVALIDOS" $ aContexto[AACBS_XML], cOperacao + " preserva erro fiscal estruturado no XML")
      Conferir(Empty(aContexto[AACBS_TIQUETE]), cOperacao + " nao reutiliza tiquete quando abertura retorna erro")
      Conferir(Empty(aContexto[AACBS_URL]) .and. Empty(aContexto[AACBS_EXPIRACAO]), cOperacao + " nao reutiliza link apos erro")
   Next
Return

Static Procedure TestarEntradasDarf()
   Local lAdquirente, cValor, cOpcao, aContexto, nI
   Local aValoresInvalidos := { "", "1,25", "1e2", "-1", "+1", " 1", "1 ", ".5", "1.", ;
      "1.001", "10000000000000000", "1..2", "0x10", Chr(163) + "1", 1, NIL, .F. }
   For Each lAdquirente In { .T., .F. }
      For Each cValor In aValoresInvalidos
         aContexto := ContextoDarf("PAGAMENTO_PARCIAL")
         aContexto[AACBS_VALORES_PARCIAIS] := { "0", cValor }
         aContexto[AACBS_VALOR_PARCIAL] := cValor
         ConferirDarfInvalido(aContexto, lAdquirente, "Valor parcial invalido bloqueado antes do COM")
      Next
      For Each cOpcao In { "", "pagamento_total", "PAGAMENTO_TOTAL ", "TOTAL", 1, NIL }
         aContexto := ContextoDarf("PAGAMENTO_TOTAL")
         aContexto[AACBS_OPCAO_PAGAMENTO] := cOpcao
         ConferirDarfInvalido(aContexto, lAdquirente, "Opcao de pagamento invalida bloqueada antes do COM")
      Next
      aContexto := ContextoDarf("PAGAMENTO_TOTAL")
      aContexto[AACBS_CNPJ] := "00000001000100"
      ConferirDarfInvalido(aContexto, lAdquirente, "DARF rejeita CNPJ completo sem truncar")
   Next

   For Each cValor In { "0", "0.00", "1.2", "9999999999999999.99", "00009999999999999999.99" }
      For Each lAdquirente In { .T., .F. }
         aContexto := ContextoDarf("PAGAMENTO_PARCIAL")
         aContexto[AACBS_VALORES_PARCIAIS] := { cValor, cValor }
         aContexto[AACBS_VALOR_PARCIAL] := cValor
         Reiniciar("")
         ExecutarDarfTeste(aContexto, lAdquirente)
         Conferir(Len(aExecucoes) == 1, "Valor decimal ASCII valido aceito: " + cValor)
      Next
   Next

   For Each cValor In { NIL, "NAO-E-ARRAY", {}, { ChaveTeste(1), NIL }, { ChaveTeste(1), 123 } }
      aContexto := ContextoDarf("PAGAMENTO_TOTAL")
      aContexto[AACBS_CHAVES] := cValor
      ConferirDarfInvalido(aContexto, .T., "RAD rejeita tipo/lista de chaves invalida")
   Next
   For Each cValor In { { Replicate("0", 43) }, { Replicate("0", 45) }, { ChaveTeste(1), ChaveTeste(1) } }
      aContexto := ContextoDarf("PAGAMENTO_TOTAL")
      aContexto[AACBS_CHAVES] := cValor
      ConferirDarfInvalido(aContexto, .T., "RAD rejeita tamanho ou duplicidade exata de chave")
   Next
   For Each cValor In { NIL, "NAO-E-ARRAY", {}, { "0" }, { "0", "1", "2" } }
      aContexto := ContextoDarf("PAGAMENTO_PARCIAL")
      aContexto[AACBS_VALORES_PARCIAIS] := cValor
      ConferirDarfInvalido(aContexto, .T., "RAD rejeita tipo/cardinalidade dos valores parciais")
   Next
   aContexto := ContextoDarf("PAGAMENTO_TOTAL")
   aContexto[AACBS_CHAVES] := {}
   For nI := 1 To 100
      AAdd(aContexto[AACBS_CHAVES], ChaveTeste(nI))
   Next
   ConferirDarfInvalido(aContexto, .T., "RAD rejeita mais de 99 chaves")

   ASize(aContexto[AACBS_CHAVES], 99)
   Reiniciar("")
   Checkpoint("RAD lote de 99 chaves, antes da confirmacao paginada")
   ExecutarDarfTeste(aContexto, .T.)
   Checkpoint("RAD lote de 99 chaves, apos a confirmacao paginada")
   Conferir(Len(aExecucoes) == 1, "RAD aceita limite de 99 chaves")
   If Len(aExecucoes) == 1
      Conferir(Len(aExecucoes[1][2]:ChaveDFE) == 99, "RAD envia as 99 chaves na ordem de inclusao")
   Endif
   aContexto := ContextoDarf("PAGAMENTO_PARCIAL")
   aContexto[AACBS_CHAVES] := { ChaveTeste(1) }
   aContexto[AACBS_VALORES_PARCIAIS] := { "0" }
   Reiniciar("")
   ExecutarDarfTeste(aContexto, .T.)
   Conferir(Len(aExecucoes) == 1, "RAD aceita minimo de uma chave com valor zero")
   For Each cValor In { "", "1/2028", "01/028", "00/2028", "13/2028", "01-2028", "01/202A", " 01/2028", 12028, NIL }
      aContexto := ContextoDarf("PAGAMENTO_TOTAL")
      aContexto[AACBS_PA] := cValor
      ConferirDarfInvalido(aContexto, .F., "PCONT rejeita PA invalido antes do COM")
   Next
Return

Static Procedure TestarConfirmacaoDarf()
   Local lAdquirente, cTeclas, aContexto, nI
   For Each lAdquirente In { .T., .F. }
      For Each cTeclas In { Chr(13), "N" + Chr(13), Chr(27) }
         aContexto := ContextoDarf("PAGAMENTO_TOTAL")
         Reiniciar("")
         ExecutarDarfTeste(aContexto, lAdquirente, cTeclas)
         ConferirCancelamentoDarf(aContexto, OperacaoDarf(lAdquirente))
      Next

      aContexto := ContextoDarf("PAGAMENTO_TOTAL")
      Reiniciar("")
      ExecutarDarfTeste(aContexto, lAdquirente, "s")
      Conferir(Len(aExecucoes) == 1, OperacaoDarf(lAdquirente) + " aceita s minusculo como confirmacao afirmativa")
      Conferir(aContexto[AACBS_TIQUETE] == "TIQUETE-SINTETICO", "Confirmacao minuscula preserva o recibo da nova abertura")
   Next

   aContexto := ContextoDarf("PAGAMENTO_TOTAL")
   aContexto[AACBS_CHAVES] := {}
   For nI := 1 To 6
      AAdd(aContexto[AACBS_CHAVES], ChaveTeste(nI))
   Next
   Reiniciar("")
   * A primeira pausa ocorre apos a quinta chave, antes da confirmacao final.
   ExecutarDarfTeste(aContexto, .T., Chr(27))
   ConferirCancelamentoDarf(aContexto, "RAD durante revisao paginada")
Return

Static Procedure ConferirCancelamentoDarf(aContexto, cDescricao)
   Conferir(Empty(aExecucoes) .and. Empty(aObjetos), cDescricao + " cancela sem criar COM")
   Conferir(aContexto[AACBS_XML] == "XML-ANTERIOR", cDescricao + " preserva XML anterior ao cancelar")
   Conferir(aContexto[AACBS_TIQUETE] == "TIQUETE-ANTERIOR", cDescricao + " preserva tiquete anterior ao cancelar")
   Conferir(aContexto[AACBS_TIPO] == 2, cDescricao + " preserva familia anterior ao cancelar")
   Conferir(aContexto[AACBS_URL] == UrlTeste(), cDescricao + " preserva URL anterior integral ao cancelar")
   Conferir(aContexto[AACBS_EXPIRACAO] == ExpiracaoTeste(), cDescricao + " preserva expiracao anterior ao cancelar")
Return

Static Procedure TestarDiagnosticoDarf()
   Local lAdquirente, cCenarioTeste, aContexto
   For Each lAdquirente In { .T., .F. }
      For Each cCenarioTeste In { "falha", "falha-com", "falha-retorno", "falha-apresentacao" }
         aContexto := ContextoDarf("PAGAMENTO_TOTAL")
         Reiniciar(cCenarioTeste)
         ExecutarDarfTeste(aContexto, lAdquirente)
         Conferir(Len(aExecucoes) == 1, OperacaoDarf(lAdquirente) + " falha sem retry: " + cCenarioTeste)
         Conferir(!("SENTINELA" $ cExibido), "DARF sanitiza diagnostico: " + cCenarioTeste)
         If cCenarioTeste == "falha-com"
            Conferir("HRESULT=-2147352571" $ cExibido, "DARF preserva HRESULT retornado pelo Invoke")
         Endif
         If cCenarioTeste == "falha-retorno" .or. cCenarioTeste == "falha-apresentacao"
            Conferir(!Empty(aContexto[AACBS_XML]), "DARF preserva XML apos falha local de retorno")
         Else
            Conferir(Empty(aContexto[AACBS_XML]), "DARF nao salva XML antigo apos falha no Executar")
            Conferir(Empty(aContexto[AACBS_TIQUETE]), "DARF nao associa tiquete antigo a abertura que falhou")
         Endif
      Next
   Next
   For Each cCenarioTeste In { "falha-add-chave", "falha-add-valor" }
      aContexto := ContextoDarf("PAGAMENTO_PARCIAL")
      Reiniciar(cCenarioTeste)
      ExecutarDarfTeste(aContexto, .T.)
      Conferir(Empty(aExecucoes), "RAD nao executa apos HRESULT de metodo de lista: " + cCenarioTeste)
      Conferir("HRESULT=-2147352571" $ cExibido, "RAD preserva HRESULT do Add via Invoke: " + cCenarioTeste)
      Conferir("Criacao/preenchimento" $ cExibido, "Falha do Add e atribuida ao preenchimento do modelo")
      Conferir(Empty(aContexto[AACBS_XML]), "Falha do Add nao reapresenta XML anterior")
   Next
Return

Static Procedure TestarContinuidadeDarf()
   Local aContexto := ContextoTeste(), nFamilia, cTiquete
   For Each nFamilia In { 1, 2, 5, 6 }
      cTiquete := "TIQUETE-FAMILIA-" + LTrim(Str(nFamilia))
      aContexto[AACBS_URL] := UrlTeste()
      aContexto[AACBS_EXPIRACAO] := ExpiracaoTeste()
      aContexto[AACBS_XML] := "XML-DA-OUTRA-FAMILIA"
      AACBSAtualizarContexto(aContexto, "00000001", nFamilia, cTiquete)
      Conferir(Empty(aContexto[AACBS_URL]) .and. Empty(aContexto[AACBS_EXPIRACAO]) .and. Empty(aContexto[AACBS_XML]), "Troca de familia/tiquete invalida arquivo e link anteriores")
      Reiniciar("")
      AACBSBaixarArquivo(aContexto)
      Conferir(Empty(aExecucoes), "Nao baixa arquivo da outra familia antes de obter novo link")
      aContexto[AACBS_CLIENT_ID] := "CLIENTE-SINTETICO"
      aContexto[AACBS_CLIENT_SECRET] := "SENTINELA-SEGREDO"
      Reiniciar("")
      AACBSConsultarSituacao(aContexto)
      Conferir(Len(aExecucoes) == 1, "Situacao por familia e uma etapa separada")
      If Len(aExecucoes) == 1
         Conferir(aContexto[AACBS_TIPO] == nFamilia .and. aExecucoes[1][2]:TiqueteSolicitacao == cTiquete, "Situacao preserva familia local e envia o tiquete correspondente")
         Conferir(aExecucoes[1][2]:TipoConsulta == NIL .and. Empty(aExecucoes[1][2]:Cnpj), "Situacao nao inventa familia/base no contrato por tiquete")
      Endif
      Reiniciar("")
      AACBSConsultarLink(aContexto)
      Conferir(Len(aExecucoes) == 1, "Link por familia nao encadeia download")
      If Len(aExecucoes) == 1
         Conferir(aContexto[AACBS_TIPO] == nFamilia .and. aExecucoes[1][2]:TiqueteSolicitacao == cTiquete, "Link preserva familia local e envia o tiquete correspondente")
         Conferir(aExecucoes[1][2]:TipoConsulta == NIL .and. Empty(aExecucoes[1][2]:Cnpj), "Link nao inventa familia/base no contrato por tiquete")
      Endif
      Conferir(Len(aContexto[AACBS_URL]) > 255 .and. aContexto[AACBS_URL] == UrlTeste(), "Link preserva URL assinada maior que 255 caracteres")
      Conferir(aContexto[AACBS_EXPIRACAO] == ExpiracaoTeste(), "Link preserva fracao e fuso da expiracao em todas familias")
      aContexto[AACBS_CLIENT_ID] := ""
      aContexto[AACBS_CLIENT_SECRET] := ""
      Reiniciar("")
      AACBSBaixarArquivo(aContexto)
      Conferir(Len(aExecucoes) == 1, "Download por familia executa sem autenticar")
      If Len(aExecucoes) == 1
         Conferir(aExecucoes[1][2]:TipoConsulta == nFamilia .and. aExecucoes[1][2]:TiqueteSolicitacao == cTiquete, "Download nao cruza familia e tiquete")
         Conferir(aExecucoes[1][2]:UrlAssinada == UrlTeste(), "Download preserva URL completa em todas familias")
         Conferir(aExecucoes[1][2]:UrlAssinadaExpiraEmField == ExpiracaoTeste(), "Download preserva expiracao original em todas familias")
         Conferir(Empty(aExecucoes[1][3]:ClientID) .and. Empty(aExecucoes[1][3]:ClientSecret), "Download de DARF nao envia credenciais ao storage")
      Endif
      If nFamilia == 5 .or. nFamilia == 6
         Conferir("retArquivo" + StrTran(OperacaoDarf(nFamilia == 5), "Gerar", "") $ aContexto[AACBS_XML], "Download preserva XML da familia DARF correspondente")
      Endif
   Next
Return

Static Procedure ConferirDarfInvalido(aContexto, lAdquirente, cDescricao)
   Reiniciar("")
   ExecutarDarfTeste(aContexto, lAdquirente)
   Conferir(Empty(aExecucoes) .and. Empty(aObjetos), cDescricao)
Return

Static Procedure ExecutarDarfTeste(aContexto, lAdquirente, cTeclas)
   If ValType(cTeclas) != "C"
      cTeclas := "S"
      If lAdquirente
         If ValType(aContexto[AACBS_CHAVES]) == "A"
            * A confirmacao mostra cinco chaves por pagina antes do S final.
            cTeclas := Replicate(Chr(13), Int((Max(1, Len(aContexto[AACBS_CHAVES])) - 1) / 5)) + "S"
         Endif
      Endif
   Endif
   Keyboard(cTeclas)
   If lAdquirente
      AACBSGerarDarfAdquirente(aContexto)
   Else
      AACBSGerarDarfContribuinte(aContexto)
   Endif
   Keyboard("")
Return

Static Function ContextoDarf(cOpcao)
   Local aContexto := ContextoTeste()
   aContexto[AACBS_CHAVES] := { ChaveTeste(2), ChaveTeste(1) }
   aContexto[AACBS_VALORES_PARCIAIS] := { "0", "9999999999999999.99" }
   aContexto[AACBS_OPCAO_PAGAMENTO] := cOpcao
   aContexto[AACBS_PA] := "02/2028"
   aContexto[AACBS_VALOR_PARCIAL] := "0"
Return aContexto

Static Function ChaveTeste(nIndice)
Return PadL(LTrim(Str(nIndice)), 44, "0")

Static Function OperacaoDarf(lAdquirente)
Return IIf(lAdquirente, "GerarDarfAdquirente", "GerarDarfContribuinte")

Static Procedure TestarDiagnosticoSeguro()
   Local aCaso, aContexto
   Local aCasos := { ;
      { "falha-config", "Criacao/configuracao", 0 }, ;
      { "falha-modelo", "Criacao/preenchimento", 0 }, ;
      { "falha-servico", "Criacao do objeto COM do servico", 0 }, ;
      { "falha", "Executar da DLL", 1 }, ;
      { "falha-com", "Executar da DLL", 1 }, ;
      { "falha-retorno", "Leitura local do retorno", 1 }, ;
      { "falha-apresentacao", "Apresentacao local do retorno", 1 } }
   For Each aCaso In aCasos
      aContexto := ContextoTeste()
      Reiniciar(aCaso[1])
      AACBSConsultarDebitos(aContexto)
      Conferir(aCaso[2] $ cExibido, "Diagnostico informa etapa: " + aCaso[1])
      Conferir(Len(aExecucoes) == aCaso[3], "Diagnostico nao repete chamada: " + aCaso[1])
      Conferir(!("SENTINELA" $ cExibido), "Diagnostico nao expoe descricao/operacao/argumentos: " + aCaso[1])
      If aCaso[1] == "falha-retorno" .or. aCaso[1] == "falha-apresentacao"
         Conferir(!Empty(aContexto[AACBS_XML]), "Falha local preserva XML apos Executar: " + aCaso[1])
         Conferir("XML fiscal preservado" $ cExibido, "Diagnostico orienta recuperar retorno: " + aCaso[1])
      Else
         Conferir(Empty(aContexto[AACBS_XML]), "Falha anterior ao retorno nao preserva XML antigo: " + aCaso[1])
      Endif
   Next
   Conferir("SubCode=" $ cExibido, "Erro local apresenta codigo numerico")

   Reiniciar("")
   AACBSExibirFalha(ErroSintetico(), 4, .F., -2147352571)
   Conferir("GenCode=11" $ cExibido, "GenCode numerico preservado")
   Conferir("SubCode=1006" $ cExibido, "SubCode local preservado")
   Conferir("HRESULT=-2147352571" $ cExibido, "HRESULT negativo preservado integralmente")
   Conferir("OsCode=5" $ cExibido, "OsCode numerico preservado")
   Conferir(!("SENTINELA" $ cExibido), "Diagnostico ignora campos arbitrarios do erro")

   Reiniciar("")
   AACBSExibirFalha("SENTINELA-ERRO-SEM-OBJETO", 99, .F.)
   Conferir("Nao informada" $ cExibido, "Etapa desconhecida usa mensagem fixa")
   Conferir(!("SENTINELA" $ cExibido), "Break textual tambem e sanitizado")

   aContexto := ContextoTeste()
   Reiniciar("falha-retorno")
   AACBSAutenticar(aContexto)
   Conferir(Empty(aContexto[AACBS_XML]), "Falha na leitura de autenticacao nunca preserva XML com token")
   Conferir(!("SENTINELA" $ cExibido), "Falha na autenticacao nao expoe token")
Return

Static Function ErroSintetico()
   Local oErro := ErrorNew()
   oErro:GenCode := 11
   oErro:SubCode := 1006
   oErro:OsCode := 5
   oErro:Description := "SENTINELA-DESCRICAO-REMOTA"
   oErro:Operation := "SENTINELA-OPERACAO-REMOTA"
   oErro:Args := { "SENTINELA-SEGREDO", "SENTINELA-TOKEN" }
Return oErro

Static Procedure TestarEntradaURLLonga()
   Local cUrl := "https://storage.example.test/a%2Fb?signature=" + ;
      Replicate("Ab9%2F%2B%20", 45) + "&z=%2B&z=%20&raw=+&tail=%3D"
   Local cLida, aContexto := ContextoTeste()

   Reiniciar("")
   Conferir(Len(cUrl) > 255, "Regressao usa URL maior que o limite do ACCEPT")
   * O mesmo leitor da tela recebe teclas reais enfileiradas; Inkey nao e simulado.
   Keyboard(cUrl + Chr(13))
   cLida := AACBSLerUrlAssinada()
   Conferir(ValType(cLida) == "C", "Entrada longa retorna texto")
   If ValType(cLida) == "C"
      Conferir(cLida == cUrl, "Leitor preserva integralmente URL longa, escapes e parametros repetidos")
      Conferir(Empty(aExecucoes), "Leitura da URL nao executa servicos")
      aContexto[AACBS_URL] := cLida
      AACBSBaixarArquivo(aContexto)
      Conferir(Len(aExecucoes) == 1, "Retomada com URL longa executa um unico download")
      If Len(aExecucoes) == 1
         Conferir(aExecucoes[1][2]:UrlAssinada == cUrl, "Download recebe a URL longa sem truncar ou recodificar")
      Endif
   Endif

   Keyboard(cUrl + "X" + Chr(8) + Chr(13))
   cLida := AACBSLerUrlAssinada()
   Conferir(cLida == cUrl, "Backspace depois de 255 caracteres preserva o restante da URL")

   Keyboard(Chr(13))
   cLida := AACBSLerUrlAssinada()
   Conferir(cLida == "", "Enter sem texto permite limpar o link")

   Keyboard(Chr(27))
   cLida := AACBSLerUrlAssinada()
   Conferir(ValType(cLida) == "U", "Esc cancela a entrada sem produzir URL parcial")
Return

Static Procedure TestarPagamentosRecolhimentos()
   Local aContexto, nFamilia, cFamilia, cOperacao, cTiquete, cNi, aChamada, cXml
   Local cBase := "00000001", bAbrir
   For nFamilia := 3 To 4
      cFamilia := IIf(nFamilia == 3, "Pagamentos", "Recolhimentos")
      cOperacao := "Consultar" + cFamilia
      cTiquete := "TIQUETE-" + cOperacao
      bAbrir := IIf(nFamilia == 3, {| a | AACBSConsultarPagamentos(a) }, {| a | AACBSConsultarRecolhimentos(a) })
      For Each cNi In {cBase, cBase + "000100"}
         aContexto := ContextoTeste()
         Reiniciar("")
         Eval(bAbrir, aContexto)
         Conferir(Len(aExecucoes) == 1 .and. Len(aObjetos) == 3, cOperacao + " cria apenas configuracao, modelo e servico e executa uma vez")
         If Len(aExecucoes) != 1
            Loop
         Endif
         aChamada := aExecucoes[1]
         Conferir(aChamada[1] == "Unimake.Business.DFe.Servicos.AACBS." + cOperacao, "Abertura usa ProgID correto")
         Conferir(aChamada[2]:Versao == "1.00" .and. aChamada[2]:UrlRetorno == "", "Abertura envia versao e omite webhook")
         Conferir(aChamada[2]:Cnpj == cBase, "Abertura envia base8 como texto com zeros")
         Conferir(aChamada[3]:ClientID == aContexto[AACBS_CLIENT_ID] .and. aChamada[3]:ClientSecret == aContexto[AACBS_CLIENT_SECRET], "Abertura recebe credenciais para a DLL")
         Conferir(aContexto[AACBS_TIPO] == nFamilia .and. aContexto[AACBS_CNPJ] == cBase, "Abertura associa familia e base ao recibo")
         Conferir(aContexto[AACBS_TIQUETE] == cTiquete, "Abertura substitui tiquete anterior pelo novo")
         Conferir(Empty(aContexto[AACBS_URL]) .and. Empty(aContexto[AACBS_EXPIRACAO]), "Abertura limpa link e expiracao anteriores")
         Conferir(("<ret" + cOperacao + ">") $ aContexto[AACBS_XML], "Abertura preserva XML do recibo da familia")

         Reiniciar("")
         AACBSBaixarArquivo(aContexto)
         Conferir(Empty(aObjetos), "Download sem link da nova abertura bloqueado")

         Reiniciar("concluida")
         AACBSConsultarSituacao(aContexto)
         Conferir(Len(aExecucoes) == 1, "Situacao e uma chamada manual")
         If Len(aExecucoes) == 1
            Conferir(aExecucoes[1][2]:TiqueteSolicitacao == cTiquete, "Situacao consulta novo tiquete")
         Endif
         Conferir("<situacao>CONCLUIDA</situacao>" $ aContexto[AACBS_XML], "Situacao preserva XML concluido")

         Reiniciar("")
         AACBSConsultarLink(aContexto)
         Conferir(Len(aExecucoes) == 1, "Link nao encadeia download")
         If Len(aExecucoes) == 1
            Conferir(aExecucoes[1][2]:TiqueteSolicitacao == cTiquete, "Link consulta novo tiquete")
         Endif
         Conferir(aContexto[AACBS_URL] == UrlTeste() .and. aContexto[AACBS_EXPIRACAO] == ExpiracaoTeste(), "Link preserva URL e expiracao completas")

         Reiniciar(cNi)
         AACBSBaixarArquivo(aContexto)
         Conferir(Len(aExecucoes) == 1 .and. Len(aObjetos) == 3, "Download executa uma vez sem autenticacao separada")
         If Len(aExecucoes) == 1
            aChamada := aExecucoes[1]
            Conferir(aChamada[2]:Cnpj == cBase .and. aChamada[2]:TipoConsulta == nFamilia .and. aChamada[2]:TiqueteSolicitacao == cTiquete, "Download preserva base8, familia e tiquete da abertura")
            Conferir(aChamada[2]:UrlAssinada == UrlTeste() .and. aChamada[2]:UrlAssinadaExpiraEmField == ExpiracaoTeste(), "Download preserva URL e expiracao da consulta")
            Conferir(Empty(aChamada[3]:ClientID) .and. Empty(aChamada[3]:ClientSecret), "Download omite credenciais mesmo preenchidas no contexto")
         Endif
         cXml := ArquivoConsulta("retArquivo" + cFamilia, cTiquete, cNi)
         Conferir(aContexto[AACBS_XML] == cXml .and. cXml $ cExibido, "Download preserva XML integral com NI de 8/14 digitos e zeros")
         Conferir(aContexto[AACBS_CNPJ] == cBase, "NI do arquivo nao modifica o CNPJ base textual")
      Next

      aContexto := ContextoTeste()
      Reiniciar("falha")
      Eval(bAbrir, aContexto)
      Conferir(Len(aExecucoes) == 1, "Abertura com falha nao repete nem executa outra etapa")
      Conferir(Empty(aContexto[AACBS_TIQUETE]) .and. Empty(aContexto[AACBS_URL]) .and. Empty(aContexto[AACBS_EXPIRACAO]) .and. Empty(aContexto[AACBS_XML]), "Falha nao reaproveita contexto ou XML anterior")
      Conferir(!(aContexto[AACBS_CLIENT_SECRET] $ cExibido) .and. !("SENTINELA-DESCRICAO" $ cExibido), "Diagnostico omite segredo e descricao bruta")

      aContexto := ContextoTeste()
      aContexto[AACBS_CNPJ] := cBase + "000100"
      Reiniciar("")
      Eval(bAbrir, aContexto)
      Conferir(Empty(aObjetos) .and. Empty(aExecucoes), "Abertura rejeita CNPJ de 14 digitos sem converter")
   Next
Return

Static Function ArquivoConsulta(cRaiz, cTiquete, cNi)
Return '<retBaixarArquivoRetorno xmlns="http://www.unimake.com.br/dfe/aacbs" versao="1.00">' + ;
   '<' + cRaiz + ' versao="1.00"><tiqueteSolicitacao>' + cTiquete + '</tiqueteSolicitacao>' + ;
   '<ni>' + cNi + '</ni><niConsumidor>00000001000100</niConsumidor>' + ;
   '<geradoEm>2099-12-01T10:11:12.123456789-03:00</geradoEm><apuracao /></' + cRaiz + '></retBaixarArquivoRetorno>'

Static Function ContextoTeste()
   Local aContexto := AACBSNovoContexto()
   aContexto[AACBS_CLIENT_ID] := "CLIENTE-SINTETICO"
   aContexto[AACBS_CLIENT_SECRET] := "SENTINELA-SEGREDO"
   aContexto[AACBS_CNPJ] := "00000001"
   aContexto[AACBS_TIPO] := 2
   aContexto[AACBS_TIQUETE] := "TIQUETE-ANTERIOR"
   aContexto[AACBS_URL] := UrlTeste()
   aContexto[AACBS_EXPIRACAO] := ExpiracaoTeste()
   aContexto[AACBS_XML] := "XML-ANTERIOR"
Return aContexto

Static Procedure Reiniciar(cNovoCenario)
   aExecucoes := {}
   aObjetos := {}
   cUltimoMetodo := ""
   cExibido := ""
   cCenario := cNovoCenario
   Keyboard("")
Return

Static Procedure Conferir(lCondicao, cDescricao)
   nAssercoes++
   If !lCondicao
      AAdd(aFalhas, cDescricao)
   Endif
Return

Static Function UrlTeste()
Return "https://storage.example.test/a%2Fb?signature=" + ;
   Replicate("Ab9%2F%2B%20", 45) + "&z=%2B&z=%20&raw=+&tail=%3D"

Static Function ExpiracaoTeste()
Return "2099-12-01T10:11:12.123456789-03:00"

* Estas duas funcoes substituem chamadas por macros apenas no projeto de teste.
Function AACBSTesteObjeto(cProgId)
   If cProgId == "AACBS.TESTE.OFFLINE"
      Return AACBSObjetoFake():New(cProgId)
   Endif
   If Left(cProgId, Len("Unimake.Business.DFe.")) != "Unimake.Business.DFe."
      Break("Objeto externo nao permitido no teste offline")
   Endif
   AAdd(aObjetos, cProgId)
   If (cCenario == "falha-config" .and. cProgId == "Unimake.Business.DFe.Servicos.Configuracao") .or. ;
      (cCenario == "falha-modelo" .and. ".Xml.AACBS." $ cProgId) .or. ;
      (cCenario == "falha-servico" .and. ".Servicos.AACBS." $ cProgId)
      Break(ErroSintetico())
   Endif
Return AACBSObjetoFake():New(cProgId)

Function AACBSTesteMemoEdit(cTexto)
   cExibido += cTexto
Return cTexto

Function AACBSTesteOleError()
   If (cCenario == "falha-add-chave" .and. cUltimoMetodo == "AddChaveDFE") .or. ;
      (cCenario == "falha-add-valor" .and. cUltimoMetodo == "AddValorDarfParcial")
      Return -2147352571
   Endif
Return IIf(cCenario == "falha-com" .and. cUltimoMetodo == "Executar", -2147352571, 0)

Class AACBSObjetoFake
   Data ProgId
   Data TipoDFe
   Data TipoAmbiente
   Data HasProxy
   Data ClientID Init ""
   Data ClientSecret Init ""
   Data Versao
   Data Cnpj Init ""
   Data Pa
   Data OpcaoPagamento
   Data ChaveDFE
   Data ValorDarfParcial
   Data ValorDarfParcialField
   Data TipoConsulta
   Data TiqueteSolicitacao Init ""
   Data TEASegundos Init 0
   Data CodigoErro Init ""
   Data MensagemErro Init ""
   Data UrlRetorno
   Data UrlAssinada
   Data UrlAssinadaExpiraEmField
   Data HttpStatusCode Init 200
   Data RetornoWSString Init ""
   Data Result
   Data Error Init ""
   Data ErrorDescription Init "SENTINELA-DESCRICAO"
   Data ErrorUri Init "https://example.test/SENTINELA-URI"
   Data AccessToken Init "SENTINELA-TOKEN"
   Data TokenType Init "Bearer"
   Method New(cProgId) Constructor
   Method Executar(oEnvio, oConfiguracao)
   Method Invoke(cMetodo, oEnvio, oConfiguracao)
EndClass

Method New(cProgId) Class AACBSObjetoFake
   ::ProgId := cProgId
   ::ChaveDFE := {}
   ::ValorDarfParcial := {}
Return Self

Method Invoke(cMetodo, oEnvio, oConfiguracao) Class AACBSObjetoFake
   cUltimoMetodo := cMetodo
   If cMetodo == "AddChaveDFE" .or. cMetodo == "AddValorDarfParcial"
      Conferir(".Xml.AACBS.GerarDarfAdquirente" $ ::ProgId, "Listas COM pertencem ao modelo RAD")
      Conferir(ValType(oEnvio) == "C", "Metodo de lista COM recebe texto sem conversao numerica")
      If cMetodo == "AddChaveDFE"
         AAdd(::ChaveDFE, oEnvio)
      Else
         AAdd(::ValorDarfParcial, oEnvio)
      Endif
      Return NIL
   Endif
   Conferir(cMetodo == "Executar", "Despacho COM usa somente o metodo Executar")
   If cCenario == "falha-com"
      AAdd(aExecucoes, {::ProgId, oEnvio, oConfiguracao})
      Return NIL // Como Invoke real: falha informada por OleError, sem excecao.
   Endif
Return ::Executar(oEnvio, oConfiguracao)

Method Executar(oEnvio, oConfiguracao) Class AACBSObjetoFake
   Local oErro, cOperacao, cRaizArquivo, cNi
   AAdd(aExecucoes, {::ProgId, oEnvio, oConfiguracao})
   Conferir(oEnvio:ProgId == StrTran(::ProgId, ".Servicos.", ".Xml."), "Modelo XML corresponde ao servico COM")
   If cCenario == "falha"
      oErro := ErroSintetico()
      Break(oErro)
   Endif
   ::Result := AACBSObjetoFake():New("retorno")
   ::Result:TiqueteSolicitacao := "TIQUETE-SINTETICO"
   ::Result:UrlAssinada := UrlTeste()
   ::Result:UrlAssinadaExpiraEmField := ExpiracaoTeste()
   ::RetornoWSString := '<retBaixarArquivoRetorno><retArquivoCreditos><apuracao /></retArquivoCreditos></retBaixarArquivoRetorno>'
   If "GerarDarf" $ ::ProgId
      cOperacao := IIf("GerarDarfAdquirente" $ ::ProgId, "GerarDarfAdquirente", "GerarDarfContribuinte")
      ::HttpStatusCode := 201
      ::RetornoWSString := "<ret" + cOperacao + "><tiqueteSolicitacao>TIQUETE-SINTETICO</tiqueteSolicitacao><tEASegundos>0</tEASegundos></ret" + cOperacao + ">"
      If cCenario == "erro-darf"
         ::HttpStatusCode := 400
         ::Result:TiqueteSolicitacao := ""
         ::Result:CodigoErro := "DADOS_DE_ENTRADA_INVALIDOS"
         ::Result:MensagemErro := "Falha sintetica"
         ::RetornoWSString := "<ret" + cOperacao + "><codigoErro>DADOS_DE_ENTRADA_INVALIDOS</codigoErro><mensagemErro>Falha sintetica</mensagemErro><dadosInvalidos><item><campo>pa</campo><valor>00/2028</valor></item></dadosInvalidos></ret" + cOperacao + ">"
      Endif
   ElseIf "ConsultarPagamentos" $ ::ProgId .or. "ConsultarRecolhimentos" $ ::ProgId
      cOperacao := IIf("ConsultarPagamentos" $ ::ProgId, "ConsultarPagamentos", "ConsultarRecolhimentos")
      ::HttpStatusCode := 201
      ::Result:TiqueteSolicitacao := "TIQUETE-" + cOperacao
      ::RetornoWSString := "<ret" + cOperacao + "><tiqueteSolicitacao>" + ::Result:TiqueteSolicitacao + ;
         "</tiqueteSolicitacao><tEASegundos>0</tEASegundos></ret" + cOperacao + ">"
   ElseIf "ConsultarSituacaoSolicitacao" $ ::ProgId .and. cCenario == "concluida"
      ::RetornoWSString := "<retConsultarSituacaoSolicitacao><situacao>CONCLUIDA</situacao></retConsultarSituacaoSolicitacao>"
   ElseIf "BaixarArquivoRetorno" $ ::ProgId
      If oEnvio:TipoConsulta == 3 .or. oEnvio:TipoConsulta == 4
         cRaizArquivo := IIf(oEnvio:TipoConsulta == 3, "retArquivoPagamentos", "retArquivoRecolhimentos")
         cNi := IIf(cCenario == "00000001000100", cCenario, "00000001")
         ::RetornoWSString := ArquivoConsulta(cRaizArquivo, oEnvio:TiqueteSolicitacao, cNi)
      ElseIf oEnvio:TipoConsulta == 5 .or. oEnvio:TipoConsulta == 6
         cRaizArquivo := IIf(oEnvio:TipoConsulta == 5, "retArquivoDarfAdquirente", "retArquivoDarfContribuinte")
         ::RetornoWSString := "<retBaixarArquivoRetorno><" + cRaizArquivo + "><tiqueteSolicitacao>" + oEnvio:TiqueteSolicitacao + "</tiqueteSolicitacao><cdRetorno>DARF_GERADO</cdRetorno></" + cRaizArquivo + "></retBaixarArquivoRetorno>"
      Endif
   Endif
   If "Autenticar" $ ::ProgId
      ::RetornoWSString := "SENTINELA-XML-TOKEN"
      If cCenario == "cache"
         ::HttpStatusCode := 0
      ElseIf cCenario == "oauth" .or. cCenario == "oauth-desconhecido"
         ::HttpStatusCode := 400
         ::Result:Error := IIf(cCenario == "oauth", "invalid_client", "SENTINELA-CODIGO")
      Endif
   Endif
   If cCenario == "falha-retorno"
      * Result sem os membros tipados simula uma falha local de leitura COM.
      ::Result := ErrorNew()
   ElseIf cCenario == "falha-apresentacao"
      ::HttpStatusCode := "SENTINELA-STATUS-INCOMPATIVEL"
   Endif
Return NIL
