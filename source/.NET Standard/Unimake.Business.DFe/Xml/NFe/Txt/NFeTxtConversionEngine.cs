using System;
using System.Collections.Generic;
using System.Globalization;
using System.Text;
using Unimake.Business.DFe.Servicos;
using Unimake.Business.DFe.Utility;
using DFeNFe = Unimake.Business.DFe.Xml.NFe;

namespace Unimake.Business.DFe.Xml.NFe.Txt
{
    internal sealed class NFeTxtConversionEngine
    {
        #region --- public properties

        private Dictionary<string, string> LayoutTXT
        {
            get
            {
                if (_LayoutTXT == null)
                {
                    _LayoutTXT = NFeTxtLayoutCatalog.Criar();
                }
                return _LayoutTXT;
            }
        }

        private List<NFeTxtDocumento> documentos = null;
        private string cMensagemErro { get; set; }

        #endregion

        #region -- private proprieties

        private Dictionary<string, string> _LayoutTXT = null;
        private decimal versaoNFe = 4.0M;
        private DFeNFe.NFe nfeOficial = null;
        private DFeNFe.Ide identificacaoOficial = null;
        private List<DFeNFe.Det> detalhesOficiais = null;
        private HashSet<int> itensIcmsPrevisto = null;
        private HashSet<int> itensIcmsConvencional = null;
        private DFeNFe.Total totalOficial = null;
        private DFeNFe.Transp transporteOficial = null;
        private DFeNFe.Dest destinatarioOficial = null;
        private DFeNFe.Retirada retiradaOficial = null;
        private DFeNFe.Entrega entregaOficial = null;
        private List<DFeNFe.AutXML> autorizadosXmlOficiais = null;
        private string FSegmento;
        private string Registro;
        private string layout;
        private string chave;
        private bool cDvInformado;
        private const string prefix = "§";
        private readonly NFeTxtConversionContext context;
        private readonly VersaoLeiauteMonofasia versaoLeiauteMonofasia;
        private readonly NFeTxtInitialSegmentDispatcher initialSegmentDispatcher;
        private readonly NFeTxtToNFeMapper nfeMapper;

        private readonly NFeTxtDetailSegmentDispatcher detailSegmentDispatcher;

        private readonly NFeTxtTotalSegmentDispatcher totalSegmentDispatcher;

        private readonly NFeTxtTransportSegmentDispatcher transportSegmentDispatcher;

        private readonly NFeTxtPaymentSegmentDispatcher paymentSegmentDispatcher;

        private readonly NFeTxtAdditionalInformationSegmentDispatcher additionalInformationSegmentDispatcher;

        #endregion

        internal NFeTxtConversionEngine(VersaoLeiauteMonofasia versaoLeiauteMonofasia)
        {
            if (!Enum.IsDefined(typeof(VersaoLeiauteMonofasia), versaoLeiauteMonofasia))
            {
                throw new ArgumentOutOfRangeException(nameof(versaoLeiauteMonofasia));
            }

            this.versaoLeiauteMonofasia = versaoLeiauteMonofasia;
            this.context = new NFeTxtConversionContext();
            this.nfeMapper = new NFeTxtToNFeMapper();
            this.documentos = new List<NFeTxtDocumento>();
            this.cMensagemErro = "";
            this.initialSegmentDispatcher = new NFeTxtInitialSegmentDispatcher(new Dictionary<string, Action<int>>
            {
                { "A", _ => this.ProcessarCabecalhoInicial() },
                { "B", this.ProcessarIdentificacao },
                { "B25D", this.ProcessarCodigoIndicadorLocalOperacao },
                { "B13", _ => this.ProcessarReferenciasDaIdentificacao() },
                { "BA02", _ => this.ProcessarReferenciasDaIdentificacao() },
                { "B14", _ => this.ProcessarReferenciasDaIdentificacao() },
                { "BA03", _ => this.ProcessarReferenciasDaIdentificacao() },
                { "BA10", _ => this.ProcessarReferenciasDaIdentificacao() },
                { "B20A", _ => this.ProcessarReferenciasDaIdentificacao() },
                { "B20D", _ => this.ProcessarReferenciasDaIdentificacao() },
                { "BA13", _ => this.ProcessarReferenciasDaIdentificacao() },
                { "B20E", _ => this.ProcessarReferenciasDaIdentificacao() },
                { "BA14", _ => this.ProcessarReferenciasDaIdentificacao() },
                { "BA19", _ => this.ProcessarReferenciasDaIdentificacao() },
                { "B20I", _ => this.ProcessarReferenciasDaIdentificacao() },
                { "B20J", _ => this.ProcessarReferenciasDaIdentificacao() },
                { "BA20", _ => this.ProcessarReferenciasDaIdentificacao() },
                { "BB01", _ => this.ProcessarReferenciasDaIdentificacao() },
                { "BB05", _ => this.ProcessarReferenciasDaIdentificacao() },
                { "BC01", _ => this.ProcessarReferenciasDaIdentificacao() },
                { "C", _ => this.ProcessarEmitente() },
                { "C02", _ => this.ProcessarDocumentoEmitente() },
                { "C02A", _ => this.ProcessarCpfEmitente() },
                { "C05", _ => this.ProcessarEnderecoEmitente() },
                { "C21", _ => this.ProcessarRegimeIbsCbsEmitente() },
                { "C22", _ => this.ProcessarIdentificacaoAdicionalEmitente() },
                { "C23", _ => this.ProcessarContranotaEmitente() },
                { "D", _ => this.ProcessarNotaAvulsa() },
                { "E", _ => this.ProcessarDestinatario() },
                { "E02", _ => this.ProcessarDocumentoDestinatario() },
                { "E03", _ => this.ProcessarCpfDestinatario() },
                { "E03A", _ => this.ProcessarIdEstrangeiroDestinatario() },
                { "E05", _ => this.ProcessarEnderecoDestinatario() },
                { "E06", _ => this.ProcessarCibObraDestinatario() },
                { "E07", _ => this.ProcessarIdentificacaoAdicionalDestinatario() },
                { "F", this.ProcessarLocalRetirada },
                { "F02", _ => this.ProcessarDocumentoRetirada() },
                { "F02A", _ => this.ProcessarCpfRetirada() },
                { "G", this.ProcessarLocalEntrega },
                { "G02", _ => this.ProcessarDocumentoEntrega() },
                { "G02A", _ => this.ProcessarCpfEntrega() },
                { "G51", _ => this.AdicionarAutorizacaoXmlCnpj() },
                { "GA02", _ => this.AdicionarAutorizacaoXmlCnpj() },
                { "G52", _ => this.AdicionarAutorizacaoXmlCpf() },
                { "GA03", _ => this.AdicionarAutorizacaoXmlCpf() }
            });
            this.detailSegmentDispatcher = new NFeTxtDetailSegmentDispatcher(new Dictionary<string, Action<int, int>>
            {
                { "I", this.ProcessarProduto },
                { "I11A", (nProd, _) => this.ProcessarValoresLiquidosProduto(nProd) },
                { "I11B", (nProd, _) => this.ProcessarDpiProduto(nProd) },
                { "I05G", (nProd, _) => this.AdicionarCreditoPresumido(nProd) },
                { "I05A", (nProd, _) => this.ProcessarNveProduto(nProd) },
                { "I05K", (nProd, _) => this.ProcessarCreditoPresumidoIbsZfm(nProd) },
                { "I05C", this.ProcessarCestProduto },
                { "I05W", this.ProcessarCestProduto },
                { "I17", (nProd, _) => this.ProcessarBemMovelUsado(nProd) },
                { "I17A", (nProd, _) => this.ProcessarAtividadeSimplesNacional(nProd) },
                { "I17B", (nProd, _) => this.ProcessarIdentificacaoProduto(nProd) },
                { "I18", this.AdicionarDeclaracaoImportacao },
                { "I25", (nProd, _) => this.AdicionarAdicaoImportacao(nProd) },
                { "I50", (nProd, _) => this.AdicionarDetalheExportacao(nProd) },
                { "I52", (nProd, _) => this.ProcessarExportacaoIndireta(nProd) },
                { "I80", (nProd, _) => this.AdicionarRastroProduto(nProd) },
                { "IRT", (nProd, _) => this.ProcessarResponsavelTecnico() },
                { "J", (nProd, _) => this.ProcessarVeiculoNovo(nProd) },
                { "JA", (nProd, _) => this.ProcessarVeiculoNovo(nProd) },
                { "K", (nProd, _) => this.AdicionarMedicamento(nProd) },
                { "L", (nProd, _) => this.AdicionarArma(nProd) },
                { "LA", this.ProcessarCombustivel },
                { "L01", this.ProcessarCombustivel },
                { "LA1", (nProd, _) => this.ProcessarEncerranteCombustivel(nProd) },
                { "LA18", (nProd, _) => this.AdicionarOrigemCombustivel(nProd) },
                { "LA07", (nProd, _) => this.ProcessarCideCombustivel(nProd) },
                { "L105", (nProd, _) => this.ProcessarCideCombustivel(nProd) },
                { "LB", (nProd, _) => this.ProcessarRecopi(nProd) },
                { "L109", (nProd, _) => this.ProcessarRecopi(nProd) },
                { "M", (nProd, _) => this.ProcessarTotalTributosItem(nProd) },
                { "N02", (nProd, _) => this.ProcessarIcms00(nProd) },
                { "N02A", (nProd, _) => this.ProcessarIcms02(nProd) },
                { "N03", this.ProcessarIcms10 },
                { "N03A", (nProd, _) => this.ProcessarIcms15(nProd) },
                { "N04", this.ProcessarIcms20 },
                { "N05", this.ProcessarIcms30 },
                { "N06", this.ProcessarIcms40_41_50 },
                { "N07", this.ProcessarIcms51 },
                { "N07A", this.ProcessarIcms53 },
                { "N08", this.ProcessarIcms60 },
                { "N08A", this.ProcessarIcms61 },
                { "N09", this.ProcessarIcms70 },
                { "N10", this.ProcessarIcms90 },
                { "N10A", this.ProcessarIcmsPart10_90 },
                { "N10B", this.ProcessarIcmsSt },
                { "N10C", this.ProcessarIcmsSn101 },
                { "N10D", this.ProcessarIcmsSn102 },
                { "N10E", this.ProcessarIcmsSn201 },
                { "N10F", this.ProcessarIcmsSn202 },
                { "N10G", this.ProcessarIcmsSn500 },
                { "N10H", this.ProcessarIcmsSn900 },
                { "NB01", (nProd, _) => this.ProcessarIcmsPrevistoPagtoAntecip(nProd) },
                { "NA", this.ProcessarDiferimentoIcms },
                { "O", (nProd, _) => this.ProcessarIpi(nProd) },
                { "O07", this.ProcessarIpiTributado },
                { "O08", this.ProcessarIpiNaoTributado },
                { "O10", this.ProcessarIpiBaseAliquota },
                { "O11", this.ProcessarIpiQuantidade },
                { "P", this.ProcessarImpostoImportacao },
                { "Q02", this.ProcessarPisAliquota },
                { "Q03", this.ProcessarPisQuantidade },
                { "Q04", this.ProcessarPisNaoTributado },
                { "Q05", this.ProcessarPisOutros },
                { "Q07", this.ProcessarPisAliquotaRetencao },
                { "Q10", this.ProcessarPisQuantidadeRetencao },
                { "R", (nProd, _) => this.ProcessarPisSt(nProd) },
                { "R02", this.ProcessarPisStBase },
                { "R04", this.ProcessarPisStQuantidade },
                { "S02", this.ProcessarCofinsAliquota },
                { "S03", this.ProcessarCofinsQuantidade },
                { "S04", this.ProcessarCofinsNaoTributado },
                { "S05", this.ProcessarCofinsOutros },
                { "S07", this.ProcessarCofinsAliquotaRetencao },
                { "S09", this.ProcessarCofinsQuantidadeRetencao },
                { "T", this.ProcessarIssqn },
                { "T02", this.ProcessarIssqnValores },
                { "T04", this.ProcessarIssqnRetencao }
            });
            this.totalSegmentDispatcher = new NFeTxtTotalSegmentDispatcher(new Dictionary<string, Action<int, int>>
            {
                { "U", this.ProcessarTotalNfe },
                { "UA", this.ProcessarTotalIbsCbs },
                { "UB01", this.ProcessarTotalIbsCbsDetalhe },
                { "UB12", this.ProcessarTotalIbsCbsRegular },
                { "UB15", this.ProcessarTotalIbsCbsDiferimento },
                { "UB17", this.ProcessarTotalIbsCbsDevolucao },
                { "UB36", this.ProcessarTotalIbsCbsCreditoPresumido },
                { "UB55", this.ProcessarTotalIbsCbsReducao },
                { "UB55A", this.ProcessarTransicaoCbs },
                { "UB15A", this.ProcessarReducaoBaseIbsCbs },
                { "UB66A", this.ProcessarGrupoAreasIncentivadasCbs },
                { "UB68", this.ProcessarTotalIbsCbsRegularCompraGov },
                { "UB82", this.ProcessarTotalIbsCbsDiferimentoCompraGov },
                { "UB84", this.ProcessarTotalIbsCbsDevolucaoCompraGov },
                { "UB85", this.ProcessarTotalIbsCbsCreditoPresumidoCompraGov },
                { "UB91", this.ProcessarTotalIbsCbsTribRegular },
                { "UB95", this.ProcessarTotalIbsCbsTribRegularCompraGov },
                { "UB100", this.ProcessarMonoDiferido },
                { "UB85IAR", this.ProcessarMonoPadraoIbsAdRem },
                { "UB91IAR", this.ProcessarMonoRetenIbsAdRem },
                { "UB95IAR", this.ProcessarMonoRetIbsAdRem },
                { "UB100IAR", this.ProcessarBioDiferencaIbsAdRem },
                { "UB85IAV", this.ProcessarMonoPadraoIbsAdValorem },
                { "UB91IAV", this.ProcessarMonoRetenIbsAdValorem },
                { "UB95IAV", this.ProcessarMonoRetIbsAdValorem },
                { "UB100IAV", this.ProcessarBioDiferencaIbsAdValorem },
                { "UB85CAR", this.ProcessarMonoPadraoCbsAdRem },
                { "UB91CAR", this.ProcessarMonoRetenCbsAdRem },
                { "UB95CAR", this.ProcessarMonoRetCbsAdRem },
                { "UB100CAR", this.ProcessarBioDiferencaCbsAdRem },
                { "UB85CAV", this.ProcessarMonoPadraoCbsAdValorem },
                { "UB91CAV", this.ProcessarMonoRetenCbsAdValorem },
                { "UB95CAV", this.ProcessarMonoRetCbsAdValorem },
                { "UB100CAV", this.ProcessarBioDiferencaCbsAdValorem },
                { "UB106", this.ProcessarTransferenciaCredito },
                { "UB112", this.ProcessarAjusteCompetencia },
                { "UB14A", this.ProcessarIndicadorDoacao },
                { "UB116", this.ProcessarEstornoCredito },
                { "UB116A", this.ProcessarDataPerdaEstorno },
                { "UB120", this.ProcessarCreditoPresumidoOperacao },
                { "UB120A", this.ProcessarDeclaracaoPagamentoCreditoPresumido },
                { "UB123", this.ProcessarCreditoPresumidoIbs },
                { "UB127", this.ProcessarCreditoPresumidoCbs },
                { "UB131", this.ProcessarCreditoPresumidoZfm },
                { "UB132", (nProd, _) => this.ProcessarTributacaoSimplesNacional(nProd) },
                { "W02", this.ProcessarTotaisIcms },
                { "W01A", (nProd, _) => this.ProcessarValorLiquidoTotal() },
                { "W04", this.ProcessarTotaisIcmsSt },
                { "W17", this.ProcessarTotaisFcp },
                { "W23", this.ProcessarTotaisIpi },
                { "W31", this.ProcessarTotaisPis },
                { "W34", (_, __) => this.ProcessarBaseTotalIbsCbs() },
                { "W36", this.ProcessarTotaisIssqn },
                { "W37", this.ProcessarTotaisRetencoes },
                { "W42", this.ProcessarTotaisTributos },
                { "W50", this.ProcessarTotaisIcmsUfDest },
                { "W57", this.ProcessarTotaisFcpUfDest },
                { "W59E", this.ProcessarTotaisFcpUfRemet },
                { "W59F", (nProd, _) => this.ProcessarTotalTributacaoSimplesNacional() },
                { "W60", this.ProcessarTotaisIbsCbs },
                { "VA02", this.ProcessarObservacaoContribuinte },
                { "VA05", this.ProcessarObservacaoFisco },
                { "VB01", this.ProcessarValorItem },
                { "VC01", this.ProcessarDfeReferenciado },
                { "VC02", this.ProcessarIndicadorReferenciaPerda },
                { "VC03", this.ProcessarReferenciaPagamentoAntecipadoItem }
            });
            this.transportSegmentDispatcher = new NFeTxtTransportSegmentDispatcher(new Dictionary<string, Action<int, int>>
            {
                { "X", this.ProcessarTransporte },
                { "X03", this.ProcessarTransportador },
                { "X04", this.ProcessarVeiculoTransporte },
                { "X05", this.ProcessarReboque },
                { "X11", this.ProcessarVolume },
                { "X18", this.ProcessarLacre }
            });
            this.paymentSegmentDispatcher = new NFeTxtPaymentSegmentDispatcher(new Dictionary<string, Action<int, int>>
            {
                { "X22", this.ProcessarFatura },
                { "X26", this.ProcessarDuplicata },
                { "X33", this.ProcessarPagamento },
                { "Y02", this.ProcessarFormaPagamento },
                { "Y07", this.ProcessarTroco },
                { "YA", this.ProcessarCartao },
                { "YA09", this.ProcessarCnpjInstituicaoPagadora },
                { "YA04", (nProd, _) => this.ProcessarTipoIntegracaoPagamento() },
                { "YA04A", (nProd, _) => this.ProcessarTipoIntegracaoPagamento() },
                { "YB", this.ProcessarIntermediador },
                { "YV01", (nProd, _) => this.ProcessarPagamentoVinculado() }
            });
            this.additionalInformationSegmentDispatcher = new NFeTxtAdditionalInformationSegmentDispatcher(new Dictionary<string, Action<int, int>>
            {
                { "Z", this.ProcessarInformacoesAdicionais },
                { "Z04", this.AdicionarObservacaoContribuinte },
                { "Z07", this.AdicionarObservacaoFisco },
                { "Z10", this.AdicionarProcessoReferenciado },
                { "ZA", (nProd, _) => this.ProcessarExportacao() },
                { "ZA01", (nProd, _) => this.ProcessarExportacao() },
                { "ZB", (nProd, _) => this.ProcessarCompra() },
                { "ZC", (nProd, _) => this.ProcessarCana() },
                { "ZC01", (nProd, _) => this.ProcessarCana() },
                { "ZC04", (nProd, _) => this.AdicionarFornecimentoDiario() },
                { "ZC10", (nProd, _) => this.AdicionarDeducaoCana() },
                { "ZD", (nProd, _) => this.ProcessarResponsavelTecnicoZ() },
                { "ZF02", (nProd, _) => this.AdicionarDefensivoAgropecuario() },
                { "ZF04", (nProd, _) => this.ProcessarGuiaTransitoAgropecuario() }
            });
        }

        /// <summary>
        /// CarregarArquivo
        /// </summary>
        private bool CarregarArquivo(string cArquivo, Encoding codificacaoWindows1252)
        {
            bool possuiCabecalho;
            string mensagemErro;
            this.context.ConteudoPorNota = new NFeTxtReader().Carregar(cArquivo, prefix, codificacaoWindows1252, out mensagemErro, out possuiCabecalho);
            this.cMensagemErro = mensagemErro;
            if (possuiCabecalho) this.context.LinhaLida = 1;
            return this.context.ConteudoPorNota.Count > 0 && string.IsNullOrEmpty(this.cMensagemErro);
        }

        private void ReiniciarConversao()
        {
            this.context.Reiniciar();
            this.documentos.Clear();
            this.cMensagemErro = string.Empty;
            this.layout = null;
            this.chave = null;
            this.cDvInformado = false;
        }

        /// <summary>
        /// Converter
        /// </summary>
        internal NFeTxtConversaoResultado Converter(string cArquivo, Encoding codificacaoWindows1252)
        {
            this.ReiniciarConversao();

            if (!this.CarregarArquivo(cArquivo, codificacaoWindows1252)) return CriarResultado();

            this.context.LinhaLida = 0;

            foreach (List<string> conteudoNota in this.context.ConteudoPorNota.Values)
            {
                this.versaoNFe = 4.0M;
                this.identificacaoOficial = new DFeNFe.Ide { NFref = new List<DFeNFe.NFref>() };
                this.detalhesOficiais = new List<DFeNFe.Det>();
                this.itensIcmsPrevisto = new HashSet<int>();
                this.itensIcmsConvencional = new HashSet<int>();
                this.destinatarioOficial = new DFeNFe.Dest { EnderDest = new DFeNFe.EnderDest() };
                this.retiradaOficial = new DFeNFe.Retirada();
                this.entregaOficial = new DFeNFe.Entrega();
                this.autorizadosXmlOficiais = new List<DFeNFe.AutXML>();
                this.totalOficial = this.nfeMapper.CriarTotal();
                this.transporteOficial = new DFeNFe.Transp();
                this.nfeOficial = null;
                this.cDvInformado = false;
                var houveErro = new NFeTxtParser().Processar(this.context, conteudoNota, this.LerRegistro, this.LayoutTXT,
                    () => versaoNFe,
                    () => this.layout, mensagem => this.cMensagemErro += mensagem, prefix);

                if (!houveErro && this.cMensagemErro == "")
                {
                    this.GerarXmlDaNota();
                }

                if (this.cMensagemErro != "")
                {
                    this.LimparDocumentosGerados();
                }
            }

            if (!string.IsNullOrEmpty(this.cMensagemErro))
            {
                this.cMensagemErro += "----------------------" + Environment.NewLine;
                this.cMensagemErro += "Para gerar o layout em TXT da NFe/NFCe, grave um arquivo com o nome 'uninfe-layout.txt' ou 'uninfe-layout.xml' com conteudo vazio na pasta 'geral' do Uninfe.";
                this.cMensagemErro += "----------------------" + Environment.NewLine;
            }

            return CriarResultado();
        }

        private NFeTxtConversaoResultado CriarResultado()
        {
            var resultado = new NFeTxtConversaoResultado { MensagemErro = this.cMensagemErro };
            resultado.Documentos.AddRange(this.documentos);
            return resultado;
        }

        private void GerarXmlDaNota()
        {
            try
            {
                this.documentos.Add(GerarDocumento(this.nfeOficial, this.cDvInformado));
            }
            catch (Exception ex)
            {
                this.cMensagemErro += ObterMensagemCompleta(ex);
            }
        }

        private static string ObterMensagemCompleta(Exception exception)
        {
            var mensagem = exception.Message;
            var interna = exception.InnerException;
            while (interna != null)
            {
                mensagem += " " + interna.Message;
                interna = interna.InnerException;
            }

            return mensagem;
        }

        private NFeTxtDocumento GerarDocumento(DFeNFe.NFe nfeOficial, bool cDvInformado)
        {
            string chave;
            if (nfeOficial == null)
            {
                throw new InvalidOperationException("Falta definir a identificação da NFe/NFCe.");
            }

            var nfe = nfeOficial;
            ValidarNovosSegmentos();
            PrepararReferenciasDaIdentificacao();
            this.nfeMapper.Mapear(nfe, identificacaoOficial, destinatarioOficial, retiradaOficial, entregaOficial,
                autorizadosXmlOficiais, detalhesOficiais, totalOficial, transporteOficial);
            NFeTxtCompatibilityValidator.Validar(nfe, detalhesOficiais);
            chave = new NFeTxtKeyValidator().MontarEValidar(nfe.InfNFeField, cDvInformado, identificacaoOficial.CDV, this.chave);
            PrepararHashCsrt(nfe, chave);
            var documento = XMLUtility.Serializar(nfe);
            NFeTxtXmlCompatibilityAdjuster.Ajustar(documento, transporteOficial.Vol);

            identificacaoOficial.CNF = chave.Substring(35, 8);
            identificacaoOficial.CDV = int.Parse(chave.Substring(43, 1));
            return new NFeTxtDocumento(documento.OuterXml, chave, identificacaoOficial.NNF, identificacaoOficial.Serie);
        }

        private void ValidarNovosSegmentos()
        {
            var emitente = nfeOficial.InfNFeField.Emit;
            if (emitente.CRT == CRT.SimplesNacional && emitente.ShouldSerializeTpRegimeIBSCBS() &&
                emitente.TpRegimeIBSCBS != TipoRegimeIBSCBS.SimplesNacionalRegimeRegular)
            {
                throw new InvalidOperationException("CRT=1: C21|" + Convert.ToInt32(emitente.TpRegimeIBSCBS) +
                    "| é incompatível com o Simples Nacional. Omita C21 se não optou pelo regime regular ou informe C21|1| se optou.");
            }

            var dataVigencia = identificacaoOficial.TpAmb == TipoAmbiente.Homologacao
                ? new DateTime(2026, 10, 26)
                : new DateTime(2026, 12, 14);
            var simplesSemRegimeRegular = identificacaoOficial.DhEmi.Date >= dataVigencia &&
                emitente.CRT == CRT.SimplesNacional && !emitente.ShouldSerializeTpRegimeIBSCBS();
            // Na devolução e no retorno por recusa, o IBSCBS espelha o item da nota referenciada.
            var tributacaoEspelhada = identificacaoOficial.FinNFe == FinalidadeNFe.Devolucao ||
                (identificacaoOficial.FinNFe == FinalidadeNFe.NotaCredito &&
                    (identificacaoOficial.TpNFCredito == TipoNFCredito.RetornoEntrega ||
                     identificacaoOficial.TpNFCredito == TipoNFCredito.RetornoRecusaParcialEntrega)) ||
                (identificacaoOficial.FinNFe == FinalidadeNFe.NotaDebito &&
                    identificacaoOficial.TpNFDebito == TipoNFDebito.RetornoRecusaParcialEntrega);

            foreach (var detalhe in detalhesOficiais)
            {
                var ibsCbs = detalhe.Imposto?.IBSCBS;
                if (simplesSemRegimeRegular && !tributacaoEspelhada && ibsCbs?.GIBSCBS != null)
                {
                    throw new InvalidOperationException("Item " + detalhe.NItem +
                        ": CRT=1 sem C21|1| não deve informar gIBSCBS regular (segmentos UB15/UB17/UB36/UB55). " +
                        "Revise o regime: sem opção regular, use I17A, UB132 e W59F; com opção regular, informe C21|1|.");
                }

                if (ibsCbs?.GTribSN != null &&
                    (string.IsNullOrWhiteSpace(ibsCbs.CST) || string.IsNullOrWhiteSpace(ibsCbs.CClassTrib)))
                {
                    throw new InvalidOperationException("Item " + detalhe.NItem +
                        ": UB132 requer UB12|CST|cClassTrib| preenchido no mesmo item para gerar gTribSN.");
                }
            }

            foreach (var indice in itensIcmsPrevisto)
            {
                if (itensIcmsConvencional.Contains(indice))
                {
                    throw new InvalidOperationException("O item " + detalhesOficiais[indice].NItem +
                        " informa NB01 junto com outro grupo de ICMS; escolha apenas uma alternativa.");
                }
            }

            var pagamentos = nfeOficial.InfNFeField.GPgtoVinc?.GPgto;
            if (pagamentos == null) return;

            if (pagamentos.Count > 99)
            {
                throw new InvalidOperationException("O grupo YV01 permite no máximo 99 pagamentos vinculados.");
            }

            var numeros = new HashSet<int>();
            var transacoes = new HashSet<string>(StringComparer.Ordinal);
            foreach (var pagamento in pagamentos)
            {
                if (!numeros.Add(pagamento.NPag))
                {
                    throw new InvalidOperationException("YV01: nPag repetido: " + pagamento.NPag + ".");
                }

                if (!transacoes.Add(pagamento.IdTransacao))
                {
                    throw new InvalidOperationException("YV01: idTransacao repetido: " + pagamento.IdTransacao + ".");
                }
            }
        }

        private static void PrepararHashCsrt(DFeNFe.NFe nfe, string chaveAcesso)
        {
            var responsavel = nfe.InfNFeField.InfRespTec;
            if (responsavel == null)
            {
                return;
            }

            if (!string.IsNullOrWhiteSpace(responsavel.CSRT) &&
                responsavel.CSRT.Length > chaveAcesso.Length &&
                responsavel.CSRT.EndsWith(chaveAcesso, StringComparison.Ordinal))
            {
                responsavel.HashCSRT = Unimake.Business.DFe.Utility.Converter.CalculateSHA1Hash(responsavel.CSRT);
                responsavel.CSRT = null;
                return;
            }

            responsavel.GerarHashCSRT(chaveAcesso);
        }

        private static void DefinirCsrt(DFeNFe.InfRespTec responsavel, string valor)
        {
            if (Unimake.Business.DFe.Utility.Converter.IsSHA1Base64(valor))
            {
                responsavel.HashCSRT = valor;
            }
            else
            {
                responsavel.CSRT = valor;
            }
        }

        private void LimparDocumentosGerados()
        {
            this.documentos.Clear();
        }

        private static string XmlTag<T>(string propertyName) => NFeXmlTagNameResolver.Get<T>(propertyName);

#if INTEROP
        private static DateTime ConverterDataHora(string valor) =>
            DateTimeOffset.Parse(valor, CultureInfo.InvariantCulture).DateTime;

        private static T ObterEnumOpcional<T>(int codigo, T valorNaoDefinido) where T : struct =>
            Enum.IsDefined(typeof(T), codigo) ? (T)Enum.ToObject(typeof(T), codigo) : valorNaoDefinido;
#else
        private static DateTimeOffset ConverterDataHora(string valor) =>
            DateTimeOffset.Parse(valor, CultureInfo.InvariantCulture);

        private static T? ObterEnumOpcional<T>(int codigo, T valorNaoDefinido) where T : struct =>
            Enum.IsDefined(typeof(T), codigo) ? (T?)Enum.ToObject(typeof(T), codigo) : null;
#endif

        /// <summary>
        /// getDateTime
        /// </summary>
        private DateTime getDateTime(TpcnTipoCampo Tipo, string value)
        {
            if (string.IsNullOrEmpty(value))
                return DateTime.MinValue;

            try
            {
                int _ano = Convert.ToInt16(value.Substring(0, 4));
                int _mes = Convert.ToInt16(value.Substring(5, 2));
                int _dia = Convert.ToInt16(value.Substring(8, 2));
                if (Tipo == TpcnTipoCampo.tcDatHor && value.Contains(":"))
                {
                    int _hora = Convert.ToInt16(value.Substring(11, 2));
                    int _min = Convert.ToInt16(value.Substring(14, 2));
                    int _seg = Convert.ToInt16(value.Substring(17, 2));
                    return new DateTime(_ano, _mes, _dia, _hora, _min, _seg);
                }
                return new DateTime(_ano, _mes, _dia);
            }
            catch
            {
                throw new Exception("Data inválida do conteudo [" + value + "]");
            }
        }

        /// <summary>
        /// getDateTime2
        /// </summary>
        private DateTime getDate2(TpcnTipoCampo Tipo, string value)
        {
            if (string.IsNullOrEmpty(value))
                return DateTime.MinValue;

            if (value.Contains("-"))
                return this.getDateTime(Tipo, value);

            try
            {
                int _ano = Convert.ToInt16(value.Substring(0, 4));
                int _mes = Convert.ToInt16(value.Substring(4, 2));
                int _dia = Convert.ToInt16(value.Substring(6, 2));
                return new DateTime(_ano, _mes, _dia);
            }
            catch
            {
                throw new Exception("Data inválida do conteudo [" + value + "]");
            }
        }

        /// <summary>
        /// getTime
        /// </summary>
        private DateTime getTime(string value)
        {
            if (string.IsNullOrEmpty(value))
                return DateTime.MinValue;

            try
            {
                int _hora = Convert.ToInt16(value.Substring(0, 2));
                int _min = Convert.ToInt16(value.Substring(3, 2));
                int _seg = Convert.ToInt16(value.Substring(6, 2));
                return new DateTime(1, 1, 1, _hora, _min, _seg);
            }
            catch
            {
                throw new Exception("Hora inválida do conteudo [" + value + "]");
            }
        }

        /// <summary>
        /// RetornarConteudoTag
        /// </summary>
        private string RetornarConteudoTag(string TAG, bool trim, ObOp optional)
        {
            // Se a tag consultada é CNPJ, o layout define quantos pipes existem até ela.
            // Para "§B14|cUF|AAMM|CNPJ|Mod|serie|nNF|", por exemplo, são usados três pipes.
            if (string.IsNullOrEmpty(layout)) throw new Exception("Layout para o segmento '" + this.FSegmento + "' não encontrado");
            if (!layout.StartsWith(prefix)) layout = prefix + layout;
            if (!layout.EndsWith("|")) layout += "|";
            string fValue = layout.Substring(0, layout.ToUpper().IndexOf("|" + TAG.ToUpper().Trim() + "|") + 1);
            if (fValue == "")
                if (optional == ObOp.Obrigatorio)
                    throw new Exception("Segmento: " + this.FSegmento + " - Tag: " + TAG + " não encontrada");
                else
                    return "";

            string[] pipes = fValue.Split(new char[] { '|' });
            int j = pipes.GetLength(0) - 1;
            if (j >= 0)
            {
                // Localiza a posição do conteúdo no registro lido.
                string[] dados = this.Registro.Split(new char[] { '|' });
                try
                {
                    var conteudo = trim ? dados[j].TrimStart().TrimEnd() : dados[j];
                    return conteudo.StartsWith(prefix) ? "" : conteudo;
                }
                catch
                {
                    return "";
                }
            }
            else
                return "";
        }

        /// <summary>
        /// SomenteNumeros
        /// </summary>
        private string SomenteNumeros(string entrada)
        {
            if (string.IsNullOrEmpty(entrada)) return "";

            StringBuilder saida = new StringBuilder(entrada.Length);
            foreach (char c in entrada)
            {
                if (char.IsDigit(c))
                {
                    saida.Append(c);
                }
            }
            return saida.ToString();
        }

        /// <summary>
        /// LerCampo
        /// </summary>

        private double LerDouble(TpcnTipoCampo Tipo, string tag, ObOp optional, int maxLength, bool returnNull) =>
            (double)LerCampo(Tipo, tag, optional, 0, maxLength, true, returnNull);

        private double LerDouble(TpcnTipoCampo Tipo, string tag, ObOp optional, int maxLength) =>
            (double)this.LerCampo(Tipo, tag, optional, 0, maxLength, true, false);
        private decimal LerDecimal(TpcnTipoCampo Tipo, string tag, ObOp optional, int maxLength) =>
            (decimal)this.LerCampo(Tipo, tag, optional, 0, maxLength, true, false);

        private double LerDouble(TpcnTipoCampo Tipo, string tag, ObOp optional, int minLength, int maxLength) =>
            (double)this.LerCampo(Tipo, tag, optional, minLength, maxLength, true, false);

        private Int32 LerInt32(string tag, ObOp optional, int minLength, int maxLength) =>
            (Int32)this.LerCampo(TpcnTipoCampo.tcInt, tag, optional, minLength, maxLength, true, false);

        private Int32 LerInt32(string tag, ObOp optional, int minLength, int maxLength, bool returnNull) =>
            (Int32)this.LerCampo(TpcnTipoCampo.tcInt, tag, optional, minLength, maxLength, true, returnNull);

        private string LerString(string tag, ObOp optional, int minLength, int maxLength) =>
            (string)this.LerCampo(TpcnTipoCampo.tcStr, tag, optional, minLength, maxLength, true, false);

        private string LerString(string tag, ObOp optional, int minLength, int maxLength, bool trim) =>
            (string)this.LerCampo(TpcnTipoCampo.tcStr, tag, optional, minLength, maxLength, trim, false);

        private object LerCampo(TpcnTipoCampo Tipo, string tag, ObOp optional, int minLength, int maxLength, bool trim, bool returnNull)
        {
            int nDecimais = 0;
            string ConteudoTag = "";
            try
            {
                ConteudoTag = RetornarConteudoTag(tag, trim, optional);

                if (string.IsNullOrEmpty(ConteudoTag) && (tag == "cEAN" || tag == "cEANTrib"))
                    return ConteudoTag = "SEM GTIN";

                int len = ConteudoTag.Length;
                if (len == 0 && (optional == ObOp.Opcional || optional == ObOp.None))
                {
                }
                else
                {
                    switch (Tipo)
                    {
                        case TpcnTipoCampo.tcHor:
                            maxLength = minLength = 8; //hh:mm:ss
                            break;
                        case TpcnTipoCampo.tcDatYYYY_MM_DD:
                            maxLength = minLength = 10; //yyyy-MM-dd
                            break;
                        case TpcnTipoCampo.tcDatYYYYMMDD:
                            maxLength = minLength = 8; //yyyyMMdd
                            break;
                        case TpcnTipoCampo.tcDatHor:
                            maxLength = minLength = 19; //aaaa-mm-dd hh:mm:ss
                            break;
                        default:
                            if (Tipo >= TpcnTipoCampo.tcDouble2 && Tipo <= TpcnTipoCampo.tcDouble10)
                            {
                                nDecimais = (int)Tipo;
                            }
                            else if (Tipo == TpcnTipoCampo.tcDec4)
                            {
                                nDecimais = 4;
                            }
                            else if (Tipo == TpcnTipoCampo.tcDec10)
                            {
                                nDecimais = 10;
                            }

                            break;
                    }

                    if (len == 0 && minLength > 0)
                    {
                        this.cMensagemErro += "Layout: " + this.layout.Replace(prefix, "") + Environment.NewLine;
                        this.cMensagemErro += string.Format("Segmento [{0}]: tag <{1}> deve ser informada.\r\n" +
                                                            "\tLinha: {2}: Conteudo do segmento: {3}",
                                                            this.FSegmento, tag, this.context.LinhaLida + 1, this.Registro.Substring(1)) + Environment.NewLine;
                    }
                    else
                    {
                        switch (Tipo)
                        {
                            case TpcnTipoCampo.tcDouble2:
                            case TpcnTipoCampo.tcDouble3:
                            case TpcnTipoCampo.tcDouble4:
                            case TpcnTipoCampo.tcDouble5:
                            case TpcnTipoCampo.tcDouble6:
                            case TpcnTipoCampo.tcDouble7:
                            case TpcnTipoCampo.tcDouble8:
                            case TpcnTipoCampo.tcDouble9:
                            case TpcnTipoCampo.tcDouble10:
                            case TpcnTipoCampo.tcDec4:
                            case TpcnTipoCampo.tcDec10:
                                //quando numerico do tipo double não consiste o tamanho minimo nem maximo
                                break;
                            default:
                                if ((len > maxLength || len < minLength) && (maxLength + minLength > 0))
                                {
                                    this.cMensagemErro += "Layout: " + this.layout.Replace(prefix, "") + Environment.NewLine;
                                    this.cMensagemErro += string.Format("Segmento [{0}]: tag <{1}> deve ter seu tamanho entre {2} e {3}. Conteudo: {4}" +
                                                            "\r\n\tLinha: {5}: Conteudo do segmento: {6}",
                                                            this.FSegmento, tag, minLength, maxLength, ConteudoTag, this.context.LinhaLida + 1, this.Registro.Substring(1)) + Environment.NewLine;
                                }
                                break;
                        }
                    }
                }

                if (optional == ObOp.Obrigatorio || ((optional == ObOp.Opcional || optional == ObOp.None) && len != 0))
                {
                    switch (Tipo)
                    {
                        case TpcnTipoCampo.tcDouble2:
                        case TpcnTipoCampo.tcDouble3:
                        case TpcnTipoCampo.tcDouble4:
                        case TpcnTipoCampo.tcDouble5:
                        case TpcnTipoCampo.tcDouble6:
                        case TpcnTipoCampo.tcDouble7:
                        case TpcnTipoCampo.tcDouble8:
                        case TpcnTipoCampo.tcDouble9:
                        case TpcnTipoCampo.tcDouble10:
                        case TpcnTipoCampo.tcDec4:
                        case TpcnTipoCampo.tcDec10:
                            {
                                int pos = ConteudoTag.IndexOf(".") + 1;
                                int ndec = (pos > 1 ? ConteudoTag.Substring(pos).Length : 0);
                                if (pos >= 1)
                                {
                                    string xdec = ConteudoTag.Substring(pos);
                                    //
                                    // ajusta o numero de casas decimais
                                    while (ndec > nDecimais)
                                    {
                                        if (xdec.Substring(ndec - 1, 1) == "0")
                                            --ndec;
                                        else
                                            break;
                                    }

                                    if (ndec > nDecimais)
                                    {
                                        this.cMensagemErro += "Layout: " + this.layout.Replace(prefix, "") + Environment.NewLine;
                                        this.cMensagemErro += string.Format("Segmento [{0}]: tag <{1}> número de casas decimais deve ser de {2} e existe(m) {3}" +
                                                                            "\r\n\tLinha: {4}: Conteudo do segmento: {5}",
                                                                            this.FSegmento, tag, nDecimais, ndec, this.context.LinhaLida + 1, this.Registro.Substring(1)) + Environment.NewLine;
                                    }
                                }
                                else
                                    ndec = nDecimais;

                                #region -- atribui o numero de casas decimais que serão gravadas

                                if (ndec < (int)TpcnTipoCampo.tcDouble2 || ndec > (int)TpcnTipoCampo.tcDouble10)
                                    ndec = (int)TpcnTipoCampo.tcDouble2;

                                TpcnTipoCampo tipo = (TpcnTipoCampo)ndec;

                                if (tag == XmlTag<DFeNFe.Cana>(nameof(DFeNFe.Cana.QTotMes)).ToString())
                                {
                                }

                                if (tag == XmlTag<DFeNFe.Cana>(nameof(DFeNFe.Cana.QTotAnt)).ToString())
                                {
                                }

                                if (tag == XmlTag<DFeNFe.Cana>(nameof(DFeNFe.Cana.QTotGer)).ToString())
                                {
                                }

                                if (tag == XmlTag<DFeNFe.ForDia>(nameof(DFeNFe.ForDia.Qtde)).ToString())
                                {
                                }

                                #endregion
                            }
                            break;
                    }
                }

                switch (Tipo)
                {
                    case TpcnTipoCampo.tcDatYYYYMMDD:
                        return this.getDate2(Tipo, ConteudoTag);

                    case TpcnTipoCampo.tcDatYYYY_MM_DD:
                    case TpcnTipoCampo.tcDatHor:
                        return this.getDateTime(Tipo, ConteudoTag);

                    case TpcnTipoCampo.tcHor:
                        return this.getTime(ConteudoTag);

                    case TpcnTipoCampo.tcDouble2:
                    case TpcnTipoCampo.tcDouble3:
                    case TpcnTipoCampo.tcDouble4:
                    case TpcnTipoCampo.tcDouble5:
                    case TpcnTipoCampo.tcDouble6:
                    case TpcnTipoCampo.tcDouble7:
                    case TpcnTipoCampo.tcDouble8:
                    case TpcnTipoCampo.tcDouble9:
                    case TpcnTipoCampo.tcDouble10:
                    case TpcnTipoCampo.tcDec4:
                    case TpcnTipoCampo.tcDec10:
                        if (string.IsNullOrEmpty(ConteudoTag) && returnNull)
                        {
                            return -9.99;
                        }
                        else
                        {
                            if (Tipo == TpcnTipoCampo.tcDec4 || Tipo == TpcnTipoCampo.tcDec10)
                            {
                                return Convert.ToDecimal("0" + ConteudoTag.Replace(".", System.Globalization.NumberFormatInfo.CurrentInfo.NumberDecimalSeparator));
                            }
                            else
                            {
                                return Convert.ToDouble("0" + ConteudoTag.Replace(".", System.Globalization.NumberFormatInfo.CurrentInfo.NumberDecimalSeparator));
                            }
                        }

                    case TpcnTipoCampo.tcInt:
                        if (string.IsNullOrEmpty(ConteudoTag) && returnNull)
                            return 100;
                        else
                            return Convert.ToInt32("0" + SomenteNumeros(ConteudoTag));

                    default:
                        return (trim ? ConteudoTag.Trim() : ConteudoTag);
                }
            }
            catch (Exception ex)
            {
                if (!string.IsNullOrEmpty(layout))
                    this.cMensagemErro += "Layout: " + this.layout.Replace(prefix, "") + Environment.NewLine;
                this.cMensagemErro += string.Format("Segmento [{0}]: tag <{1}> Conteudo: {2}\r\n" +
                                                    "\tLinha: {3}: Conteudo do segmento: {4}\r\n\tMensagem de erro: {5}",
                                                    this.FSegmento, tag, ConteudoTag, this.context.LinhaLida + 1, this.Registro.Substring(1),
                                                    ex.Message) + Environment.NewLine;
                return RetornarValorPadraoDoCampo(Tipo);
            }
        }


        private static object RetornarValorPadraoDoCampo(TpcnTipoCampo tipo)
        {
            switch (tipo)
            {
                    case TpcnTipoCampo.tcHor:
                    case TpcnTipoCampo.tcDatYYYY_MM_DD:
                    case TpcnTipoCampo.tcDatYYYYMMDD:
                    case TpcnTipoCampo.tcDatHor:
                        return DateTime.MinValue;

                    case TpcnTipoCampo.tcDouble2:
                    case TpcnTipoCampo.tcDouble3:
                    case TpcnTipoCampo.tcDouble4:
                    case TpcnTipoCampo.tcDouble5:
                    case TpcnTipoCampo.tcDouble6:
                    case TpcnTipoCampo.tcDouble7:
                    case TpcnTipoCampo.tcDouble8:
                    case TpcnTipoCampo.tcDouble9:
                    case TpcnTipoCampo.tcDouble10:
                    case TpcnTipoCampo.tcDec4:
                    case TpcnTipoCampo.tcDec10:
                        return 0.0;

                    case TpcnTipoCampo.tcInt:
                        return 0;

                    default:
                        return "";

            }
        }

        private int CasasDecimais75
        {
            get
            {
                return 7;
            }
        }
        private TpcnTipoCampo TipoCampo42
        {
            get
            {
                return TpcnTipoCampo.tcDouble4;
            }
        }


        private void AdicionarDefensivoAgropecuario()
        {
            if (this.nfeOficial.InfNFeField.Agropecuario == null) this.nfeOficial.InfNFeField.Agropecuario = new DFeNFe.Agropecuario();
            if (this.nfeOficial.InfNFeField.Agropecuario.Defensivo == null) this.nfeOficial.InfNFeField.Agropecuario.Defensivo = new List<DFeNFe.Defensivo>();
            this.nfeOficial.InfNFeField.Agropecuario.Defensivo.Add(new DFeNFe.Defensivo
            {
                NReceituario = this.LerString(XmlTag<DFeNFe.Defensivo>(nameof(DFeNFe.Defensivo.NReceituario)), ObOp.Obrigatorio, 1, 30),
                CPFRespTec = this.LerString(XmlTag<DFeNFe.Defensivo>(nameof(DFeNFe.Defensivo.CPFRespTec)), ObOp.Obrigatorio, 11, 11)
            });
        }

        private void ProcessarGuiaTransitoAgropecuario()
        {
            if (this.nfeOficial.InfNFeField.Agropecuario == null) this.nfeOficial.InfNFeField.Agropecuario = new DFeNFe.Agropecuario();
            this.nfeOficial.InfNFeField.Agropecuario.GuiaTransito = new DFeNFe.GuiaTransito
            {
                TpGuia = (TipoGuiaTransito)this.LerInt32(XmlTag<DFeNFe.GuiaTransito>(nameof(DFeNFe.GuiaTransito.TpGuia)), ObOp.Obrigatorio, 1, 1),
                UFGuia = (UFBrasil)Enum.Parse(typeof(UFBrasil), this.LerString(XmlTag<DFeNFe.GuiaTransito>(nameof(DFeNFe.GuiaTransito.UFGuia)), ObOp.Obrigatorio, 2, 2), true),
                SerieGuia = VazioParaNulo(this.LerString(XmlTag<DFeNFe.GuiaTransito>(nameof(DFeNFe.GuiaTransito.SerieGuia)), ObOp.Opcional, 1, 9)),
                NGuia = this.LerString(XmlTag<DFeNFe.GuiaTransito>(nameof(DFeNFe.GuiaTransito.NGuia)), ObOp.Obrigatorio, 1, 9)
            };
        }
        private void ProcessarCana()
        {
            this.nfeOficial.InfNFeField.Cana = new DFeNFe.Cana
            {
                Safra = this.LerString(XmlTag<DFeNFe.Cana>(nameof(DFeNFe.Cana.Safra)), ObOp.Obrigatorio, 4, 9),
                Ref = this.LerString(NFeTxtFieldNames.Referencia, ObOp.Obrigatorio, 7, 7),
                QTotMes = this.LerDouble(TpcnTipoCampo.tcDouble10, XmlTag<DFeNFe.Cana>(nameof(DFeNFe.Cana.QTotMes)), ObOp.Obrigatorio, 11),
                QTotAnt = this.LerDouble(TpcnTipoCampo.tcDouble10, XmlTag<DFeNFe.Cana>(nameof(DFeNFe.Cana.QTotAnt)), ObOp.Obrigatorio, 11),
                QTotGer = this.LerDouble(TpcnTipoCampo.tcDouble10, XmlTag<DFeNFe.Cana>(nameof(DFeNFe.Cana.QTotGer)), ObOp.Obrigatorio, 11),
                VFor = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.Cana>(nameof(DFeNFe.Cana.VFor)), ObOp.Obrigatorio, 15),
                VTotDed = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.Cana>(nameof(DFeNFe.Cana.VTotDed)), ObOp.Obrigatorio, 15),
                VLiqFor = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.Cana>(nameof(DFeNFe.Cana.VLiqFor)), ObOp.Obrigatorio, 15)
            };
        }
        private void ProcessarReferenciasDaIdentificacao()
        {
            switch (this.FSegmento.ToUpper())
            {
                case "B13":
                case "BA02":
                    // Grupo da TAG <ide><NFref><refNFe>
                    #region <ide><NFref><refNFe>

                    identificacaoOficial.NFref.Add(new DFeNFe.NFref
                    {
                        RefNFe = this.LerString(XmlTag<DFeNFe.NFref>(nameof(DFeNFe.NFref.RefNFe)), ObOp.Obrigatorio, 44, 44)
                    });

                    #endregion
                    break;

                case "B14":
                case "BA03":
                    // Grupo da TAG <ide><NFref><RefNF>
                    #region <ide><NFref><RefNF>
                    {
                        identificacaoOficial.NFref.Add(new DFeNFe.NFref
                        {
                            RefNF = new DFeNFe.RefNF
                            {
                                CUF = (UFBrasil)this.LerInt32(XmlTag<DFeNFe.Ide>(nameof(DFeNFe.Ide.CUF)), ObOp.Obrigatorio, 2, 2),
                                AAMM = this.LerString(XmlTag<DFeNFe.RefNF>(nameof(DFeNFe.RefNF.AAMM)), ObOp.Obrigatorio, 4, 4),
                                CNPJ = this.LerString(XmlTag<DFeNFe.RefNF>(nameof(DFeNFe.RefNF.CNPJ)), ObOp.Obrigatorio, 14, 14),
                                Mod = this.LerString(XmlTag<DFeNFe.Ide>(nameof(DFeNFe.Ide.Mod)), ObOp.Obrigatorio, 2, 2),
                                Serie = this.LerInt32(XmlTag<DFeNFe.Ide>(nameof(DFeNFe.Ide.Serie)), ObOp.Obrigatorio, 1, 3),
                                NNF = this.LerInt32(XmlTag<DFeNFe.Ide>(nameof(DFeNFe.Ide.NNF)), ObOp.Obrigatorio, 1, 9)
                            }
                        });
                    }
                    #endregion
                    break;

                case "BA10":
                case "B20A":
                    #region B20a | BA10
                    {
                        var item = new DFeNFe.NFref
                        {
                            RefNFP = new DFeNFe.RefNFP
                            {
                                CUF = (UFBrasil)this.LerInt32(XmlTag<DFeNFe.Ide>(nameof(DFeNFe.Ide.CUF)), ObOp.Obrigatorio, 2, 2),
                                AAMM = this.LerString(XmlTag<DFeNFe.RefNF>(nameof(DFeNFe.RefNF.AAMM)), ObOp.Obrigatorio, 4, 4),
                                IE = VazioParaNulo(this.LerString(XmlTag<DFeNFe.RefNFP>(nameof(DFeNFe.RefNFP.IE)), ObOp.Obrigatorio, 1, 14)),
                                Mod = this.LerString(XmlTag<DFeNFe.Ide>(nameof(DFeNFe.Ide.Mod)), ObOp.Obrigatorio, 2, 2),
                                Serie = this.LerInt32(XmlTag<DFeNFe.Ide>(nameof(DFeNFe.Ide.Serie)), ObOp.Obrigatorio, 1, 3),
                                NNF = this.LerInt32(XmlTag<DFeNFe.Ide>(nameof(DFeNFe.Ide.NNF)), ObOp.Obrigatorio, 1, 9)
                            }
                        };
                        identificacaoOficial.NFref.Add(item);
                        if (FSegmento.ToUpper().Equals("BA10"))
                        {
                            var refCTe = this.LerString(XmlTag<DFeNFe.NFref>(nameof(DFeNFe.NFref.RefCTe)), ObOp.Opcional, 44, 44);
                            if (!string.IsNullOrWhiteSpace(refCTe)) identificacaoOficial.NFref.Add(new DFeNFe.NFref { RefCTe = refCTe });
                        }
                    }
                    #endregion
                    break;

                case "B20D":
                case "BA13":
                    ObterUltimaReferenciaProdutor(FSegmento.ToUpper().Equals("B20D") ? "Segmento B20d sem segmento B20A" : "Segmento BA13 sem segmento BA10").CNPJ =
                        this.LerString(XmlTag<DFeNFe.RefNF>(nameof(DFeNFe.RefNF.CNPJ)), ObOp.Obrigatorio, 14, 14);
                    break;

                case "B20E":
                case "BA14":
                    ObterUltimaReferenciaProdutor(FSegmento.ToUpper().Equals("B20E") ? "Segmento B20e sem segmento B20A" : "Segmento BA14 sem segmento BA10").CPF =
                        this.LerString(XmlTag<DFeNFe.RefNFP>(nameof(DFeNFe.RefNFP.CPF)), ObOp.Obrigatorio, 11, 11);
                    break;

                case "BA19":
                case "B20I":
                    //layout = "§BA19|refCTe"; //ok
                    identificacaoOficial.NFref.Add(new DFeNFe.NFref
                    {
                        RefCTe = LerString(XmlTag<DFeNFe.NFref>(nameof(DFeNFe.NFref.RefCTe)), ObOp.Obrigatorio, 44, 44)
                    });
                    break;

                case "B20J":
                case "BA20":
                    //layout = prefix + this.FSegmento + "|mod|nECF|nCOO"; //ok
                    {
                        identificacaoOficial.NFref.Add(new DFeNFe.NFref
                        {
                            RefECF = new DFeNFe.RefECF
                            {
                                Mod = this.LerString(XmlTag<DFeNFe.Ide>(nameof(DFeNFe.Ide.Mod)), ObOp.Obrigatorio, 2, 2),
                                NECF = this.LerInt32(XmlTag<DFeNFe.RefECF>(nameof(DFeNFe.RefECF.NECF)), ObOp.Obrigatorio, 1, 3),
                                NCOO = this.LerInt32(XmlTag<DFeNFe.RefECF>(nameof(DFeNFe.RefECF.NCOO)), ObOp.Obrigatorio, 1, 6)
                            }
                        });
                    }
                    break;

                case "BB01":
                    {
                        //layout = BB01|tpEnteGov|pRedutor|tpOperGov|refDFeAnt|
                        var refDFeAnt = VazioParaNulo(this.LerString(XmlTag<DFeNFe.GCompraGov>(nameof(DFeNFe.GCompraGov.RefDFeAnt)), ObOp.Opcional, 44, 44));
                        identificacaoOficial.GCompraGov = new DFeNFe.GCompraGov
                        {
                            TpEnteGov = (TipoEnteGovernamental)this.LerInt32(XmlTag<DFeNFe.GCompraGov>(nameof(DFeNFe.GCompraGov.TpEnteGov)), ObOp.Obrigatorio, 1, 1),
                            PRedutor = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.GCompraGov>(nameof(DFeNFe.GCompraGov.PRedutor)), ObOp.Obrigatorio, 7),
                            TpOperGov = (TipoOperacaoEnteGovernamental)this.LerInt32(XmlTag<DFeNFe.GCompraGov>(nameof(DFeNFe.GCompraGov.TpOperGov)), ObOp.Obrigatorio, 1, 1),
                            RefDFeAnt = refDFeAnt == null ? null : new List<string> { refDFeAnt }
                        };
                    }
                    break;

                case "BB05":
                    //layout = BB05|refDFeAnt|
                    if (identificacaoOficial.GCompraGov == null)
                    {
                        throw new Exception("Segmento BB05 informado sem o segmento BB01.");
                    }

                    if (identificacaoOficial.GCompraGov.RefDFeAnt == null) identificacaoOficial.GCompraGov.RefDFeAnt = new List<string>();
                    identificacaoOficial.GCompraGov.RefDFeAnt.Add(this.LerString(XmlTag<DFeNFe.GCompraGov>(nameof(DFeNFe.GCompraGov.RefDFeAnt)), ObOp.Obrigatorio, 44, 44));
                    break;

                case "BC01":
                    //layout = BC01|refNFe|

                    if (identificacaoOficial.GPagAntecipado == null) identificacaoOficial.GPagAntecipado = new DFeNFe.GPagAntecipado { RefNFe = new List<string>() };
                    identificacaoOficial.GPagAntecipado.RefNFe.Add(this.LerString(XmlTag<DFeNFe.GPagAntecipado>(nameof(DFeNFe.GPagAntecipado.RefNFe)), ObOp.Obrigatorio, 44, 44));
                    break;
            }
        }

        private DFeNFe.RefNFP ObterUltimaReferenciaProdutor(string mensagem)
        {
            for (var i = identificacaoOficial.NFref.Count - 1; i >= 0; i--)
            {
                if (identificacaoOficial.NFref[i].RefNFP != null)
                {
                    return identificacaoOficial.NFref[i].RefNFP;
                }
            }

            throw new Exception(mensagem);
        }

        private void PrepararReferenciasDaIdentificacao()
        {
            if (identificacaoOficial.NFref == null || identificacaoOficial.NFref.Count == 0)
            {
                identificacaoOficial.NFref = null;
                return;
            }

            var referencias = new List<DFeNFe.NFref>();
            referencias.AddRange(identificacaoOficial.NFref.FindAll(x => !string.IsNullOrWhiteSpace(x.RefNFe)));
            referencias.AddRange(identificacaoOficial.NFref.FindAll(x => x.RefNF != null && x.RefNF.NNF > 0));
            referencias.AddRange(identificacaoOficial.NFref.FindAll(x => x.RefNFP != null && x.RefNFP.NNF > 0));
            referencias.AddRange(identificacaoOficial.NFref.FindAll(x => !string.IsNullOrWhiteSpace(x.RefCTe) && !x.RefCTe.StartsWith("00", StringComparison.Ordinal)));
            referencias.AddRange(identificacaoOficial.NFref.FindAll(x => x.RefECF != null && x.RefECF.NCOO > 0));
            identificacaoOficial.NFref = referencias.Count == 0 ? null : referencias;
        }

        private void ProcessarCabecalhoInicial()
        {
                    double v = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.EnviNFe>(nameof(DFeNFe.EnviNFe.Versao)), ObOp.Opcional, 6);
                    this.chave = this.LerString(NFeTxtFieldNames.Id, ObOp.Opcional, 0, 47);
                    // Alguns emissores informam apenas o tipo do documento (NFe ou NFCe) no campo reservado à chave.
                    if (string.Equals(this.chave, "NFe", StringComparison.OrdinalIgnoreCase) ||
                        string.Equals(this.chave, "NFCe", StringComparison.OrdinalIgnoreCase))
                    {
                        this.chave = string.Empty;
                    }
                    this.chave = NormalizarChaveDFe(this.chave);
                    if (!string.IsNullOrEmpty(this.chave) && this.chave.Length != 44)
                    {
                        throw new Exception("Chave de acesso inválida no segmento A");
                    }

                    if (Convert.ToDecimal(v) != 4.00M)
                    {
                        throw new Exception("Somente a versão 4.00 da NFe/NFCe é suportada");
                    }

                    versaoNFe = 4.00M;
        }

        private void ProcessarCodigoIndicadorLocalOperacao(int lenPipesRegistro)
        {
            if (nfeOficial == null)
            {
                throw new InvalidOperationException("B25d: informe o segmento B antes de cIndOp.");
            }

            if (identificacaoOficial.Mod != ModeloDFe.NFe)
            {
                throw new InvalidOperationException("B25d: cIndOp é permitido somente na NF-e modelo 55.");
            }

            if (identificacaoOficial.CIndOp != null)
            {
                throw new InvalidOperationException("B25d: cIndOp foi informado mais de uma vez na mesma nota.");
            }

            var codigo = this.LerString("cIndOp", ObOp.None, 0, 0);
            if (lenPipesRegistro != 2 || codigo.Length != 6)
            {
                throw new InvalidOperationException("B25d: cIndOp deve conter exatamente seis dígitos.");
            }

            foreach (var digito in codigo)
            {
                if (digito < '0' || digito > '9')
                {
                    throw new InvalidOperationException("B25d: cIndOp deve conter exatamente seis dígitos.");
                }
            }

            identificacaoOficial.CIndOp = codigo;
        }

        private void ProcessarIdentificacao(int lenPipesRegistro)
        {
            identificacaoOficial.CUF = (UFBrasil)this.LerInt32(XmlTag<DFeNFe.Ide>(nameof(DFeNFe.Ide.CUF)), ObOp.Obrigatorio, 2, 2);
            var codigoNumerico = this.LerInt32(XmlTag<DFeNFe.Ide>(nameof(DFeNFe.Ide.CNF)), ObOp.Opcional, 8, 8);
            identificacaoOficial.CNF = codigoNumerico > 0 ? codigoNumerico.ToString("00000000") : null;
            identificacaoOficial.NatOp = this.LerString(XmlTag<DFeNFe.Ide>(nameof(DFeNFe.Ide.NatOp)), ObOp.Obrigatorio, 1, 60);
            identificacaoOficial.Mod = (ModeloDFe)this.LerInt32(XmlTag<DFeNFe.Ide>(nameof(DFeNFe.Ide.Mod)), ObOp.Obrigatorio, 2, 2);
            identificacaoOficial.Serie = this.LerInt32(XmlTag<DFeNFe.Ide>(nameof(DFeNFe.Ide.Serie)), ObOp.Obrigatorio, 1, 3);
            identificacaoOficial.NNF = this.LerInt32(XmlTag<DFeNFe.Ide>(nameof(DFeNFe.Ide.NNF)), ObOp.Obrigatorio, 1, 9);

            var dataEmissao = this.LerString(XmlTag<DFeNFe.Ide>(nameof(DFeNFe.Ide.DhEmi)), ObOp.Obrigatorio, 19, 25);
            var dataSaida = this.LerString(XmlTag<DFeNFe.Ide>(nameof(DFeNFe.Ide.DhSaiEnt)), ObOp.Opcional, 0, 25);
            var destinoOperacao = this.LerInt32(XmlTag<DFeNFe.Ide>(nameof(DFeNFe.Ide.IdDest)), ObOp.Obrigatorio, 1, 1);
            if (string.IsNullOrEmpty(dataEmissao) || Convert.ToDateTime(dataEmissao).Year == 1 || dataEmissao.EndsWith("00:00"))
            {
                throw new Exception("Data de emissão da nota inválida");
            }
            if (!string.IsNullOrEmpty(dataSaida) && Convert.ToDateTime(dataSaida).Year == 1)
            {
                throw new Exception("Data de saida da nota inválida");
            }

            identificacaoOficial.DhEmi = ConverterDataHora(dataEmissao);
            if (identificacaoOficial.Mod == ModeloDFe.NFe && !string.IsNullOrWhiteSpace(dataSaida))
            {
                identificacaoOficial.DhSaiEnt = ConverterDataHora(dataSaida);
            }
            identificacaoOficial.IdDest = identificacaoOficial.Mod == ModeloDFe.NFCe
                ? DestinoOperacao.OperacaoInterna
                : (DestinoOperacao)destinoOperacao;
            identificacaoOficial.TpNF = (TipoOperacao)this.LerInt32(XmlTag<DFeNFe.Ide>(nameof(DFeNFe.Ide.TpNF)), ObOp.Obrigatorio, 1, 1);
            identificacaoOficial.CMunFG = this.LerInt32(XmlTag<DFeNFe.Ide>(nameof(DFeNFe.Ide.CMunFG)), ObOp.Obrigatorio, 7, 7);
            identificacaoOficial.CMunFGIBS = this.LerInt32(XmlTag<DFeNFe.Ide>(nameof(DFeNFe.Ide.CMunFGIBS)), ObOp.Opcional, 7, 7);
            identificacaoOficial.TpImp = (FormatoImpressaoDANFE)this.LerInt32(XmlTag<DFeNFe.Ide>(nameof(DFeNFe.Ide.TpImp)), ObOp.Obrigatorio, 1, 1);
            identificacaoOficial.TpEmis = (TipoEmissao)this.LerInt32(XmlTag<DFeNFe.Ide>(nameof(DFeNFe.Ide.TpEmis)), ObOp.Obrigatorio, 1, 1);
            identificacaoOficial.CDV = this.LerInt32(XmlTag<DFeNFe.Ide>(nameof(DFeNFe.Ide.CDV)), ObOp.Opcional, 1, 1);
            this.cDvInformado = identificacaoOficial.CDV != 0;
            identificacaoOficial.TpAmb = (TipoAmbiente)this.LerInt32(XmlTag<DFeNFe.Ide>(nameof(DFeNFe.Ide.TpAmb)), ObOp.Obrigatorio, 1, 1);
            identificacaoOficial.FinNFe = (FinalidadeNFe)this.LerInt32(XmlTag<DFeNFe.Ide>(nameof(DFeNFe.Ide.FinNFe)), ObOp.Obrigatorio, 1, 1);

            var tipoDebito = this.LerInt32(XmlTag<DFeNFe.Ide>(nameof(DFeNFe.Ide.TpNFDebito)), ObOp.Opcional, 2, 2, true);
            identificacaoOficial.TpNFDebito = ObterEnumOpcional(tipoDebito, (TipoNFDebito)(-1));
            var tipoCredito = this.LerInt32(XmlTag<DFeNFe.Ide>(nameof(DFeNFe.Ide.TpNFCredito)), ObOp.Opcional, 2, 2, true);
            identificacaoOficial.TpNFCredito = ObterEnumOpcional(tipoCredito, (TipoNFCredito)(-1));
            identificacaoOficial.IndFinal = (SimNao)this.LerInt32(XmlTag<DFeNFe.Ide>(nameof(DFeNFe.Ide.IndFinal)), ObOp.Obrigatorio, 1, 1);
            identificacaoOficial.IndPres = (IndicadorPresenca)this.LerInt32(XmlTag<DFeNFe.Ide>(nameof(DFeNFe.Ide.IndPres)), ObOp.Obrigatorio, 1, 1);

            if (lenPipesRegistro >= 24)
            {
                var indicadorIntermediario = this.LerInt32(XmlTag<DFeNFe.Ide>(nameof(DFeNFe.Ide.IndIntermed)), ObOp.Opcional, 1, 1, true);
                identificacaoOficial.IndIntermed = ObterEnumOpcional(indicadorIntermediario, (IndicadorIntermediario)(-1));
            }

            identificacaoOficial.ProcEmi = (ProcessoEmissao)this.LerInt32(XmlTag<DFeNFe.Ide>(nameof(DFeNFe.Ide.ProcEmi)), ObOp.Obrigatorio, 1, 1);
            identificacaoOficial.VerProc = this.LerString(XmlTag<DFeNFe.Ide>(nameof(DFeNFe.Ide.VerProc)), ObOp.Obrigatorio, 1, 20);
            var dataContingencia = this.LerString(XmlTag<DFeNFe.Ide>(nameof(DFeNFe.Ide.DhCont)), ObOp.Opcional, 0, 25);
            if (!string.IsNullOrWhiteSpace(dataContingencia))
            {
                identificacaoOficial.DhCont = ConverterDataHora(dataContingencia);
            }
            identificacaoOficial.XJust = VazioParaNulo(this.LerString(XmlTag<DFeNFe.Ide>(nameof(DFeNFe.Ide.XJust)), ObOp.Opcional, 15, 256));

            if (lenPipesRegistro >= 28)
            {
                var previsaoEntrega = (DateTime)this.LerCampo(TpcnTipoCampo.tcDatYYYY_MM_DD, XmlTag<DFeNFe.Ide>(nameof(DFeNFe.Ide.DPrevEntrega)), ObOp.Opcional, 8, 10, true, false);
                if (identificacaoOficial.Mod == ModeloDFe.NFe && previsaoEntrega > DateTime.MinValue)
                {
                    identificacaoOficial.DPrevEntrega = previsaoEntrega;
                }
            }

            if (!string.IsNullOrEmpty(this.chave))
            {
                if (codigoNumerico == 0)
                {
                    identificacaoOficial.CNF = this.chave.Substring(35, 8);
                }
                if (identificacaoOficial.CDV == 0)
                {
                    identificacaoOficial.CDV = Convert.ToInt32(this.chave.Substring(this.chave.Length - 1, 1));
                    this.cDvInformado = true;
                }
            }

            this.nfeOficial = new DFeNFe.NFe
            {
                InfNFeField = new DFeNFe.InfNFe
                {
                    Versao = "4.00",
                    Ide = identificacaoOficial
                }
            };
        }

        /// <summary>
        /// LerRegistro
        /// </summary>
        private void ProcessarEmitente()
        {
            this.nfeOficial.InfNFeField.Emit = new DFeNFe.Emit();
            this.nfeOficial.InfNFeField.Emit.XNome = this.LerString(XmlTag<DFeNFe.Emit>(nameof(DFeNFe.Emit.XNome)), ObOp.Obrigatorio, 2, 60);
            this.nfeOficial.InfNFeField.Emit.XFant = VazioParaNulo(this.LerString(XmlTag<DFeNFe.Emit>(nameof(DFeNFe.Emit.XFant)), ObOp.Opcional, 1, 60));
            this.nfeOficial.InfNFeField.Emit.IE = this.LerString(XmlTag<DFeNFe.RefNFP>(nameof(DFeNFe.RefNFP.IE)), ObOp.Opcional, 0, 14);
            this.nfeOficial.InfNFeField.Emit.IEST = VazioParaNulo(this.LerString(XmlTag<DFeNFe.Emit>(nameof(DFeNFe.Emit.IEST)), ObOp.Opcional, 2, 14));
            this.nfeOficial.InfNFeField.Emit.IM = VazioParaNulo(this.LerString(XmlTag<DFeNFe.Emit>(nameof(DFeNFe.Emit.IM)), ObOp.Opcional, 1, 15));
            this.nfeOficial.InfNFeField.Emit.CNAE = VazioParaNulo(this.LerString(XmlTag<DFeNFe.Emit>(nameof(DFeNFe.Emit.CNAE)), ObOp.Opcional, 7, 7));
            this.nfeOficial.InfNFeField.Emit.CRT = (CRT)this.LerInt32(XmlTag<DFeNFe.Emit>(nameof(DFeNFe.Emit.CRT)), ObOp.Obrigatorio, 1, 1);
            this.nfeOficial.InfNFeField.Emit.ISUFEmit = VazioParaNulo(this.LerString(XmlTag<DFeNFe.Emit>(nameof(DFeNFe.Emit.ISUFEmit)), ObOp.Opcional, 8, 9));
        }

        private void ProcessarRegimeIbsCbsEmitente()
        {
            var codigo = this.LerString(XmlTag<DFeNFe.Emit>(nameof(DFeNFe.Emit.TpRegimeIBSCBS)), ObOp.Obrigatorio, 1, 1);
            if (codigo != "1" && codigo != "2" && codigo != "3" && codigo != "4")
            {
                throw new InvalidOperationException("C21: tpRegimeIBSCBS deve ser 1, 2, 3 ou 4.");
            }

            this.nfeOficial.InfNFeField.Emit.TpRegimeIBSCBS = (TipoRegimeIBSCBS)int.Parse(codigo, CultureInfo.InvariantCulture);
        }

        private DFeNFe.GIdentificacaoAdicional LerIdentificacaoAdicional()
        {
            var cpf = VazioParaNulo(this.LerString("CPFAdicional", ObOp.Opcional, 0, 11));
            var cnpj = VazioParaNulo(this.LerString("CNPJAdicional", ObOp.Opcional, 0, 14));
            if ((cpf == null) == (cnpj == null) ||
                (cpf != null && !System.Text.RegularExpressions.Regex.IsMatch(cpf, "^[0-9]{11}$")) ||
                (cnpj != null && !System.Text.RegularExpressions.Regex.IsMatch(cnpj, "^[0-9]{14}$")))
            {
                throw new InvalidOperationException(FSegmento + ": informe exatamente um documento, CPFAdicional (11 dígitos) ou CNPJAdicional (14 dígitos).");
            }

            return new DFeNFe.GIdentificacaoAdicional { CPFAdicional = cpf, CNPJAdicional = cnpj };
        }

        private void ProcessarIdentificacaoAdicionalEmitente()
        {
            this.nfeOficial.InfNFeField.Emit.GIdentificacaoAdicional = LerIdentificacaoAdicional();
        }

        private void ProcessarContranotaEmitente()
        {
            var codigo = this.LerInt32("cIndOpCN", ObOp.Obrigatorio, 1, 1);
            if (codigo < 1 || codigo > 5)
            {
                throw new InvalidOperationException("C23: cIndOpCN deve ser de 1 a 5.");
            }

            this.nfeOficial.InfNFeField.Emit.GContranotaPR = new DFeNFe.GContranotaPR
            {
                CIndOpCN = (TipoOperacaoContranotaPR)codigo
            };
        }

        private void ProcessarDocumentoEmitente()
        {
            this.nfeOficial.InfNFeField.Emit.CNPJ = this.LerString(XmlTag<DFeNFe.RefNF>(nameof(DFeNFe.RefNF.CNPJ)), ObOp.Obrigatorio, 14, 14);
        }

        private void ProcessarCpfEmitente()
        {
            this.nfeOficial.InfNFeField.Emit.CPF = this.LerString(XmlTag<DFeNFe.RefNFP>(nameof(DFeNFe.RefNFP.CPF)), ObOp.Obrigatorio, 11, 11);
        }

        private void ProcessarEnderecoEmitente()
        {
            this.nfeOficial.InfNFeField.Emit.EnderEmit = new DFeNFe.EnderEmit();
            this.nfeOficial.InfNFeField.Emit.EnderEmit.XLgr = this.LerString(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.XLgr)), ObOp.Obrigatorio, 1, 60);
            this.nfeOficial.InfNFeField.Emit.EnderEmit.Nro = this.LerString(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.Nro)), ObOp.Obrigatorio, 1, 60);
            this.nfeOficial.InfNFeField.Emit.EnderEmit.XCpl = VazioParaNulo(this.LerString(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.XCpl)), ObOp.Opcional, 1, 60));
            this.nfeOficial.InfNFeField.Emit.EnderEmit.XBairro = this.LerString(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.XBairro)), ObOp.Obrigatorio, 2, 60);
            this.nfeOficial.InfNFeField.Emit.EnderEmit.CMun = this.LerInt32(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.CMun)), ObOp.Obrigatorio, 7, 7);
            this.nfeOficial.InfNFeField.Emit.EnderEmit.XMun = this.LerString(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.XMun)), ObOp.Obrigatorio, 2, 60);
            this.nfeOficial.InfNFeField.Emit.EnderEmit.UF = (UFBrasil)Enum.Parse(typeof(UFBrasil), this.LerString(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.UF)), ObOp.Obrigatorio, 2, 2), true);
            var cep = this.LerInt32(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.CEP)), ObOp.Opcional, 0, 8);
            this.nfeOficial.InfNFeField.Emit.EnderEmit.CEP = cep > 0 ? cep.ToString("00000000") : null;
            this.nfeOficial.InfNFeField.Emit.EnderEmit.CPais = this.LerInt32(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.CPais)), ObOp.Obrigatorio, 4, 4);
            this.nfeOficial.InfNFeField.Emit.EnderEmit.XPais = VazioParaNulo(this.LerString(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.XPais)), ObOp.Opcional, 1, 60));
            this.nfeOficial.InfNFeField.Emit.EnderEmit.Fone = VazioParaNulo(this.LerString(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.Fone)), ObOp.Opcional, 6, 14));
        }
        private void ProcessarNotaAvulsa()
        {
            this.LerString(XmlTag<DFeNFe.RefNF>(nameof(DFeNFe.RefNF.CNPJ)), ObOp.Obrigatorio, 14, 14);
            this.LerString(XmlTag<DFeNFe.Avulsa>(nameof(DFeNFe.Avulsa.XOrgao)), ObOp.Obrigatorio, 1, 60);
            this.LerString(XmlTag<DFeNFe.Avulsa>(nameof(DFeNFe.Avulsa.Matr)), ObOp.Obrigatorio, 1, 60);
            this.LerString(XmlTag<DFeNFe.Avulsa>(nameof(DFeNFe.Avulsa.XAgente)), ObOp.Obrigatorio, 1, 60);
            this.LerString(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.Fone)), ObOp.Obrigatorio, 6, 14);
            this.LerString(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.UF)), ObOp.Obrigatorio, 2, 2);
            this.LerString(XmlTag<DFeNFe.Avulsa>(nameof(DFeNFe.Avulsa.NDAR)), ObOp.Obrigatorio, 1, 60);
            this.LerCampo(TpcnTipoCampo.tcDatYYYY_MM_DD, XmlTag<DFeNFe.Avulsa>(nameof(DFeNFe.Avulsa.DEmi)), ObOp.Obrigatorio, 10, 10, true, false);
            this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.Avulsa>(nameof(DFeNFe.Avulsa.VDAR)), ObOp.Obrigatorio, 15);
            this.LerString(XmlTag<DFeNFe.Avulsa>(nameof(DFeNFe.Avulsa.RepEmi)), ObOp.Obrigatorio, 1, 60);
            this.LerCampo(TpcnTipoCampo.tcDatYYYY_MM_DD, XmlTag<DFeNFe.Avulsa>(nameof(DFeNFe.Avulsa.DPag)), ObOp.Opcional, 10, 10, true, false);
        }
        private void ProcessarDestinatario()
        {
            destinatarioOficial.XNome = this.LerString(XmlTag<DFeNFe.Emit>(nameof(DFeNFe.Emit.XNome)), identificacaoOficial.Mod != ModeloDFe.NFe ? ObOp.Opcional : ObOp.Obrigatorio, 2, 60);
            if (versaoNFe >= 3)
            {
                var indicadorIE = this.LerInt32(XmlTag<DFeNFe.Dest>(nameof(DFeNFe.Dest.IndIEDest)), ObOp.Opcional, 0, 1);
                destinatarioOficial.IndIEDest = indicadorIE == 0
                    ? IndicadorIEDestinatario.NaoContribuinte
                    : (IndicadorIEDestinatario)indicadorIE;
            }
            destinatarioOficial.IE = VazioParaNulo(this.LerString(XmlTag<DFeNFe.RefNFP>(nameof(DFeNFe.RefNFP.IE)), ObOp.Opcional, 0, 14));
            destinatarioOficial.ISUF = VazioParaNulo(this.LerString(XmlTag<DFeNFe.Dest>(nameof(DFeNFe.Dest.ISUF)), ObOp.Opcional, 8, 9));
            if (versaoNFe >= 3)
                destinatarioOficial.IM = VazioParaNulo(this.LerString(XmlTag<DFeNFe.Emit>(nameof(DFeNFe.Emit.IM)), ObOp.Opcional, 1, 15));
            destinatarioOficial.Email = VazioParaNulo(this.LerString(XmlTag<DFeNFe.Dest>(nameof(DFeNFe.Dest.Email)), ObOp.Opcional, 1, 60));
        }

        private void ProcessarDocumentoDestinatario()
        {
            destinatarioOficial.CNPJ = VazioParaNulo(this.LerString(XmlTag<DFeNFe.RefNF>(nameof(DFeNFe.RefNF.CNPJ)), ObOp.Opcional, 14, 14));
        }

        private void ProcessarCpfDestinatario()
        {
            if (identificacaoOficial.Mod == ModeloDFe.NFCe)
                destinatarioOficial.CPF = VazioParaNulo(this.LerString(XmlTag<DFeNFe.RefNFP>(nameof(DFeNFe.RefNFP.CPF)), ObOp.Opcional, 11, 11));
            else
                destinatarioOficial.CPF = VazioParaNulo(this.LerString(XmlTag<DFeNFe.RefNFP>(nameof(DFeNFe.RefNFP.CPF)), ObOp.Obrigatorio, 11, 11));
        }

        private void ProcessarIdEstrangeiroDestinatario()
        {
            destinatarioOficial.IdEstrangeiro = this.LerString(XmlTag<DFeNFe.Dest>(nameof(DFeNFe.Dest.IdEstrangeiro)), ObOp.Opcional, 5, 20);
            if (string.IsNullOrEmpty(destinatarioOficial.IdEstrangeiro) && string.IsNullOrEmpty(destinatarioOficial.CPF)) destinatarioOficial.IdEstrangeiro = "NAO GERAR TAG";
        }

        private void ProcessarEnderecoDestinatario()
        {
            destinatarioOficial.EnderDest.XLgr = this.LerString(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.XLgr)), ObOp.Obrigatorio, 1, 60);
            destinatarioOficial.EnderDest.Nro = this.LerString(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.Nro)), ObOp.Obrigatorio, 1, 60);
            destinatarioOficial.EnderDest.XCpl = VazioParaNulo(this.LerString(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.XCpl)), ObOp.Opcional, 1, 60));
            destinatarioOficial.EnderDest.XBairro = this.LerString(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.XBairro)), ObOp.Obrigatorio, 1, 60);
            destinatarioOficial.EnderDest.CMun = this.LerInt32(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.CMun)), ObOp.Obrigatorio, 7, 7);
            destinatarioOficial.EnderDest.XMun = this.LerString(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.XMun)), ObOp.Obrigatorio, 2, 60);
            destinatarioOficial.EnderDest.UF = LerUF(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.UF)), ObOp.Obrigatorio).Value;
            var cep = this.LerInt32(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.CEP)), ObOp.Opcional, 0, 8);
            destinatarioOficial.EnderDest.CEP = cep > 0 ? cep.ToString("00000000") : null;
            destinatarioOficial.EnderDest.CPais = this.LerInt32(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.CPais)), ObOp.Obrigatorio, 2, 4);
            destinatarioOficial.EnderDest.XPais = VazioParaNulo(this.LerString(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.XPais)), ObOp.Opcional, 2, 60));
            destinatarioOficial.EnderDest.Fone = VazioParaNulo(this.LerString(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.Fone)), ObOp.Opcional, 6, 14));
        }

        private void ProcessarCibObraDestinatario()
        {
            destinatarioOficial.CCIBObra = this.LerString("cCIBObra", ObOp.Obrigatorio, 12, 12);
        }

        private void ProcessarIdentificacaoAdicionalDestinatario()
        {
            destinatarioOficial.GIdentificacaoAdicional = LerIdentificacaoAdicional();
        }
        private void ProcessarLocalRetirada(int lenPipesRegistro)
        {
            bool novo;
            if ((novo = lenPipesRegistro == 16 || versaoNFe >= 4))
            {
                retiradaOficial.CNPJ = VazioParaNulo(this.LerString(NFeTxtFieldNames.CnpjCpf, ObOp.Opcional, 0, 0));
                if (!string.IsNullOrEmpty(retiradaOficial.CNPJ) && retiradaOficial.CNPJ.Length == 11)
                {
                    retiradaOficial.CPF = retiradaOficial.CNPJ;
                    retiradaOficial.CNPJ = null;
                }
                retiradaOficial.XNome = VazioParaNulo(this.LerString(XmlTag<DFeNFe.Emit>(nameof(DFeNFe.Emit.XNome)), ObOp.Opcional, 2, 60));
            }
            retiradaOficial.XLgr = this.LerString(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.XLgr)), ObOp.Obrigatorio, 1, 60);
            retiradaOficial.Nro = this.LerString(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.Nro)), ObOp.Obrigatorio, 1, 60);
            retiradaOficial.XCpl = VazioParaNulo(this.LerString(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.XCpl)), ObOp.Opcional, 1, 60));
            retiradaOficial.XBairro = this.LerString(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.XBairro)), ObOp.Obrigatorio, 1, 60);
            retiradaOficial.CMun = this.LerInt32(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.CMun)), ObOp.Obrigatorio, 7, 7);
            retiradaOficial.XMun = this.LerString(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.XMun)), ObOp.Obrigatorio, 2, 60);
            retiradaOficial.UF = LerUF(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.UF)), ObOp.Obrigatorio).Value;
            if (novo)
            {
                retiradaOficial.CEP = VazioParaNulo(this.LerString(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.CEP)), ObOp.Opcional, 8, 8));
                retiradaOficial.CPais = this.LerInt32(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.CPais)), ObOp.Opcional, 4, 4);
                retiradaOficial.XPais = VazioParaNulo(this.LerString(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.XPais)), ObOp.Opcional, 2, 60));
                retiradaOficial.Fone = VazioParaNulo(this.LerString(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.Fone)), ObOp.Opcional, 6, 14));
                retiradaOficial.Email = VazioParaNulo(this.LerString(XmlTag<DFeNFe.Dest>(nameof(DFeNFe.Dest.Email)), ObOp.Opcional, 1, 60));
                retiradaOficial.IE = VazioParaNulo(this.LerString(XmlTag<DFeNFe.RefNFP>(nameof(DFeNFe.RefNFP.IE)), ObOp.Opcional, 2, 14));
            }
        }

        private void ProcessarDocumentoRetirada()
        {
            retiradaOficial.CNPJ = this.LerString(XmlTag<DFeNFe.RefNF>(nameof(DFeNFe.RefNF.CNPJ)), ObOp.Obrigatorio, 14, 14);
        }

        private void ProcessarCpfRetirada()
        {
            retiradaOficial.CPF = this.LerString(XmlTag<DFeNFe.RefNFP>(nameof(DFeNFe.RefNFP.CPF)), ObOp.Obrigatorio, 11, 11);
        }
        private void ProcessarLocalEntrega(int lenPipesRegistro)
        {
            bool novo;
            if ((novo = lenPipesRegistro == 16 || versaoNFe >= 4))
            {
                entregaOficial.CNPJ = VazioParaNulo(this.LerString(NFeTxtFieldNames.CnpjCpf, ObOp.Opcional, 0, 0));
                if (!string.IsNullOrEmpty(entregaOficial.CNPJ) && entregaOficial.CNPJ.Length == 11)
                {
                    entregaOficial.CPF = entregaOficial.CNPJ;
                    entregaOficial.CNPJ = null;
                }
                entregaOficial.XNome = VazioParaNulo(this.LerString(XmlTag<DFeNFe.Emit>(nameof(DFeNFe.Emit.XNome)), ObOp.Opcional, 2, 60));
            }
            entregaOficial.XLgr = this.LerString(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.XLgr)), ObOp.Obrigatorio, 1, 60);
            entregaOficial.Nro = this.LerString(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.Nro)), ObOp.Obrigatorio, 1, 60);
            entregaOficial.XCpl = VazioParaNulo(this.LerString(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.XCpl)), ObOp.Opcional, 1, 60));
            entregaOficial.XBairro = this.LerString(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.XBairro)), ObOp.Obrigatorio, 1, 60);
            entregaOficial.CMun = this.LerInt32(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.CMun)), ObOp.Obrigatorio, 7, 7);
            entregaOficial.XMun = this.LerString(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.XMun)), ObOp.Obrigatorio, 2, 60);
            entregaOficial.UF = LerUF(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.UF)), ObOp.Obrigatorio).Value;
            if (novo)
            {
                entregaOficial.CEP = VazioParaNulo(this.LerString(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.CEP)), ObOp.Opcional, 8, 8));
                entregaOficial.CPais = this.LerInt32(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.CPais)), ObOp.Opcional, 4, 4);
                entregaOficial.XPais = VazioParaNulo(this.LerString(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.XPais)), ObOp.Opcional, 2, 60));
                entregaOficial.Fone = VazioParaNulo(this.LerString(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.Fone)), ObOp.Opcional, 6, 14));
                entregaOficial.Email = VazioParaNulo(this.LerString(XmlTag<DFeNFe.Dest>(nameof(DFeNFe.Dest.Email)), ObOp.Opcional, 1, 60));
                entregaOficial.IE = VazioParaNulo(this.LerString(XmlTag<DFeNFe.RefNFP>(nameof(DFeNFe.RefNFP.IE)), ObOp.Opcional, 2, 14));
            }
        }

        private void ProcessarDocumentoEntrega()
        {
            entregaOficial.CNPJ = this.LerString(XmlTag<DFeNFe.RefNF>(nameof(DFeNFe.RefNF.CNPJ)), ObOp.Obrigatorio, 14, 14);
        }

        private void ProcessarCpfEntrega()
        {
            entregaOficial.CPF = this.LerString(XmlTag<DFeNFe.RefNFP>(nameof(DFeNFe.RefNFP.CPF)), ObOp.Obrigatorio, 11, 11);
        }

        private void AdicionarAutorizacaoXmlCnpj()
        {
            autorizadosXmlOficiais.Add(new DFeNFe.AutXML
            {
                CNPJ = this.LerString(XmlTag<DFeNFe.RefNF>(nameof(DFeNFe.RefNF.CNPJ)), ObOp.Obrigatorio, 14, 14)
            });
        }

        private void AdicionarAutorizacaoXmlCpf()
        {
            autorizadosXmlOficiais.Add(new DFeNFe.AutXML
            {
                CPF = this.LerString(XmlTag<DFeNFe.RefNFP>(nameof(DFeNFe.RefNFP.CPF)), ObOp.Obrigatorio, 11, 11)
            });
        }
        private void IniciarItemDaNota(ref int nProd)
        {
            nProd = detalhesOficiais.Count;
            detalhesOficiais.Add(new DFeNFe.Det
            {
                NItem = this.LerInt32(NFeTxtFieldNames.NumeroItem, ObOp.Obrigatorio, 1, 3),
                InfAdProd = VazioParaNulo(this.LerString(XmlTag<DFeNFe.Det>(nameof(DFeNFe.Det.InfAdProd)), ObOp.Opcional, 0, 500, false)),
                Prod = new DFeNFe.Prod(),
                Imposto = new DFeNFe.Imposto()
            });
        }

        private void ProcessarValoresLiquidosProduto(int nProd)
        {
            var campos = Registro.Split('|');
            if (campos.Length < 4 || string.IsNullOrWhiteSpace(campos[1]) != string.IsNullOrWhiteSpace(campos[2]))
            {
                throw new InvalidOperationException("I11A: vUnComLiq e vProdLiq devem ser informados juntos.");
            }

            if (string.IsNullOrWhiteSpace(campos[1]))
            {
                throw new InvalidOperationException("I11A: informe vUnComLiq e vProdLiq ou omita o segmento.");
            }

            var produto = detalhesOficiais[nProd].Prod;
            produto.VUnComLiq = LerDecimal(TpcnTipoCampo.tcDec10, "vUnComLiq", ObOp.Obrigatorio, 21);
            produto.VProdLiq = LerDouble(TpcnTipoCampo.tcDouble2, "vProdLiq", ObOp.Obrigatorio, 15);
        }

        private void ProcessarDpiProduto(int nProd)
        {
            var dpi = this.LerString("nDPI", ObOp.Obrigatorio, 15, 15);
            if (!System.Text.RegularExpressions.Regex.IsMatch(dpi, "^20[0-9]{13}$"))
            {
                throw new InvalidOperationException("I11B: nDPI deve começar com 20 e conter 15 dígitos.");
            }

            detalhesOficiais[nProd].Prod.NDPI = dpi;
        }

        private void ProcessarIcmsPrevistoPagtoAntecip(int nProd)
        {
            detalhesOficiais[nProd].Imposto.ICMS = new DFeNFe.ICMS
            {
                ICMSPrevistoPagtoAntecip = new DFeNFe.ICMSPrevistoPagtoAntecip
                {
                    VICMSPrevisto = LerDouble(TpcnTipoCampo.tcDouble2, "vICMSPrevisto", ObOp.Obrigatorio, 15)
                }
            };
        }

        private void ProcessarValorLiquidoTotal()
        {
            totalOficial.VProdLiqTot = LerDouble(TpcnTipoCampo.tcDouble2, "vProdLiqTot", ObOp.Obrigatorio, 15);
        }

        private void ProcessarPagamentoVinculado()
        {
            var numeroInformado = Registro.Split('|')[1].Trim();
            var pagamento = new DFeNFe.GPgto
            {
                NPag = LerInt32("nPag", ObOp.Obrigatorio, 1, 3),
                IdTransacao = LerString("idTransacao", ObOp.Obrigatorio, 2, 35),
                TpMeioPgto = LerString("tpMeioPgto", ObOp.Obrigatorio, 2, 2),
                CNPJReceb = LerString("CNPJReceb", ObOp.Obrigatorio, 14, 14),
                CNPJBasePSP = LerString("CNPJBasePSP", ObOp.Obrigatorio, 8, 8)
            };

            if (pagamento.NPag < 1 || pagamento.NPag > 990 ||
                numeroInformado != pagamento.NPag.ToString(CultureInfo.InvariantCulture))
            {
                throw new InvalidOperationException("YV01: nPag deve estar entre 1 e 990, sem zeros à esquerda.");
            }

            if (pagamento.TpMeioPgto?.Length != 2 || !SomenteDigitos(pagamento.TpMeioPgto))
            {
                throw new InvalidOperationException("YV01: tpMeioPgto deve conter dois dígitos.");
            }

            if (pagamento.CNPJReceb?.Length != 14 ||
                !SomenteLetrasMaiusculasOuDigitos(pagamento.CNPJReceb.Substring(0, 12)) ||
                !SomenteDigitos(pagamento.CNPJReceb.Substring(12, 2)))
            {
                throw new InvalidOperationException("YV01: CNPJReceb deve conter 12 letras maiúsculas ou dígitos, seguidos de dois dígitos.");
            }

            if (pagamento.CNPJBasePSP?.Length != 8 || !SomenteLetrasMaiusculasOuDigitos(pagamento.CNPJBasePSP))
            {
                throw new InvalidOperationException("YV01: CNPJBasePSP deve conter oito letras maiúsculas ou dígitos.");
            }

            if (nfeOficial.InfNFeField.GPgtoVinc == null)
            {
                nfeOficial.InfNFeField.GPgtoVinc = new DFeNFe.GPgtoVinc { GPgto = new List<DFeNFe.GPgto>() };
            }

            nfeOficial.InfNFeField.GPgtoVinc.GPgto.Add(pagamento);
        }

        private static bool SomenteDigitos(string valor)
        {
            if (string.IsNullOrEmpty(valor)) return false;
            foreach (var caracter in valor)
            {
                if (caracter < '0' || caracter > '9') return false;
            }

            return true;
        }

        private static bool SomenteLetrasMaiusculasOuDigitos(string valor)
        {
            if (string.IsNullOrEmpty(valor)) return false;
            foreach (var caracter in valor)
            {
                if (caracter < '0' || caracter > '9')
                {
                    if (caracter < 'A' || caracter > 'Z') return false;
                }
            }

            return true;
        }

        private void ProcessarProduto(int nProd, int lenPipesRegistro)
        {
            var produto = detalhesOficiais[nProd].Prod;
            produto.CProd = this.LerString(XmlTag<DFeNFe.Prod>(nameof(DFeNFe.Prod.CProd)), ObOp.Obrigatorio, 1, 60);
            produto.CEAN = this.LerString(XmlTag<DFeNFe.Prod>(nameof(DFeNFe.Prod.CEAN)), ObOp.Obrigatorio, 0, 14);
            if (lenPipesRegistro >= 30)
            {
                produto.CBarra = VazioParaNulo(this.LerString(XmlTag<DFeNFe.Prod>(nameof(DFeNFe.Prod.CBarra)), ObOp.Opcional, 0, 30));
            }

            var descricao = this.LerString(XmlTag<DFeNFe.Prod>(nameof(DFeNFe.Prod.XProd)), ObOp.Obrigatorio, 1, 120);
            produto.XProd = identificacaoOficial.TpAmb == TipoAmbiente.Homologacao &&
                identificacaoOficial.Mod == ModeloDFe.NFCe && detalhesOficiais[nProd].NItem == 1
                    ? "NOTA FISCAL EMITIDA EM AMBIENTE DE HOMOLOGACAO - SEM VALOR FISCAL"
                    : descricao;
            produto.NCM = this.LerString(XmlTag<DFeNFe.Prod>(nameof(DFeNFe.Prod.NCM)), ObOp.Obrigatorio, 2, 8);
            var nve = this.LerString(XmlTag<DFeNFe.Prod>(nameof(DFeNFe.Prod.NVE)), ObOp.Opcional, 0, 6);
            produto.NVE = string.IsNullOrWhiteSpace(nve) ? null : new List<string> { nve };
            var cest = this.LerInt32(XmlTag<DFeNFe.Prod>(nameof(DFeNFe.Prod.CEST)), ObOp.Opcional, 0, 7);
            produto.CEST = cest > 0 ? cest.ToString("0000000") : null;

            switch (this.LerString(XmlTag<DFeNFe.Prod>(nameof(DFeNFe.Prod.IndEscala)), ObOp.Opcional, 1, 1))
            {
                case "S":
                    produto.IndEscala = IndicadorEscalaRelevante.Sim;
                    break;
                case "N":
                    produto.IndEscala = IndicadorEscalaRelevante.Nao;
                    break;
                default:
                    produto.IndEscala = ObterEnumOpcional(-1, (IndicadorEscalaRelevante)(-1));
                    break;
            }

            produto.CNPJFab = VazioParaNulo(this.LerString(XmlTag<DFeNFe.Prod>(nameof(DFeNFe.Prod.CNPJFab)), ObOp.Opcional, 0, 14));
            produto.CBenef = VazioParaNulo(this.LerString(XmlTag<DFeNFe.Prod>(nameof(DFeNFe.Prod.CBenef)), ObOp.Opcional, 0, 10));
            produto.EXTIPI = VazioParaNulo(this.LerString(XmlTag<DFeNFe.Prod>(nameof(DFeNFe.Prod.EXTIPI)), ObOp.Opcional, 2, 3));
            produto.CFOP = this.LerString(XmlTag<DFeNFe.Prod>(nameof(DFeNFe.Prod.CFOP)), ObOp.Obrigatorio, 4, 4);
            produto.UCom = this.LerString(XmlTag<DFeNFe.Prod>(nameof(DFeNFe.Prod.UCom)), ObOp.Obrigatorio, 1, 6);
            produto.QCom = decimal.Round(this.LerDecimal(TpcnTipoCampo.tcDec4, XmlTag<DFeNFe.Prod>(nameof(DFeNFe.Prod.QCom)), ObOp.Obrigatorio, 11), 4);
            produto.VUnCom = decimal.Round(this.LerDecimal(TpcnTipoCampo.tcDec10, XmlTag<DFeNFe.Prod>(nameof(DFeNFe.Prod.VUnCom)), ObOp.Opcional, 21), 10);
            produto.VProd = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.Prod>(nameof(DFeNFe.Prod.VProd)), ObOp.Obrigatorio, 15);
            produto.CEANTrib = this.LerString(XmlTag<DFeNFe.Prod>(nameof(DFeNFe.Prod.CEANTrib)), ObOp.Obrigatorio, 0, 14);
            if (lenPipesRegistro >= 30)
            {
                produto.CBarraTrib = VazioParaNulo(this.LerString(XmlTag<DFeNFe.Prod>(nameof(DFeNFe.Prod.CBarraTrib)), ObOp.Opcional, 0, 30));
            }
            produto.UTrib = this.LerString(XmlTag<DFeNFe.Prod>(nameof(DFeNFe.Prod.UTrib)), ObOp.Obrigatorio, 1, 6);
            produto.QTrib = decimal.Round(this.LerDecimal(TpcnTipoCampo.tcDec4, XmlTag<DFeNFe.Prod>(nameof(DFeNFe.Prod.QTrib)), ObOp.Obrigatorio, 15), 4);
            produto.VUnTrib = decimal.Round(this.LerDecimal(TpcnTipoCampo.tcDec10, XmlTag<DFeNFe.Prod>(nameof(DFeNFe.Prod.VUnTrib)), ObOp.Obrigatorio, 21), 10);
            produto.VFrete = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.Prod>(nameof(DFeNFe.Prod.VFrete)), ObOp.Opcional, 15);
            produto.VSeg = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.Prod>(nameof(DFeNFe.Prod.VSeg)), ObOp.Opcional, 15);
            produto.VDesc = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.Prod>(nameof(DFeNFe.Prod.VDesc)), ObOp.Opcional, 15);
            produto.VOutro = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.Prod>(nameof(DFeNFe.Prod.VOutro)), ObOp.Opcional, 15);
            produto.IndTot = (SimNao)this.LerInt32(XmlTag<DFeNFe.Prod>(nameof(DFeNFe.Prod.IndTot)), ObOp.Obrigatorio, 1, 1);
            produto.XPed = VazioParaNulo(this.LerString(XmlTag<DFeNFe.Prod>(nameof(DFeNFe.Prod.XPed)), ObOp.Opcional, 1, 15));
            produto.NItemPed = VazioParaNulo(this.LerString(XmlTag<DFeNFe.Prod>(nameof(DFeNFe.Prod.NItemPed)), ObOp.Opcional, 0, 6));
            produto.NFCI = VazioParaNulo(this.LerString(XmlTag<DFeNFe.Prod>(nameof(DFeNFe.Prod.NFCI)), ObOp.Opcional, 0, 255));
        }

        private void ProcessarAtividadeSimplesNacional(int nProd)
        {
            var codigo = this.LerString(XmlTag<DFeNFe.Prod>(nameof(DFeNFe.Prod.CAtivSN)), ObOp.Obrigatorio, 2, 2);
            if (codigo != "01" && codigo != "02" && codigo != "03" && codigo != "04" && codigo != "90")
            {
                throw new InvalidOperationException("I17A: cAtivSN deve ser 01, 02, 03, 04 ou 90.");
            }

            detalhesOficiais[nProd].Prod.CAtivSN = (CodigoAtividadeSimplesNacional)int.Parse(codigo, CultureInfo.InvariantCulture);
        }

        private void AdicionarCreditoPresumido(int nProd)
        {
            var produto = detalhesOficiais[nProd].Prod;
            if (produto.GCred == null) produto.GCred = new List<DFeNFe.GCred>();
            produto.GCred.Add(new DFeNFe.GCred
            {
                CCredPresumido = this.LerString(XmlTag<DFeNFe.GCred>(nameof(DFeNFe.GCred.CCredPresumido)), ObOp.Obrigatorio, 8, 10),
                PCredPresumido = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.GCred>(nameof(DFeNFe.GCred.PCredPresumido)), ObOp.Obrigatorio, 8),
                VCredPresumido = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GCred>(nameof(DFeNFe.GCred.VCredPresumido)), ObOp.Obrigatorio, 16)
            });
        }

        private void ProcessarNveProduto(int nProd)
        {
            var nve = this.LerString(XmlTag<DFeNFe.Prod>(nameof(DFeNFe.Prod.NVE)), ObOp.Opcional, 0, 6);
            detalhesOficiais[nProd].Prod.NVE = string.IsNullOrWhiteSpace(nve) ? null : new List<string> { nve };
        }

        private void ProcessarCreditoPresumidoIbsZfm(int nProd)
        {
            var valor = this.LerString(XmlTag<DFeNFe.Prod>(nameof(DFeNFe.Prod.TpCredPresIBSZFM)), ObOp.Opcional, 1, 1);
            int codigo;
            detalhesOficiais[nProd].Prod.TpCredPresIBSZFM = ObterEnumOpcional(
                int.TryParse(valor, out codigo) ? codigo : -1, (TipoCreditoPresumidoIBSZFM)(-1));
        }

        private void ProcessarCestProduto(int nProd, int lenPipesRegistro)
        {
            var produto = detalhesOficiais[nProd].Prod;
            var cest = this.LerInt32(XmlTag<DFeNFe.Prod>(nameof(DFeNFe.Prod.CEST)), ObOp.Opcional, 0, 7);
            produto.CEST = cest > 0 ? cest.ToString("0000000") : null;
            if (lenPipesRegistro == 4)
            {
                var indicadorEscala = this.LerString(XmlTag<DFeNFe.Prod>(nameof(DFeNFe.Prod.IndEscala)), ObOp.Opcional, 1, 1);
                produto.IndEscala = string.Equals(indicadorEscala, "S", StringComparison.OrdinalIgnoreCase)
                    ? IndicadorEscalaRelevante.Sim
                    : string.Equals(indicadorEscala, "N", StringComparison.OrdinalIgnoreCase)
                        ? IndicadorEscalaRelevante.Nao
                        : ObterEnumOpcional(-1, (IndicadorEscalaRelevante)(-1));
                produto.CNPJFab = VazioParaNulo(this.LerString(XmlTag<DFeNFe.Prod>(nameof(DFeNFe.Prod.CNPJFab)), ObOp.Opcional, 0, 14));
            }
        }

        private void ProcessarBemMovelUsado(int nProd)
        {
            detalhesOficiais[nProd].Prod.IndBemMovelUsado = this.LerInt32(XmlTag<DFeNFe.Prod>(nameof(DFeNFe.Prod.IndBemMovelUsado)), ObOp.Opcional, 1, 1);
        }

        private void ProcessarIdentificacaoProduto(int nProd)
        {
            var tipoTexto = VazioParaNulo(this.LerString("tpIdentProd", ObOp.Opcional, 0, 2));
            var codigo = VazioParaNulo(this.LerString("cIdentProd", ObOp.Opcional, 0, 50));
            var automotorTexto = VazioParaNulo(this.LerString("indAutomotor", ObOp.Opcional, 0, 1));
            if (tipoTexto == null && codigo == null && automotorTexto == null)
            {
                throw new InvalidOperationException("I17B: informe ao menos um campo de identificação do produto.");
            }

            if (codigo != null && codigo.Length < 2)
            {
                throw new InvalidOperationException("I17B: cIdentProd deve ter de 2 a 50 caracteres.");
            }

            var produto = detalhesOficiais[nProd].Prod;
            var identificacao = produto.IdentProd ?? new DFeNFe.IdentProd();
            if (tipoTexto != null)
            {
                int tipo;
                if (!int.TryParse(tipoTexto, NumberStyles.None, CultureInfo.InvariantCulture, out tipo) ||
                    !Enum.IsDefined(typeof(TipoIdentificacaoProduto), tipo))
                {
                    throw new InvalidOperationException("I17B: tpIdentProd deve ser 01, 02, 03, 04, 05, 90, 91 ou 99.");
                }

                var tipoIdentificacao = (TipoIdentificacaoProduto)tipo;
                if (identificacao.ShouldSerializeTpIdentProd() && identificacao.TpIdentProd != tipoIdentificacao)
                {
                    throw new InvalidOperationException("I17B: tpIdentProd deve ser o mesmo em todos os registros do item.");
                }

                identificacao.TpIdentProd = tipoIdentificacao;
            }

            if (automotorTexto != null)
            {
                if (automotorTexto != "0" && automotorTexto != "1")
                {
                    throw new InvalidOperationException("I17B: indAutomotor deve ser 0 ou 1.");
                }

                var indicadorAutomotor = (SimNao)int.Parse(automotorTexto, CultureInfo.InvariantCulture);
                if (identificacao.ShouldSerializeIndAutomotor() && identificacao.IndAutomotor != indicadorAutomotor)
                {
                    throw new InvalidOperationException("I17B: indAutomotor deve ser o mesmo em todos os registros do item.");
                }

                identificacao.IndAutomotor = indicadorAutomotor;
            }

            if (codigo != null)
            {
                if (identificacao.CIdentProdList.Count >= 500)
                {
                    throw new InvalidOperationException("I17B: informe no máximo 500 códigos cIdentProd por item.");
                }

                identificacao.CIdentProdList.Add(codigo);
            }

            produto.IdentProd = identificacao;
        }
        private void AdicionarDeclaracaoImportacao(int nProd, int lenPipesRegistro)
        {
            var produto = detalhesOficiais[nProd].Prod;
            if (produto.DI == null) produto.DI = new List<DFeNFe.DI>();
            var item = new DFeNFe.DI
            {
                NDI = this.LerString(XmlTag<DFeNFe.DI>(nameof(DFeNFe.DI.NDI)), ObOp.Obrigatorio, 1, 15),
                DDI = (DateTime)this.LerCampo(TpcnTipoCampo.tcDatYYYY_MM_DD, XmlTag<DFeNFe.DI>(nameof(DFeNFe.DI.DDI)), ObOp.Obrigatorio, 10, 10, true, false),
                XLocDesemb = this.LerString(XmlTag<DFeNFe.DI>(nameof(DFeNFe.DI.XLocDesemb)), ObOp.Obrigatorio, 1, 60),
                UFDesemb = LerUF(XmlTag<DFeNFe.DI>(nameof(DFeNFe.DI.UFDesemb)), ObOp.Obrigatorio).Value,
                DDesemb = (DateTime)this.LerCampo(TpcnTipoCampo.tcDatYYYY_MM_DD, XmlTag<DFeNFe.DI>(nameof(DFeNFe.DI.DDesemb)), ObOp.Obrigatorio, 10, 10, true, false),
                TpViaTransp = (ViaTransporteInternacional)this.LerInt32(XmlTag<DFeNFe.DI>(nameof(DFeNFe.DI.TpViaTransp)), ObOp.Opcional, 1, 2),
                VAFRMM = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.DI>(nameof(DFeNFe.DI.VAFRMM)), ObOp.Opcional, 15),
                TpIntermedio = (FormaImportacaoIntermediacao)this.LerInt32(XmlTag<DFeNFe.DI>(nameof(DFeNFe.DI.TpIntermedio)), ObOp.Opcional, 1, 1),
                CNPJ = VazioParaNulo(this.LerString(XmlTag<DFeNFe.RefNF>(nameof(DFeNFe.RefNF.CNPJ)), ObOp.Opcional, 14, 14))
            };
            if (lenPipesRegistro >= 13)
            {
                item.CPF = VazioParaNulo(this.LerString(XmlTag<DFeNFe.RefNFP>(nameof(DFeNFe.RefNFP.CPF)), ObOp.Opcional, 11, 11));
            }
            var ufTerceiro = this.LerString(XmlTag<DFeNFe.DI>(nameof(DFeNFe.DI.UFTerceiro)), ObOp.Opcional, 2, 2);
#if INTEROP
            item.UFTerceiro = string.IsNullOrWhiteSpace(ufTerceiro) ? UFBrasil.NaoDefinido : (UFBrasil)Enum.Parse(typeof(UFBrasil), ufTerceiro, true);
#else
            item.UFTerceiro = string.IsNullOrWhiteSpace(ufTerceiro) ? null : (UFBrasil?)Enum.Parse(typeof(UFBrasil), ufTerceiro, true);
#endif
            item.CExportador = this.LerString(XmlTag<DFeNFe.DI>(nameof(DFeNFe.DI.CExportador)), ObOp.Obrigatorio, 1, 60);
            produto.DI.Add(item);
        }

        private void AdicionarAdicaoImportacao(int nProd)
        {
            var declaracoes = detalhesOficiais[nProd].Prod.DI;
            var declaracao = declaracoes[declaracoes.Count - 1];
            if (declaracao.Adi == null) declaracao.Adi = new List<DFeNFe.Adi>();
            var campos = Registro.Split('|');
            var numeroAdicao = this.LerInt32(XmlTag<DFeNFe.Adi>(nameof(DFeNFe.Adi.NAdicao)), ObOp.Opcional, 1, 3);
            if (campos.Length > 1 && !string.IsNullOrWhiteSpace(campos[1]) && numeroAdicao == 0)
            {
                throw new InvalidOperationException("I25: nAdicao deve ser de 1 a 999 ou ficar vazio para DUImp.");
            }

            var sequencialItem = this.LerInt32(XmlTag<DFeNFe.Adi>(nameof(DFeNFe.Adi.NSeqAdic)), ObOp.Obrigatorio, 1, 5);
            if (campos.Length > 2 && !string.IsNullOrWhiteSpace(campos[2]) && sequencialItem == 0)
            {
                throw new InvalidOperationException("I25: nSeqAdic deve ser de 1 a 99999.");
            }

            declaracao.Adi.Add(new DFeNFe.Adi
            {
                NAdicao = numeroAdicao,
                NSeqAdic = sequencialItem,
                CFabricante = this.LerString(XmlTag<DFeNFe.Adi>(nameof(DFeNFe.Adi.CFabricante)), ObOp.Obrigatorio, 1, 60),
                VDescDI = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.Adi>(nameof(DFeNFe.Adi.VDescDI)), ObOp.Opcional, 15),
                NDraw = VazioParaNulo(this.LerString(XmlTag<DFeNFe.Adi>(nameof(DFeNFe.Adi.NDraw)), ObOp.Opcional, 0, 20))
            });
        }

        private void AdicionarDetalheExportacao(int nProd)
        {
            var produto = detalhesOficiais[nProd].Prod;
            if (produto.DetExport == null) produto.DetExport = new List<DFeNFe.DetExport>();
            produto.DetExport.Add(new DFeNFe.DetExport { NDraw = VazioParaNulo(this.LerString(XmlTag<DFeNFe.Adi>(nameof(DFeNFe.Adi.NDraw)), ObOp.Opcional, 0, 11)) });
        }

        private void ProcessarExportacaoIndireta(int nProd)
        {
            var exportacoes = detalhesOficiais[nProd].Prod.DetExport;
            exportacoes[exportacoes.Count - 1].ExportInd = new DFeNFe.ExportInd
            {
                NRE = this.LerString(XmlTag<DFeNFe.ExportInd>(nameof(DFeNFe.ExportInd.NRE)), ObOp.Opcional, 1, 12),
                ChNFe = this.LerString(XmlTag<DFeNFe.ExportInd>(nameof(DFeNFe.ExportInd.ChNFe)), ObOp.Obrigatorio, 44, 44),
                QExport = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.ExportInd>(nameof(DFeNFe.ExportInd.QExport)), ObOp.Obrigatorio, 1, 15)
            };
        }

        private void AdicionarRastroProduto(int nProd)
        {
            var produto = detalhesOficiais[nProd].Prod;
            if (produto.Rastro == null) produto.Rastro = new List<DFeNFe.Rastro>();
            produto.Rastro.Add(new DFeNFe.Rastro
            {
                NLote = this.LerString(XmlTag<DFeNFe.Rastro>(nameof(DFeNFe.Rastro.NLote)), ObOp.Obrigatorio, 1, 20),
                QLote = this.LerDouble(TpcnTipoCampo.tcDouble3, XmlTag<DFeNFe.Rastro>(nameof(DFeNFe.Rastro.QLote)), ObOp.Obrigatorio, 11),
                DFab = (DateTime)this.LerCampo(TpcnTipoCampo.tcDatYYYY_MM_DD, XmlTag<DFeNFe.Rastro>(nameof(DFeNFe.Rastro.DFab)), ObOp.Obrigatorio, 10, 10, true, false),
                DVal = (DateTime)this.LerCampo(TpcnTipoCampo.tcDatYYYY_MM_DD, XmlTag<DFeNFe.Rastro>(nameof(DFeNFe.Rastro.DVal)), ObOp.Obrigatorio, 10, 10, true, false),
                CAgreg = VazioParaNulo(this.LerString(XmlTag<DFeNFe.Rastro>(nameof(DFeNFe.Rastro.CAgreg)), ObOp.Opcional, 0, 20))
            });
        }
        private void ProcessarResponsavelTecnico()
        {
            var responsavel = CriarResponsavelTecnico();
            responsavel.CNPJ = this.LerString(XmlTag<DFeNFe.RefNF>(nameof(DFeNFe.RefNF.CNPJ)), ObOp.Obrigatorio, 14, 14);
            responsavel.XContato = this.LerString("xContato", ObOp.Obrigatorio, 2, 60);
            responsavel.Email = this.LerString(XmlTag<DFeNFe.Dest>(nameof(DFeNFe.Dest.Email)), ObOp.Obrigatorio, 2, 60);
            responsavel.Fone = this.LerString(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.Fone)), ObOp.Obrigatorio, 6, 14);
            var idCsrt = this.LerInt32("idCSRT", ObOp.Opcional, 2, 2);
            responsavel.IdCSRT = idCsrt > 0 ? idCsrt.ToString("00") : null;
            DefinirCsrt(responsavel, VazioParaNulo(this.LerString("hashCSRT", ObOp.Opcional, 28, 28)));
        }

        private DFeNFe.InfRespTec CriarResponsavelTecnico()
        {
            return this.nfeOficial.InfNFeField.InfRespTec = new DFeNFe.InfRespTec();
        }
        private void ProcessarVeiculoNovo(int nProd)
        {
            detalhesOficiais[nProd].Prod.VeicProd = new DFeNFe.VeicProd
            {
                TpOp = (TipoOperacaoVeicNovo)this.LerInt32(XmlTag<DFeNFe.VeicProd>(nameof(DFeNFe.VeicProd.TpOp)), ObOp.Obrigatorio, 1, 1),
                Chassi = this.LerString(XmlTag<DFeNFe.VeicProd>(nameof(DFeNFe.VeicProd.Chassi)), ObOp.Obrigatorio, 17, 17),
                CCor = this.LerString(XmlTag<DFeNFe.VeicProd>(nameof(DFeNFe.VeicProd.CCor)), ObOp.Obrigatorio, 1, 4),
                XCor = this.LerString(XmlTag<DFeNFe.VeicProd>(nameof(DFeNFe.VeicProd.XCor)), ObOp.Obrigatorio, 1, 40),
                Pot = this.LerString(XmlTag<DFeNFe.VeicProd>(nameof(DFeNFe.VeicProd.Pot)), ObOp.Obrigatorio, 1, 4),
                Cilin = this.LerString(XmlTag<DFeNFe.VeicProd>(nameof(DFeNFe.VeicProd.Cilin)), ObOp.Obrigatorio, 1, 4),
                PesoL = this.LerString(XmlTag<DFeNFe.VeicProd>(nameof(DFeNFe.VeicProd.PesoL)), ObOp.Obrigatorio, 1, 9),
                PesoB = this.LerString(XmlTag<DFeNFe.VeicProd>(nameof(DFeNFe.VeicProd.PesoB)), ObOp.Obrigatorio, 1, 9),
                NSerie = this.LerString(XmlTag<DFeNFe.Arma>(nameof(DFeNFe.Arma.NSerie)), ObOp.Obrigatorio, 1, 9),
                TpComb = this.LerString(XmlTag<DFeNFe.VeicProd>(nameof(DFeNFe.VeicProd.TpComb)), ObOp.Obrigatorio, 1, 2),
                NMotor = this.LerString(XmlTag<DFeNFe.VeicProd>(nameof(DFeNFe.VeicProd.NMotor)), ObOp.Obrigatorio, 1, 21),
                CMT = this.LerString(XmlTag<DFeNFe.VeicProd>(nameof(DFeNFe.VeicProd.CMT)), ObOp.Obrigatorio, 1, 9),
                Dist = this.LerString(XmlTag<DFeNFe.VeicProd>(nameof(DFeNFe.VeicProd.Dist)), ObOp.Obrigatorio, 1, 4),
                AnoMod = this.LerInt32(XmlTag<DFeNFe.VeicProd>(nameof(DFeNFe.VeicProd.AnoMod)), ObOp.Obrigatorio, 4, 4).ToString("0000"),
                AnoFab = this.LerInt32(XmlTag<DFeNFe.VeicProd>(nameof(DFeNFe.VeicProd.AnoFab)), ObOp.Obrigatorio, 4, 4).ToString("0000"),
                TpPint = this.LerString(XmlTag<DFeNFe.VeicProd>(nameof(DFeNFe.VeicProd.TpPint)), ObOp.Obrigatorio, 1, 1),
                TpVeic = this.LerInt32(XmlTag<DFeNFe.VeicProd>(nameof(DFeNFe.VeicProd.TpVeic)), ObOp.Obrigatorio, 1, 2).ToString(),
                EspVeic = this.LerInt32(XmlTag<DFeNFe.VeicProd>(nameof(DFeNFe.VeicProd.EspVeic)), ObOp.Obrigatorio, 1, 1).ToString(),
                VIN = (CondicaoVIN)this.LerInt32(XmlTag<DFeNFe.VeicProd>(nameof(DFeNFe.VeicProd.VIN)), ObOp.Obrigatorio, 1, 1),
                CondVeic = (CondicaoVeiculo)this.LerInt32(XmlTag<DFeNFe.VeicProd>(nameof(DFeNFe.VeicProd.CondVeic)), ObOp.Obrigatorio, 1, 1),
                CMod = this.LerInt32(XmlTag<DFeNFe.VeicProd>(nameof(DFeNFe.VeicProd.CMod)), ObOp.Obrigatorio, 1, 6),
                CCorDENATRAN = this.LerInt32(XmlTag<DFeNFe.VeicProd>(nameof(DFeNFe.VeicProd.CCorDENATRAN)), ObOp.Obrigatorio, 1, 2).ToString("00"),
                Lota = this.LerInt32(XmlTag<DFeNFe.VeicProd>(nameof(DFeNFe.VeicProd.Lota)), ObOp.Obrigatorio, 1, 3),
                TpRest = (TipoRestricaoVeiculo)this.LerInt32(XmlTag<DFeNFe.VeicProd>(nameof(DFeNFe.VeicProd.TpRest)), ObOp.Obrigatorio, 1, 1)
            };
        }

        private void AdicionarMedicamento(int nProd)
        {
            if (detalhesOficiais[nProd].Prod.Med != null)
            {
                throw new NotSupportedException("A classe NFe da Unimake.DFe aceita somente um grupo med por produto.");
            }
            detalhesOficiais[nProd].Prod.Med = new DFeNFe.Med
            {
                CProdANVISA = LerString(XmlTag<DFeNFe.Med>(nameof(DFeNFe.Med.CProdANVISA)), ObOp.Obrigatorio, 1, 13),
                XMotivoIsencao = VazioParaNulo(LerString("xMotivoIsencao", ObOp.Opcional, 1, 255)),
                VPMC = LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.Med>(nameof(DFeNFe.Med.VPMC)), ObOp.Obrigatorio, 15)
            };
        }

        private void AdicionarArma(int nProd)
        {
            var produto = detalhesOficiais[nProd].Prod;
            if (produto.Arma == null) produto.Arma = new List<DFeNFe.Arma>();
            produto.Arma.Add(new DFeNFe.Arma
            {
                TpArma = (TipoArma)this.LerInt32(XmlTag<DFeNFe.Arma>(nameof(DFeNFe.Arma.TpArma)), ObOp.Obrigatorio, 1, 1),
                NSerie = LerString(XmlTag<DFeNFe.Arma>(nameof(DFeNFe.Arma.NSerie)), ObOp.Obrigatorio, 1, 15),
                NCano = LerString(XmlTag<DFeNFe.Arma>(nameof(DFeNFe.Arma.NCano)), ObOp.Obrigatorio, 1, 15),
                Descr = LerString(XmlTag<DFeNFe.Arma>(nameof(DFeNFe.Arma.Descr)), ObOp.Obrigatorio, 1, 256)
            });
        }

        private void ProcessarCombustivel(int nProd, int lenPipesRegistro)
        {
            var produto = detalhesOficiais[nProd].Prod;
            var combustivel = new DFeNFe.Comb
            {
                CProdANP = this.LerInt32(XmlTag<DFeNFe.Comb>(nameof(DFeNFe.Comb.CProdANP)), ObOp.Obrigatorio, 9, 9).ToString("000000000"),
                DescANP = this.LerString(XmlTag<DFeNFe.Comb>(nameof(DFeNFe.Comb.DescANP)), ObOp.Opcional, 2, 295),
                PGLP = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.Comb>(nameof(DFeNFe.Comb.PGLP)), ObOp.Opcional, 16),
                PGNn = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.Comb>(nameof(DFeNFe.Comb.PGNn)), ObOp.Opcional, 16),
                PGNi = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.Comb>(nameof(DFeNFe.Comb.PGNi)), ObOp.Opcional, 16),
                VPart = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.Comb>(nameof(DFeNFe.Comb.VPart)), ObOp.Opcional, 16),
                CODIF = VazioParaNulo(this.LerString(XmlTag<DFeNFe.Comb>(nameof(DFeNFe.Comb.CODIF)), ObOp.Opcional, 0, 21)),
                QTemp = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.Comb>(nameof(DFeNFe.Comb.QTemp)), ObOp.Opcional, 16),
                UFCons = LerUF(XmlTag<DFeNFe.Comb>(nameof(DFeNFe.Comb.UFCons)), ObOp.Obrigatorio).Value
            };

            if (lenPipesRegistro >= 11)
            {
                combustivel.PBio = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.Comb>(nameof(DFeNFe.Comb.PBio)), ObOp.Opcional, 15);
            }
            produto.Comb = new List<DFeNFe.Comb> { combustivel };
        }

        private void ProcessarEncerranteCombustivel(int nProd)
        {
            var combustivel = ObterCombustivel(nProd);
            combustivel.Encerrante = new DFeNFe.Encerrante
            {
                NBico = this.LerInt32(XmlTag<DFeNFe.Encerrante>(nameof(DFeNFe.Encerrante.NBico)), ObOp.Obrigatorio, 1, 3),
                NBomba = this.LerInt32(XmlTag<DFeNFe.Encerrante>(nameof(DFeNFe.Encerrante.NBomba)), ObOp.Opcional, 0, 3),
                NTanque = this.LerInt32(XmlTag<DFeNFe.Encerrante>(nameof(DFeNFe.Encerrante.NTanque)), ObOp.Obrigatorio, 1, 3),
                VEncIni = double.Parse(this.LerString(XmlTag<DFeNFe.Encerrante>(nameof(DFeNFe.Encerrante.VEncIni)), ObOp.Obrigatorio, 1, 15), CultureInfo.InvariantCulture),
                VEncFin = double.Parse(this.LerString(XmlTag<DFeNFe.Encerrante>(nameof(DFeNFe.Encerrante.VEncFin)), ObOp.Obrigatorio, 1, 15), CultureInfo.InvariantCulture)
            };
        }

        private void AdicionarOrigemCombustivel(int nProd)
        {
            var combustivel = ObterCombustivel(nProd);
            if (combustivel.OrigComb == null) combustivel.OrigComb = new List<DFeNFe.OrigComb>();
            combustivel.OrigComb.Add(new DFeNFe.OrigComb
            {
                IndImport = (IndicadorImportacao)this.LerInt32(XmlTag<DFeNFe.OrigComb>(nameof(DFeNFe.OrigComb.IndImport)), ObOp.Obrigatorio, 1, 1),
                CUFOrig = (UFBrasil)this.LerInt32(XmlTag<DFeNFe.OrigComb>(nameof(DFeNFe.OrigComb.CUFOrig)), ObOp.Obrigatorio, 2, 2),
                POrig = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.OrigComb>(nameof(DFeNFe.OrigComb.POrig)), ObOp.Obrigatorio, 15)
            });
        }

        private void ProcessarCideCombustivel(int nProd)
        {
            var quantidade = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.CIDE>(nameof(DFeNFe.CIDE.QBCProd)), ObOp.Obrigatorio, 16);
            var aliquota = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.CIDE>(nameof(DFeNFe.CIDE.VAliqProd)), ObOp.Obrigatorio, 15);
            var valor = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.CIDE>(nameof(DFeNFe.CIDE.VCIDE)), ObOp.Obrigatorio, 15);
            ObterCombustivel(nProd).CIDE = quantidade > 0 ? new DFeNFe.CIDE
            {
                QBCProd = quantidade,
                VAliqProd = aliquota,
                VCIDE = valor
            } : null;
        }
        private void ProcessarRecopi(int nProd)
        {
            detalhesOficiais[nProd].Prod.NRECOPI = VazioParaNulo(this.LerString(XmlTag<DFeNFe.Prod>(nameof(DFeNFe.Prod.NRECOPI)), ObOp.Opcional, 20, 20));
        }

        private DFeNFe.Comb ObterCombustivel(int nProd)
        {
            var combustiveis = detalhesOficiais[nProd].Prod.Comb;
            if (combustiveis == null || combustiveis.Count == 0)
            {
                throw new InvalidOperationException("Grupo de combustível não informado para o item.");
            }
            return combustiveis[combustiveis.Count - 1];
        }

        private void ProcessarTotalTributosItem(int nProd)
        {
            detalhesOficiais[nProd].Imposto.VTotTrib = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.Imposto>(nameof(DFeNFe.Imposto.VTotTrib)), ObOp.Opcional, 15);
        }
        private void ProcessarIcms00(int nProd)
        {
            var icms = new DFeNFe.ICMS00
            {
                Orig = (OrigemMercadoria)this.LerInt32(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.Orig)), ObOp.Obrigatorio, 1, 1),
                CST = this.LerString(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.CST)), ObOp.Obrigatorio, 2, 2),
                ModBC = (ModalidadeBaseCalculoICMS)this.LerInt32(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.ModBC)), ObOp.Obrigatorio, 1, 1),
                VBC = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.VBC)), ObOp.Obrigatorio, 15),
                PICMS = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.PICMS)), ObOp.Obrigatorio, this.CasasDecimais75),
                VICMS = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.VICMS)), ObOp.Obrigatorio, 15)
            };
            if (versaoNFe >= 4)
            {
                icms.PFCP = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.PFCP)), ObOp.Obrigatorio, 15);
                icms.VFCP = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.VFCP)), ObOp.Obrigatorio, 15);
            }
            if (icms.CST == "90")
            {
                // O legado seleciona o grupo XML pelo CST, mesmo quando o ERP envia o segmento N02.
                detalhesOficiais[nProd].Imposto.ICMS = new DFeNFe.ICMS
                {
                    ICMS90 = new DFeNFe.ICMS90
                    {
                        Orig = icms.Orig,
                        CST = icms.CST,
                        ModBC = icms.ModBC,
                        VBC = icms.VBC,
                        PICMS = icms.PICMS,
                        VICMS = icms.VICMS,
                        PFCP = icms.PFCP,
                        VFCP = icms.VFCP
                    }
                };
                return;
            }
            detalhesOficiais[nProd].Imposto.ICMS = new DFeNFe.ICMS { ICMS00 = icms };
        }

        private void ProcessarIcms02(int nProd)
        {
            detalhesOficiais[nProd].Imposto.ICMS = new DFeNFe.ICMS
            {
                ICMS02 = new DFeNFe.ICMS02
                {
                    Orig = (OrigemMercadoria)this.LerInt32(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.Orig)), ObOp.Obrigatorio, 1, 1),
                    CST = this.LerString(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.CST)), ObOp.Obrigatorio, 2, 2),
                    QBCMono = (decimal)this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.ICMS02>(nameof(DFeNFe.ICMS02.QBCMono)), ObOp.Opcional, 15),
                    AdRemICMS = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.ICMS02>(nameof(DFeNFe.ICMS02.AdRemICMS)), ObOp.Obrigatorio, 15),
                    VICMSMono = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS02>(nameof(DFeNFe.ICMS02.VICMSMono)), ObOp.Obrigatorio, 13)
                }
            };
        }
        private void ProcessarIcms10(int nProd, int lenPipesRegistro)
        {
            var icms = new DFeNFe.ICMS10
            {
                Orig = (OrigemMercadoria)this.LerInt32(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.Orig)), ObOp.Obrigatorio, 1, 1),
                CST = this.LerString(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.CST)), ObOp.Obrigatorio, 2, 2),
                ModBC = (ModalidadeBaseCalculoICMS)this.LerInt32(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.ModBC)), ObOp.Obrigatorio, 1, 1),
                VBC = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.VBC)), ObOp.Obrigatorio, 15),
                PICMS = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.PICMS)), ObOp.Obrigatorio, this.CasasDecimais75),
                VICMS = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.VICMS)), ObOp.Obrigatorio, 15),
                VBCFCP = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.VBCFCP)), ObOp.Obrigatorio, 15),
                PFCP = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.PFCP)), ObOp.Obrigatorio, 15),
                VFCP = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.VFCP)), ObOp.Obrigatorio, 15),
                ModBCST = (ModalidadeBaseCalculoICMSST)this.LerInt32(XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.ModBCST)), ObOp.Obrigatorio, 1, 1),
                PMVAST = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.PMVAST)), ObOp.Opcional, this.CasasDecimais75),
                PRedBCST = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.PRedBCST)), ObOp.Opcional, this.CasasDecimais75),
                VBCST = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.VBCST)), ObOp.Obrigatorio, 15),
                PICMSST = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.PICMSST)), ObOp.Obrigatorio, this.CasasDecimais75),
                VICMSST = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.VICMSST)), ObOp.Obrigatorio, 15),
                VBCFCPST = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.VBCFCPST)), ObOp.Obrigatorio, 15),
                PFCPST = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.PFCPST)), ObOp.Obrigatorio, 15),
                VFCPST = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.VFCPST)), ObOp.Obrigatorio, 15)
            };
            if (lenPipesRegistro >= 21)
            {
                icms.VICMSSTDeson = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.VICMSSTDeson)), ObOp.Opcional, 15);
                icms.MotDesICMSST = (MotivoDesoneracaoICMS)this.LerInt32(XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.MotDesICMSST)), ObOp.Opcional, 1, 2);
            }
            if ((icms.PMVAST ?? 0) <= 0) icms.PMVAST = null;
            if ((icms.PRedBCST ?? 0) <= 0) icms.PRedBCST = null;
            detalhesOficiais[nProd].Imposto.ICMS = new DFeNFe.ICMS { ICMS10 = icms };
        }

        private void ProcessarIcms15(int nProd)
        {
            detalhesOficiais[nProd].Imposto.ICMS = new DFeNFe.ICMS
            {
                ICMS15 = new DFeNFe.ICMS15
                {
                    Orig = (OrigemMercadoria)this.LerInt32(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.Orig)), ObOp.Obrigatorio, 1, 1),
                    CST = this.LerString(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.CST)), ObOp.Obrigatorio, 2, 2),
                    QBCMono = (decimal)this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.ICMS02>(nameof(DFeNFe.ICMS02.QBCMono)), ObOp.Opcional, 11),
                    AdRemICMS = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.ICMS02>(nameof(DFeNFe.ICMS02.AdRemICMS)), ObOp.Obrigatorio, 15),
                    VICMSMono = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS02>(nameof(DFeNFe.ICMS02.VICMSMono)), ObOp.Obrigatorio, 15),
                    QBCMonoReten = (decimal)this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.ICMS15>(nameof(DFeNFe.ICMS15.QBCMonoReten)), ObOp.Opcional, 11),
                    AdRemICMSReten = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.ICMS15>(nameof(DFeNFe.ICMS15.AdRemICMSReten)), ObOp.Obrigatorio, 15),
                    VICMSMonoReten = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS15>(nameof(DFeNFe.ICMS15.VICMSMonoReten)), ObOp.Obrigatorio, 15),
                    PRedAdRem = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS15>(nameof(DFeNFe.ICMS15.PRedAdRem)), ObOp.Obrigatorio, 15),
                    MotRedAdRem = (MotivoReducaoAdRem)this.LerInt32(XmlTag<DFeNFe.ICMS15>(nameof(DFeNFe.ICMS15.MotRedAdRem)), ObOp.Obrigatorio, 1, 1)
                }
            };
        }

        private void ProcessarIcms20(int nProd, int lenPipesRegistro)
        {
            var icms = new DFeNFe.ICMS20
            {
                Orig = (OrigemMercadoria)this.LerInt32(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.Orig)), ObOp.Obrigatorio, 1, 1),
                CST = this.LerString(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.CST)), ObOp.Obrigatorio, 2, 2),
                ModBC = (ModalidadeBaseCalculoICMS)this.LerInt32(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.ModBC)), ObOp.Obrigatorio, 1, 1),
                PRedBC = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.ICMS20>(nameof(DFeNFe.ICMS20.PRedBC)), ObOp.Obrigatorio, this.CasasDecimais75),
                VBC = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.VBC)), ObOp.Obrigatorio, 15),
                PICMS = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.PICMS)), ObOp.Obrigatorio, this.CasasDecimais75),
                VICMS = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.VICMS)), ObOp.Obrigatorio, 15)
            };
            if (versaoNFe >= 4)
            {
                icms.VBCFCP = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.VBCFCP)), ObOp.Obrigatorio, 15);
                icms.PFCP = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.PFCP)), ObOp.Obrigatorio, 15);
                icms.VFCP = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.VFCP)), ObOp.Obrigatorio, 15);
            }
            icms.VICMSDeson = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS20>(nameof(DFeNFe.ICMS20.VICMSDeson)), ObOp.Opcional, 15);
            icms.MotDesICMS = (MotivoDesoneracaoICMS)this.LerInt32(XmlTag<DFeNFe.ICMS20>(nameof(DFeNFe.ICMS20.MotDesICMS)), ObOp.Opcional, 1, 1);
            if (lenPipesRegistro >= 14) icms.IndDeduzDeson = LerSimNaoOpcional(XmlTag<DFeNFe.ICMS20>(nameof(DFeNFe.ICMS20.IndDeduzDeson)));
            if (icms.VICMSDeson <= 0)
            {
                icms.MotDesICMS = default(MotivoDesoneracaoICMS);
                icms.IndDeduzDeson = ObterEnumOpcional(-1, (SimNao)(-1));
            }
            detalhesOficiais[nProd].Imposto.ICMS = new DFeNFe.ICMS { ICMS20 = icms };
        }

        private void ProcessarIcms30(int nProd, int lenPipesRegistro)
        {
            var icms = new DFeNFe.ICMS30
            {
                Orig = (OrigemMercadoria)this.LerInt32(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.Orig)), ObOp.Obrigatorio, 1, 1),
                CST = this.LerString(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.CST)), ObOp.Obrigatorio, 2, 2),
                ModBCST = (ModalidadeBaseCalculoICMSST)this.LerInt32(XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.ModBCST)), ObOp.Obrigatorio, 1, 1),
                PMVAST = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.PMVAST)), ObOp.Opcional, this.CasasDecimais75),
                PRedBCST = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.PRedBCST)), ObOp.Opcional, this.CasasDecimais75),
                VBCST = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.VBCST)), ObOp.Obrigatorio, 15),
                PICMSST = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.PICMSST)), ObOp.Obrigatorio, this.CasasDecimais75),
                VICMSST = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.VICMSST)), ObOp.Obrigatorio, 15)
            };
            if (versaoNFe >= 4)
            {
                icms.VBCFCPST = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.VBCFCPST)), ObOp.Obrigatorio, 15);
                icms.PFCPST = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.PFCPST)), ObOp.Obrigatorio, 15);
                icms.VFCPST = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.VFCPST)), ObOp.Obrigatorio, 15);
            }
            icms.VICMSDeson = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS20>(nameof(DFeNFe.ICMS20.VICMSDeson)), ObOp.Opcional, 15);
            icms.MotDesICMS = (MotivoDesoneracaoICMS)this.LerInt32(XmlTag<DFeNFe.ICMS20>(nameof(DFeNFe.ICMS20.MotDesICMS)), ObOp.Opcional, 1, 1);
            if (lenPipesRegistro >= 15) icms.IndDeduzDeson = LerSimNaoOpcional(XmlTag<DFeNFe.ICMS20>(nameof(DFeNFe.ICMS20.IndDeduzDeson)));
            detalhesOficiais[nProd].Imposto.ICMS = new DFeNFe.ICMS { ICMS30 = icms };
        }

        private void ProcessarIcms40_41_50(int nProd, int lenPipesRegistro)
        {
            var icms = new DFeNFe.ICMS40
            {
                Orig = (OrigemMercadoria)this.LerInt32(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.Orig)), ObOp.Obrigatorio, 1, 1),
                CST = this.LerString(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.CST)), ObOp.Obrigatorio, 2, 2)
            };
            if (lenPipesRegistro >= 5)
            {
                if (versaoNFe >= 3) icms.VICMSDeson = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS20>(nameof(DFeNFe.ICMS20.VICMSDeson)), ObOp.Opcional, 15);
                else this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.VICMS)), ObOp.Opcional, 15);
                icms.MotDesICMS = (MotivoDesoneracaoICMS)this.LerInt32(XmlTag<DFeNFe.ICMS20>(nameof(DFeNFe.ICMS20.MotDesICMS)), ObOp.Opcional, 1, 1);
            }
            if (lenPipesRegistro >= 6) icms.IndDeduzDeson = LerSimNaoOpcional(XmlTag<DFeNFe.ICMS20>(nameof(DFeNFe.ICMS20.IndDeduzDeson)));
            if (icms.VICMSDeson <= 0)
            {
                icms.MotDesICMS = default(MotivoDesoneracaoICMS);
                icms.IndDeduzDeson = ObterEnumOpcional(-1, (SimNao)(-1));
            }
            detalhesOficiais[nProd].Imposto.ICMS = new DFeNFe.ICMS { ICMS40 = icms };
        }

        private void ProcessarIcms51(int nProd, int lenPipesRegistro)
        {
            var modalidadeBaseCalculo = this.LerInt32(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.ModBC)), ObOp.Opcional, 1, 1);
            var icms = new DFeNFe.ICMS51
            {
                Orig = (OrigemMercadoria)this.LerInt32(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.Orig)), ObOp.Obrigatorio, 1, 1),
                CST = this.LerString(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.CST)), ObOp.Obrigatorio, 2, 2),
                ModBC = (ModalidadeBaseCalculoICMS)(modalidadeBaseCalculo > 0 ? modalidadeBaseCalculo : -1),
                PRedBC = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.ICMS20>(nameof(DFeNFe.ICMS20.PRedBC)), ObOp.Opcional, this.CasasDecimais75, true),
                VBC = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.VBC)), ObOp.Opcional, 15),
                PICMS = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.PICMS)), ObOp.Opcional, this.CasasDecimais75),
                VICMSOp = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS51>(nameof(DFeNFe.ICMS51.VICMSOp)), ObOp.Opcional, 15),
                PDif = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.ICMS51>(nameof(DFeNFe.ICMS51.PDif)), ObOp.Opcional, this.CasasDecimais75),
                VICMSDif = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS51>(nameof(DFeNFe.ICMS51.VICMSDif)), ObOp.Opcional, 15),
                VICMS = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.VICMS)), ObOp.Opcional, 15),
                VBCFCP = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.VBCFCP)), ObOp.Obrigatorio, 15),
                PFCP = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.PFCP)), ObOp.Obrigatorio, 15),
                VFCP = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.VFCP)), ObOp.Obrigatorio, 15)
            };
            if (lenPipesRegistro == 10 && !(icms.VICMS > 0))
            {
                icms.VICMS = ManterValorPositivo((icms.VICMSOp ?? 0) - (icms.VICMSDif ?? 0));
            }
            var possuiValoresIcms = icms.PRedBC > 0 || icms.VBC > 0 || icms.PICMS > 0 ||
                icms.VICMSOp > 0 || icms.PDif > 0 || icms.VICMSDif > 0 || icms.VICMS > 0;
            if (possuiValoresIcms)
            {
                icms.PRedBC = ManterValorNaoNegativo(icms.PRedBC);
                icms.VBC = ManterValorNaoNegativo(icms.VBC);
                icms.PICMS = ManterValorNaoNegativo(icms.PICMS);
                icms.VICMSOp = ManterValorNaoNegativo(icms.VICMSOp);
                icms.PDif = ManterValorNaoNegativo(icms.PDif);
                icms.VICMSDif = ManterValorNaoNegativo(icms.VICMSDif);
                icms.VICMS = ManterValorNaoNegativo(icms.VICMS);
            }
            else
            {
                icms.PRedBC = null;
                icms.VBC = null;
                icms.PICMS = null;
                icms.VICMSOp = null;
                icms.PDif = null;
                icms.VICMSDif = null;
                icms.VICMS = null;
            }
            if (lenPipesRegistro >= 17)
            {
                icms.PFCPDif = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.ICMS51>(nameof(DFeNFe.ICMS51.PFCPDif)), ObOp.Opcional, 15);
                icms.VFCPDif = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS51>(nameof(DFeNFe.ICMS51.VFCPDif)), ObOp.Opcional, 15);
                icms.VFCPEfet = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS51>(nameof(DFeNFe.ICMS51.VFCPEfet)), ObOp.Opcional, 15);
                if (lenPipesRegistro >= 18) icms.CBenefRBC = this.LerString(XmlTag<DFeNFe.ICMS51>(nameof(DFeNFe.ICMS51.CBenefRBC)), ObOp.Opcional, 8, 10);
            }
            detalhesOficiais[nProd].Imposto.ICMS = new DFeNFe.ICMS { ICMS51 = icms };
        }

        private static double? ManterValorPositivo(double? valor) => valor > 0 ? valor : null;

        private static double? ManterValorNaoNegativo(double? valor) => valor >= 0 ? valor : 0;

        private void ProcessarIcms53(int nProd, int lenPipesRegistro)
        {
            detalhesOficiais[nProd].Imposto.ICMS = new DFeNFe.ICMS
            {
                ICMS53 = new DFeNFe.ICMS53
                {
                    Orig = (OrigemMercadoria)this.LerInt32(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.Orig)), ObOp.Obrigatorio, 1, 1),
                    CST = this.LerString(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.CST)), ObOp.Obrigatorio, 2, 2),
                    QBCMono = (decimal)this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.ICMS02>(nameof(DFeNFe.ICMS02.QBCMono)), ObOp.Opcional, 15),
                    AdRemICMS = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.ICMS02>(nameof(DFeNFe.ICMS02.AdRemICMS)), ObOp.Obrigatorio, 15),
                    VICMSMonoOp = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS53>(nameof(DFeNFe.ICMS53.VICMSMonoOp)), ObOp.Opcional, 15),
                    PDif = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS51>(nameof(DFeNFe.ICMS51.PDif)), ObOp.Opcional, 15),
                    VICMSMonoDif = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS53>(nameof(DFeNFe.ICMS53.VICMSMonoDif)), ObOp.Opcional, 15),
                    VICMSMono = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS02>(nameof(DFeNFe.ICMS02.VICMSMono)), ObOp.Opcional, 15)
                }
            };
        }

        private void ProcessarIcms60(int nProd, int lenPipesRegistro)
        {
            var origem = (OrigemMercadoria)this.LerInt32(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.Orig)), ObOp.Obrigatorio, 1, 1);
            var cst = this.LerString(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.CST)), ObOp.Obrigatorio, 2, 2);
            double vBCSTRet = 0;
            double pST = 0;
            double vICMSSTRet = 0;
            double vICMSSubstituto = 0;
            var icms = new DFeNFe.ICMS60
            {
                Orig = origem,
                CST = cst
            };
            if (versaoNFe >= 4)
            {
                vBCSTRet = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS60>(nameof(DFeNFe.ICMS60.VBCSTRet)), ObOp.Obrigatorio, 15);
                pST = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.ICMS60>(nameof(DFeNFe.ICMS60.PST)), ObOp.Opcional, 15);
                vICMSSTRet = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS60>(nameof(DFeNFe.ICMS60.VICMSSTRet)), ObOp.Obrigatorio, 15);
                icms.VBCFCPSTRet = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS60>(nameof(DFeNFe.ICMS60.VBCFCPSTRet)), ObOp.Opcional, 15);
                icms.PFCPSTRet = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.ICMS60>(nameof(DFeNFe.ICMS60.PFCPSTRet)), ObOp.Opcional, 15);
                icms.VFCPSTRet = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS60>(nameof(DFeNFe.ICMS60.VFCPSTRet)), ObOp.Opcional, 15);
                if (lenPipesRegistro >= 13)
                {
                    icms.PRedBCEfet = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.ICMS60>(nameof(DFeNFe.ICMS60.PRedBCEfet)), ObOp.Opcional, 15);
                    icms.VBCEfet = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS60>(nameof(DFeNFe.ICMS60.VBCEfet)), ObOp.Opcional, 15);
                    icms.PICMSEfet = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.ICMS60>(nameof(DFeNFe.ICMS60.PICMSEfet)), ObOp.Opcional, 15);
                    icms.VICMSEfet = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS60>(nameof(DFeNFe.ICMS60.VICMSEfet)), ObOp.Opcional, 15);
                }
                vICMSSubstituto = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS60>(nameof(DFeNFe.ICMS60.VICMSSubstituto)), ObOp.Opcional, 15);

                // A rotina histórica só gera estes quatro campos quando existe valor
                // no grupo de retenção ou quando a operação não é para consumidor final.
                var possuiGrupoIcms60 = vBCSTRet + vICMSSTRet + pST +
                    icms.VBCFCPSTRet + icms.PFCPSTRet + icms.VFCPSTRet +
                    icms.PRedBCEfet + icms.VBCEfet + icms.PICMSEfet + icms.VICMSEfet > 0 ||
                    identificacaoOficial.IndFinal == SimNao.Nao;
                var deveGerarRetidos = possuiGrupoIcms60 &&
                    (vBCSTRet + pST + vICMSSubstituto + vICMSSTRet > 0 ||
                     identificacaoOficial.IndFinal == SimNao.Nao);
                if (deveGerarRetidos)
                {
                    icms.VBCSTRet = vBCSTRet;
                    icms.PST = pST;
                    icms.VICMSSubstituto = vICMSSubstituto;
                    icms.VICMSSTRet = vICMSSTRet;
                }
            }

            // O gerador histórico escolhe a tag pelo CST efetivamente informado.
            // Quando um N08 com CST 00 complementa um N02 anterior, o ICMS00 já
            // preenchido deve ser preservado em vez de ser substituído por ICMS60.
            var grupoAtual = detalhesOficiais[nProd].Imposto.ICMS;
            if (cst == "00" && grupoAtual != null && grupoAtual.ICMS00 != null)
            {
                grupoAtual.ICMS00.Orig = origem;
                grupoAtual.ICMS00.CST = cst;
                return;
            }

            detalhesOficiais[nProd].Imposto.ICMS = new DFeNFe.ICMS { ICMS60 = icms };
        }

        private void ProcessarIcms61(int nProd, int lenPipesRegistro)
        {
            var icms = new DFeNFe.ICMS61
            {
                Orig = (OrigemMercadoria)this.LerInt32(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.Orig)), ObOp.Obrigatorio, 1, 1),
                CST = this.LerString(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.CST)), ObOp.Obrigatorio, 2, 2)
            };
            if (versaoNFe >= 4)
            {
                icms.QBCMonoRet = this.LerDecimal(TpcnTipoCampo.tcDec4, XmlTag<DFeNFe.ICMS61>(nameof(DFeNFe.ICMS61.QBCMonoRet)), ObOp.Obrigatorio, 15);
                icms.AdRemICMSRet = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.ICMS61>(nameof(DFeNFe.ICMS61.AdRemICMSRet)), ObOp.Opcional, 15);
                icms.VICMSMonoRet = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS61>(nameof(DFeNFe.ICMS61.VICMSMonoRet)), ObOp.Obrigatorio, 15);
            }
            detalhesOficiais[nProd].Imposto.ICMS = new DFeNFe.ICMS { ICMS61 = icms };
        }

        private void ProcessarIcms70(int nProd, int lenPipesRegistro)
        {
            var icms = new DFeNFe.ICMS70
            {
                Orig = (OrigemMercadoria)this.LerInt32(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.Orig)), ObOp.Obrigatorio, 1, 1),
                CST = this.LerString(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.CST)), ObOp.Obrigatorio, 2, 2),
                ModBC = (ModalidadeBaseCalculoICMS)this.LerInt32(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.ModBC)), ObOp.Obrigatorio, 1, 1),
                PRedBC = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.ICMS20>(nameof(DFeNFe.ICMS20.PRedBC)), ObOp.Obrigatorio, this.CasasDecimais75),
                VBC = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.VBC)), ObOp.Obrigatorio, 15),
                PICMS = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.PICMS)), ObOp.Obrigatorio, this.CasasDecimais75),
                VICMS = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.VICMS)), ObOp.Obrigatorio, 15),
                ModBCST = (ModalidadeBaseCalculoICMSST)this.LerInt32(XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.ModBCST)), ObOp.Obrigatorio, 1, 1),
                PMVAST = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.PMVAST)), ObOp.Opcional, this.CasasDecimais75),
                PRedBCST = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.PRedBCST)), ObOp.Opcional, this.CasasDecimais75),
                VBCST = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.VBCST)), ObOp.Obrigatorio, 15),
                PICMSST = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.PICMSST)), ObOp.Obrigatorio, this.CasasDecimais75),
                VICMSST = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.VICMSST)), ObOp.Obrigatorio, 15),
                VBCFCP = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.VBCFCP)), ObOp.Opcional, 15),
                PFCP = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.PFCP)), ObOp.Opcional, 15),
                VFCP = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.VFCP)), ObOp.Opcional, 15),
                VBCFCPST = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.VBCFCPST)), ObOp.Opcional, 15),
                PFCPST = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.PFCPST)), ObOp.Opcional, 15),
                VFCPST = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.VFCPST)), ObOp.Opcional, 15),
                VICMSDeson = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS20>(nameof(DFeNFe.ICMS20.VICMSDeson)), ObOp.Opcional, 15),
                MotDesICMS = (MotivoDesoneracaoICMS)this.LerInt32(XmlTag<DFeNFe.ICMS20>(nameof(DFeNFe.ICMS20.MotDesICMS)), ObOp.Opcional, 1, 1)
            };
            if (lenPipesRegistro >= 24)
            {
                icms.VICMSSTDeson = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.VICMSSTDeson)), ObOp.Opcional, 15);
                icms.MotDesICMSST = (MotivoDesoneracaoICMS)this.LerInt32(XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.MotDesICMSST)), ObOp.Opcional, 1, 2);
                if (lenPipesRegistro >= 25) icms.IndDeduzDeson = LerSimNaoOpcional(XmlTag<DFeNFe.ICMS20>(nameof(DFeNFe.ICMS20.IndDeduzDeson)));
            }
            if (icms.VICMSDeson <= 0)
            {
                icms.MotDesICMS = (MotivoDesoneracaoICMS)(-1);
            }
            if (icms.PRedBCST <= 0)
            {
                icms.PRedBCST = null;
            }
            detalhesOficiais[nProd].Imposto.ICMS = new DFeNFe.ICMS { ICMS70 = icms };
        }

        private void ProcessarIcms90(int nProd, int lenPipesRegistro)
        {
            if (lenPipesRegistro > 32)
            {
                throw new FormatException($"N10: são permitidos até 32 pipes. Foram informados {lenPipesRegistro}.");
            }

            var icms = new DFeNFe.ICMS90
            {
                Orig = (OrigemMercadoria)this.LerInt32(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.Orig)), ObOp.Obrigatorio, 1, 1),
                CST = this.LerString(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.CST)), ObOp.Obrigatorio, 2, 2),
                ModBC = (ModalidadeBaseCalculoICMS)this.LerInt32(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.ModBC)), ObOp.Obrigatorio, 1, 1),
                PRedBC = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.ICMS20>(nameof(DFeNFe.ICMS20.PRedBC)), ObOp.Opcional, this.CasasDecimais75),
                VBC = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.VBC)), ObOp.Obrigatorio, 15),
                PICMS = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.PICMS)), ObOp.Obrigatorio, this.CasasDecimais75),
                VICMS = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.VICMS)), ObOp.Obrigatorio, 15),
                ModBCST = (ModalidadeBaseCalculoICMSST)this.LerInt32(XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.ModBCST)), ObOp.Obrigatorio, 1, 1),
                PMVAST = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.PMVAST)), ObOp.Opcional, this.CasasDecimais75),
                PRedBCST = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.PRedBCST)), ObOp.Opcional, this.CasasDecimais75),
                VBCST = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.VBCST)), ObOp.Obrigatorio, 15),
                PICMSST = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.PICMSST)), ObOp.Obrigatorio, this.CasasDecimais75),
                VICMSST = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.VICMSST)), ObOp.Obrigatorio, 15),
                VICMSDeson = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS20>(nameof(DFeNFe.ICMS20.VICMSDeson)), ObOp.Opcional, 15),
                MotDesICMS = (MotivoDesoneracaoICMS)this.LerInt32(XmlTag<DFeNFe.ICMS20>(nameof(DFeNFe.ICMS20.MotDesICMS)), ObOp.Opcional, 1, 1),
                VBCFCP = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.VBCFCP)), ObOp.Opcional, 15),
                PFCP = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.PFCP)), ObOp.Opcional, 15),
                VFCP = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.VFCP)), ObOp.Opcional, 15),
                VBCFCPST = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.VBCFCPST)), ObOp.Opcional, 15),
                PFCPST = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.PFCPST)), ObOp.Opcional, 15),
                VFCPST = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.VFCPST)), ObOp.Opcional, 15)
            };
            if (lenPipesRegistro >= 24)
            {
                icms.VICMSSTDeson = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.VICMSSTDeson)), ObOp.Opcional, 15);
                icms.MotDesICMSST = (MotivoDesoneracaoICMS)this.LerInt32(XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.MotDesICMSST)), ObOp.Opcional, 1, 2);
                if (lenPipesRegistro >= 25) icms.IndDeduzDeson = LerSimNaoOpcional(XmlTag<DFeNFe.ICMS20>(nameof(DFeNFe.ICMS20.IndDeduzDeson)));
            }
            if (lenPipesRegistro > 25)
            {
                var tagBeneficio = XmlTag<DFeNFe.ICMS90>(nameof(DFeNFe.ICMS90.CBenefRBC));
                var beneficio = VazioParaNulo(RetornarConteudoTag(tagBeneficio, true, ObOp.Opcional));
                if (beneficio != null && beneficio.Length != 8 && beneficio.Length != 10)
                {
                    throw new FormatException("N10: cBenefRBC deve ter 8 ou 10 caracteres quando informado.");
                }

                icms.CBenefRBC = beneficio;
                // Os auxiliares XML distinguem campos vazios de zero e aplicam a leitura estrita.
                icms.VICMSOpField = LerCampoDiferimento(nameof(DFeNFe.ICMS90.VICMSOpField), 2);
                icms.PDifField = LerCampoDiferimento(nameof(DFeNFe.ICMS90.PDifField), 4);
                icms.VICMSDifField = LerCampoDiferimento(nameof(DFeNFe.ICMS90.VICMSDifField), 2);
                icms.PFCPDifField = LerCampoDiferimento(nameof(DFeNFe.ICMS90.PFCPDifField), 4);
                icms.VFCPDifField = LerCampoDiferimento(nameof(DFeNFe.ICMS90.VFCPDifField), 2);
                icms.VFCPEfetField = LerCampoDiferimento(nameof(DFeNFe.ICMS90.VFCPEfetField), 2);
            }
            if ((icms.PMVAST ?? 0) + (icms.PRedBCST ?? 0) + icms.VBCST + icms.PICMSST + icms.VICMSST + icms.VBCFCPST + icms.PFCPST + icms.VFCPST <= 0)
            {
                icms.ModBCST = (ModalidadeBaseCalculoICMSST)(-1);
                icms.PMVAST = null;
                icms.PRedBCST = null;
            }
            if (icms.VICMSDeson <= 0)
            {
                icms.MotDesICMS = (MotivoDesoneracaoICMS)(-1);
            }
            detalhesOficiais[nProd].Imposto.ICMS = new DFeNFe.ICMS { ICMS90 = icms };

            string LerCampoDiferimento(string propriedade, int casasDecimais)
            {
                var tag = XmlTag<DFeNFe.ICMS90>(propriedade);
                var valor = RetornarConteudoTag(tag, true, ObOp.Opcional);
                var separador = valor.IndexOf('.');
                if (separador >= 0 && valor.TrimEnd('0').Length - separador - 1 > casasDecimais)
                {
                    throw new FormatException($"N10: {tag} admite até {casasDecimais} casas decimais. Valor informado: '{valor}'.");
                }

                return valor;
            }
        }

        private void ProcessarIcmsPart10_90(int nProd, int lenPipesRegistro)
        {
            var icms = new DFeNFe.ICMSPart
            {
                Orig = (OrigemMercadoria)this.LerInt32(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.Orig)), ObOp.Obrigatorio, 1, 1),
                CST = this.LerString(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.CST)), ObOp.Obrigatorio, 2, 2),
                ModBC = (ModalidadeBaseCalculoICMS)this.LerInt32(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.ModBC)), ObOp.Obrigatorio, 1, 1),
                PRedBC = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.ICMS20>(nameof(DFeNFe.ICMS20.PRedBC)), ObOp.Opcional, this.CasasDecimais75),
                VBC = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.VBC)), ObOp.Obrigatorio, 15),
                PICMS = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.PICMS)), ObOp.Obrigatorio, this.CasasDecimais75),
                VICMS = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.VICMS)), ObOp.Obrigatorio, 15),
                ModBCSTField = (ModalidadeBaseCalculoICMSST)this.LerInt32(XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.ModBCST)), ObOp.Obrigatorio, 1, 1),
                PMVAST = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.PMVAST)), ObOp.Opcional, this.CasasDecimais75),
                PRedBCST = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.PRedBCST)), ObOp.Opcional, this.CasasDecimais75),
                VBCST = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.VBCST)), ObOp.Obrigatorio, 15),
                PICMSST = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.PICMSST)), ObOp.Obrigatorio, this.CasasDecimais75),
                VICMSST = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.VICMSST)), ObOp.Obrigatorio, 15),
                PBCOp = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.ICMSPart>(nameof(DFeNFe.ICMSPart.PBCOp)), ObOp.Obrigatorio, this.CasasDecimais75),
                UFST = (UFBrasil)Enum.Parse(typeof(UFBrasil), this.LerString(XmlTag<DFeNFe.ICMSPart>(nameof(DFeNFe.ICMSPart.UFST)), ObOp.Obrigatorio, 2, 2))
            };
            if (lenPipesRegistro >= 19)
            {
                icms.VBCFCPST = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.VBCFCPST)), ObOp.Obrigatorio, 15);
                icms.PFCPST = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.PFCPST)), ObOp.Obrigatorio, 15);
                icms.VFCPST = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.VFCPST)), ObOp.Obrigatorio, 15);
            }
            detalhesOficiais[nProd].Imposto.ICMS = new DFeNFe.ICMS { ICMSPart = icms };
        }

        private void ProcessarIcmsSt(int nProd, int lenPipesRegistro)
        {
            detalhesOficiais[nProd].Imposto.ICMS = new DFeNFe.ICMS
            {
                ICMSST = new DFeNFe.ICMSST
                {
                    Orig = (OrigemMercadoria)this.LerInt32(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.Orig)), ObOp.Obrigatorio, 1, 1),
                    CST = this.LerString(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.CST)), ObOp.Obrigatorio, 2, 2),
                    VBCSTRet = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS60>(nameof(DFeNFe.ICMS60.VBCSTRet)), ObOp.Obrigatorio, 15),
                    VICMSSTRet = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS60>(nameof(DFeNFe.ICMS60.VICMSSTRet)), ObOp.Obrigatorio, 15),
                    VBCSTDest = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMSST>(nameof(DFeNFe.ICMSST.VBCSTDest)), ObOp.Obrigatorio, 15),
                    VICMSSTDest = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMSST>(nameof(DFeNFe.ICMSST.VICMSSTDest)), ObOp.Obrigatorio, 15),
                    PST = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.ICMS60>(nameof(DFeNFe.ICMS60.PST)), ObOp.None, 15, true),
                    VICMSSubstituto = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS60>(nameof(DFeNFe.ICMS60.VICMSSubstituto)), ObOp.None, 15, true),
                    VBCFCPSTRet = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS60>(nameof(DFeNFe.ICMS60.VBCFCPSTRet)), ObOp.None, 15, true),
                    PFCPSTRet = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.ICMS60>(nameof(DFeNFe.ICMS60.PFCPSTRet)), ObOp.None, 15, true),
                    VFCPSTRet = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS60>(nameof(DFeNFe.ICMS60.VFCPSTRet)), ObOp.None, 15, true),
                    PRedBCEfet = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.ICMS60>(nameof(DFeNFe.ICMS60.PRedBCEfet)), ObOp.None, 15, true),
                    VBCEfet = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS60>(nameof(DFeNFe.ICMS60.VBCEfet)), ObOp.None, 15, true),
                    PICMSEfet = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.ICMS60>(nameof(DFeNFe.ICMS60.PICMSEfet)), ObOp.None, 15, true),
                    VICMSEfet = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS60>(nameof(DFeNFe.ICMS60.VICMSEfet)), ObOp.None, 15, true)
                }
            };
        }

        private void ProcessarIcmsSn101(int nProd, int lenPipesRegistro)
        {
            var origem = (OrigemMercadoria)this.LerInt32(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.Orig)), ObOp.Obrigatorio, 1, 1);
            var csosn = this.LerInt32(XmlTag<DFeNFe.ICMSSN101>(nameof(DFeNFe.ICMSSN101.CSOSN)), ObOp.Obrigatorio, 3, 3).ToString(CultureInfo.InvariantCulture);

            // O gerador histórico definia a tag final pelo CSOSN. Assim, mesmo
            // quando o TXT utiliza o layout N10c, os CSOSN 102/103/300/400 devem
            // ser serializados no grupo ICMSSN102.
            if (csosn == "102" || csosn == "103" || csosn == "300" || csosn == "400")
            {
                detalhesOficiais[nProd].Imposto.ICMS = new DFeNFe.ICMS
                {
                    ICMSSN102 = new DFeNFe.ICMSSN102
                    {
                        Orig = origem,
                        CSOSN = csosn
                    }
                };
                return;
            }

            detalhesOficiais[nProd].Imposto.ICMS = new DFeNFe.ICMS
            {
                ICMSSN101 = new DFeNFe.ICMSSN101
                {
                    Orig = origem,
                    CSOSN = csosn,
                    PCredSN = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.ICMSSN101>(nameof(DFeNFe.ICMSSN101.PCredSN)), ObOp.Obrigatorio, this.CasasDecimais75),
                    VCredICMSSN = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMSSN101>(nameof(DFeNFe.ICMSSN101.VCredICMSSN)), ObOp.Obrigatorio, 15)
                }
            };
        }

        private void ProcessarIcmsSn102(int nProd, int lenPipesRegistro)
        {
            var origem = (OrigemMercadoria)this.LerInt32(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.Orig)), ObOp.Obrigatorio, 1, 1);
            var csosn = this.LerInt32(XmlTag<DFeNFe.ICMSSN101>(nameof(DFeNFe.ICMSSN101.CSOSN)), ObOp.Obrigatorio, 3, 3).ToString(CultureInfo.InvariantCulture);

            if (csosn == "500")
            {
                detalhesOficiais[nProd].Imposto.ICMS = new DFeNFe.ICMS
                {
                    ICMSSN500 = new DFeNFe.ICMSSN500
                    {
                        Orig = origem,
                        CSOSN = csosn
                    }
                };
                return;
            }

            detalhesOficiais[nProd].Imposto.ICMS = new DFeNFe.ICMS
            {
                ICMSSN102 = new DFeNFe.ICMSSN102
                {
                    Orig = origem,
                    CSOSN = csosn
                }
            };
        }

        private void ProcessarIcmsSn201(int nProd, int lenPipesRegistro)
        {
            var icms = new DFeNFe.ICMSSN201
            {
                Orig = (OrigemMercadoria)this.LerInt32(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.Orig)), ObOp.Obrigatorio, 1, 1),
                CSOSN = this.LerInt32(XmlTag<DFeNFe.ICMSSN101>(nameof(DFeNFe.ICMSSN101.CSOSN)), ObOp.Obrigatorio, 3, 3).ToString(CultureInfo.InvariantCulture),
                ModBCSTField = (ModalidadeBaseCalculoICMSST)this.LerInt32(XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.ModBCST)), ObOp.Obrigatorio, 1, 1),
                PMVAST = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.PMVAST)), ObOp.Opcional, this.CasasDecimais75),
                PRedBCST = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.PRedBCST)), ObOp.Opcional, this.CasasDecimais75),
                VBCST = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.VBCST)), ObOp.Obrigatorio, 15),
                PICMSST = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.PICMSST)), ObOp.Obrigatorio, this.CasasDecimais75),
                VICMSST = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.VICMSST)), ObOp.Obrigatorio, 15)
            };
            if (versaoNFe >= 4)
            {
                icms.VBCFCPST = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.VBCFCPST)), ObOp.Obrigatorio, 15);
                icms.PFCPST = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.PFCPST)), ObOp.Obrigatorio, 15);
                icms.VFCPST = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.VFCPST)), ObOp.Obrigatorio, 15);
            }
            icms.PCredSN = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.ICMSSN101>(nameof(DFeNFe.ICMSSN101.PCredSN)), ObOp.Obrigatorio, this.CasasDecimais75);
            icms.VCredICMSSN = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMSSN101>(nameof(DFeNFe.ICMSSN101.VCredICMSSN)), ObOp.Obrigatorio, 15);
            detalhesOficiais[nProd].Imposto.ICMS = new DFeNFe.ICMS { ICMSSN201 = icms };
        }

        private void ProcessarIcmsSn202(int nProd, int lenPipesRegistro)
        {
            var icms = new DFeNFe.ICMSSN202
            {
                Orig = (OrigemMercadoria)this.LerInt32(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.Orig)), ObOp.Obrigatorio, 1, 1),
                CSOSN = this.LerInt32(XmlTag<DFeNFe.ICMSSN101>(nameof(DFeNFe.ICMSSN101.CSOSN)), ObOp.Obrigatorio, 3, 3).ToString(CultureInfo.InvariantCulture),
                ModBCSTField = (ModalidadeBaseCalculoICMSST)this.LerInt32(XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.ModBCST)), ObOp.Obrigatorio, 1, 1),
                PMVAST = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.PMVAST)), ObOp.Opcional, this.CasasDecimais75),
                PRedBCST = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.PRedBCST)), ObOp.Opcional, this.CasasDecimais75),
                VBCST = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.VBCST)), ObOp.Obrigatorio, 15),
                PICMSST = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.PICMSST)), ObOp.Obrigatorio, this.CasasDecimais75),
                VICMSST = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.VICMSST)), ObOp.Obrigatorio, 15)
            };
            if (versaoNFe >= 4)
            {
                icms.VBCFCPST = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.VBCFCPST)), ObOp.Obrigatorio, 15);
                icms.PFCPST = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.PFCPST)), ObOp.Obrigatorio, 15);
                icms.VFCPST = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.VFCPST)), ObOp.Obrigatorio, 15);
            }
            detalhesOficiais[nProd].Imposto.ICMS = new DFeNFe.ICMS { ICMSSN202 = icms };
        }

        private void ProcessarIcmsSn500(int nProd, int lenPipesRegistro)
        {
            var origem = (OrigemMercadoria)this.LerInt32(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.Orig)), ObOp.Obrigatorio, 1, 1);
            var csosn = this.LerInt32(XmlTag<DFeNFe.ICMSSN101>(nameof(DFeNFe.ICMSSN101.CSOSN)), ObOp.Obrigatorio, 3, 3).ToString(CultureInfo.InvariantCulture);

            // O layout N10g é utilizado por TXT legados também para os CSOSN que
            // são serializados como ICMSSN102. O gerador histórico escolhia a tag
            // final pelo CSOSN, e não apenas pelo identificador do segmento.
            if (csosn == "102" || csosn == "103" || csosn == "300" || csosn == "400")
            {
                detalhesOficiais[nProd].Imposto.ICMS = new DFeNFe.ICMS
                {
                    ICMSSN102 = new DFeNFe.ICMSSN102
                    {
                        Orig = origem,
                        CSOSN = csosn
                    }
                };
                return;
            }

            var icms = new DFeNFe.ICMSSN500
            {
                Orig = origem,
                CSOSN = csosn
            };
            if (versaoNFe < 3) this.LerInt32(XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.ModBCST)), ObOp.Opcional, 1, 1);
            var baseRetida = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS60>(nameof(DFeNFe.ICMS60.VBCSTRet)), ObOp.Opcional, 15);
            var icmsRetido = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS60>(nameof(DFeNFe.ICMS60.VICMSSTRet)), ObOp.Opcional, 15);
            var percentualSt = 0d;
            var substituto = 0d;
            if (versaoNFe >= 4)
            {
                percentualSt = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.ICMS60>(nameof(DFeNFe.ICMS60.PST)), ObOp.Obrigatorio, 15);
                icms.VBCFCPSTRet = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS60>(nameof(DFeNFe.ICMS60.VBCFCPSTRet)), ObOp.Obrigatorio, 15);
                icms.PFCPSTRet = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.ICMS60>(nameof(DFeNFe.ICMS60.PFCPSTRet)), ObOp.Obrigatorio, 15);
                icms.VFCPSTRet = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS60>(nameof(DFeNFe.ICMS60.VFCPSTRet)), ObOp.Obrigatorio, 15);
                if (lenPipesRegistro >= 13)
                {
                    icms.PRedBCEfet = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.ICMS60>(nameof(DFeNFe.ICMS60.PRedBCEfet)), ObOp.Opcional, 15);
                    icms.VBCEfet = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS60>(nameof(DFeNFe.ICMS60.VBCEfet)), ObOp.Opcional, 15);
                    icms.PICMSEfet = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.ICMS60>(nameof(DFeNFe.ICMS60.PICMSEfet)), ObOp.Opcional, 15);
                    icms.VICMSEfet = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS60>(nameof(DFeNFe.ICMS60.VICMSEfet)), ObOp.Opcional, 15);
                }
                substituto = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS60>(nameof(DFeNFe.ICMS60.VICMSSubstituto)), ObOp.Opcional, 15);
            }
            if (baseRetida + percentualSt + substituto + icmsRetido > 0 || identificacaoOficial.IndFinal == SimNao.Nao)
            {
                icms.VBCSTRet = baseRetida;
                icms.PST = percentualSt;
                icms.VICMSSubstituto = substituto;
                icms.VICMSSTRet = icmsRetido;
            }
            detalhesOficiais[nProd].Imposto.ICMS = new DFeNFe.ICMS { ICMSSN500 = icms };
        }

        private void ProcessarIcmsSn900(int nProd, int lenPipesRegistro)
        {
            var icms = new DFeNFe.ICMSSN900
            {
                Orig = (OrigemMercadoria)this.LerInt32(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.Orig)), ObOp.Obrigatorio, 1, 1),
                CSOSN = this.LerInt32(XmlTag<DFeNFe.ICMSSN101>(nameof(DFeNFe.ICMSSN101.CSOSN)), ObOp.Obrigatorio, 3, 3).ToString(CultureInfo.InvariantCulture),
                ModBC = (ModalidadeBaseCalculoICMS)this.LerInt32(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.ModBC)), ObOp.Opcional, 1, 1),
                VBC = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.VBC)), ObOp.Opcional, 15, true)
            };
            var reducao = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.ICMS20>(nameof(DFeNFe.ICMS20.PRedBC)), ObOp.Opcional, this.CasasDecimais75);
            icms.PRedBC = reducao > 0 ? (double?)reducao : null;
            icms.PICMS = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.PICMS)), ObOp.Opcional, this.CasasDecimais75, true);
            icms.VICMS = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.VICMS)), ObOp.Opcional, 15, true);
            var modalidadeBaseCalculoSt = this.LerInt32(XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.ModBCST)), ObOp.Opcional, 1, 1, true);
            icms.ModBCSTField = (ModalidadeBaseCalculoICMSST)(modalidadeBaseCalculoSt == 100 ? -1 : modalidadeBaseCalculoSt);
            var margemValorAdicionadoSt = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.PMVAST)), ObOp.Opcional, this.CasasDecimais75, true);
            icms.PMVAST = margemValorAdicionadoSt < 0 && icms.ModBCSTField != ModalidadeBaseCalculoICMSST.MargemValorAgregado
                ? (double?)null
                : Math.Max(0, margemValorAdicionadoSt);
            var reducaoSt = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.PRedBCST)), ObOp.Opcional, this.CasasDecimais75);
            icms.PRedBCST = reducaoSt > 0 ? (double?)reducaoSt : null;
            icms.VBCST = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.VBCST)), ObOp.Opcional, 15, true);
            icms.PICMSST = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.PICMSST)), ObOp.Opcional, this.CasasDecimais75, true);
            icms.VICMSST = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.VICMSST)), ObOp.Opcional, 15, true);
            var percentualCredito = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.ICMSSN101>(nameof(DFeNFe.ICMSSN101.PCredSN)), ObOp.Opcional, this.CasasDecimais75, true);
            icms.PCredSN = percentualCredito < 0 ? (double?)null : percentualCredito;
            var valorCredito = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMSSN101>(nameof(DFeNFe.ICMSSN101.VCredICMSSN)), ObOp.Opcional, 15, true);
            icms.VCredICMSSN = valorCredito < 0 ? (double?)null : valorCredito;
            if (versaoNFe >= 4)
            {
                icms.VBCFCPST = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.VBCFCPST)), ObOp.Obrigatorio, 15);
                icms.PFCPST = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.PFCPST)), ObOp.Obrigatorio, 15);
                icms.VFCPST = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.VFCPST)), ObOp.Obrigatorio, 15);
            }
            detalhesOficiais[nProd].Imposto.ICMS = new DFeNFe.ICMS { ICMSSN900 = icms };
        }

        private void ProcessarDiferimentoIcms(int nProd, int lenPipesRegistro)
        {
            var imposto = new DFeNFe.ICMSUFDest
            {
                VBCUFDest = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMSUFDest>(nameof(DFeNFe.ICMSUFDest.VBCUFDest)), ObOp.Obrigatorio, 1, 15),
                PFCPUFDest = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMSUFDest>(nameof(DFeNFe.ICMSUFDest.PFCPUFDest)), ObOp.Opcional, 1, 8),
                PICMSUFDest = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.ICMSUFDest>(nameof(DFeNFe.ICMSUFDest.PICMSUFDest)), ObOp.Opcional, 1, 8),
                PICMSInter = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMSUFDest>(nameof(DFeNFe.ICMSUFDest.PICMSInter)), ObOp.Obrigatorio, 1, 8),
                PICMSInterPart = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.ICMSUFDest>(nameof(DFeNFe.ICMSUFDest.PICMSInterPart)), ObOp.Opcional, 1, 8),
                VFCPUFDest = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMSUFDest>(nameof(DFeNFe.ICMSUFDest.VFCPUFDest)), ObOp.Opcional, 1, 15),
                VICMSUFDest = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMSUFDest>(nameof(DFeNFe.ICMSUFDest.VICMSUFDest)), ObOp.Obrigatorio, 1, 15),
                VICMSUFRemet = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMSUFDest>(nameof(DFeNFe.ICMSUFDest.VICMSUFRemet)), ObOp.Opcional, 1, 15)
            };
            if (versaoNFe >= 4)
            {
                imposto.VBCFCPUFDest = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMSUFDest>(nameof(DFeNFe.ICMSUFDest.VBCFCPUFDest)), ObOp.Obrigatorio, 15);
            }
            detalhesOficiais[nProd].Imposto.ICMSUFDest = imposto;
        }

        private void ProcessarIpi(int nProd)
        {
            var cnpjProdutor = this.LerString(XmlTag<DFeNFe.IPI>(nameof(DFeNFe.IPI.CNPJProd)), ObOp.Opcional, 14, 14);
            var codigoSelo = this.LerString(XmlTag<DFeNFe.IPI>(nameof(DFeNFe.IPI.CSelo)), ObOp.Opcional, 1, 60);
            var quantidadeSelo = this.LerInt32(XmlTag<DFeNFe.IPI>(nameof(DFeNFe.IPI.QSelo)), ObOp.Opcional, 1, 12);
            var codigoEnquadramento = this.LerString(XmlTag<DFeNFe.IPI>(nameof(DFeNFe.IPI.CEnq)), ObOp.Obrigatorio, 3, 3);
            detalhesOficiais[nProd].Imposto.IPI = new DFeNFe.IPI
            {
                CNPJProd = VazioParaNulo(cnpjProdutor),
                CSelo = VazioParaNulo(codigoSelo),
                QSelo = quantidadeSelo > 0 ? (int?)quantidadeSelo : null,
                CEnq = codigoEnquadramento
            };
        }

        private void ProcessarIpiTributado(int nProd, int lenPipesRegistro)
        {
            var ipi = ObterIpi(nProd);
            ipi.IPINT = null;
            ipi.IPITrib = new DFeNFe.IPITrib
            {
                CST = this.LerString(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.CST)), ObOp.Obrigatorio, 2, 2),
                VIPI = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.IPITrib>(nameof(DFeNFe.IPITrib.VIPI)), ObOp.Opcional, 15)
            };
        }

        private void ProcessarIpiNaoTributado(int nProd, int lenPipesRegistro)
        {
            var cst = this.LerString(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.CST)), ObOp.Obrigatorio, 2, 2);
            var ipi = ObterIpi(nProd);
            if (cst == "00" || cst == "49" || cst == "50" || cst == "99")
            {
                ipi.IPINT = null;
                if (ipi.IPITrib == null) ipi.IPITrib = new DFeNFe.IPITrib();
                ipi.IPITrib.CST = cst;
            }
            else
            {
                ipi.IPITrib = null;
                ipi.IPINT = new DFeNFe.IPINT { CST = cst };
            }
        }

        private void ProcessarIpiBaseAliquota(int nProd, int lenPipesRegistro)
        {
            var vbc = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.VBC)), ObOp.Obrigatorio, 15);
            var aliquota = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.IPITrib>(nameof(DFeNFe.IPITrib.PIPI)), ObOp.Obrigatorio, 7);
            if (ObterIpi(nProd).IPINT != null) return;
            var tributado = ObterIpiTributado(nProd);
            tributado.VBC = vbc;
            tributado.PIPI = aliquota;
        }

        private void ProcessarIpiQuantidade(int nProd, int lenPipesRegistro)
        {
            var quantidade = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.IPITrib>(nameof(DFeNFe.IPITrib.QUnid)), ObOp.Obrigatorio, 16);
            var valorUnitario = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.IPITrib>(nameof(DFeNFe.IPITrib.VUnid)), ObOp.Obrigatorio, 15);
            var valorIpi = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.IPITrib>(nameof(DFeNFe.IPITrib.VIPI)), ObOp.Opcional, 15);
            if (ObterIpi(nProd).IPINT != null) return;
            var tributado = ObterIpiTributado(nProd);
            tributado.QUnid = quantidade;
            tributado.VUnid = valorUnitario;
            tributado.VIPI = valorIpi;
        }

        private void ProcessarImpostoImportacao(int nProd, int lenPipesRegistro)
        {
            detalhesOficiais[nProd].Imposto.II = new DFeNFe.II
            {
                VBC = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.VBC)), ObOp.Obrigatorio, 15),
                VDespAdu = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.II>(nameof(DFeNFe.II.VDespAdu)), ObOp.Obrigatorio, 15),
                VII = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.II>(nameof(DFeNFe.II.VII)), ObOp.Obrigatorio, 15),
                VIOF = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.II>(nameof(DFeNFe.II.VIOF)), ObOp.Obrigatorio, 15)
            };
        }

        private DFeNFe.IPI ObterIpi(int nProd)
        {
            if (detalhesOficiais[nProd].Imposto.IPI == null) detalhesOficiais[nProd].Imposto.IPI = new DFeNFe.IPI { CEnq = "999" };
            return detalhesOficiais[nProd].Imposto.IPI;
        }

        private DFeNFe.IPITrib ObterIpiTributado(int nProd)
        {
            var ipi = ObterIpi(nProd);
            if (ipi.IPITrib == null) ipi.IPITrib = new DFeNFe.IPITrib();
            return ipi.IPITrib;
        }

        private void ProcessarPisAliquota(int nProd, int lenPipesRegistro)
        {
            var cst = this.LerString(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.CST)), ObOp.Obrigatorio, 2, 2);
            var vbc = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.VBC)), ObOp.Obrigatorio, 15);
            var aliquota = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.PISAliq>(nameof(DFeNFe.PISAliq.PPIS)), ObOp.Obrigatorio, 7);
            var valor = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.PISAliq>(nameof(DFeNFe.PISAliq.VPIS)), ObOp.Obrigatorio, 15);
            if (cst != "01" && cst != "02")
            {
                detalhesOficiais[nProd].Imposto.PIS = new DFeNFe.PIS
                {
                    PISOutr = new DFeNFe.PISOutr { CST = cst, VBC = vbc, PPIS = aliquota, VPIS = valor }
                };
                return;
            }
            detalhesOficiais[nProd].Imposto.PIS = new DFeNFe.PIS
            {
                PISAliq = new DFeNFe.PISAliq
                {
                    CST = cst,
                    VBC = vbc,
                    PPIS = aliquota,
                    VPIS = valor
                }
            };
        }

        private void ProcessarPisQuantidade(int nProd, int lenPipesRegistro)
        {
            detalhesOficiais[nProd].Imposto.PIS = new DFeNFe.PIS
            {
                PISQtde = new DFeNFe.PISQtde
                {
                    CST = this.LerString(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.CST)), ObOp.Obrigatorio, 2, 2),
                    QBCProd = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.CIDE>(nameof(DFeNFe.CIDE.QBCProd)), ObOp.Obrigatorio, 16),
                    VAliqProd = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.CIDE>(nameof(DFeNFe.CIDE.VAliqProd)), ObOp.Obrigatorio, 15),
                    VPIS = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.PISAliq>(nameof(DFeNFe.PISAliq.VPIS)), ObOp.Obrigatorio, 15)
                }
            };
        }

        private void ProcessarPisNaoTributado(int nProd, int lenPipesRegistro)
        {
            var cst = this.LerString(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.CST)), ObOp.Obrigatorio, 2, 2);
            if (cst == "01" || cst == "02")
            {
                detalhesOficiais[nProd].Imposto.PIS = new DFeNFe.PIS
                {
                    PISAliq = new DFeNFe.PISAliq { CST = cst, VBC = 0, PPIS = 0, VPIS = 0 }
                };
                return;
            }
            if (cst == "03")
            {
                detalhesOficiais[nProd].Imposto.PIS = new DFeNFe.PIS
                {
                    PISQtde = new DFeNFe.PISQtde { CST = cst, QBCProd = 0, VAliqProd = 0, VPIS = 0 }
                };
                return;
            }
            if (!CstPisCofinsNaoTributado(cst))
            {
                detalhesOficiais[nProd].Imposto.PIS = new DFeNFe.PIS
                {
                    PISOutr = new DFeNFe.PISOutr { CST = cst, VBC = 0, PPIS = 0, VPIS = 0 }
                };
                return;
            }

            detalhesOficiais[nProd].Imposto.PIS = new DFeNFe.PIS
            {
                PISNT = new DFeNFe.PISNT { CST = cst }
            };
        }

        private void ProcessarPisOutros(int nProd, int lenPipesRegistro)
        {
            var cst = this.LerString(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.CST)), ObOp.Obrigatorio, 2, 2);
            if (CstPisCofinsNaoTributado(cst))
            {
                detalhesOficiais[nProd].Imposto.PIS = new DFeNFe.PIS
                {
                    PISNT = new DFeNFe.PISNT { CST = cst }
                };
                return;
            }

            detalhesOficiais[nProd].Imposto.PIS = new DFeNFe.PIS
            {
                PISOutr = new DFeNFe.PISOutr
                {
                    CST = cst,
                    VBC = 0,
                    PPIS = 0,
                    VPIS = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.PISAliq>(nameof(DFeNFe.PISAliq.VPIS)), ObOp.Opcional, 15)
                }
            };
        }

        private void ProcessarPisAliquotaRetencao(int nProd, int lenPipesRegistro)
        {
            if (detalhesOficiais[nProd].Imposto.PIS?.PISNT != null) return;
            var pis = ObterPisOutros(nProd);
            pis.VBC = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.VBC)), ObOp.Obrigatorio, 15);
            pis.PPIS = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.PISAliq>(nameof(DFeNFe.PISAliq.PPIS)), ObOp.Obrigatorio, 7);
            pis.VPIS = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.PISAliq>(nameof(DFeNFe.PISAliq.VPIS)), ObOp.Obrigatorio, 15);
        }

        private void ProcessarPisQuantidadeRetencao(int nProd, int lenPipesRegistro)
        {
            if (detalhesOficiais[nProd].Imposto.PIS?.PISNT != null) return;
            var pis = ObterPisOutros(nProd);
            var quantidade = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.CIDE>(nameof(DFeNFe.CIDE.QBCProd)), ObOp.Obrigatorio, 15);
            var aliquota = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.CIDE>(nameof(DFeNFe.CIDE.VAliqProd)), ObOp.Obrigatorio, 15);
            if (quantidade + aliquota > 0)
            {
                pis.QBCProd = quantidade;
                pis.VAliqProd = aliquota;
                pis.VBC = null;
                pis.PPIS = null;
            }
        }

        private void ProcessarPisSt(int nProd)
        {
            detalhesOficiais[nProd].Imposto.PISST = new DFeNFe.PISST
            {
                VPIS = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.PISAliq>(nameof(DFeNFe.PISAliq.VPIS)), ObOp.Obrigatorio, 15)
            };
        }

        private void ProcessarPisStBase(int nProd, int lenPipesRegistro)
        {
            var pis = ObterPisSt(nProd);
            pis.VBC = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.VBC)), ObOp.Obrigatorio, 15);
            pis.PPIS = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.PISAliq>(nameof(DFeNFe.PISAliq.PPIS)), ObOp.Obrigatorio, this.CasasDecimais75);
        }

        private void ProcessarPisStQuantidade(int nProd, int lenPipesRegistro)
        {
            var pis = ObterPisSt(nProd);
            pis.QBCProd = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.CIDE>(nameof(DFeNFe.CIDE.QBCProd)), ObOp.Obrigatorio, 16);
            pis.VAliqProd = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.CIDE>(nameof(DFeNFe.CIDE.VAliqProd)), ObOp.Obrigatorio, 15);
            pis.VPIS = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.PISAliq>(nameof(DFeNFe.PISAliq.VPIS)), ObOp.Obrigatorio, 15);
            pis.VBC = null;
            pis.PPIS = null;
            if (lenPipesRegistro >= 5)
            {
                var indicador = this.LerString(XmlTag<DFeNFe.PISST>(nameof(DFeNFe.PISST.IndSomaPISST)), ObOp.Opcional, 0, 1);
                int codigo;
                pis.IndSomaPISST = ObterEnumOpcional(
                    int.TryParse(indicador, out codigo) ? codigo : -1, (IndicaSomaPISST)(-1));
            }
        }

        private DFeNFe.PISOutr ObterPisOutros(int nProd)
        {
            if (detalhesOficiais[nProd].Imposto.PIS == null) detalhesOficiais[nProd].Imposto.PIS = new DFeNFe.PIS();
            if (detalhesOficiais[nProd].Imposto.PIS.PISOutr == null) detalhesOficiais[nProd].Imposto.PIS.PISOutr = new DFeNFe.PISOutr();
            return detalhesOficiais[nProd].Imposto.PIS.PISOutr;
        }

        private DFeNFe.PISST ObterPisSt(int nProd)
        {
            if (detalhesOficiais[nProd].Imposto.PISST == null) detalhesOficiais[nProd].Imposto.PISST = new DFeNFe.PISST();
            return detalhesOficiais[nProd].Imposto.PISST;
        }

#if INTEROP
        private SimNao LerSimNaoOpcional(string recurso)
#else
        private SimNao? LerSimNaoOpcional(string recurso)
#endif
        {
            var valor = this.LerString(recurso, ObOp.Opcional, 1, 1);
            int codigo;
            return ObterEnumOpcional(int.TryParse(valor, out codigo) ? codigo : -1, (SimNao)(-1));
        }

        private void ProcessarCofinsAliquota(int nProd, int lenPipesRegistro)
        {
            var cst = this.LerString(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.CST)), ObOp.Obrigatorio, 2, 2);
            var vbc = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.VBC)), ObOp.Obrigatorio, 15);
            var aliquota = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.COFINSAliq>(nameof(DFeNFe.COFINSAliq.PCOFINS)), ObOp.Obrigatorio, this.CasasDecimais75);
            var valor = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.COFINSAliq>(nameof(DFeNFe.COFINSAliq.VCOFINS)), ObOp.Obrigatorio, 15);
            if (cst != "01" && cst != "02")
            {
                detalhesOficiais[nProd].Imposto.COFINS = new DFeNFe.COFINS
                {
                    COFINSOutr = new DFeNFe.COFINSOutr { CST = cst, VBC = vbc, PCOFINS = aliquota, VCOFINS = valor }
                };
                return;
            }
            detalhesOficiais[nProd].Imposto.COFINS = new DFeNFe.COFINS
            {
                COFINSAliq = new DFeNFe.COFINSAliq
                {
                    CST = cst,
                    VBC = vbc,
                    PCOFINS = aliquota,
                    VCOFINS = valor
                }
            };
        }

        private void ProcessarCofinsQuantidade(int nProd, int lenPipesRegistro)
        {
            detalhesOficiais[nProd].Imposto.COFINS = new DFeNFe.COFINS
            {
                COFINSQtde = new DFeNFe.COFINSQtde
                {
                    CST = this.LerString(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.CST)), ObOp.Obrigatorio, 2, 2),
                    QBCProd = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.CIDE>(nameof(DFeNFe.CIDE.QBCProd)), ObOp.Obrigatorio, 16),
                    VAliqProd = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.CIDE>(nameof(DFeNFe.CIDE.VAliqProd)), ObOp.Obrigatorio, 15),
                    VCOFINS = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.COFINSAliq>(nameof(DFeNFe.COFINSAliq.VCOFINS)), ObOp.Obrigatorio, 15)
                }
            };
        }

        private void ProcessarCofinsNaoTributado(int nProd, int lenPipesRegistro)
        {
            var cst = this.LerString(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.CST)), ObOp.Obrigatorio, 2, 2);
            if (cst == "01" || cst == "02")
            {
                detalhesOficiais[nProd].Imposto.COFINS = new DFeNFe.COFINS
                {
                    COFINSAliq = new DFeNFe.COFINSAliq { CST = cst, VBC = 0, PCOFINS = 0, VCOFINS = 0 }
                };
                return;
            }
            if (cst == "03")
            {
                detalhesOficiais[nProd].Imposto.COFINS = new DFeNFe.COFINS
                {
                    COFINSQtde = new DFeNFe.COFINSQtde { CST = cst, QBCProd = 0, VAliqProd = 0, VCOFINS = 0 }
                };
                return;
            }
            if (!CstPisCofinsNaoTributado(cst))
            {
                detalhesOficiais[nProd].Imposto.COFINS = new DFeNFe.COFINS
                {
                    COFINSOutr = new DFeNFe.COFINSOutr { CST = cst, VBC = 0, PCOFINS = 0, VCOFINS = 0 }
                };
                return;
            }

            detalhesOficiais[nProd].Imposto.COFINS = new DFeNFe.COFINS
            {
                COFINSNT = new DFeNFe.COFINSNT { CST = cst }
            };
        }

        private void ProcessarCofinsOutros(int nProd, int lenPipesRegistro)
        {
            var cst = this.LerString(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.CST)), ObOp.Obrigatorio, 2, 2);
            if (cst == "01" || cst == "02")
            {
                var valor = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.COFINSAliq>(nameof(DFeNFe.COFINSAliq.VCOFINS)), ObOp.Obrigatorio, 15);
                detalhesOficiais[nProd].Imposto.COFINS = new DFeNFe.COFINS
                {
                    COFINSAliq = new DFeNFe.COFINSAliq
                    {
                        CST = cst,
                        VBC = 0,
                        PCOFINS = 0,
                        VCOFINS = valor
                    }
                };
                return;
            }
            if (CstPisCofinsNaoTributado(cst))
            {
                detalhesOficiais[nProd].Imposto.COFINS = new DFeNFe.COFINS
                {
                    COFINSNT = new DFeNFe.COFINSNT { CST = cst }
                };
                return;
            }

            var valorOutros = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.COFINSAliq>(nameof(DFeNFe.COFINSAliq.VCOFINS)), ObOp.Obrigatorio, 15);
            detalhesOficiais[nProd].Imposto.COFINS = new DFeNFe.COFINS
            {
                COFINSOutr = new DFeNFe.COFINSOutr
                {
                    CST = cst,
                    VBC = 0,
                    PCOFINS = 0,
                    VCOFINS = valorOutros
                }
            };
        }

        private void ProcessarCofinsAliquotaRetencao(int nProd, int lenPipesRegistro)
        {
            if (detalhesOficiais[nProd].Imposto.COFINS?.COFINSNT != null) return;
            var cofinsAliquota = detalhesOficiais[nProd].Imposto.COFINS?.COFINSAliq;
            if (cofinsAliquota != null)
            {
                cofinsAliquota.VBC = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.VBC)), ObOp.Obrigatorio, 15);
                cofinsAliquota.PCOFINS = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.COFINSAliq>(nameof(DFeNFe.COFINSAliq.PCOFINS)), ObOp.Obrigatorio, this.CasasDecimais75);
                return;
            }
            var cofins = ObterCofinsOutros(nProd);
            cofins.VBC = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.VBC)), ObOp.Obrigatorio, 15);
            cofins.PCOFINS = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.COFINSAliq>(nameof(DFeNFe.COFINSAliq.PCOFINS)), ObOp.Obrigatorio, this.CasasDecimais75);
        }

        private void ProcessarCofinsQuantidadeRetencao(int nProd, int lenPipesRegistro)
        {
            if (detalhesOficiais[nProd].Imposto.COFINS?.COFINSNT != null) return;
            var cofins = ObterCofinsOutros(nProd);
            var quantidade = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.CIDE>(nameof(DFeNFe.CIDE.QBCProd)), ObOp.Obrigatorio, 16);
            var aliquota = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.CIDE>(nameof(DFeNFe.CIDE.VAliqProd)), ObOp.Obrigatorio, 15);
            if (quantidade + aliquota > 0)
            {
                cofins.QBCProd = quantidade;
                cofins.VAliqProd = aliquota;
                cofins.VBC = null;
                cofins.PCOFINS = null;
            }
        }

        private static bool CstPisCofinsNaoTributado(string cst)
        {
            int codigo;
            return int.TryParse(cst, NumberStyles.Integer, CultureInfo.InvariantCulture, out codigo) && codigo >= 4 && codigo <= 9;
        }

        private void ProcessarIssqn(int nProd, int lenPipesRegistro)
        {
            detalhesOficiais[nProd].Imposto.COFINSST = new DFeNFe.COFINSST
            {
                VCOFINS = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.COFINSAliq>(nameof(DFeNFe.COFINSAliq.VCOFINS)), ObOp.Obrigatorio, 15)
            };
        }

        private void ProcessarIssqnValores(int nProd, int lenPipesRegistro)
        {
            var cofins = ObterCofinsSt(nProd);
            cofins.VBC = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.VBC)), ObOp.Obrigatorio, 15);
            cofins.PCOFINS = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.COFINSAliq>(nameof(DFeNFe.COFINSAliq.PCOFINS)), ObOp.Obrigatorio, this.CasasDecimais75);
        }

        private void ProcessarIssqnRetencao(int nProd, int lenPipesRegistro)
        {
            var cofins = ObterCofinsSt(nProd);
            cofins.QBCProd = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.CIDE>(nameof(DFeNFe.CIDE.QBCProd)), ObOp.Obrigatorio, 16);
            cofins.VAliqProd = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.CIDE>(nameof(DFeNFe.CIDE.VAliqProd)), ObOp.Obrigatorio, 15);
            cofins.VCOFINS = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.COFINSAliq>(nameof(DFeNFe.COFINSAliq.VCOFINS)), ObOp.Obrigatorio, 15);
            cofins.VBC = null;
            cofins.PCOFINS = null;
            if (lenPipesRegistro >= 5)
            {
                var indicador = this.LerString(XmlTag<DFeNFe.COFINSST>(nameof(DFeNFe.COFINSST.IndSomaCOFINSST)), ObOp.Opcional, 0, 1);
                int codigo;
                cofins.IndSomaCOFINSST = ObterEnumOpcional(
                    int.TryParse(indicador, out codigo) ? codigo : -1, (IndicaSomaCOFINSST)(-1));
            }
        }

        private DFeNFe.COFINSOutr ObterCofinsOutros(int nProd)
        {
            if (detalhesOficiais[nProd].Imposto.COFINS == null) detalhesOficiais[nProd].Imposto.COFINS = new DFeNFe.COFINS();
            if (detalhesOficiais[nProd].Imposto.COFINS.COFINSOutr == null) detalhesOficiais[nProd].Imposto.COFINS.COFINSOutr = new DFeNFe.COFINSOutr();
            return detalhesOficiais[nProd].Imposto.COFINS.COFINSOutr;
        }

        private DFeNFe.COFINSST ObterCofinsSt(int nProd)
        {
            if (detalhesOficiais[nProd].Imposto.COFINSST == null) detalhesOficiais[nProd].Imposto.COFINSST = new DFeNFe.COFINSST();
            return detalhesOficiais[nProd].Imposto.COFINSST;
        }

        private void ProcessarTotalNfe(int nProd, int lenPipesRegistro)
        {
            var issqn = new DFeNFe.ISSQN
            {
                VBC = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.VBC)), ObOp.Obrigatorio, 15),
                VAliq = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.ISSQN>(nameof(DFeNFe.ISSQN.VAliq)), ObOp.Obrigatorio, this.CasasDecimais75),
                VISSQN = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ISSQN>(nameof(DFeNFe.ISSQN.VISSQN)), ObOp.Obrigatorio, 15),
                CMunFG = this.LerInt32(XmlTag<DFeNFe.Ide>(nameof(DFeNFe.Ide.CMunFG)), ObOp.Obrigatorio, 7, 7)
            };
            var listaServico = this.LerString(XmlTag<DFeNFe.ISSQN>(nameof(DFeNFe.ISSQN.CListServ)), ObOp.Obrigatorio, versaoNFe >= 3 ? 5 : 3, versaoNFe >= 3 ? 5 : 4);
            issqn.CListServ = (ListaServicoISSQN)int.Parse(listaServico.Replace(".", string.Empty), CultureInfo.InvariantCulture);
            if (versaoNFe >= 3)
            {
                issqn.VDeducao = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ISSQN>(nameof(DFeNFe.ISSQN.VDeducao)), ObOp.Opcional, 15);
                issqn.VOutro = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.Prod>(nameof(DFeNFe.Prod.VOutro)), ObOp.Opcional, 15);
                issqn.VDescIncond = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ISSQN>(nameof(DFeNFe.ISSQN.VDescIncond)), ObOp.Opcional, 15);
                issqn.VDescCond = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ISSQN>(nameof(DFeNFe.ISSQN.VDescCond)), ObOp.Opcional, 15);
                issqn.VISSRet = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ISSQN>(nameof(DFeNFe.ISSQN.VISSRet)), ObOp.Opcional, 15);
                issqn.IndISS = (IndicadorExigibilidadeISSQN)this.LerInt32(XmlTag<DFeNFe.ISSQN>(nameof(DFeNFe.ISSQN.IndISS)), ObOp.Obrigatorio, 1, 1);
                issqn.CServico = VazioParaNulo(this.LerString(XmlTag<DFeNFe.ISSQN>(nameof(DFeNFe.ISSQN.CServico)), ObOp.Opcional, 1, 20));
                issqn.CMun = this.LerInt32(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.CMun)), ObOp.Opcional, 7, 7);
                issqn.CPais = this.LerInt32(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.CPais)), ObOp.Opcional, 4, 4);
                issqn.NProcesso = VazioParaNulo(this.LerString(XmlTag<DFeNFe.ISSQN>(nameof(DFeNFe.ISSQN.NProcesso)), ObOp.Opcional, 1, 30));
                issqn.IndIncentivo = this.LerInt32(XmlTag<DFeNFe.ISSQN>(nameof(DFeNFe.ISSQN.IndIncentivo)), ObOp.Opcional, 1, 1) == 1 ? SimNao12.Sim : SimNao12.Nao;
            }
            else this.LerString(NFeTxtFieldNames.SituacaoTributaria, ObOp.Obrigatorio, 1, 1);
            detalhesOficiais[nProd].Imposto.ISSQN = issqn;
        }

        private void ProcessarTotalIbsCbs(int nProd, int lenPipesRegistro)
        {
            detalhesOficiais[nProd].ImpostoDevol = new DFeNFe.ImpostoDevol
            {
                PDevol = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ImpostoDevol>(nameof(DFeNFe.ImpostoDevol.PDevol)), ObOp.Opcional, 5),
                IPI = new DFeNFe.IPIDevol { VIPIDevol = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.IPIDevol>(nameof(DFeNFe.IPIDevol.VIPIDevol)), ObOp.Opcional, 5) }
            };
        }

        private void ProcessarTotalIbsCbsDetalhe(int nProd, int lenPipesRegistro)
        {
            double? LerValorOpcional(TpcnTipoCampo tipo, string tag, int tamanhoMaximo)
            {
                return string.IsNullOrWhiteSpace(RetornarConteudoTag(tag, true, ObOp.Opcional))
                    ? (double?)null
                    : LerDouble(tipo, tag, ObOp.Opcional, 1, tamanhoMaximo);
            }

            var impostoSeletivo = new DFeNFe.IS
            {
                CSTIS = this.LerString(XmlTag<DFeNFe.IS>(nameof(DFeNFe.IS.CSTIS)), ObOp.Obrigatorio, 1, 3),
                CClassTribIS = this.LerString(XmlTag<DFeNFe.IS>(nameof(DFeNFe.IS.CClassTribIS)), ObOp.Obrigatorio, 1, 6),
                UTrib = VazioParaNulo(this.LerString(XmlTag<DFeNFe.IS>(nameof(DFeNFe.IS.UTrib)), ObOp.Opcional, 1, 6))
            };

            var vBCIS = LerValorOpcional(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.IS>(nameof(DFeNFe.IS.VBCIS)), 15);
            var pIS = LerValorOpcional(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.IS>(nameof(DFeNFe.IS.PIS)), 7);
            var adRemIS = LerValorOpcional(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.IS>(nameof(DFeNFe.IS.AdRemIS)), 7);
            var qTrib = LerValorOpcional(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.IS>(nameof(DFeNFe.IS.QTrib)), 15);
            var vIS = LerValorOpcional(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.IS>(nameof(DFeNFe.IS.VIS)), 15);

            if (vBCIS.HasValue || pIS.HasValue || vIS.HasValue || adRemIS.HasValue || qTrib.HasValue || impostoSeletivo.UTrib != null)
            {
                if (!vBCIS.HasValue || !pIS.HasValue || !vIS.HasValue)
                {
                    throw new InvalidOperationException("UB01: vBCIS, pIS e vIS devem ser informados juntos quando houver dados de cálculo do Imposto Seletivo.");
                }

                impostoSeletivo.VBCIS = vBCIS.Value;
                impostoSeletivo.PIS = pIS.Value;
                impostoSeletivo.VIS = vIS.Value;
                if (adRemIS.HasValue)
                {
                    impostoSeletivo.AdRemIS = adRemIS.Value;
                }
                if (qTrib.HasValue)
                {
                    impostoSeletivo.QTrib = qTrib.Value;
                }
            }

            detalhesOficiais[nProd].Imposto.IS = impostoSeletivo;
        }

        private DFeNFe.IBSCBS ObterIBSCBS(int nProd)
        {
            var imposto = detalhesOficiais[nProd].Imposto;
            if (imposto.IBSCBS == null) imposto.IBSCBS = new DFeNFe.IBSCBS();
            return imposto.IBSCBS;
        }

        private DFeNFe.GIBSCBS ObterGIBSCBS(int nProd)
        {
            var imposto = ObterIBSCBS(nProd);
            if (imposto.GIBSCBS == null) imposto.GIBSCBS = new DFeNFe.GIBSCBS();
            return imposto.GIBSCBS;
        }

        private DFeNFe.GIBSCBSMono ObterGIBSCBSMono(int nProd)
        {
            var imposto = ObterIBSCBS(nProd);
            if (imposto.GIBSCBSMono == null)
            {
                imposto.GIBSCBSMono = new DFeNFe.GIBSCBSMono
                {
                    VersaoLeiaute = ObterVersaoLeiauteMonofasia()
                };
            }
            return imposto.GIBSCBSMono;
        }

        private DFeNFe.GIBSCBSMono ObterGIBSCBSMonoNovo(int nProd)
        {
            var monofasico = ObterGIBSCBSMono(nProd);
            if (monofasico.GMonoPadrao != null || monofasico.GMonoReten != null || monofasico.GMonoRet != null || monofasico.GMonoDif != null)
            {
                throw new InvalidOperationException(
                    "O segmento " + FSegmento + " não pode ser utilizado no mesmo item que os segmentos legados UB85, UB91, UB95 ou UB100.");
            }

            return monofasico;
        }

        private void ValidarSegmentoMonofasicoLegado(int nProd)
        {
            var monofasico = ObterGIBSCBSMono(nProd);
            if (monofasico.TemGrupoAtualInformado)
            {
                throw new InvalidOperationException(
                    "O segmento legado " + FSegmento + " não pode ser utilizado no mesmo item que os novos segmentos monofásicos.");
            }
        }

        private DFeNFe.GIBSMonoAdRem ObterGIBSMonoAdRem(int nProd)
        {
            var monofasico = ObterGIBSCBSMonoNovo(nProd);
            if (monofasico.GIBSMonoAdValorem != null)
            {
                throw new InvalidOperationException("Não é permitido informar IBS Ad Rem e IBS Ad Valorem no mesmo item.");
            }
            if (monofasico.GIBSMonoAdRem == null) monofasico.GIBSMonoAdRem = new DFeNFe.GIBSMonoAdRem();
            return monofasico.GIBSMonoAdRem;
        }

        private DFeNFe.GIBSMonoAdValorem ObterGIBSMonoAdValorem(int nProd)
        {
            var monofasico = ObterGIBSCBSMonoNovo(nProd);
            if (monofasico.GIBSMonoAdRem != null)
            {
                throw new InvalidOperationException("Não é permitido informar IBS Ad Rem e IBS Ad Valorem no mesmo item.");
            }
            if (monofasico.GIBSMonoAdValorem == null) monofasico.GIBSMonoAdValorem = new DFeNFe.GIBSMonoAdValorem();
            return monofasico.GIBSMonoAdValorem;
        }

        private DFeNFe.GCBSMonoAdRem ObterGCBSMonoAdRem(int nProd)
        {
            var monofasico = ObterGIBSCBSMonoNovo(nProd);
            if (monofasico.GCBSMonoAdValorem != null)
            {
                throw new InvalidOperationException("Não é permitido informar CBS Ad Rem e CBS Ad Valorem no mesmo item.");
            }
            if (monofasico.GCBSMonoAdRem == null) monofasico.GCBSMonoAdRem = new DFeNFe.GCBSMonoAdRem();
            return monofasico.GCBSMonoAdRem;
        }

        private DFeNFe.GCBSMonoAdValorem ObterGCBSMonoAdValorem(int nProd)
        {
            var monofasico = ObterGIBSCBSMonoNovo(nProd);
            if (monofasico.GCBSMonoAdRem != null)
            {
                throw new InvalidOperationException("Não é permitido informar CBS Ad Rem e CBS Ad Valorem no mesmo item.");
            }
            if (monofasico.GCBSMonoAdValorem == null) monofasico.GCBSMonoAdValorem = new DFeNFe.GCBSMonoAdValorem();
            return monofasico.GCBSMonoAdValorem;
        }

        private VersaoLeiauteMonofasia ObterVersaoLeiauteMonofasia()
        {
            if (versaoLeiauteMonofasia != VersaoLeiauteMonofasia.Automatica)
            {
                return versaoLeiauteMonofasia;
            }

            var ano = identificacaoOficial.DhEmi.Year;
            if (ano < 2026)
            {
                return VersaoLeiauteMonofasia.Legado;
            }

            if (ano == 2026)
            {
                return VersaoLeiauteMonofasia.Atual2026;
            }

            return ano <= 2028
                ? VersaoLeiauteMonofasia.Atual2027A2028
                : VersaoLeiauteMonofasia.Atual2029EmDiante;
        }

        private DFeNFe.GCredPresOper ObterGCredPresOper(int nProd)
        {
            var imposto = ObterIBSCBS(nProd);
            if (imposto.GCredPresOper == null) imposto.GCredPresOper = new DFeNFe.GCredPresOper();
            return imposto.GCredPresOper;
        }

        private void ProcessarTotalIbsCbsRegular(int nProd, int lenPipesRegistro)
        {
            //layout = "UB12|CST|cClassTrib|"
            var imposto = ObterIBSCBS(nProd);
            imposto.CST = this.LerString(XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.CST)), ObOp.Obrigatorio, 1, 3);
            imposto.CClassTrib = this.LerString(XmlTag<DFeNFe.IBSCBS>(nameof(DFeNFe.IBSCBS.CClassTrib)), ObOp.Obrigatorio, 1, 6);
        }

        private void ProcessarTotalIbsCbsDiferimento(int nProd, int lenPipesRegistro)
        {
            //layout = "UB15|vBC|vIBS|"
            var imposto = ObterGIBSCBS(nProd);
            imposto.VBC = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.VBC)), ObOp.Obrigatorio, 1, 15);
            imposto.VIBS = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GIBSCBS>(nameof(DFeNFe.GIBSCBS.VIBS)), ObOp.Obrigatorio, 15, true);
        }

        private void ProcessarTotalIbsCbsDevolucao(int nProd, int lenPipesRegistro)
        {
            //layout = "UB17|pIBSUF|pDif|vDif|pDevTrib|vDevTrib|pRedAliq|pAliqEfet|vIBSUF|"
            AjustarLayoutLegadoGrupoDevolucaoTributos();
            ObterGIBSCBS(nProd).GIBSUF = new DFeNFe.GIBSUF
            {
                PIBSUF = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.GIBSUF>(nameof(DFeNFe.GIBSUF.PIBSUF)), ObOp.Obrigatorio, 1, 7),
                GDif = new DFeNFe.GDif
                {
                    PDif = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.ICMS51>(nameof(DFeNFe.ICMS51.PDif)), ObOp.Opcional, 1, 7),
                    VDif = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GDif>(nameof(DFeNFe.GDif.VDif)), ObOp.Opcional, 1, 15)
                },
                GDevTrib = CriarGrupoDevolucaoTributos(),
                GRed = new DFeNFe.GRed
                {
                    PRedAliq = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.GRed>(nameof(DFeNFe.GRed.PRedAliq)), ObOp.Opcional, 1, 7),
                    PAliqEfet = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.GRed>(nameof(DFeNFe.GRed.PAliqEfet)), ObOp.Opcional, 1, 7)
                },
                VIBSUF = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GIBSUF>(nameof(DFeNFe.GIBSUF.VIBSUF)), ObOp.Obrigatorio, 1, 15)
            };
        }

        private void ProcessarTotalIbsCbsCreditoPresumido(int nProd, int lenPipesRegistro)
        {
            //layout = "UB36|pIBSMun|pDif|vDif|pDevTrib|vDevTrib|pRedAliq|pAliqEfet|vIBSMun|"
            AjustarLayoutLegadoGrupoDevolucaoTributos();
            ObterGIBSCBS(nProd).GIBSMun = new DFeNFe.GIBSMun
            {
                PIBSMun = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.GIBSMun>(nameof(DFeNFe.GIBSMun.PIBSMun)), ObOp.Obrigatorio, 1, 7),
                GDif = new DFeNFe.GDif
                {
                    PDif = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.ICMS51>(nameof(DFeNFe.ICMS51.PDif)), ObOp.Opcional, 1, 7),
                    VDif = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GDif>(nameof(DFeNFe.GDif.VDif)), ObOp.Opcional, 1, 15)
                },
                GDevTrib = CriarGrupoDevolucaoTributos(),
                GRed = new DFeNFe.GRed
                {
                    PRedAliq = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.GRed>(nameof(DFeNFe.GRed.PRedAliq)), ObOp.Opcional, 1, 7),
                    PAliqEfet = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.GRed>(nameof(DFeNFe.GRed.PAliqEfet)), ObOp.Opcional, 1, 7)
                },
                VIBSMun = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.GIBSMun>(nameof(DFeNFe.GIBSMun.VIBSMun)), ObOp.Obrigatorio, 1, 7)
            };
        }

        private void ProcessarTotalIbsCbsReducao(int nProd, int lenPipesRegistro)
        {
            //layout = "UB55|pCBS|pDif|vDif|pDevTrib|vDevTrib|pRedAliq|pAliqEfet|vCBS|"
            AjustarLayoutLegadoGrupoDevolucaoTributos();
            ObterGIBSCBS(nProd).GCBS = new DFeNFe.GCBS
            {
                PCBS = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.GCBS>(nameof(DFeNFe.GCBS.PCBS)), ObOp.Obrigatorio, 1, 7),
                GDif = new DFeNFe.GDif
                {
                    PDif = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.ICMS51>(nameof(DFeNFe.ICMS51.PDif)), ObOp.Opcional, 1, 7),
                    VDif = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GDif>(nameof(DFeNFe.GDif.VDif)), ObOp.Opcional, 1, 15)
                },
                GDevTrib = CriarGrupoDevolucaoTributos(),
                GRed = new DFeNFe.GRed
                {
                    PRedAliq = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.GRed>(nameof(DFeNFe.GRed.PRedAliq)), ObOp.Opcional, 1, 7),
                    PAliqEfet = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.GRed>(nameof(DFeNFe.GRed.PAliqEfet)), ObOp.Opcional, 1, 7)
                },
                VCBS = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.GCBS>(nameof(DFeNFe.GCBS.VCBS)), ObOp.Obrigatorio, 1, 7)
            };
        }

        private void ProcessarReducaoBaseIbsCbs(int nProd, int lenPipesRegistro)
        {
            var ibsTexto = VazioParaNulo(this.LerString("vRedBCIBS", ObOp.Opcional, 0, 15));
            var cbsTexto = VazioParaNulo(this.LerString("vRedBCCBS", ObOp.Opcional, 0, 15));
            if (ibsTexto == null && cbsTexto == null)
            {
                throw new InvalidOperationException("UB15A: informe vRedBCIBS ou vRedBCCBS, inclusive zero explícito, ou omita o segmento.");
            }

            var reducao = new DFeNFe.GRedBC();
            if (ibsTexto != null)
            {
                reducao.VRedBCIBS = this.LerDouble(TpcnTipoCampo.tcDouble2, "vRedBCIBS", ObOp.Obrigatorio, 1, 15);
            }

            if (cbsTexto != null)
            {
                reducao.VRedBCCBS = this.LerDouble(TpcnTipoCampo.tcDouble2, "vRedBCCBS", ObOp.Obrigatorio, 1, 15);
            }

            ObterGIBSCBS(nProd).GRedBC = reducao;
        }

        private void ProcessarTransicaoCbs(int nProd, int lenPipesRegistro)
        {
            var codigo = this.LerString("indTransicao408", ObOp.Obrigatorio, 1, 1);
            if (codigo != "1")
            {
                throw new InvalidOperationException("UB55A: indTransicao408 deve ser 1.");
            }

            var cbs = ObterGIBSCBS(nProd).GCBS;
            if (cbs == null)
            {
                throw new InvalidOperationException("UB55A: informe UB55 antes de indTransicao408.");
            }

            cbs.IndTransicao408 = IndicadorTransicao408.FornecimentoTributadoPISCofins;
        }

        private DFeNFe.GDevTrib CriarGrupoDevolucaoTributos()
        {
            var percentualDevolucao = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.GDevTrib>(nameof(DFeNFe.GDevTrib.PDevTrib)), ObOp.Opcional, 7, true);
            var valorDevolvido = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GDevTrib>(nameof(DFeNFe.GDevTrib.VDevTrib)), ObOp.Opcional, 15, true);
            if (percentualDevolucao == -9.99)
            {
                return null;
            }

            return new DFeNFe.GDevTrib
            {
                PDevTrib = percentualDevolucao == -9.99 ? 0 : percentualDevolucao,
                VDevTrib = valorDevolvido == -9.99 ? 0 : valorDevolvido
            };
        }

        private void AjustarLayoutLegadoGrupoDevolucaoTributos()
        {
            const string campoPercentualDevolucao = "|pDevTrib|";
            const string campoValorDevolvido = "|vDevTrib|";
            var indicePercentualLayout = layout.IndexOf(campoPercentualDevolucao, StringComparison.OrdinalIgnoreCase);
            var indiceValorLayout = layout.IndexOf(campoValorDevolvido, StringComparison.OrdinalIgnoreCase);
            if (indicePercentualLayout < 0 || indiceValorLayout < 0)
            {
                return;
            }

            var camposLayout = layout.Substring(1).Split('|');
            var camposRegistro = Registro.Split('|');
            var indicePercentual = Array.FindIndex(camposLayout, campo => string.Equals(campo, "pDevTrib", StringComparison.OrdinalIgnoreCase));
            var indiceValor = Array.FindIndex(camposLayout, campo => string.Equals(campo, "vDevTrib", StringComparison.OrdinalIgnoreCase));
            double valorPosicaoLegadaReducao;
            if (indicePercentual < 0 || indiceValor < 0 || indiceValor >= camposRegistro.Length ||
                !string.IsNullOrWhiteSpace(camposRegistro[indicePercentual]) ||
                !double.TryParse(camposRegistro[indiceValor], NumberStyles.Float, CultureInfo.InvariantCulture, out valorPosicaoLegadaReducao) ||
                valorPosicaoLegadaReducao <= 0)
            {
                return;
            }

            layout = layout.Remove(indicePercentualLayout, campoPercentualDevolucao.Length - 1);
        }

        private void ProcessarGrupoAreasIncentivadasCbs(int nProd, int lenPipesRegistro)
        {
            //layout = "UB66a|tpALCZFMCBS|nProcSuframa|pAliqEfetRegCBS|vTribRegCBS|"
            var gCBS = ObterGIBSCBS(nProd).GCBS;
            if (gCBS == null)
            {
                throw new Exception("Segmento UB66a informado sem o segmento UB55.");
            }

            gCBS.GALCZFMCBS = new DFeNFe.GALCZFMCBS
            {
                TpALCZFMCBS = (TipoAplicacaoAliquotaZeroCBS)this.LerInt32(XmlTag<DFeNFe.GALCZFMCBS>(nameof(DFeNFe.GALCZFMCBS.TpALCZFMCBS)), ObOp.Obrigatorio, 1, 1),
                NProcSuframa = VazioParaNulo(this.LerString(XmlTag<DFeNFe.GALCZFMCBS>(nameof(DFeNFe.GALCZFMCBS.NProcSuframa)), ObOp.Opcional, 8, 12)),
                PAliqEfetRegCBS = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.GALCZFMCBS>(nameof(DFeNFe.GALCZFMCBS.PAliqEfetRegCBS)), ObOp.Obrigatorio, 1, 7),
                VTribRegCBS = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GALCZFMCBS>(nameof(DFeNFe.GALCZFMCBS.VTribRegCBS)), ObOp.Obrigatorio, 1, 15)
            };
        }

        private void ProcessarTotalIbsCbsRegularCompraGov(int nProd, int lenPipesRegistro)
        {
            //layout = "UB68|CSTReg|cClassTribReg|pAliqEfetRegIBSUF|vTribRegIBSUF|pAliqEfetRegIBSMun|vTribRegIBSMun|pAliqEfetRegCBS|vTribRegCBS|"
            ObterGIBSCBS(nProd).GTribRegular = new DFeNFe.GTribRegular
            {
                CSTReg = this.LerString(XmlTag<DFeNFe.GTribRegular>(nameof(DFeNFe.GTribRegular.CSTReg)), ObOp.Obrigatorio, 1, 3),
                CClassTribReg = this.LerString(XmlTag<DFeNFe.GTribRegular>(nameof(DFeNFe.GTribRegular.CClassTribReg)), ObOp.Obrigatorio, 1, 6),
                PAliqEfetRegIBSUF = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.GTribRegular>(nameof(DFeNFe.GTribRegular.PAliqEfetRegIBSUF)), ObOp.Obrigatorio, 1, 7),
                VTribRegIBSUF = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GTribRegular>(nameof(DFeNFe.GTribRegular.VTribRegIBSUF)), ObOp.Obrigatorio, 1, 15),
                PAliqEfetRegIBSMun = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.GTribRegular>(nameof(DFeNFe.GTribRegular.PAliqEfetRegIBSMun)), ObOp.Obrigatorio, 1, 7),
                VTribRegIBSMun = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GTribRegular>(nameof(DFeNFe.GTribRegular.VTribRegIBSMun)), ObOp.Obrigatorio, 1, 15),
                PAliqEfetRegCBS = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.GALCZFMCBS>(nameof(DFeNFe.GALCZFMCBS.PAliqEfetRegCBS)), ObOp.Obrigatorio, 1, 7),
                VTribRegCBS = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GALCZFMCBS>(nameof(DFeNFe.GALCZFMCBS.VTribRegCBS)), ObOp.Obrigatorio, 1, 15)
            };
        }

        private void ProcessarTotalIbsCbsDiferimentoCompraGov(int nProd, int lenPipesRegistro)
        {
            //layout = UB82|pAliqIBSUF|vTribIBSUF|pAliqIBSMun|vTribIBSMun|pAliqCBS|vTribCBS|
            ObterGIBSCBS(nProd).GTribCompraGov = new DFeNFe.GTribCompraGov
            {
                PAliqIBSUF = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.GTribCompraGov>(nameof(DFeNFe.GTribCompraGov.PAliqIBSUF)), ObOp.Obrigatorio, 1, 7),
                VTribIBSUF = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GTribCompraGov>(nameof(DFeNFe.GTribCompraGov.VTribIBSUF)), ObOp.Obrigatorio, 1, 15),
                PAliqIBSMun = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.GTribCompraGov>(nameof(DFeNFe.GTribCompraGov.PAliqIBSMun)), ObOp.Obrigatorio, 1, 7),
                VTribIBSMun = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GTribCompraGov>(nameof(DFeNFe.GTribCompraGov.VTribIBSMun)), ObOp.Obrigatorio, 1, 15),
                PAliqCBS = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.GTribCompraGov>(nameof(DFeNFe.GTribCompraGov.PAliqCBS)), ObOp.Obrigatorio, 1, 7),
                VTribCBS = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GTribCompraGov>(nameof(DFeNFe.GTribCompraGov.VTribCBS)), ObOp.Obrigatorio, 1, 15)
            };
        }

        private void ProcessarTotalIbsCbsDevolucaoCompraGov(int nProd, int lenPipesRegistro)
        {
            //layout = "UB84|vTotIBSMonoItem|vTotCBSMonoItem|"
            var monofasico = ObterGIBSCBSMono(nProd);
            monofasico.VTotIBSMonoItem = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GIBSCBSMono>(nameof(DFeNFe.GIBSCBSMono.VTotIBSMonoItem)), ObOp.Opcional, 1, 15);
            monofasico.VTotCBSMonoItem = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GIBSCBSMono>(nameof(DFeNFe.GIBSCBSMono.VTotCBSMonoItem)), ObOp.Opcional, 1, 15);
        }

        private void ProcessarTotalIbsCbsCreditoPresumidoCompraGov(int nProd, int lenPipesRegistro)
        {
            //layout = "UB85|qBCMono|adRemIBS|adRemCBS|vIBSMono|vCBSMono|"
            ValidarSegmentoMonofasicoLegado(nProd);
            ObterGIBSCBSMono(nProd).GMonoPadrao = new DFeNFe.GMonoPadrao
            {
                QBCMono = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.GMonoPadrao>(nameof(DFeNFe.GMonoPadrao.QBCMono)), ObOp.Opcional, 1, 15),
                AdRemIBS = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.GMonoPadrao>(nameof(DFeNFe.GMonoPadrao.AdRemIBS)), ObOp.Opcional, 1, 7),
                AdRemCBS = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.GMonoPadrao>(nameof(DFeNFe.GMonoPadrao.AdRemCBS)), ObOp.Opcional, 1, 7),
                VIBSMono = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GMonoPadrao>(nameof(DFeNFe.GMonoPadrao.VIBSMono)), ObOp.Opcional, 1, 15),
                VCBSMono = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GMonoPadrao>(nameof(DFeNFe.GMonoPadrao.VCBSMono)), ObOp.Opcional, 1, 15)
            };
        }

        private void ProcessarTotalIbsCbsTribRegular(int nProd, int lenPipesRegistro)
        {
            //layout = "UB91|qBCMonoReten|adRemIBSReten|vIBSMonoReten|adRemCBSReten|vCBSMonoReten|"
            ValidarSegmentoMonofasicoLegado(nProd);
            ObterGIBSCBSMono(nProd).GMonoReten = new DFeNFe.GMonoReten
            {
                QBCMonoReten = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.GMonoReten>(nameof(DFeNFe.GMonoReten.QBCMonoReten)), ObOp.Opcional, 1, 15),
                AdRemIBSReten = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.GMonoReten>(nameof(DFeNFe.GMonoReten.AdRemIBSReten)), ObOp.Opcional, 1, 7),
                VIBSMonoReten = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GMonoReten>(nameof(DFeNFe.GMonoReten.VIBSMonoReten)), ObOp.Opcional, 1, 15),
                AdRemCBSReten = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.GMonoReten>(nameof(DFeNFe.GMonoReten.AdRemCBSReten)), ObOp.Opcional, 1, 7),
                VCBSMonoReten = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GMonoReten>(nameof(DFeNFe.GMonoReten.VCBSMonoReten)), ObOp.Opcional, 1, 15)
            };
        }

        private void ProcessarTotalIbsCbsTribRegularCompraGov(int nProd, int lenPipesRegistro)
        {
            //layout = "UB95|qBCMonoRet|adRemIBSRet|vIBSMonoRet|adRemCBSRet|vCBSMonoRet|"
            ValidarSegmentoMonofasicoLegado(nProd);
            ObterGIBSCBSMono(nProd).GMonoRet = new DFeNFe.GMonoRet
            {
                QBCMonoRet = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.GMonoRet>(nameof(DFeNFe.GMonoRet.QBCMonoRet)), ObOp.Opcional, 1, 15),
                AdRemIBSRet = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.GMonoRet>(nameof(DFeNFe.GMonoRet.AdRemIBSRet)), ObOp.Opcional, 1, 7),
                VIBSMonoRet = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GMonoRet>(nameof(DFeNFe.GMonoRet.VIBSMonoRet)), ObOp.Opcional, 1, 15),
                AdRemCBSRet = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.GMonoRet>(nameof(DFeNFe.GMonoRet.AdRemCBSRet)), ObOp.Opcional, 1, 7),
                VCBSMonoRet = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GMonoRet>(nameof(DFeNFe.GMonoRet.VCBSMonoRet)), ObOp.Opcional, 1, 15)
            };
        }

        private void ProcessarMonoPadraoIbsAdRem(int nProd, int lenPipesRegistro)
        {
            ObterGIBSMonoAdRem(nProd).GMonoPadrao = new DFeNFe.GMonoPadraoIBSAdRem
            {
                QBCMono = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.GMonoPadraoIBSAdRem>(nameof(DFeNFe.GMonoPadraoIBSAdRem.QBCMono)), ObOp.Opcional, 1, 15),
                AdRemIBS = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.GMonoPadraoIBSAdRem>(nameof(DFeNFe.GMonoPadraoIBSAdRem.AdRemIBS)), ObOp.Opcional, 1, 7),
                VIBSMono = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GMonoPadraoIBSAdRem>(nameof(DFeNFe.GMonoPadraoIBSAdRem.VIBSMono)), ObOp.Opcional, 1, 15)
            };
        }

        private void ProcessarMonoRetenIbsAdRem(int nProd, int lenPipesRegistro)
        {
            ObterGIBSMonoAdRem(nProd).GMonoReten = new DFeNFe.GMonoRetenIBSAdRem
            {
                QBCMonoReten = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.GMonoRetenIBSAdRem>(nameof(DFeNFe.GMonoRetenIBSAdRem.QBCMonoReten)), ObOp.Opcional, 1, 15),
                AdRemIBSReten = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.GMonoRetenIBSAdRem>(nameof(DFeNFe.GMonoRetenIBSAdRem.AdRemIBSReten)), ObOp.Opcional, 1, 7),
                VIBSMonoReten = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GMonoRetenIBSAdRem>(nameof(DFeNFe.GMonoRetenIBSAdRem.VIBSMonoReten)), ObOp.Opcional, 1, 15)
            };
        }

        private void ProcessarMonoRetIbsAdRem(int nProd, int lenPipesRegistro)
        {
            ObterGIBSMonoAdRem(nProd).GMonoRet = new DFeNFe.GMonoRetIBS
            {
                VIBSMonoRet = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GMonoRetIBS>(nameof(DFeNFe.GMonoRetIBS.VIBSMonoRet)), ObOp.Opcional, 1, 15)
            };
        }

        private void ProcessarBioDiferencaIbsAdRem(int nProd, int lenPipesRegistro)
        {
            ObterGIBSMonoAdRem(nProd).GPBioDiferenca = new DFeNFe.GPBioDiferencaIBS
            {
                QBCBioComb = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.GPBioDiferencaIBS>(nameof(DFeNFe.GPBioDiferencaIBS.QBCBioComb)), ObOp.Opcional, 1, 15),
                VIBSDiferenca = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GPBioDiferencaIBS>(nameof(DFeNFe.GPBioDiferencaIBS.VIBSDiferenca)), ObOp.Opcional, 1, 15)
            };
        }

        private void ProcessarMonoPadraoIbsAdValorem(int nProd, int lenPipesRegistro)
        {
            ObterGIBSMonoAdValorem(nProd).GMonoPadrao = new DFeNFe.GMonoPadraoIBSAdValorem
            {
                VBCMono = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GMonoPadraoIBSAdValorem>(nameof(DFeNFe.GMonoPadraoIBSAdValorem.VBCMono)), ObOp.Opcional, 1, 15),
                PAliqMonoUF = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.GMonoPadraoIBSAdValorem>(nameof(DFeNFe.GMonoPadraoIBSAdValorem.PAliqMonoUF)), ObOp.Opcional, 1, 7),
                VIBSMonoUF = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GMonoPadraoIBSAdValorem>(nameof(DFeNFe.GMonoPadraoIBSAdValorem.VIBSMonoUF)), ObOp.Opcional, 1, 15),
                PAliqMonoMun = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.GMonoPadraoIBSAdValorem>(nameof(DFeNFe.GMonoPadraoIBSAdValorem.PAliqMonoMun)), ObOp.Opcional, 1, 7),
                VIBSMonoMun = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GMonoPadraoIBSAdValorem>(nameof(DFeNFe.GMonoPadraoIBSAdValorem.VIBSMonoMun)), ObOp.Opcional, 1, 15),
                VIBSMono = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GMonoPadraoIBSAdValorem>(nameof(DFeNFe.GMonoPadraoIBSAdValorem.VIBSMono)), ObOp.Opcional, 1, 15)
            };
        }

        private void ProcessarMonoRetenIbsAdValorem(int nProd, int lenPipesRegistro)
        {
            ObterGIBSMonoAdValorem(nProd).GMonoReten = new DFeNFe.GMonoRetenIBSAdValorem
            {
                VBCMonoReten = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GMonoRetenIBSAdValorem>(nameof(DFeNFe.GMonoRetenIBSAdValorem.VBCMonoReten)), ObOp.Opcional, 1, 15),
                PAliqMonoReten = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.GMonoRetenIBSAdValorem>(nameof(DFeNFe.GMonoRetenIBSAdValorem.PAliqMonoReten)), ObOp.Opcional, 1, 7),
                VIBSMonoReten = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GMonoRetenIBSAdValorem>(nameof(DFeNFe.GMonoRetenIBSAdValorem.VIBSMonoReten)), ObOp.Opcional, 1, 15)
            };
        }

        private void ProcessarMonoRetIbsAdValorem(int nProd, int lenPipesRegistro)
        {
            ObterGIBSMonoAdValorem(nProd).GMonoRet = new DFeNFe.GMonoRetIBS
            {
                VIBSMonoRet = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GMonoRetIBS>(nameof(DFeNFe.GMonoRetIBS.VIBSMonoRet)), ObOp.Opcional, 1, 15)
            };
        }

        private void ProcessarBioDiferencaIbsAdValorem(int nProd, int lenPipesRegistro)
        {
            ObterGIBSMonoAdValorem(nProd).GPBioDiferenca = new DFeNFe.GPBioDiferencaIBS
            {
                QBCBioComb = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.GPBioDiferencaIBS>(nameof(DFeNFe.GPBioDiferencaIBS.QBCBioComb)), ObOp.Opcional, 1, 15),
                VIBSDiferenca = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GPBioDiferencaIBS>(nameof(DFeNFe.GPBioDiferencaIBS.VIBSDiferenca)), ObOp.Opcional, 1, 15)
            };
        }

        private void ProcessarMonoPadraoCbsAdRem(int nProd, int lenPipesRegistro)
        {
            ObterGCBSMonoAdRem(nProd).GMonoPadrao = new DFeNFe.GMonoPadraoCBSAdRem
            {
                QBCMono = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.GMonoPadraoCBSAdRem>(nameof(DFeNFe.GMonoPadraoCBSAdRem.QBCMono)), ObOp.Opcional, 1, 15),
                AdRemCBS = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.GMonoPadraoCBSAdRem>(nameof(DFeNFe.GMonoPadraoCBSAdRem.AdRemCBS)), ObOp.Opcional, 1, 7),
                VCBSMono = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GMonoPadraoCBSAdRem>(nameof(DFeNFe.GMonoPadraoCBSAdRem.VCBSMono)), ObOp.Opcional, 1, 15)
            };
        }

        private void ProcessarMonoRetenCbsAdRem(int nProd, int lenPipesRegistro)
        {
            ObterGCBSMonoAdRem(nProd).GMonoReten = new DFeNFe.GMonoRetenCBSAdRem
            {
                QBCMonoReten = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.GMonoRetenCBSAdRem>(nameof(DFeNFe.GMonoRetenCBSAdRem.QBCMonoReten)), ObOp.Opcional, 1, 15),
                AdRemCBSReten = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.GMonoRetenCBSAdRem>(nameof(DFeNFe.GMonoRetenCBSAdRem.AdRemCBSReten)), ObOp.Opcional, 1, 7),
                VCBSMonoReten = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GMonoRetenCBSAdRem>(nameof(DFeNFe.GMonoRetenCBSAdRem.VCBSMonoReten)), ObOp.Opcional, 1, 15)
            };
        }

        private void ProcessarMonoRetCbsAdRem(int nProd, int lenPipesRegistro)
        {
            ObterGCBSMonoAdRem(nProd).GMonoRet = new DFeNFe.GMonoRetCBS
            {
                VCBSMonoRet = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GMonoRetCBS>(nameof(DFeNFe.GMonoRetCBS.VCBSMonoRet)), ObOp.Opcional, 1, 15)
            };
        }

        private void ProcessarBioDiferencaCbsAdRem(int nProd, int lenPipesRegistro)
        {
            ObterGCBSMonoAdRem(nProd).GPBioDiferenca = new DFeNFe.GPBioDiferencaCBS
            {
                QBCBioComb = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.GPBioDiferencaCBS>(nameof(DFeNFe.GPBioDiferencaCBS.QBCBioComb)), ObOp.Opcional, 1, 15),
                VCBSDiferenca = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GPBioDiferencaCBS>(nameof(DFeNFe.GPBioDiferencaCBS.VCBSDiferenca)), ObOp.Opcional, 1, 15)
            };
        }

        private void ProcessarMonoPadraoCbsAdValorem(int nProd, int lenPipesRegistro)
        {
            ObterGCBSMonoAdValorem(nProd).GMonoPadrao = new DFeNFe.GMonoPadraoCBSAdValorem
            {
                VBCMono = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GMonoPadraoCBSAdValorem>(nameof(DFeNFe.GMonoPadraoCBSAdValorem.VBCMono)), ObOp.Opcional, 1, 15),
                PAliqMonoCBS = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.GMonoPadraoCBSAdValorem>(nameof(DFeNFe.GMonoPadraoCBSAdValorem.PAliqMonoCBS)), ObOp.Opcional, 1, 7),
                VCBSMono = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GMonoPadraoCBSAdValorem>(nameof(DFeNFe.GMonoPadraoCBSAdValorem.VCBSMono)), ObOp.Opcional, 1, 15)
            };
        }

        private void ProcessarMonoRetenCbsAdValorem(int nProd, int lenPipesRegistro)
        {
            ObterGCBSMonoAdValorem(nProd).GMonoReten = new DFeNFe.GMonoRetenCBSAdValorem
            {
                VBCMonoReten = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GMonoRetenCBSAdValorem>(nameof(DFeNFe.GMonoRetenCBSAdValorem.VBCMonoReten)), ObOp.Opcional, 1, 15),
                PAliqMonoReten = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.GMonoRetenCBSAdValorem>(nameof(DFeNFe.GMonoRetenCBSAdValorem.PAliqMonoReten)), ObOp.Opcional, 1, 7),
                VCBSMonoReten = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GMonoRetenCBSAdValorem>(nameof(DFeNFe.GMonoRetenCBSAdValorem.VCBSMonoReten)), ObOp.Opcional, 1, 15)
            };
        }

        private void ProcessarMonoRetCbsAdValorem(int nProd, int lenPipesRegistro)
        {
            ObterGCBSMonoAdValorem(nProd).GMonoRet = new DFeNFe.GMonoRetCBS
            {
                VCBSMonoRet = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GMonoRetCBS>(nameof(DFeNFe.GMonoRetCBS.VCBSMonoRet)), ObOp.Opcional, 1, 15)
            };
        }

        private void ProcessarBioDiferencaCbsAdValorem(int nProd, int lenPipesRegistro)
        {
            ObterGCBSMonoAdValorem(nProd).GPBioDiferenca = new DFeNFe.GPBioDiferencaCBS
            {
                QBCBioComb = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.GPBioDiferencaCBS>(nameof(DFeNFe.GPBioDiferencaCBS.QBCBioComb)), ObOp.Opcional, 1, 15),
                VCBSDiferenca = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GPBioDiferencaCBS>(nameof(DFeNFe.GPBioDiferencaCBS.VCBSDiferenca)), ObOp.Opcional, 1, 15)
            };
        }

        private void ProcessarTotaisRetencao(int nProd, int lenPipesRegistro)
        {
            var observacao = ObterObservacaoItem(nProd);
            if (observacao.ObsCont == null) observacao.ObsCont = new List<DFeNFe.ObsCont>();
            observacao.ObsCont.Add(new DFeNFe.ObsCont
            {
                XCampo = this.LerString(XmlTag<DFeNFe.ObsCont>(nameof(DFeNFe.ObsCont.XCampo)), ObOp.Obrigatorio, 1, 20),
                XTexto = this.LerString(XmlTag<DFeNFe.ObsCont>(nameof(DFeNFe.ObsCont.XTexto)), ObOp.Obrigatorio, 1, 60)
            });
        }

        private void ProcessarTotaisRetencaoCbs(int nProd, int lenPipesRegistro)
        {
            var observacao = ObterObservacaoItem(nProd);
            if (observacao.ObsFisco == null) observacao.ObsFisco = new List<DFeNFe.ObsFisco>();
            observacao.ObsFisco.Add(new DFeNFe.ObsFisco
            {
                XCampo = this.LerString(XmlTag<DFeNFe.ObsCont>(nameof(DFeNFe.ObsCont.XCampo)), ObOp.Obrigatorio, 1, 20),
                XTexto = this.LerString(XmlTag<DFeNFe.ObsCont>(nameof(DFeNFe.ObsCont.XTexto)), ObOp.Obrigatorio, 1, 60)
            });
        }

        private void ProcessarTotaisMonofasico(int nProd, int lenPipesRegistro)
        {
            var valor = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.Det>(nameof(DFeNFe.Det.VItem)), ObOp.Opcional, 15);
            var campos = Registro.Split('|');
            if (valor == 0 && campos.Length > 1 && !string.IsNullOrWhiteSpace(campos[1]))
            {
                detalhesOficiais[nProd].VItemField = "0.00";
            }
            else
            {
                detalhesOficiais[nProd].VItem = valor;
            }
        }

        private void ProcessarTotaisMonofasicoRetido(int nProd, int lenPipesRegistro)
        {
            var chaveAcesso = this.LerString(XmlTag<DFeNFe.DFeReferenciado>(nameof(DFeNFe.DFeReferenciado.ChaveAcesso)), ObOp.Obrigatorio, 1, 44);
            var numeroItem = this.LerInt32(NFeTxtFieldNames.NumeroItem, ObOp.Opcional, 1, 3);
            var detalhe = detalhesOficiais[nProd];
            if (detalhe.DFeReferenciados == null)
            {
                detalhe.DFeReferenciados = new List<DFeNFe.DFeReferenciado>();
            }

            detalhe.DFeReferenciados.Add(new DFeNFe.DFeReferenciado
            {
                ChaveAcesso = chaveAcesso,
                NItem = numeroItem > 0 ? numeroItem.ToString(CultureInfo.InvariantCulture) : null
            });
        }

        private void ProcessarIndicadorReferenciaPerda(int nProd, int lenPipesRegistro)
        {
            var referencias = detalhesOficiais[nProd].DFeReferenciados;
            if (referencias == null || referencias.Count == 0)
            {
                throw new InvalidOperationException("VC02: informe VC01 antes de indRefPerda no mesmo item.");
            }

            var codigo = this.LerInt32("indRefPerda", ObOp.Obrigatorio, 1, 1);
            if (codigo < 1 || codigo > 3)
            {
                throw new InvalidOperationException("VC02: indRefPerda deve ser 1, 2 ou 3.");
            }

            referencias[referencias.Count - 1].IndRefPerda = (IndicadorReferenciaPerda)codigo;
        }

        private void ProcessarReferenciaPagamentoAntecipadoItem(int nProd, int lenPipesRegistro)
        {
            var referencia = this.LerString("refNFe", ObOp.Obrigatorio, 44, 44);
            if (!System.Text.RegularExpressions.Regex.IsMatch(referencia, "^[0-9]{44}$"))
            {
                throw new InvalidOperationException("VC03: refNFe deve conter exatamente 44 dígitos.");
            }

            var detalhe = detalhesOficiais[nProd];
            if (detalhe.GPagAntecipado == null)
            {
                detalhe.GPagAntecipado = new DFeNFe.GPagAntecipadoItem { GRefNFe = new List<DFeNFe.GRefNFe>() };
            }

            if (detalhe.GPagAntecipado.GRefNFe.Count >= 99)
            {
                throw new InvalidOperationException("VC03: são permitidas no máximo 99 referências de pagamento antecipado por item.");
            }

            detalhe.GPagAntecipado.GRefNFe.Add(new DFeNFe.GRefNFe { RefNFe = referencia });
        }

        private DFeNFe.ObsItem ObterObservacaoItem(int nProd)
        {
            if (detalhesOficiais[nProd].ObsItem == null) detalhesOficiais[nProd].ObsItem = new DFeNFe.ObsItem();
            return detalhesOficiais[nProd].ObsItem;
        }

        private void ProcessarMonoDiferido(int nProd, int lenPipesRegistro)
        {
            //layout = "UB100|pDifIBS|vIBSMonoDif|pDifCBS|vCBSMonoDif|"
            ValidarSegmentoMonofasicoLegado(nProd);
            ObterGIBSCBSMono(nProd).GMonoDif = new DFeNFe.GMonoDif
            {
                PDifIBS = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.GMonoDif>(nameof(DFeNFe.GMonoDif.PDifIBS)), ObOp.Opcional, 1, 7),
                VIBSMonoDif = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GMonoDif>(nameof(DFeNFe.GMonoDif.VIBSMonoDif)), ObOp.Opcional, 1, 15),
                PDifCBS = this.LerDouble(TpcnTipoCampo.tcDouble4, XmlTag<DFeNFe.GMonoDif>(nameof(DFeNFe.GMonoDif.PDifCBS)), ObOp.Opcional, 1, 7),
                VCBSMonoDif = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GMonoDif>(nameof(DFeNFe.GMonoDif.VCBSMonoDif)), ObOp.Opcional, 1, 15)
            };
        }

        private void ProcessarTransferenciaCredito(int nProd, int lenPipesRegistro)
        {
            //layout = UB106|vIBS|vCBS|competApur|
            var transferencia = new DFeNFe.GTransfCred
            {
                VIBS = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GIBSCBS>(nameof(DFeNFe.GIBSCBS.VIBS)), ObOp.Obrigatorio, 1, 15),
                VCBS = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GCBS>(nameof(DFeNFe.GCBS.VCBS)), ObOp.Obrigatorio, 1, 15)
            };

            var competencia = this.LerString(XmlTag<DFeNFe.GTransfCred>(nameof(DFeNFe.GTransfCred.CompetApur)), ObOp.Obrigatorio, 7, 7);
            DateTime competenciaValida;
            if (!DateTime.TryParseExact(competencia, "yyyy-MM", CultureInfo.InvariantCulture, DateTimeStyles.None, out competenciaValida))
            {
                throw new InvalidOperationException("UB106: competApur deve estar no formato AAAA-MM.");
            }

            transferencia.CompetApur = competencia;
            ObterIBSCBS(nProd).GTransfCred = transferencia;
        }

        private void ProcessarAjusteCompetencia(int nProd, int lenPipesRegistro)
        {
            var competencia = this.LerString(XmlTag<DFeNFe.GAjusteCompet>(nameof(DFeNFe.GAjusteCompet.CompetApur)), ObOp.Obrigatorio, 7, 7);
            ObterIBSCBS(nProd).GAjusteCompet = new DFeNFe.GAjusteCompet
            {
                CompetApur = DateTime.ParseExact(competencia, "yyyy-MM", CultureInfo.InvariantCulture),
                VIBS = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GIBSCBS>(nameof(DFeNFe.GIBSCBS.VIBS)), ObOp.Obrigatorio, 1, 13),
                VCBS = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GCBS>(nameof(DFeNFe.GCBS.VCBS)), ObOp.Obrigatorio, 1, 13)
            };
        }

        private void ProcessarIndicadorDoacao(int nProd, int lenPipesRegistro)
        {
            //layout = "UB14a|indDoacao|;
            var indicador = this.LerString(XmlTag<DFeNFe.IBSCBS>(nameof(DFeNFe.IBSCBS.IndDoacao)), ObOp.Opcional, 1, 1);
            ObterIBSCBS(nProd).IndDoacao = int.TryParse(indicador, out var valor) ? valor : 0;
        }

        private void ProcessarEstornoCredito(int nProd, int lenPipesRegistro)
        {
            var valorCbs = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GEstornoCred>(nameof(DFeNFe.GEstornoCred.VCBSEstCred)), ObOp.None, 13, true);
            ObterIBSCBS(nProd).GEstornoCred = new DFeNFe.GEstornoCredNFe
            {
                VCBSEstCred = valorCbs,
                VIBSEstCred = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GEstornoCred>(nameof(DFeNFe.GEstornoCred.VIBSEstCred)), ObOp.None, 13, true)
            };
        }

        private void ProcessarDataPerdaEstorno(int nProd, int lenPipesRegistro)
        {
            var estorno = ObterIBSCBS(nProd).GEstornoCred as DFeNFe.GEstornoCredNFe;
            if (estorno == null)
            {
                throw new InvalidOperationException("UB116A: informe UB116 antes de dPerda.");
            }

            var data = this.LerString("dPerda", ObOp.Obrigatorio, 10, 10);
            DateTime dataValida;
            if (!DateTime.TryParseExact(data, "yyyy-MM-dd", CultureInfo.InvariantCulture, DateTimeStyles.None, out dataValida))
            {
                throw new InvalidOperationException("UB116A: dPerda deve ser uma data válida no formato AAAA-MM-DD.");
            }

            estorno.DPerdaField = data;
        }

        private void ProcessarTributacaoSimplesNacional(int nProd)
        {
            var campos = Registro.Split('|');
            var ibsInformado = campos.Length > 2 &&
                (!string.IsNullOrWhiteSpace(campos[1]) || !string.IsNullOrWhiteSpace(campos[2]));
            if (ibsInformado && (string.IsNullOrWhiteSpace(campos[1]) || string.IsNullOrWhiteSpace(campos[2])))
            {
                throw new InvalidOperationException("UB132: pIBSSN e vIBSSN devem ser informados juntos ou ambos omitidos.");
            }

            var grupo = new DFeNFe.GTribSN();
            if (ibsInformado)
            {
                grupo.GIBSSN = new DFeNFe.GIBSSN
                {
                    PIBSSN = this.LerDouble(TpcnTipoCampo.tcDouble4, "pIBSSN", ObOp.Obrigatorio, 1, 8),
                    VIBSSN = this.LerDouble(TpcnTipoCampo.tcDouble2, "vIBSSN", ObOp.Obrigatorio, 1, 15)
                };
            }
            else
            {
                this.LerString("pIBSSN", ObOp.Opcional, 0, 8);
                this.LerString("vIBSSN", ObOp.Opcional, 0, 15);
            }

            grupo.GCBSSN = new DFeNFe.GCBSSN
            {
                PCBSSN = this.LerDouble(TpcnTipoCampo.tcDouble4, "pCBSSN", ObOp.Obrigatorio, 1, 8),
                VCBSSN = this.LerDouble(TpcnTipoCampo.tcDouble2, "vCBSSN", ObOp.Obrigatorio, 1, 15)
            };
            ObterIBSCBS(nProd).GTribSN = grupo;
        }

        private void ProcessarCreditoPresumidoOperacao(int nProd, int lenPipesRegistro)
        {
            var credito = ObterGCredPresOper(nProd);
            credito.VBCCredPres = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GCredPresOper>(nameof(DFeNFe.GCredPresOper.VBCCredPres)), ObOp.Obrigatorio, 1, 13);
            credito.CCredPres = this.LerString(XmlTag<DFeNFe.GCredPresOper>(nameof(DFeNFe.GCredPresOper.CCredPres)), ObOp.Obrigatorio, 2, 2);
            if (!System.Text.RegularExpressions.Regex.IsMatch(credito.CCredPres, "^[0-9]{2}$"))
            {
                throw new InvalidOperationException("UB120: cCredPres deve conter exatamente dois dígitos.");
            }
        }

        private void ProcessarDeclaracaoPagamentoCreditoPresumido(int nProd, int lenPipesRegistro)
        {
            var codigo = this.LerString("xDecPag", ObOp.Obrigatorio, 1, 1);
            if (codigo != "0" && codigo != "1")
            {
                throw new InvalidOperationException("UB120A: xDecPag deve ser 0 (declaração com acentuação) ou 1 (sem acentuação).");
            }

            if (ObterIBSCBS(nProd).GCredPresOper == null)
            {
                throw new InvalidOperationException("UB120A: informe UB120 antes de xDecPag.");
            }

            ObterGCredPresOper(nProd).XDecPag = (DeclaracaoPagamentoCreditoPresumido)int.Parse(codigo, CultureInfo.InvariantCulture);
        }

        private void ProcessarCreditoPresumidoIbs(int nProd, int lenPipesRegistro)
        {
            ObterGCredPresOper(nProd).GIBSCredPres = new DFeNFe.GIBSCredPres
            {
                PCredPres = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GIBSCredPres>(nameof(DFeNFe.GIBSCredPres.PCredPres)), ObOp.Opcional, 1, 4),
                VCredPres = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GIBSCredPres>(nameof(DFeNFe.GIBSCredPres.VCredPres)), ObOp.Opcional, 1, 13),
                VCredPresCondSus = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GIBSCredPres>(nameof(DFeNFe.GIBSCredPres.VCredPresCondSus)), ObOp.Opcional, 1, 13)
            };
        }

        private void ProcessarCreditoPresumidoCbs(int nProd, int lenPipesRegistro)
        {
            ObterGCredPresOper(nProd).GCBSCredPres = new DFeNFe.GCBSCredPres
            {
                PCredPres = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GIBSCredPres>(nameof(DFeNFe.GIBSCredPres.PCredPres)), ObOp.Opcional, 1, 4),
                VCredPres = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GIBSCredPres>(nameof(DFeNFe.GIBSCredPres.VCredPres)), ObOp.Opcional, 1, 13),
                VCredPresCondSus = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GIBSCredPres>(nameof(DFeNFe.GIBSCredPres.VCredPresCondSus)), ObOp.Opcional, 1, 13)
            };
        }

        private void ProcessarCreditoPresumidoZfm(int nProd, int lenPipesRegistro)
        {
            //layout = UB109|tpCredPresIBSZFM|vCredPresIBSZFM|
            var competencia = this.LerString(XmlTag<DFeNFe.GAjusteCompet>(nameof(DFeNFe.GAjusteCompet.CompetApur)), ObOp.Obrigatorio, 7, 7);
            var tipoCredito = this.LerString(XmlTag<DFeNFe.Prod>(nameof(DFeNFe.Prod.TpCredPresIBSZFM)), ObOp.Obrigatorio, 1, 1);
            ObterIBSCBS(nProd).GCredPresIBSZFM = new DFeNFe.GCredPresIBSZFM
            {
                CompetApur = DateTime.ParseExact(competencia, "yyyy-MM", CultureInfo.InvariantCulture),
                TpCredPresIBSZFM = (TipoCreditoPresumidoIBSZFM)int.Parse(tipoCredito),
                VCredPresIBSZFM = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GCredPresIBSZFM>(nameof(DFeNFe.GCredPresIBSZFM.VCredPresIBSZFM)), ObOp.Opcional, 1, 15)
            };
        }

        private void ProcessarObservacaoContribuinte(int nProd, int lenPipesRegistro)
        {
                    this.ProcessarTotaisRetencao(nProd, lenPipesRegistro);
        }

        private void ProcessarObservacaoFisco(int nProd, int lenPipesRegistro)
        {
                    this.ProcessarTotaisRetencaoCbs(nProd, lenPipesRegistro);
        }

        private void ProcessarValorItem(int nProd, int lenPipesRegistro)
        {
                    this.ProcessarTotaisMonofasico(nProd, lenPipesRegistro);
        }

        private void ProcessarDfeReferenciado(int nProd, int lenPipesRegistro)
        {
                    this.ProcessarTotaisMonofasicoRetido(nProd, lenPipesRegistro);
        }

        private void ProcessarTotaisIcms(int nProd, int lenPipesRegistro)
        {
                    // Grupo da TAG <total><ICMSTot>.
                    #region <total><ICMSTot>
                    var icms = totalOficial.ICMSTot;
                    icms.VBC = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.VBC)), ObOp.Obrigatorio, 15);
                    icms.VICMS = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.VICMS)), ObOp.Obrigatorio, 15);
                    icms.VBCST = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.VBCST)), ObOp.Obrigatorio, 15);
                    icms.VST = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMSTot>(nameof(DFeNFe.ICMSTot.VST)), ObOp.Obrigatorio, 15);
                    icms.VProd = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.Prod>(nameof(DFeNFe.Prod.VProd)), ObOp.Obrigatorio, 15);
                    icms.VFrete = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.Prod>(nameof(DFeNFe.Prod.VFrete)), ObOp.Obrigatorio, 15);
                    icms.VSeg = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.Prod>(nameof(DFeNFe.Prod.VSeg)), ObOp.Obrigatorio, 15);
                    icms.VDesc = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.Prod>(nameof(DFeNFe.Prod.VDesc)), ObOp.Obrigatorio, 15);
                    icms.VII = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.II>(nameof(DFeNFe.II.VII)), ObOp.Obrigatorio, 15);
                    icms.VIPI = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.IPITrib>(nameof(DFeNFe.IPITrib.VIPI)), ObOp.Obrigatorio, 15);
                    icms.VPIS = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.PISAliq>(nameof(DFeNFe.PISAliq.VPIS)), ObOp.Obrigatorio, 15);
                    icms.VCOFINS = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.COFINSAliq>(nameof(DFeNFe.COFINSAliq.VCOFINS)), ObOp.Obrigatorio, 15);
                    icms.VOutro = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.Prod>(nameof(DFeNFe.Prod.VOutro)), ObOp.Obrigatorio, 15);
                    icms.VNF = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMSTot>(nameof(DFeNFe.ICMSTot.VNF)), ObOp.Obrigatorio, 15);
                    icms.VTotTrib = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.Imposto>(nameof(DFeNFe.Imposto.VTotTrib)), ObOp.Opcional, 15);



                    icms.VICMSDeson = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS20>(nameof(DFeNFe.ICMS20.VICMSDeson)), ObOp.Opcional, 15);

                    if (versaoNFe >= 3 && lenPipesRegistro > 17)
                    {
                        icms.VICMSUFDest = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMSUFDest>(nameof(DFeNFe.ICMSUFDest.VICMSUFDest)), ObOp.Opcional, 15);
                        icms.VFCPUFDest = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMSUFDest>(nameof(DFeNFe.ICMSUFDest.VFCPUFDest)), ObOp.Opcional, 15);
                        icms.VICMSUFRemet = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMSUFDest>(nameof(DFeNFe.ICMSUFDest.VICMSUFRemet)), ObOp.Opcional, 15);

                        if (versaoNFe >= 4)
                        {
                            icms.VFCP = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.VFCP)), ObOp.Opcional, 15);
                            icms.VFCPST = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS10>(nameof(DFeNFe.ICMS10.VFCPST)), ObOp.Opcional, 15);
                            icms.VFCPSTRet = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS60>(nameof(DFeNFe.ICMS60.VFCPSTRet)), ObOp.Opcional, 15);
                            icms.VIPIDevol = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.IPIDevol>(nameof(DFeNFe.IPIDevol.VIPIDevol)), ObOp.Opcional, 15);
                            icms.QBCMono = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS02>(nameof(DFeNFe.ICMS02.QBCMono)), ObOp.Opcional, 15);
                            icms.VICMSMono = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS02>(nameof(DFeNFe.ICMS02.VICMSMono)), ObOp.Opcional, 15);
                            icms.QBCMonoReten = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS15>(nameof(DFeNFe.ICMS15.QBCMonoReten)), ObOp.Opcional, 15);
                            icms.VICMSMonoReten = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS15>(nameof(DFeNFe.ICMS15.VICMSMonoReten)), ObOp.Opcional, 15);
                            icms.QBCMonoRet = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS61>(nameof(DFeNFe.ICMS61.QBCMonoRet)), ObOp.Opcional, 15);
                            icms.VICMSMonoRet = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS61>(nameof(DFeNFe.ICMS61.VICMSMonoRet)), ObOp.Opcional, 15);
                        }
                    }
                    #endregion
        }

        private void ProcessarTotaisIcmsSt(int nProd, int lenPipesRegistro)
        {
                    //layout = prefix + this.FSegmento + "|vICMSUFDest|vICMSUFRemet|vFCPUFDest";
                    totalOficial.ICMSTot.VICMSUFDest = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMSUFDest>(nameof(DFeNFe.ICMSUFDest.VICMSUFDest)), ObOp.Opcional, 15);
                    totalOficial.ICMSTot.VICMSUFRemet = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMSUFDest>(nameof(DFeNFe.ICMSUFDest.VICMSUFRemet)), ObOp.Opcional, 15);
                    totalOficial.ICMSTot.VFCPUFDest = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMSUFDest>(nameof(DFeNFe.ICMSUFDest.VFCPUFDest)), ObOp.Opcional, 15);
        }

        private void ProcessarTotaisFcp(int nProd, int lenPipesRegistro)
        {
                    //layout = (NFe.infNFe.Versao >= 3 ?
                    //            "§W17|VServ|VBC|VISS|VPIS|VCOFINS|dCompet|vDeducao|vOutro|vDescIncond|vDescCond|vISSRet|cRegTrib" :
                    //            "§W17|VServ|VBC|VISS|VPIS|VCOFINS");
                    // Grupo da TAG <total><ISSQNtot>.
                    #region <total><ISSQNtot>
                    var issqn = totalOficial.ISSQNtot;
                    issqn.VServ = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ISSQNtot>(nameof(DFeNFe.ISSQNtot.VServ)), ObOp.Opcional, 15);
                    issqn.VBC = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ICMS00>(nameof(DFeNFe.ICMS00.VBC)), ObOp.Opcional, 15);
                    issqn.VISS = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ISSQNtot>(nameof(DFeNFe.ISSQNtot.VISS)), ObOp.Opcional, 15);
                    issqn.VPIS = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.PISAliq>(nameof(DFeNFe.PISAliq.VPIS)), ObOp.Opcional, 15);
                    issqn.VCOFINS = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.COFINSAliq>(nameof(DFeNFe.COFINSAliq.VCOFINS)), ObOp.Opcional, 15);

                    if ((double)versaoNFe >= 3.10)
                    {
                        issqn.DCompet = (DateTime)this.LerCampo(TpcnTipoCampo.tcDatYYYY_MM_DD, XmlTag<DFeNFe.ISSQNtot>(nameof(DFeNFe.ISSQNtot.DCompet)), ObOp.Opcional, 10, 10, true, false);
                        issqn.VDeducao = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ISSQN>(nameof(DFeNFe.ISSQN.VDeducao)), ObOp.Opcional, 15);
                        issqn.VOutro = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.Prod>(nameof(DFeNFe.Prod.VOutro)), ObOp.Opcional, 15);
                        issqn.VDescIncond = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ISSQN>(nameof(DFeNFe.ISSQN.VDescIncond)), ObOp.Opcional, 15);
                        issqn.VDescCond = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ISSQN>(nameof(DFeNFe.ISSQN.VDescCond)), ObOp.Opcional, 15);
                        issqn.VISSRet = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ISSQN>(nameof(DFeNFe.ISSQN.VISSRet)), ObOp.Opcional, 15);
                        issqn.CRegTrib = (CodigoRegimeEspecialTributacao)this.LerInt32(XmlTag<DFeNFe.ISSQNtot>(nameof(DFeNFe.ISSQNtot.CRegTrib)), ObOp.Opcional, 1, 1);
                    }
                    #endregion
        }

        private void ProcessarTotaisIpi(int nProd, int lenPipesRegistro)
        {
                    //layout = "§W23|VRetPIS|VRetCOFINS|VRetCSLL|VBCIRRF|VIRRF|VBCRetPrev|VRetPrev"; //ok
                    // Grupo da TAG <total><retTrib>.
                    #region <total><retTrib>
                    var retencoes = totalOficial.RetTrib;
                    retencoes.VRetPIS = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.RetTrib>(nameof(DFeNFe.RetTrib.VRetPIS)), ObOp.Opcional, 15);
                    retencoes.VRetCOFINS = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.RetTrib>(nameof(DFeNFe.RetTrib.VRetCOFINS)), ObOp.Opcional, 15);
                    retencoes.VRetCSLL = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.RetTrib>(nameof(DFeNFe.RetTrib.VRetCSLL)), ObOp.Opcional, 15);
                    retencoes.VBCIRRF = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.RetTrib>(nameof(DFeNFe.RetTrib.VBCIRRF)), ObOp.Opcional, 15);
                    retencoes.VIRRF = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.RetTrib>(nameof(DFeNFe.RetTrib.VIRRF)), ObOp.Opcional, 15);
                    retencoes.VBCRetPrev = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.RetTrib>(nameof(DFeNFe.RetTrib.VBCRetPrev)), ObOp.Opcional, 15);
                    retencoes.VRetPrev = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.RetTrib>(nameof(DFeNFe.RetTrib.VRetPrev)), ObOp.Opcional, 15);
                    #endregion
        }

        private void ProcessarTotaisPis(int nProd, int lenPipesRegistro)
        {
                    //layout = "W31|vIS|"

                    totalOficial.ISTot.VIS = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.IS>(nameof(DFeNFe.IS.VIS)), ObOp.Obrigatorio, 15);
        }

        private void ProcessarBaseTotalIbsCbs()
        {
            const string tag = "vBCIBSCBS";
            if (!string.IsNullOrEmpty(RetornarConteudoTag(tag, true, ObOp.Opcional)))
            {
                totalOficial.IBSCBSTot.VBCIBSCBS = LerDouble(TpcnTipoCampo.tcDouble2, tag, ObOp.Obrigatorio, 15);
            }
        }

        private void ProcessarTotaisIssqn(int nProd, int lenPipesRegistro)
        {
                    //layout = "W36|vIBS|vCredPres|vCredPresCondSus|"

                    var ibs = ObterTotalIbs();
                    ibs.VIBS = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GIBSCBS>(nameof(DFeNFe.GIBSCBS.VIBS)), ObOp.Obrigatorio, 15);
                    ibs.VCredPres = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GIBSCredPres>(nameof(DFeNFe.GIBSCredPres.VCredPres)), ObOp.Obrigatorio, 15);
                    ibs.VCredPresCondSus = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GIBSCredPres>(nameof(DFeNFe.GIBSCredPres.VCredPresCondSus)), ObOp.Obrigatorio, 15);
        }

        private void ProcessarTotaisRetencoes(int nProd, int lenPipesRegistro)
        {
                    //layout = "W37|vDif|vDevTrib|vIBSUF|"

                    var ibsUf = ObterTotalIbs().GIBSUF;
                    ibsUf.VDif = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GDif>(nameof(DFeNFe.GDif.VDif)), ObOp.Obrigatorio, 15);
                    ibsUf.VDevTrib = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GDevTrib>(nameof(DFeNFe.GDevTrib.VDevTrib)), ObOp.Obrigatorio, 15);
                    ibsUf.VIBSUF = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GIBSUF>(nameof(DFeNFe.GIBSUF.VIBSUF)), ObOp.Obrigatorio, 15);
        }

        private void ProcessarTotaisTributos(int nProd, int lenPipesRegistro)
        {
                    //layout = "W42|vDif|vDevTrib|vIBSMun|"

                    var ibsMun = ObterTotalIbs().GIBSMun;
                    ibsMun.VDif = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GDif>(nameof(DFeNFe.GDif.VDif)), ObOp.Obrigatorio, 15);
                    ibsMun.VDevTrib = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GDevTrib>(nameof(DFeNFe.GDevTrib.VDevTrib)), ObOp.Obrigatorio, 15);
                    ibsMun.VIBSMun = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GIBSMun>(nameof(DFeNFe.GIBSMun.VIBSMun)), ObOp.Obrigatorio, 15);
        }

        private void ProcessarTotaisIcmsUfDest(int nProd, int lenPipesRegistro)
        {
                    //layout = "W50|vDif|vDevTrib|vCBS|vCredPres|vCredPresCondSus|"

                    var cbs = totalOficial.IBSCBSTot.GCBS ?? (totalOficial.IBSCBSTot.GCBS = new DFeNFe.GCBSTot());
                    cbs.VDif = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GDif>(nameof(DFeNFe.GDif.VDif)), ObOp.Obrigatorio, 15);
                    cbs.VDevTrib = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GDevTrib>(nameof(DFeNFe.GDevTrib.VDevTrib)), ObOp.Obrigatorio, 15);
                    cbs.VCBS = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GCBS>(nameof(DFeNFe.GCBS.VCBS)), ObOp.Obrigatorio, 15);
                    cbs.VCredPres = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GIBSCredPres>(nameof(DFeNFe.GIBSCredPres.VCredPres)), ObOp.Obrigatorio, 15);
                    cbs.VCredPresCondSus = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GIBSCredPres>(nameof(DFeNFe.GIBSCredPres.VCredPresCondSus)), ObOp.Obrigatorio, 15);
        }

        private DFeNFe.GIBSTot ObterTotalIbs()
        {
            if (totalOficial.IBSCBSTot.GIBS == null)
            {
                totalOficial.IBSCBSTot.GIBS = new DFeNFe.GIBSTot
                {
                    GIBSUF = new DFeNFe.GIBSUFTot(),
                    GIBSMun = new DFeNFe.GIBSMunTot()
                };
            }

            return totalOficial.IBSCBSTot.GIBS;
        }

        private void ProcessarTotaisFcpUfDest(int nProd, int lenPipesRegistro)
        {
                    //layout = "W57|vIBSMono|vCBSMono|vIBSMonoReten|vCBSMonoReten|vIBSMonoRet|vCBSMonoRet|"

                    var monofasia = totalOficial.IBSCBSTot.GMono ?? (totalOficial.IBSCBSTot.GMono = new DFeNFe.GMono());
                    monofasia.VIBSMono = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GMonoPadrao>(nameof(DFeNFe.GMonoPadrao.VIBSMono)), ObOp.Obrigatorio, 15);
                    monofasia.VCBSMono = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GMonoPadrao>(nameof(DFeNFe.GMonoPadrao.VCBSMono)), ObOp.Obrigatorio, 15);
                    monofasia.VIBSMonoReten = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GMonoReten>(nameof(DFeNFe.GMonoReten.VIBSMonoReten)), ObOp.Obrigatorio, 15);
                    monofasia.VCBSMonoReten = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GMonoReten>(nameof(DFeNFe.GMonoReten.VCBSMonoReten)), ObOp.Obrigatorio, 15);
                    monofasia.VIBSMonoRet = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GMonoRet>(nameof(DFeNFe.GMonoRet.VIBSMonoRet)), ObOp.Obrigatorio, 15);
                    monofasia.VCBSMonoRet = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GMonoRet>(nameof(DFeNFe.GMonoRet.VCBSMonoRet)), ObOp.Obrigatorio, 15);
        }

        private void ProcessarTotaisFcpUfRemet(int nProd, int lenPipesRegistro)
        {
                    var campos = Registro.Split('|');
                    var informouEstorno = (campos.Length > 1 && !string.IsNullOrWhiteSpace(campos[1])) ||
                        (campos.Length > 2 && !string.IsNullOrWhiteSpace(campos[2]));
                    var valorIbs = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GEstornoCred>(nameof(DFeNFe.GEstornoCred.VIBSEstCred)), ObOp.Opcional, 1, 13);
                    var valorCbs = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.GEstornoCred>(nameof(DFeNFe.GEstornoCred.VCBSEstCred)), ObOp.Opcional, 1, 13);
                    if (informouEstorno)
                    {
                        totalOficial.IBSCBSTot.GEstornoCred = new DFeNFe.GEstornoCred
                        {
                            VIBSEstCred = valorIbs,
                            VCBSEstCred = valorCbs
                        };
                    }
        }

        private void ProcessarTotalTributacaoSimplesNacional()
        {
            totalOficial.IBSCBSTot.GTribSN = new DFeNFe.GTribSNTot
            {
                VIBSSN = this.LerDouble(TpcnTipoCampo.tcDouble2, "vIBSSN", ObOp.Obrigatorio, 1, 15),
                VCBSSN = this.LerDouble(TpcnTipoCampo.tcDouble2, "vCBSSN", ObOp.Obrigatorio, 1, 15)
            };
        }

        private void ProcessarTotaisIbsCbs(int nProd, int lenPipesRegistro)
        {
                    //layout = "W60|vNFTot|"

                    var valorNotaFiscal = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.Total>(nameof(DFeNFe.Total.VNFTot)), ObOp.Opcional, 15, true);

                    if (valorNotaFiscal >= 0)
                    {
                        totalOficial.VNFTot = valorNotaFiscal;
                    }
        }

        private void ProcessarTransporte(int nProd, int lenPipesRegistro)
        {
                    //layout = "§X|modFrete"; //ok
                    // Grupo da TAG <transp>.
                    transporteOficial.ModFrete = (ModalidadeFrete)this.LerInt32(XmlTag<DFeNFe.Transp>(nameof(DFeNFe.Transp.ModFrete)), ObOp.Obrigatorio, 1, 1);
        }

        private void ProcessarTransportador(int nProd, int lenPipesRegistro)
        {
                    //layout = "§X03|xNome|IE|xEnder|UF|xMun"; //ok - alterado em 18/3/15
                    //layout = "§X03|xNome|IE|xEnder|xMun|UF"; //ok
                    // Grupo da TAG <transp><transporta>.
                    #region <transp><TRansportadora>
                    var transportador = ObterTransportador();
                    transportador.XNome = this.LerString(XmlTag<DFeNFe.Emit>(nameof(DFeNFe.Emit.XNome)), ObOp.Opcional, 1, 60);
                    transportador.IE = this.LerString(XmlTag<DFeNFe.RefNFP>(nameof(DFeNFe.RefNFP.IE)), ObOp.Opcional, 0, 14);
                    transportador.XEnder = this.LerString(XmlTag<DFeNFe.Transporta>(nameof(DFeNFe.Transporta.XEnder)), ObOp.Opcional, 1, 60);
                    transportador.XMun = this.LerString(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.XMun)), ObOp.Opcional, 1, 60);
#if INTEROP
                    transportador.UF = LerUF(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.UF)), ObOp.Opcional) ?? UFBrasil.NaoDefinido;
#else
                    transportador.UF = LerUF(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.UF)), ObOp.Opcional);
#endif
                    #endregion
        }

        private void ProcessarVeiculoTransporte(int nProd, int lenPipesRegistro)
        {
                    //layout = "§X04|CNPJ"; //ok

                    ObterTransportador().CNPJ = this.LerString(XmlTag<DFeNFe.RefNF>(nameof(DFeNFe.RefNF.CNPJ)), ObOp.Opcional, 14, 14);
        }

        private void ProcessarReboque(int nProd, int lenPipesRegistro)
        {
                    //layout = "§X05|CPF"; //ok

                    ObterTransportador().CPF = this.LerString(XmlTag<DFeNFe.RefNFP>(nameof(DFeNFe.RefNFP.CPF)), ObOp.Opcional, 11, 11);
        }

        private void ProcessarVolume(int nProd, int lenPipesRegistro)
        {
                    //layout = "§X11|VServ|VBCRet|PICMSRet|VICMSRet|CFOP|CMunFG"; //ok
                    // Grupo da TAG <transp><retTransp>.
                    #region <transp><retTransp>
                    transporteOficial.RetTransp = new DFeNFe.RetTransp
                    {
                        VServ = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.ISSQNtot>(nameof(DFeNFe.ISSQNtot.VServ)), ObOp.Obrigatorio, 15),
                        VBCRet = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.RetTransp>(nameof(DFeNFe.RetTransp.VBCRet)), ObOp.Obrigatorio, 15),
                        PICMSRet = this.LerDouble(this.TipoCampo42, XmlTag<DFeNFe.RetTransp>(nameof(DFeNFe.RetTransp.PICMSRet)), ObOp.Obrigatorio, this.CasasDecimais75),
                        VICMSRet = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.RetTransp>(nameof(DFeNFe.RetTransp.VICMSRet)), ObOp.Obrigatorio, 15),
                        CFOP = this.LerString(XmlTag<DFeNFe.Prod>(nameof(DFeNFe.Prod.CFOP)), ObOp.Obrigatorio, 4, 4),
                        CMunFG = this.LerInt32(XmlTag<DFeNFe.Ide>(nameof(DFeNFe.Ide.CMunFG)), ObOp.Obrigatorio, 7, 7)
                    };
                    #endregion
        }

        private void ProcessarLacre(int nProd, int lenPipesRegistro)
        {
                    //layout = "§X18|Placa|UF|RNTC"; //ok
                    // Grupo da TAG <transp><veicTransp>.
                    #region <transp><veicTransp>
                    transporteOficial.VeicTransp = new DFeNFe.VeicTransp
                    {
                        Placa = this.LerString(XmlTag<DFeNFe.VeiculoBase>(nameof(DFeNFe.VeiculoBase.Placa)), ObOp.Obrigatorio, 1, 8),
#if INTEROP
                        UF = LerUF(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.UF)), ObOp.Obrigatorio) ?? UFBrasil.NaoDefinido,
#else
                        UF = LerUF(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.UF)), ObOp.Obrigatorio),
#endif
                        RNTC = VazioParaNulo(this.LerString(XmlTag<DFeNFe.VeiculoBase>(nameof(DFeNFe.VeiculoBase.RNTC)), ObOp.Opcional, 1, 20))
                    };
                    #endregion
        }

        private void ProcessarFatura(int nProd, int lenPipesRegistro)
        {
                    //layout = "§X22|Placa|UF|RNTC" + (NFe.infNFe.Versao >= 3 ? "|vagao|balsa" : "");
                    // Grupo da TAG <transp><reboque>.
                    #region <transp><reboque>
                    if (transporteOficial.Reboque == null)
                    {
                        transporteOficial.Reboque = new List<DFeNFe.Reboque>();
                    }
                    transporteOficial.Reboque.Add(new DFeNFe.Reboque
                    {
                        Placa = this.LerString(XmlTag<DFeNFe.VeiculoBase>(nameof(DFeNFe.VeiculoBase.Placa)), ObOp.Obrigatorio, 1, 8),
#if INTEROP
                        UF = LerUF(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.UF)), ObOp.Obrigatorio) ?? UFBrasil.NaoDefinido,
#else
                        UF = LerUF(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.UF)), ObOp.Obrigatorio),
#endif
                        RNTC = VazioParaNulo(this.LerString(XmlTag<DFeNFe.VeiculoBase>(nameof(DFeNFe.VeiculoBase.RNTC)), ObOp.Opcional, 1, 20))
                    });
                    if (versaoNFe >= 3)
                    {
                        transporteOficial.Vagao = VazioParaNulo(this.LerString(XmlTag<DFeNFe.Transp>(nameof(DFeNFe.Transp.Vagao)), ObOp.Opcional, 1, 20));
                        transporteOficial.Balsa = VazioParaNulo(this.LerString(XmlTag<DFeNFe.Transp>(nameof(DFeNFe.Transp.Balsa)), ObOp.Opcional, 1, 20));
                    }
                    #endregion
        }

        private void ProcessarDuplicata(int nProd, int lenPipesRegistro)
        {
                    //layout = "§X26|QVol|Esp|Marca|NVol|PesoL|PesoB"; //ok
                    // Grupo da TAG <transp><vol>.
                    #region <transp><vol>
                    transporteOficial.Vol.Add(new DFeNFe.Vol
                    {
                        QVol = this.LerInt32(XmlTag<DFeNFe.Vol>(nameof(DFeNFe.Vol.QVol)), ObOp.Obrigatorio, 1, 15),
                        Esp = VazioParaNulo(this.LerString(XmlTag<DFeNFe.Vol>(nameof(DFeNFe.Vol.Esp)), ObOp.Opcional, 1, 60)),
                        Marca = VazioParaNulo(this.LerString(XmlTag<DFeNFe.Vol>(nameof(DFeNFe.Vol.Marca)), ObOp.Opcional, 1, 60)),
                        NVol = VazioParaNulo(this.LerString(XmlTag<DFeNFe.Vol>(nameof(DFeNFe.Vol.NVol)), ObOp.Opcional, 1, 60)),
                        PesoL = this.LerDouble(TpcnTipoCampo.tcDouble3, XmlTag<DFeNFe.VeicProd>(nameof(DFeNFe.VeicProd.PesoL)), ObOp.Opcional, 15),
                        PesoB = this.LerDouble(TpcnTipoCampo.tcDouble3, XmlTag<DFeNFe.VeicProd>(nameof(DFeNFe.VeicProd.PesoB)), ObOp.Opcional, 15)
                    });
                    #endregion
        }

        private void ProcessarPagamento(int nProd, int lenPipesRegistro)
        {
                    //layout = "§X33|NLacre"; //ok
                    // Grupo da TAG <transp><vol><lacres>.
                    #region <transp><vol><lacres>
                    var volume = transporteOficial.Vol[transporteOficial.Vol.Count - 1];
                    if (volume.Lacres == null)
                    {
                        volume.Lacres = new List<DFeNFe.Lacres>();
                    }
                    volume.Lacres.Add(new DFeNFe.Lacres
                    {
                        NLacre = this.LerString(XmlTag<DFeNFe.Lacres>(nameof(DFeNFe.Lacres.NLacre)), ObOp.Obrigatorio, 1, 60)
                    });
                    #endregion
        }

        private DFeNFe.Transporta ObterTransportador()
        {
            if (transporteOficial.Transporta == null)
            {
                transporteOficial.Transporta = new DFeNFe.Transporta();
            }
            return transporteOficial.Transporta;
        }

        private UFBrasil? LerUF(string campo, ObOp obrigatoriedade)
        {
            var uf = this.LerString(campo, obrigatoriedade, 2, 2);
            return string.IsNullOrWhiteSpace(uf) ? (UFBrasil?)null : (UFBrasil)Enum.Parse(typeof(UFBrasil), uf);
        }

        private void ProcessarFormaPagamento(int nProd, int lenPipesRegistro)
        {
                    //layout = "§Y02|NFat|VOrig|VDesc|VLiq"; //ok
                    // Grupo da TAG <cobr>.
                    #region <cobr>
                    var cobranca = CriarCobranca();
                    cobranca.Fat = new DFeNFe.Fat
                    {
                        NFat = this.LerString(XmlTag<DFeNFe.Fat>(nameof(DFeNFe.Fat.NFat)), ObOp.Opcional, 1, 60),
                        VOrig = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.Fat>(nameof(DFeNFe.Fat.VOrig)), ObOp.Opcional, 15),
                        VDesc = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.Prod>(nameof(DFeNFe.Prod.VDesc)), ObOp.None, 15, true),
                        VLiq = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.Fat>(nameof(DFeNFe.Fat.VLiq)), ObOp.Opcional, 15)
                    };
                    #endregion
        }

        private void ProcessarTroco(int nProd, int lenPipesRegistro)
        {
                    //layout = "§Y07|NDup|DVenc|VDup"; //ok
                    // Grupo da TAG <cobr><dup>.
                    #region <cobr><dup>
                    var cobranca = CriarCobranca();
                    if (cobranca.Dup == null) cobranca.Dup = new List<DFeNFe.Dup>();
                    var duplicata = new DFeNFe.Dup();
                    if (DateTime.Today >= new DateTime(2018, 9, 3))
                        duplicata.NDup = this.LerString(XmlTag<DFeNFe.Dup>(nameof(DFeNFe.Dup.NDup)), ObOp.Opcional, 1, 3);
                    else
                        duplicata.NDup = this.LerString(XmlTag<DFeNFe.Dup>(nameof(DFeNFe.Dup.NDup)), ObOp.Opcional, 1, 60);
                    duplicata.DVenc = (DateTime)this.LerCampo(TpcnTipoCampo.tcDatYYYY_MM_DD, XmlTag<DFeNFe.Dup>(nameof(DFeNFe.Dup.DVenc)), ObOp.Opcional, 10, 10, true, false);
                    duplicata.VDup = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.Dup>(nameof(DFeNFe.Dup.VDup)), ObOp.Opcional, 15);
                    cobranca.Dup.Add(duplicata);
                    #endregion


                // NFC-e e NF-e.
        }

        private void ProcessarCartao(int nProd, int lenPipesRegistro)
        {
                    #region YA

                    //_LayoutTXT.Add("YA_9", prefix +  "YA|indPag|tPag|xPag|vPag|CNPJ|tBand|cAut|tpIntegra|");
                    //_LayoutTXT.Add("YA_14", prefix + "YA|indPag|tPag|xPag|vPag|dPag|CNPJPag|UFPag|CNPJ|tBand|cAut|tpIntegra|CNPJReceb|idTermPag|");


                    var pagamentoLegado = new NFeTxtPagamentoLido();
                    pagamentoLegado.indPag = (TpcnIndicadorPagamento)this.LerInt32(XmlTag<DFeNFe.DetPag>(nameof(DFeNFe.DetPag.IndPag)), ObOp.Opcional, 1, 1, true);
                    pagamentoLegado.tPag = (TpcnFormaPagamento)this.LerInt32(XmlTag<DFeNFe.DetPag>(nameof(DFeNFe.DetPag.TPag)), ObOp.Obrigatorio, 2, 2);
                    pagamentoLegado.xPag = this.LerString(XmlTag<DFeNFe.DetPag>(nameof(DFeNFe.DetPag.XPag)), ObOp.Opcional, 0, 60);
                    pagamentoLegado.vPag = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.DetPag>(nameof(DFeNFe.DetPag.VPag)), ObOp.Obrigatorio, 15);

                    if (lenPipesRegistro >= 14)
                    {
                        pagamentoLegado.dPag = (DateTime)this.LerCampo(TpcnTipoCampo.tcDatYYYY_MM_DD, XmlTag<DFeNFe.Avulsa>(nameof(DFeNFe.Avulsa.DPag)), ObOp.Opcional, 10, 10, true, false);
                        pagamentoLegado.CNPJPag = this.LerString(XmlTag<DFeNFe.DetPag>(nameof(DFeNFe.DetPag.CNPJPag)), ObOp.Opcional, 14, 14);
                        pagamentoLegado.UFPag = this.LerString(XmlTag<DFeNFe.DetPag>(nameof(DFeNFe.DetPag.UFPag)), ObOp.Opcional, 1, 2);
                    }

                    pagamentoLegado.CNPJ = this.LerString(XmlTag<DFeNFe.RefNF>(nameof(DFeNFe.RefNF.CNPJ)), ObOp.Opcional, 14, 14);
                    pagamentoLegado.tBand = (TpcnBandeiraCartao)this.LerInt32(XmlTag<DFeNFe.Card>(nameof(DFeNFe.Card.TBand)), ObOp.Opcional, 2, 2);
                    pagamentoLegado.cAut = this.LerString(XmlTag<DFeNFe.Card>(nameof(DFeNFe.Card.CAut)), ObOp.Opcional, 1, 128);
                    pagamentoLegado.tpIntegra = this.LerInt32(XmlTag<DFeNFe.Card>(nameof(DFeNFe.Card.TpIntegra)), ObOp.Opcional, 1, 1);

                    if (lenPipesRegistro >= 14)
                    {
                        pagamentoLegado.CNPJReceb = this.LerString(XmlTag<DFeNFe.Card>(nameof(DFeNFe.Card.CNPJReceb)), ObOp.Opcional, 14, 14);
                        pagamentoLegado.idTermPag = this.LerString(XmlTag<DFeNFe.Card>(nameof(DFeNFe.Card.IdTermPag)), ObOp.Opcional, 0, 40);
                    }

                    var pagamentoOficial = this.nfeOficial.InfNFeField.Pag ?? (this.nfeOficial.InfNFeField.Pag = new DFeNFe.Pag());
                    pagamentoOficial.DetPag.Add(new DFeNFe.DetPag
                    {
                        IndPag = ObterEnumOpcional(
                            pagamentoLegado.indPag == TpcnIndicadorPagamento.ipNone ? -1 : (int)pagamentoLegado.indPag,
                            (IndicadorPagamento)(-1)),
                        TPag = (MeioPagamento)(int)pagamentoLegado.tPag,
                        XPag = pagamentoLegado.tPag == TpcnFormaPagamento.fpOutro ? VazioParaNulo(pagamentoLegado.xPag) : null,
                        VPag = pagamentoLegado.vPag, DPag = pagamentoLegado.dPag, CNPJPag = VazioParaNulo(pagamentoLegado.CNPJPag),
                        UFPag = string.IsNullOrWhiteSpace(pagamentoLegado.UFPag) ? default(UFBrasil) : (UFBrasil)Enum.Parse(typeof(UFBrasil), pagamentoLegado.UFPag, true),
                        Card = pagamentoLegado.tpIntegra == 0 ? null : new DFeNFe.Card { TpIntegra = (TipoIntegracaoPagamento)pagamentoLegado.tpIntegra, CNPJ = VazioParaNulo(pagamentoLegado.CNPJ), TBand = ObterEnumOpcional(pagamentoLegado.tBand == 0 ? -1 : (int)pagamentoLegado.tBand, (BandeiraOperadoraCartao)(-1)), CAut = VazioParaNulo(pagamentoLegado.cAut), CNPJReceb = VazioParaNulo(pagamentoLegado.CNPJReceb), IdTermPag = VazioParaNulo(pagamentoLegado.idTermPag) }
                    });

                    #endregion
        }

        private void ProcessarCnpjInstituicaoPagadora(int nProd, int lenPipesRegistro)
        {
                    this.nfeOficial.InfNFeField.Pag.VTroco = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.Pag>(nameof(DFeNFe.Pag.VTroco)), ObOp.Opcional, 15);
        }

        private void ProcessarTipoIntegracaoPagamento()
        {
            var tipoIntegracao = this.LerInt32(XmlTag<DFeNFe.Card>(nameof(DFeNFe.Card.TpIntegra)), ObOp.Obrigatorio, 1, 1);
            var detalhe = this.nfeOficial.InfNFeField.Pag.DetPag[this.nfeOficial.InfNFeField.Pag.DetPag.Count - 1];
            if (detalhe.Card == null) detalhe.Card = new DFeNFe.Card();
            detalhe.Card.TpIntegra = (TipoIntegracaoPagamento)tipoIntegracao;
        }

        private DFeNFe.Cobr CriarCobranca()
        {
            if (this.nfeOficial.InfNFeField.Cobr == null) this.nfeOficial.InfNFeField.Cobr = new DFeNFe.Cobr();
            return this.nfeOficial.InfNFeField.Cobr;
        }
        private void ProcessarIntermediador(int nProd, int lenPipesRegistro)
        {
                    this.nfeOficial.InfNFeField.InfIntermed = new DFeNFe.InfIntermed
                    {
                        CNPJ = LerString(XmlTag<DFeNFe.RefNF>(nameof(DFeNFe.RefNF.CNPJ)), ObOp.Obrigatorio, 1, 14, true),
                        IdCadIntTran = LerString(XmlTag<DFeNFe.InfIntermed>(nameof(DFeNFe.InfIntermed.IdCadIntTran)), ObOp.Obrigatorio, 1, 60, true)
                    };
        }

        private void ProcessarInformacoesAdicionais(int nProd, int lenPipesRegistro)
        {
                    //layout = "§Z|InfAdFisco|InfCpl"; //ok
                    // Grupo da TAG <infAdic>.
                    #region <InfAdic>
                    var informacaoFisco = this.LerString(XmlTag<DFeNFe.InfAdic>(nameof(DFeNFe.InfAdic.InfAdFisco)), ObOp.Opcional, 1, 2000, false);
                    var informacaoContribuinte = this.LerString(XmlTag<DFeNFe.InfAdic>(nameof(DFeNFe.InfAdic.InfCpl)), ObOp.Opcional, 1, 5000, false);
                    if (string.IsNullOrEmpty(informacaoFisco) && string.IsNullOrEmpty(informacaoContribuinte)) return;

                    var informacoes = CriarInformacoesAdicionais();
                    informacoes.InfAdFisco += informacaoFisco;
                    informacoes.InfCpl += informacaoContribuinte;
                    #endregion
        }

        private void AdicionarObservacaoContribuinte(int nProd, int lenPipesRegistro)
        {
                    //layout = "§Z04|XCampo|XTexto"; //ok
                    // Grupo da TAG <infAdic><obsCont>.
                    #region <infAdic><obsCont>
                    var informacoes = CriarInformacoesAdicionais();
                    if (informacoes.ObsCont == null) informacoes.ObsCont = new List<DFeNFe.ObsCont>();
                    informacoes.ObsCont.Add(new DFeNFe.ObsCont { XCampo = this.LerString(XmlTag<DFeNFe.ObsCont>(nameof(DFeNFe.ObsCont.XCampo)), ObOp.Obrigatorio, 1, 20), XTexto = this.LerString(XmlTag<DFeNFe.ObsCont>(nameof(DFeNFe.ObsCont.XTexto)), ObOp.Obrigatorio, 1, 60) });
                    #endregion
        }

        private void AdicionarObservacaoFisco(int nProd, int lenPipesRegistro)
        {
                    //layout = "§Z07|XCampo|XTexto"; //ok - ?
                    // Grupo da TAG <infAdic><obsFisco>.
                    #region <infAdic><obsFisco>
                    var informacoes = CriarInformacoesAdicionais();
                    if (informacoes.ObsFisco == null) informacoes.ObsFisco = new List<DFeNFe.ObsFisco>();
                    informacoes.ObsFisco.Add(new DFeNFe.ObsFisco { XCampo = this.LerString(XmlTag<DFeNFe.ObsCont>(nameof(DFeNFe.ObsCont.XCampo)), ObOp.Obrigatorio, 1, 20), XTexto = this.LerString(XmlTag<DFeNFe.ObsCont>(nameof(DFeNFe.ObsCont.XTexto)), ObOp.Obrigatorio, 1, 60) });
                    #endregion
        }

        private void AdicionarProcessoReferenciado(int nProd, int lenPipesRegistro)
        {
                    //layout = "§Z10|NProc|IndProc"; //ok
                    // Grupo da TAG <infAdic><procRef>.
                    #region <infAdic><procRef>
                    var informacoes = CriarInformacoesAdicionais();
                    if (informacoes.ProcRef == null) informacoes.ProcRef = new List<DFeNFe.ProcRef>();
                    var processo = new DFeNFe.ProcRef { NProc = this.LerString(XmlTag<DFeNFe.ProcRef>(nameof(DFeNFe.ProcRef.NProc)), ObOp.Obrigatorio, 1, 60), IndProc = (IndicadorOrigemProcesso)this.LerInt32(XmlTag<DFeNFe.ProcRef>(nameof(DFeNFe.ProcRef.IndProc)), ObOp.Obrigatorio, 1, 1) };
                    if (lenPipesRegistro >= 4)
                    {
                        processo.TpAto = ObterEnumOpcional(
                            this.LerInt32(XmlTag<DFeNFe.ProcRef>(nameof(DFeNFe.ProcRef.TpAto)), ObOp.Opcional, 2, 2),
                            (TipoAtoConcessorio)(-1));
                    }
                    informacoes.ProcRef.Add(processo);
                    #endregion
        }

        private void ProcessarExportacao()
        {
                    if (versaoNFe >= 3)
                    {
                        //layout = prefix + this.FSegmento + "|UFSaidaPais|xLocExporta|xLocDespacho"; //ok
                        // Grupo da TAG <exporta>.
                        this.nfeOficial.InfNFeField.Exporta = new DFeNFe.Exporta
                        {
                            UFSaidaPais = (UFBrasil)Enum.Parse(typeof(UFBrasil), this.LerString(XmlTag<DFeNFe.Exporta>(nameof(DFeNFe.Exporta.UFSaidaPais)), ObOp.Obrigatorio, 2, 2), true),
                            XLocExporta = this.LerString(XmlTag<DFeNFe.Exporta>(nameof(DFeNFe.Exporta.XLocExporta)), ObOp.Obrigatorio, 1, 60),
                            XLocDespacho = VazioParaNulo(this.LerString(XmlTag<DFeNFe.Exporta>(nameof(DFeNFe.Exporta.XLocDespacho)), ObOp.Opcional, 1, 60))
                        };
                    }
                    else
                    {
                        //layout = "§ZA|UFEmbarq|XLocEmbarq"; //ok
                        // Grupo da TAG <exporta>.
                        this.LerString(NFeTxtFieldNames.UfEmbarque, ObOp.Obrigatorio, 2, 2);
                        this.LerString(NFeTxtFieldNames.LocalEmbarque, ObOp.Obrigatorio, 1, 60);
                    }
        }

        private void ProcessarCompra()
        {
                    //layout = "§ZB|XNEmp|XPed|XCont"; //ok
                    // Grupo da TAG <compra>.
                    this.nfeOficial.InfNFeField.Compra = new DFeNFe.Compra
                    {
                        XNEmp = VazioParaNulo(this.LerString(XmlTag<DFeNFe.Compra>(nameof(DFeNFe.Compra.XNEmp)), ObOp.Opcional, 1, 17)),
                        XPed = VazioParaNulo(this.LerString(XmlTag<DFeNFe.Prod>(nameof(DFeNFe.Prod.XPed)), ObOp.Opcional, 1, 60)),
                        XCont = VazioParaNulo(this.LerString(XmlTag<DFeNFe.Compra>(nameof(DFeNFe.Compra.XCont)), ObOp.Opcional, 1, 60))
                    };
        }

        private void AdicionarFornecimentoDiario()
        {
                    //layout = "§ZC04|dia|qtde";
                    if (this.nfeOficial.InfNFeField.Cana == null) this.nfeOficial.InfNFeField.Cana = new DFeNFe.Cana();
                    if (this.nfeOficial.InfNFeField.Cana.ForDia == null) this.nfeOficial.InfNFeField.Cana.ForDia = new List<DFeNFe.ForDia>();
                    this.nfeOficial.InfNFeField.Cana.ForDia.Add(new DFeNFe.ForDia { Dia = this.LerInt32(XmlTag<DFeNFe.ForDia>(nameof(DFeNFe.ForDia.Dia)), ObOp.Obrigatorio, 1, 2), Qtde = this.LerDouble(TpcnTipoCampo.tcDouble10, XmlTag<DFeNFe.ForDia>(nameof(DFeNFe.ForDia.Qtde)), ObOp.Obrigatorio, 11) });
        }

        private void AdicionarDeducaoCana()
        {
                    //layout = "§ZC10|xDed|vDed";
                    if (this.nfeOficial.InfNFeField.Cana == null) this.nfeOficial.InfNFeField.Cana = new DFeNFe.Cana();
                    if (this.nfeOficial.InfNFeField.Cana.Deduc == null) this.nfeOficial.InfNFeField.Cana.Deduc = new List<DFeNFe.Deduc>();
                    this.nfeOficial.InfNFeField.Cana.Deduc.Add(new DFeNFe.Deduc { XDed = this.LerString(XmlTag<DFeNFe.Deduc>(nameof(DFeNFe.Deduc.XDed)), ObOp.Obrigatorio, 1, 60), VDed = this.LerDouble(TpcnTipoCampo.tcDouble2, XmlTag<DFeNFe.Deduc>(nameof(DFeNFe.Deduc.VDed)), ObOp.Obrigatorio, 15) });
        }

        private void ProcessarResponsavelTecnicoZ()
        {
                    //layout = "ZD|CNPJ|xContato|email|fone|idCSRT|hashCSRT|"
                    var responsavel = CriarResponsavelTecnico();
                    responsavel.CNPJ = this.LerString(XmlTag<DFeNFe.RefNF>(nameof(DFeNFe.RefNF.CNPJ)), ObOp.Obrigatorio, 14, 14);
                    responsavel.XContato = this.LerString("xContato", ObOp.Obrigatorio, 2, 60);
                    responsavel.Email = this.LerString(XmlTag<DFeNFe.Dest>(nameof(DFeNFe.Dest.Email)), ObOp.Obrigatorio, 2, 60);
                    responsavel.Fone = this.LerString(XmlTag<DFeNFe.EnderEmit>(nameof(DFeNFe.EnderEmit.Fone)), ObOp.Obrigatorio, 6, 14);
                    var idCsrt = this.LerInt32("idCSRT", ObOp.Opcional, 2, 2);
                    responsavel.IdCSRT = idCsrt > 0 ? idCsrt.ToString("00") : null;
                    DefinirCsrt(responsavel, VazioParaNulo(this.LerString("hashCSRT", ObOp.Opcional, 16, 80)));
        }

        private void LerRegistro(NFeTxtSegment segmento)
        {
            if (segmento.Ignorar) return;

            int lenPipesRegistro = segmento.QuantidadePipes;
            int nProd = detalhesOficiais.Count - 1;
            this.Registro = segmento.Conteudo;
            this.FSegmento = segmento.Codigo;
#if DEBUG
            Console.WriteLine("Segmento lido: {0} - linha: {1} - Pipes: {2}", FSegmento, this.context.LinhaLida + 1, lenPipesRegistro);
#endif
            layout = segmento.Layout;

            if (nProd >= 0 && this.FSegmento == "NB01")
            {
                if (!itensIcmsPrevisto.Add(nProd))
                {
                    throw new InvalidOperationException("NB01: o ICMS previsto foi informado mais de uma vez no mesmo item.");
                }
            }
            else if (nProd >= 0 && (this.FSegmento.StartsWith("N0", StringComparison.Ordinal) ||
                this.FSegmento.StartsWith("N10", StringComparison.Ordinal)))
            {
                itensIcmsConvencional.Add(nProd);
            }

            if (this.initialSegmentDispatcher.TentarDespachar(this.FSegmento, lenPipesRegistro)) return;
            if (this.detailSegmentDispatcher.TentarDespachar(this.FSegmento, nProd, lenPipesRegistro)) return;
            if (this.totalSegmentDispatcher.TentarDespachar(this.FSegmento, nProd, lenPipesRegistro)) return;
            if (this.transportSegmentDispatcher.TentarDespachar(this.FSegmento, nProd, lenPipesRegistro)) return;
            if (this.paymentSegmentDispatcher.TentarDespachar(this.FSegmento, nProd, lenPipesRegistro)) return;
            if (this.additionalInformationSegmentDispatcher.TentarDespachar(this.FSegmento, nProd, lenPipesRegistro)) return;

            if (string.Equals(this.FSegmento, "H", StringComparison.OrdinalIgnoreCase))
            {
                this.IniciarItemDaNota(ref nProd);
            }
        }

        private DFeNFe.InfAdic CriarInformacoesAdicionais()
        {
            if (this.nfeOficial.InfNFeField.InfAdic == null) this.nfeOficial.InfNFeField.InfAdic = new DFeNFe.InfAdic();
            return this.nfeOficial.InfNFeField.InfAdic;
        }

        private static string NormalizarChaveDFe(string chave)
        {
            if (string.IsNullOrWhiteSpace(chave)) return string.Empty;

            var chaveNormalizada = chave.Trim().ToUpperInvariant();
            var prefixos = new[] { "NFCOM", "NFGAS", "MDFE", "NF3E", "NFE", "CTE", "DCE" };
            foreach (var prefixo in prefixos)
            {
                if (chaveNormalizada.StartsWith(prefixo))
                {
                    return chaveNormalizada.Substring(prefixo.Length);
                }
            }

            return chaveNormalizada;
        }

        private static string VazioParaNulo(string valor)
        {
            return string.IsNullOrWhiteSpace(valor) ? null : valor;
        }
    }
}
