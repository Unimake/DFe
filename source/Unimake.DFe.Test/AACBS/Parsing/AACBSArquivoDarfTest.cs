using System;
using System.Net;
using Unimake.Business.DFe.ConsumirServico.Transport;
using Unimake.Business.DFe.Servicos;
using Unimake.DFe.Test.AACBS.Servicos;
using Unimake.DFe.Test.AACBS.Validacao;
using Xunit;
using ServicosAACBS = Unimake.Business.DFe.Servicos.AACBS;
using XmlAACBS = Unimake.Business.DFe.Xml.AACBS;
using static Unimake.DFe.Test.AACBS.Parsing.AACBSArquivosConsultasTest;
using static Unimake.DFe.Test.AACBS.Servicos.AACBSFluxoDebitosTest;

namespace Unimake.DFe.Test.AACBS.Parsing
{
    [Collection(AACBSExecucaoCollection.Nome)]
    [Trait("DFe", "AACBS")]
    public class AACBSArquivoDarfTest
    {
        private const string Data = "2028-02-29";
        internal const string DataMaxima = "dataMaximaPagamento";
        internal const string Vencimento = "dataVencimento";
        private const string LinkPdf = "https://example.com/a%2Fb?teste=a%2Bb&v=2";
        private const string Guia = """
            "darf":{"linkDarfPDF":"https://example.com/a%2Fb?teste=a%2Bb&v=2","chavePIX":"PIX-SINTETICO","codigoBarras":"00000000000000000001"}
            """;
        private const string ValoresRad = "\"valorDarfPrincipal\":9999999999999999.99,\"valorDarfTotal\":0";
        private const string ValoresPcont = "\"valorDarfTotal\":45.67,\"valorDarfMulta\":0,\"valorDarfJuros\":0.01,\"valorDarfPrincipal\":12.34";

        [Theory]
        [InlineData(true, DataMaxima)]
        [InlineData(true, Vencimento)]
        [InlineData(false, DataMaxima)]
        [InlineData(false, Vencimento)]
        public void ArquivoDarfPreservaDadosDaGuiaDataEValores(bool adquirente, string nomeData)
        {
            var transporte = new AACBSTransporteControlado();
            transporte.Enfileirar(HttpStatusCode.OK, JsonDarf(adquirente, nomeData));
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);
            using var baixar = new ServicosAACBS.BaixarArquivoRetorno(Pedido(adquirente), CriarConfiguracao());

            baixar.Executar();

            ConferirArquivoDarf(baixar, adquirente, nomeData);
            ConferirGetStorage(Assert.Single(transporte.Requisicoes), UrlAssinada);
        }

        [Theory]
        [InlineData(false, false)]
        [InlineData(false, true)]
        [InlineData(true, false)]
        public void SucessoRadNaoFabricaGruposOpcionais(bool incluirDarf, bool incluirPagamento)
        {
            var transporte = new AACBSTransporteControlado();
            transporte.Enfileirar(HttpStatusCode.OK, JsonDarf(true, Vencimento, incluirDarf, incluirPagamento));
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);
            using var baixar = new ServicosAACBS.BaixarArquivoRetorno(Pedido(true), CriarConfiguracao());

            baixar.Executar();

            ValidarRetorno(baixar, "retBaixarArquivoRetorno");
            var resultado = Assert.IsType<XmlAACBS.RetArquivoDarfAdquirente>(baixar.Result.ArquivoDarfAdquirente);
            Assert.Equal("DARF_GERADO", resultado.CdRetorno);
            Assert.Equal(TiqueteArquivo, resultado.TiqueteSolicitacao);
            Assert.Equal(incluirDarf, resultado.Darf != null);
            Assert.Equal(incluirPagamento, resultado.InformacoesPagamento != null);
            Assert.Single(transporte.Requisicoes);
        }

        [Theory]
        [InlineData(true, "DFE_NAO_ENCONTRADO", null)]
        [InlineData(false, "DFE_NAO_ENCONTRADO", null)]
        [InlineData(true, "VALOR_PARCIAL_SUPERIOR_DFE", """["chaveDFE","valorDarfParcial"]""")]
        [InlineData(false, "CNPJ_NAO_ADQUIRENTE", """["cnpj"]""")]
        [InlineData(true, "DADOS_DE_ENTRADA_INVALIDOS", """["chaveDFE","valorDarfParcial","chaveDFE"]""")]
        [InlineData(false, "DADOS_DE_ENTRADA_INVALIDOS", """["pa","valorDarfParcial","pa"]""")]
        public void ErroNoArquivoPreservaTiqueteCodigoMensagemEListaTextual(bool adquirente, string codigo, string dados)
        {
            var dadosJson = dados == null ? "" : ""","dadosInvalidos":""" + dados;
            var arquivo = $$"""{"tiqueteSolicitacao":"{{TiqueteArquivo}}","cdRetorno":"{{codigo}}","mensagem":"Mensagem sintética"{{dadosJson}}}""";
            var transporte = new AACBSTransporteControlado();
            transporte.Enfileirar(HttpStatusCode.OK, arquivo);
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);
            using var baixar = new ServicosAACBS.BaixarArquivoRetorno(Pedido(adquirente), CriarConfiguracao());

            baixar.Executar();

            ValidarRetorno(baixar, "retBaixarArquivoRetorno");
            Assert.Equal(HttpStatusCode.OK, baixar.HttpStatusCode);
            Assert.Null(baixar.Result.ErroLocal);
            var (tiquete, codigoRecebido, mensagem, invalidos, darf, pagamento) = adquirente
                ? (baixar.Result.ArquivoDarfAdquirente.TiqueteSolicitacao, baixar.Result.ArquivoDarfAdquirente.CdRetorno,
                    baixar.Result.ArquivoDarfAdquirente.Mensagem, baixar.Result.ArquivoDarfAdquirente.DadosInvalidos,
                    (object)baixar.Result.ArquivoDarfAdquirente.Darf, (object)baixar.Result.ArquivoDarfAdquirente.InformacoesPagamento)
                : (baixar.Result.ArquivoDarfContribuinte.TiqueteSolicitacao, baixar.Result.ArquivoDarfContribuinte.CdRetorno,
                    baixar.Result.ArquivoDarfContribuinte.Mensagem, baixar.Result.ArquivoDarfContribuinte.DadosInvalidos,
                    (object)baixar.Result.ArquivoDarfContribuinte.Darf, (object)baixar.Result.ArquivoDarfContribuinte.InformacoesPagamento);
            Assert.Equal(TiqueteArquivo, tiquete);
            Assert.Equal(codigo, codigoRecebido);
            Assert.Equal("Mensagem sintética", mensagem);
            Assert.Equal(dados == null ? null : System.Text.Json.JsonSerializer.Deserialize<string[]>(dados), invalidos);
            Assert.Null(darf);
            Assert.Null(pagamento);
            ConferirGetStorage(Assert.Single(transporte.Requisicoes), UrlAssinada);
        }

        public static TheoryData<bool, string> ArquivosIncompativeis => new()
        {
            { true, JsonDarf(false, Vencimento) },
            { false, JsonDarf(true, Vencimento) },
            { false, JsonDarf(false, Vencimento, incluirDarf: false) },
            { false, JsonDarf(false, Vencimento, incluirPagamento: false) },
            { true, JsonDarf(true, Vencimento).Replace(Data, "2028-02-30", StringComparison.Ordinal) },
            { false, JsonDarf(false, Vencimento).Replace(Data, "2028-02-29T00:00:00Z", StringComparison.Ordinal) },
            { true, JsonDarf(true, Vencimento).Replace(ValoresRad, "\"dataMaximaPagamento\":\"2028-02-29\"," + ValoresRad, StringComparison.Ordinal) },
            { false, JsonDarf(false, Vencimento).Replace("\"dataVencimento\":\"2028-02-29\",", "", StringComparison.Ordinal) },
            { false, JsonDarf(false, Vencimento).Replace("45.67", "45.671", StringComparison.Ordinal) },
            { true, JsonDarf(true, Vencimento).Replace("9999999999999999.99", "9999999999999999.99000000000000000001", StringComparison.Ordinal) },
            { false, JsonDarf(false, Vencimento).Replace("\"valorDarfMulta\":0", "\"valorDarfMulta\":0,\"valorDarfMulta\":0", StringComparison.Ordinal) },
            { true, JsonDarf(true, Vencimento).Replace("\"chavePIX\"", "\"campoNovoDarf\"", StringComparison.Ordinal) },
            { true, "[" + JsonDarf(true, Vencimento) + "]" },
            { true, JsonDarf(true, Vencimento).Replace(TiqueteArquivo, "SENTINELA-TIQUETE-REMOTO", StringComparison.Ordinal) },
            { false, JsonDarf(false, Vencimento).Replace(TiqueteArquivo, TiqueteArquivo.ToLowerInvariant(), StringComparison.Ordinal) },
            { false, JsonDarf(false, Vencimento).Replace($"\"tiqueteSolicitacao\":\"{TiqueteArquivo}\",", "", StringComparison.Ordinal) },
            { true, JsonDarf(true, Vencimento, incluirDarf: false, incluirPagamento: false).Replace(
                "\"cdRetorno\"", "\"darf\":null,\"cdRetorno\"", StringComparison.Ordinal) },
            { false, ErroDarf("CODIGO_NOVO", "Mensagem sintética", null) },
            { false, ErroDarf("DFE_NAO_ENCONTRADO", "", null) },
            { true, ErroDarf("DADOS_DE_ENTRADA_INVALIDOS", "Mensagem sintética", null) },
            { false, ErroDarf("DADOS_DE_ENTRADA_INVALIDOS", "Mensagem sintética", "[]") },
            { true, ErroDarf("DADOS_DE_ENTRADA_INVALIDOS", "Mensagem sintética", "null") },
            { false, ErroDarf("DADOS_DE_ENTRADA_INVALIDOS", "Mensagem sintética", """["pa",null]""") },
            { false, ErroDarf("DADOS_DE_ENTRADA_INVALIDOS", "Mensagem sintética", """{"pa":"02/2028"}""") }
        };

        [Theory]
        [MemberData(nameof(ArquivosIncompativeis))]
        public void ArquivoIncompativelPreservaHttpSemResultadoParcial(bool adquirente, string arquivo)
        {
            var transporte = new AACBSTransporteControlado();
            transporte.Enfileirar(HttpStatusCode.OK, arquivo);
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);
            using var baixar = new ServicosAACBS.BaixarArquivoRetorno(Pedido(adquirente), CriarConfiguracao());

            var erro = Assert.Throws<FormatException>(baixar.Executar);

            Assert.Contains("BaixarArquivoRetorno", erro.Message);
            Assert.DoesNotContain("SENTINELA-TIQUETE-REMOTO", erro.ToString());
            ConferirSemArquivo(baixar, HttpStatusCode.OK);
            ConferirGetStorage(Assert.Single(transporte.Requisicoes), UrlAssinada);
        }

        [Theory]
        [InlineData(true, HttpStatusCode.Forbidden)]
        [InlineData(false, HttpStatusCode.TemporaryRedirect)]
        [InlineData(true, HttpStatusCode.Created)]
        [InlineData(false, HttpStatusCode.PartialContent)]
        public void StorageComFalhaDepoisDeSucessoLimpaResultadoPreservaHttpESemNovoGet(bool adquirente, HttpStatusCode status)
        {
            var transporte = new AACBSTransporteControlado();
            var json = JsonDarf(adquirente, Vencimento);
            transporte.Enfileirar(HttpStatusCode.OK, json);
            transporte.Enfileirar(status, json);
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);
            using var baixar = new ServicosAACBS.BaixarArquivoRetorno(Pedido(adquirente), CriarConfiguracao());
            baixar.Executar();
            ConferirArquivoDarf(baixar, adquirente, Vencimento);
            Assert.Single(transporte.Requisicoes);

            Assert.Throws<FormatException>(baixar.Executar);

            ConferirSemArquivo(baixar, status);
            Assert.Collection(transporte.Requisicoes,
                primeira => ConferirGetStorage(primeira, UrlAssinada),
                segunda => ConferirGetStorage(segunda, UrlAssinada));
        }

        [Theory]
        [InlineData(true)]
        [InlineData(false)]
        public void ExpiracaoImpedeGetDoArquivoDarf(bool adquirente)
        {
            var transporte = new AACBSTransporteControlado();
            var pedido = Pedido(adquirente);
            pedido.UrlAssinadaExpiraEmField = "2028-03-01T12:00:00.123456789-03:00";
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);
            using var baixar = new ServicosAACBS.BaixarArquivoRetorno(pedido, CriarConfiguracao())
            {
                RelogioUtc = () => new DateTimeOffset(2028, 3, 1, 16, 0, 0, TimeSpan.Zero)
            };

            var erro = Assert.Throws<InvalidOperationException>(baixar.Executar);

            Assert.Contains("expirada", erro.Message);
            Assert.DoesNotContain(UrlAssinada, erro.ToString());
            ConferirSemArquivo(baixar, (HttpStatusCode)0);
            Assert.Empty(transporte.Requisicoes);
        }

        internal static string JsonDarf(bool adquirente, string nomeData, bool incluirDarf = true, bool incluirPagamento = true)
        {
            var cabecalho = $"{{\"tiqueteSolicitacao\":\"{TiqueteArquivo}\",\"cdRetorno\":\"DARF_GERADO\"";
            var darf = incluirDarf ? "," + Guia : "";
            var pagamento = incluirPagamento
                ? $$""","informacoesPagamento":{"{{nomeData}}":"{{Data}}",{{(adquirente ? ValoresRad : ValoresPcont)}}}"""
                : "";
            return cabecalho + darf + pagamento + "}";
        }

        private static string ErroDarf(string codigo, string mensagem, string invalidos)
        {
            var lista = invalidos == null ? "" : ""","dadosInvalidos":""" + invalidos;
            return $$"""{"tiqueteSolicitacao":"{{TiqueteArquivo}}","cdRetorno":"{{codigo}}","mensagem":"{{mensagem}}"{{lista}}}""";
        }

        private static XmlAACBS.BaixarArquivoRetorno Pedido(bool adquirente) => new()
        {
            TipoConsulta = adquirente ? TipoConsultaAACBS.DarfAdquirente : TipoConsultaAACBS.DarfContribuinte,
            Cnpj = Cnpj,
            TiqueteSolicitacao = TiqueteArquivo,
            UrlAssinada = UrlAssinada
        };

        internal static void ConferirGetStorage(AACBSTransporteControlado.Requisicao get, string url)
        {
            Assert.Equal("GET", get.Transporte.Method);
            Assert.Equal(url, get.Transporte.RequestUri);
            Assert.Empty(get.Headers);
            Assert.False(get.Transporte.AllowAutoRedirect);
            Assert.False(get.Transporte.UseCookies);
            Assert.Null(get.Transporte.Cookies);
            Assert.Null(get.Transporte.Certificate);
            Assert.Null(get.Corpo);
        }

        internal static void ConferirArquivoDarf(ServicosAACBS.BaixarArquivoRetorno baixar, bool adquirente, string nomeData)
        {
            const string raizEnvelope = "retBaixarArquivoRetorno";
            var raiz = adquirente ? "retArquivoDarfAdquirente" : "retArquivoDarfContribuinte";
            var esperado = AACBSFixture.Carregar(raiz).DocumentElement.OuterXml
                .Replace(adquirente ? DataMaxima : Vencimento, nomeData, StringComparison.Ordinal);
            Assert.Equal(HttpStatusCode.OK, baixar.HttpStatusCode);
            ValidarRetorno(baixar, raizEnvelope);
            Assert.Null(baixar.Result.ErroLocal);
            Assert.Null(baixar.Result.ArquivoDebitos);
            Assert.Null(baixar.Result.ArquivoCreditos);
            Assert.Null(baixar.Result.ArquivoPagamentos);
            Assert.Null(baixar.Result.ArquivoRecolhimentos);
            if (adquirente)
            {
                Assert.Null(baixar.Result.ArquivoDarfContribuinte);
                var arquivo = Assert.IsType<XmlAACBS.RetArquivoDarfAdquirente>(baixar.Result.ArquivoDarfAdquirente);
                Assert.Equal(TiqueteArquivo, arquivo.TiqueteSolicitacao);
                Assert.Equal("DARF_GERADO", arquivo.CdRetorno);
                Assert.Equal(LinkPdf, arquivo.Darf.LinkDarfPDF);
                Assert.Equal(9999999999999999.99m, arquivo.InformacoesPagamento.ValorDarfPrincipal);
                Assert.Equal(0m, arquivo.InformacoesPagamento.ValorDarfTotal);
                Assert.Equal(nomeData == DataMaxima ? Data : null, arquivo.InformacoesPagamento.DataMaximaPagamento);
                Assert.Equal(nomeData == Vencimento ? Data : null, arquivo.InformacoesPagamento.DataVencimento);
                CompararXml(esperado, arquivo.GerarXML().DocumentElement.OuterXml);
            }
            else
            {
                Assert.Null(baixar.Result.ArquivoDarfAdquirente);
                var arquivo = Assert.IsType<XmlAACBS.RetArquivoDarfContribuinte>(baixar.Result.ArquivoDarfContribuinte);
                Assert.Equal(TiqueteArquivo, arquivo.TiqueteSolicitacao);
                Assert.Equal("DARF_GERADO", arquivo.CdRetorno);
                Assert.Equal(LinkPdf, arquivo.Darf.LinkDarfPDF);
                Assert.Equal(12.34m, arquivo.InformacoesPagamento.ValorDarfPrincipal);
                Assert.Equal(0m, arquivo.InformacoesPagamento.ValorDarfMulta);
                Assert.Equal(0.01m, arquivo.InformacoesPagamento.ValorDarfJuros);
                Assert.Equal(45.67m, arquivo.InformacoesPagamento.ValorDarfTotal);
                Assert.Equal(nomeData == DataMaxima ? Data : null, arquivo.InformacoesPagamento.DataMaximaPagamento);
                Assert.Equal(nomeData == Vencimento ? Data : null, arquivo.InformacoesPagamento.DataVencimento);
                CompararXml(esperado, arquivo.GerarXML().DocumentElement.OuterXml);
            }
            CompararXml(baixar.RetornoWSXML.DocumentElement.OuterXml, baixar.Result.GerarXML().DocumentElement.OuterXml);
        }

        private static void ConferirSemArquivo(ServicosAACBS.BaixarArquivoRetorno baixar, HttpStatusCode status)
        {
            Assert.Equal(status, baixar.HttpStatusCode);
            Assert.Null(baixar.RetornoWSXML);
            Assert.True(string.IsNullOrEmpty(baixar.RetornoWSString));
            Assert.Equal("SEM_RETORNO", baixar.Result.ErroLocal.Codigo);
            Assert.Null(baixar.Result.ArquivoDarfAdquirente);
            Assert.Null(baixar.Result.ArquivoDarfContribuinte);
        }
    }
}
