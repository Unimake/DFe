using System;
using System.Globalization;
using System.Linq;
using System.Net;
using System.Text.Json;
using Unimake.Business.DFe.ConsumirServico.Transport;
using Unimake.Business.DFe.Servicos;
using Unimake.DFe.Test.AACBS.Validacao;
using Unimake.Exceptions;
using Xunit;
using ServicosAACBS = Unimake.Business.DFe.Servicos.AACBS;
using XmlAACBS = Unimake.Business.DFe.Xml.AACBS;
using static Unimake.DFe.Test.AACBS.Parsing.AACBSArquivosConsultasTest;
using static Unimake.DFe.Test.AACBS.Servicos.AACBSFluxoConsultasTest;
using static Unimake.DFe.Test.AACBS.Servicos.AACBSFluxoDebitosTest;

namespace Unimake.DFe.Test.AACBS.Servicos
{
    [Collection(AACBSExecucaoCollection.Nome)]
    [Trait("DFe", "AACBS")]
    public class AACBSDarfTest
    {
        private const string Total = "PAGAMENTO_TOTAL";
        private const string Parcial = "PAGAMENTO_PARCIAL";
        private const string Webhook = "https://example.com/retorno?teste=a%2Bb";
        private const string JsonErroEstruturado = """
            {"codigoErro":"DADOS_DE_ENTRADA_INVALIDOS","mensagemErro":"Falha sintética",
             "dadosInvalidos":{"chaveDFE[0]":" 0001 ","valorDarfParcial[0]":-0.00e+02,"valorDarfParcial[1]":1.2300E+999,"":""}}
            """;

        [Theory]
        [InlineData(1, Parcial, null, -1)]
        [InlineData(2, Parcial, Webhook, 0)]
        [InlineData(99, Total, "", 120)]
        public void RadEnviaObjetoComOpcaoGlobalEListasOrdenadas(int quantidade, string opcao, string webhook, int estimativa)
        {
            var chaves = Enumerable.Range(1, quantidade).Select(i => ChaveSintetica(i)).ToArray();
            var parcelas = quantidade == 1 ? new[] { 0m } : new[] { 0m, 9999999999999999.99m };
            var entrada = new XmlAACBS.GerarDarfAdquirente
            {
                Cnpj = Cnpj,
                UrlRetorno = webhook,
                ChaveDFE = chaves.ToList(),
                OpcaoPagamento = opcao,
                ValorDarfParcial = parcelas.ToList()
            };
            var transporte = new AACBSTransporteControlado();
            transporte.Enfileirar(HttpStatusCode.OK, JsonToken);
            transporte.Enfileirar(HttpStatusCode.Created, JsonAbertura(estimativa));
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);
            using var servico = new ServicosAACBS.GerarDarfAdquirente(entrada, CriarConfiguracao());

            ExecutarEmPtBr(servico);

            ConferirAbertura(servico, true, estimativa);
            Assert.Equal(2, transporte.Requisicoes.Count);
            Assert.Equal(EndpointToken, transporte.Requisicoes[0].Transporte.RequestUri);
            var post = transporte.Requisicoes[1];
            ConferirPostFiscal(post, "rad", Cnpj);
            var valorParcial = opcao != Parcial ? "" : quantidade == 1
                ? ""","valorDarfParcial":[0.0]"""
                : ""","valorDarfParcial":[0.0,9999999999999999.99]""";
            Assert.Equal(
                $$"""{"urlRetorno":"{{webhook ?? ""}}","chaveDFE":{{JsonSerializer.Serialize(chaves)}},"opcaoPagamento":"{{opcao}}"{{valorParcial}}}""",
                post.Corpo);
        }

        [Fact]
        public void RadPreservaChaveDe44CaracteresUnicodeSemAparar()
        {
            var chave = " " + new string('A', 41) + char.ConvertFromUtf32(0x1F600) + " ";
            var entrada = new XmlAACBS.GerarDarfAdquirente { Cnpj = Cnpj, ChaveDFE = new() { chave }, OpcaoPagamento = Total };
            var transporte = new AACBSTransporteControlado();
            transporte.Enfileirar(HttpStatusCode.Created, JsonAbertura(-1));
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);
            using var servico = new ServicosAACBS.GerarDarfAdquirente(entrada, ConfiguracaoComToken());

            servico.Executar();

            var post = Assert.Single(transporte.Requisicoes);
            using var corpo = JsonDocument.Parse(post.Corpo);
            Assert.Equal(chave, Assert.Single(corpo.RootElement.GetProperty("chaveDFE").EnumerateArray()).GetString());
        }

        [Theory]
        [InlineData(Parcial, null, "0", "0.0", -1)]
        [InlineData(Parcial, Webhook, "9999999999999999.99", "9999999999999999.99", 0)]
        [InlineData(Total, "", null, null, 120)]
        [InlineData(Total, null, null, null, -1)]
        [InlineData(Total, "", "12.34", null, 0)]
        public void PcontEnviaPeriodoOpcaoGlobalEValorCondicional(
            string opcao, string webhook, string valorXml, string valorJson, int estimativa)
        {
            var entrada = new XmlAACBS.GerarDarfContribuinte
            {
                Cnpj = Cnpj,
                UrlRetorno = webhook,
                Pa = "02/2028",
                OpcaoPagamento = opcao,
                ValorDarfParcial = valorXml == null ? null : decimal.Parse(valorXml, CultureInfo.InvariantCulture)
            };
            var transporte = new AACBSTransporteControlado();
            transporte.Enfileirar(HttpStatusCode.Created, JsonAbertura(estimativa));
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);
            using var servico = new ServicosAACBS.GerarDarfContribuinte(entrada.GerarXML().OuterXml, ConfiguracaoComToken());

            ExecutarEmPtBr(servico);

            ConferirAbertura(servico, false, estimativa);
            var post = Assert.Single(transporte.Requisicoes);
            ConferirPostFiscal(post, "pcont", Cnpj);
            var parcela = valorJson == null ? "" : $""","valorDarfParcial":{valorJson}""";
            Assert.Equal($$"""{"urlRetorno":"{{webhook ?? ""}}","pa":"02/2028","opcaoPagamento":"{{opcao}}"{{parcela}}}""", post.Corpo);
        }

        [Theory]
        [InlineData(true, HttpStatusCode.BadRequest, JsonErroEstruturado, 4)]
        [InlineData(false, HttpStatusCode.Unauthorized, JsonErroEstruturado, 4)]
        [InlineData(true, HttpStatusCode.InternalServerError, """{"codigoErro":"ERRO_INTERNO","mensagemErro":"Falha sintética"}""", null)]
        [InlineData(false, HttpStatusCode.BadRequest,
            """{"codigoErro":"DADOS_DE_ENTRADA_INVALIDOS","mensagemErro":"Falha sintética","dadosInvalidos":{}}""", 0)]
        public void AberturaPreservaStatusCodigoEDadosInvalidosComTipoEOrdem(bool adquirente, HttpStatusCode status, string corpo, int? quantidade)
        {
            var transporte = new AACBSTransporteControlado();
            transporte.Enfileirar(status, corpo);
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);
            using var servico = CriarDarf(adquirente, ConfiguracaoComToken());

            servico.Executar();

            Assert.Equal(status, servico.HttpStatusCode);
            ValidarRetorno(servico, "ret" + Operacao(adquirente));
            var resultado = Resultado(servico);
            Assert.Equal(quantidade.HasValue ? "DADOS_DE_ENTRADA_INVALIDOS" : "ERRO_INTERNO", resultado.Codigo);
            Assert.Equal("Falha sintética", resultado.Mensagem);
            Assert.Null(resultado.Tiquete);
            Assert.Null(resultado.Estimativa);
            Assert.Null(resultado.Valor.ErroLocal);
            Assert.Equal(quantidade, resultado.Dados?.Count);
            if (quantidade == 4)
            {
                Assert.Collection(resultado.Dados,
                    primeiro => ConferirDado(primeiro, "chaveDFE[0]", " 0001 ", TipoValorDadoInvalidoAACBS.Texto),
                    segundo => ConferirDado(segundo, "valorDarfParcial[0]", "-0.00e+02", TipoValorDadoInvalidoAACBS.Numero),
                    terceiro => ConferirDado(terceiro, "valorDarfParcial[1]", "1.2300E+999", TipoValorDadoInvalidoAACBS.Numero),
                    quarto => ConferirDado(quarto, "", "", TipoValorDadoInvalidoAACBS.Texto));
            }
            CompararXml(servico.RetornoWSXML.DocumentElement.OuterXml, resultado.Valor.GerarXML().DocumentElement.OuterXml);
            Assert.Single(transporte.Requisicoes);
        }

        [Theory]
        [InlineData(true, HttpStatusCode.OK, """{"cdRetorno":"DARF_GERADO"}""")]
        [InlineData(false, HttpStatusCode.Created, """{"cdRetorno":"DARF_GERADO"}""")]
        [InlineData(true, HttpStatusCode.OK, """{"tiqueteSolicitacao":"TESTE","tEASegundos":0}""")]
        [InlineData(false, HttpStatusCode.Created, """{"tiqueteSolicitacao":"TESTE","tEASegundos":-2}""")]
        [InlineData(true, HttpStatusCode.Created, """{"tiqueteSolicitacao":"TESTE","tEASegundos":"0"}""")]
        [InlineData(false, HttpStatusCode.Created, """{"tiqueteSolicitacao":"TESTE","tEASegundos":0.5}""")]
        [InlineData(true, HttpStatusCode.Created, """{"tiqueteSolicitacao":"","tEASegundos":0}""")]
        [InlineData(false, HttpStatusCode.Created, """{"tiqueteSolicitacao":"TESTE","tEASegundos":0,"codigoErro":"ERRO","mensagemErro":"Teste"}""")]
        [InlineData(true, HttpStatusCode.BadRequest, """{"codigoErro":"ERRO","mensagemErro":"Teste","dadosInvalidos":{"campo":0,"campo":"0"}}""")]
        [InlineData(false, HttpStatusCode.BadRequest, """{"codigoErro":"ERRO","mensagemErro":"Teste","dadosInvalidos":["pa"]}""")]
        public void AberturaIncompativelFalhaComStatusESemResultado(bool adquirente, HttpStatusCode status, string retorno) =>
            RejeitarResposta(adquirente, status, retorno, "application/json");

        [Theory]
        [InlineData("true")]
        [InlineData("null")]
        [InlineData("{}")]
        [InlineData("[]")]
        public void AberturaRejeitaValorEstruturadoSemTipoQualificado(string valor) =>
            RejeitarResposta(true, HttpStatusCode.BadRequest,
                """{"codigoErro":"ERRO","mensagemErro":"Teste","dadosInvalidos":{"campo":""" + valor + "}}", "application/json");

        [Theory]
        [InlineData(true, HttpStatusCode.Unauthorized, "", "text/plain")]
        [InlineData(true, HttpStatusCode.Forbidden, "SENTINELA-CORPO-REMOTO", "text/plain")]
        [InlineData(false, HttpStatusCode.NotFound, "", "text/plain")]
        [InlineData(false, HttpStatusCode.TooManyRequests, "<p>SENTINELA-CORPO-REMOTO</p>", "text/html")]
        [InlineData(true, HttpStatusCode.InternalServerError, "<p>SENTINELA-CORPO-REMOTO</p>", "text/html")]
        public void HttpComCorpoNaoFiscalFalhaSemRepetirPost(bool adquirente, HttpStatusCode status, string corpo, string tipoMidia) =>
            RejeitarResposta(adquirente, status, corpo, tipoMidia);

        [Theory]
        [InlineData(0, 44, false, 0)]
        [InlineData(100, 44, false, 100)]
        [InlineData(1, 43, false, 1)]
        [InlineData(1, 45, false, 1)]
        [InlineData(2, 44, true, 2)]
        [InlineData(2, 44, false, 1)]
        [InlineData(1, 44, false, 2)]
        [InlineData(1, 44, false, 0)]
        public void RadRecusaLimitesDuplicidadeEDesalinhamentoAntesDoPost(int quantidade, int tamanho, bool duplicar, int parcelas)
        {
            var entrada = new XmlAACBS.GerarDarfAdquirente
            {
                Cnpj = Cnpj,
                ChaveDFE = Enumerable.Range(1, quantidade).Select(i => ChaveSintetica(duplicar ? 1 : i, tamanho)).ToList(),
                OpcaoPagamento = Parcial,
                ValorDarfParcial = Enumerable.Repeat(10m, parcelas).ToList()
            };
            ConferirEnvioInvalido(true, entrada.GerarXML().DocumentElement.OuterXml);
        }

        [Theory]
        [InlineData(2)]
        [InlineData(100)]
        public void RadRecusaChaveNulaERespeitaCardinalidadeAntesDeQualquerRequisicao(int quantidade)
        {
            var entrada = new XmlAACBS.GerarDarfAdquirente
            {
                Cnpj = Cnpj,
                ChaveDFE = Enumerable.Range(1, quantidade).Select(i => ChaveSintetica(i)).ToList(),
                OpcaoPagamento = Total
            };
            entrada.ChaveDFE[1] = null;
            var transporte = new AACBSTransporteControlado();
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);

            Assert.Throws<ValidarXMLException>(() =>
            {
                using var servico = new ServicosAACBS.GerarDarfAdquirente(entrada, CriarConfiguracao());
                servico.Executar();
            });
            Assert.Empty(transporte.Requisicoes);
        }

        [Fact]
        public void PcontParcialExigeValorAntesDeQualquerRequisicao()
        {
            var xml = AACBSFixture.Carregar("gerarDarfContribuinte");
            var valor = AACBSFixture.Procurar(xml, "valorDarfParcial");
            valor.ParentNode.RemoveChild(valor);

            ConferirEnvioInvalido(false, xml.DocumentElement.OuterXml);
        }

        [Theory]
        [InlineData(true, "cnpj", "00000001000001")]
        [InlineData(false, "cnpj", "00000001000001")]
        [InlineData(false, "pa", "13/2028")]
        [InlineData(true, "opcaoPagamento", "pagamento_total")]
        [InlineData(true, "valorDarfParcial/item[1]", "0.001")]
        [InlineData(false, "valorDarfParcial", "10000000000000000.00")]
        public void DarfComXmlInvalidoFalhaAntesDeAutenticarOuEmitir(bool adquirente, string caminho, string valor)
        {
            var xml = AACBSFixture.Carregar(RaizEnvio(adquirente));
            AACBSFixture.Procurar(xml, caminho).InnerText = valor;
            ConferirEnvioInvalido(adquirente, xml.DocumentElement.OuterXml);
        }

        [Theory]
        [InlineData(true)]
        [InlineData(false)]
        public void TimeoutDepoisDeSucessoLimpaResultadoESemReplay(bool adquirente)
        {
            var falha = new TimeoutException("Falha sintética de transporte.");
            var transporte = new AACBSTransporteControlado();
            transporte.Enfileirar(HttpStatusCode.Created, JsonAbertura(-1));
            transporte.EnfileirarFalha(falha);
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);
            using var servico = CriarDarf(adquirente, ConfiguracaoComToken());
            servico.Executar();
            ConferirAbertura(servico, adquirente, -1);
            Assert.Single(transporte.Requisicoes);

            var erro = Assert.Throws<TimeoutException>(servico.Executar);
            Assert.Contains(Operacao(adquirente), erro.Message);
            Assert.DoesNotContain(falha.Message, erro.ToString());
            Assert.Equal((HttpStatusCode)0, servico.HttpStatusCode);
            Assert.Null(servico.RetornoWSXML);
            Assert.Equal("SEM_RETORNO", Resultado(servico).Valor.ErroLocal.Codigo);
            Assert.Equal(2, transporte.Requisicoes.Count);
        }

        internal static string JsonAbertura(int estimativa) =>
            JsonSerializer.Serialize(new { tiqueteSolicitacao = TiqueteArquivo, tEASegundos = estimativa });

        internal static string ConferirAbertura(ServicosAACBS.ServicoBase servico, bool adquirente, int estimativa)
        {
            Assert.Equal(HttpStatusCode.Created, servico.HttpStatusCode);
            ValidarRetorno(servico, "ret" + Operacao(adquirente));
            var resultado = Resultado(servico);
            Assert.Equal(TiqueteArquivo, resultado.Tiquete);
            Assert.Equal(estimativa, resultado.Estimativa);
            Assert.Null(resultado.Codigo);
            Assert.Null(resultado.Mensagem);
            Assert.Null(resultado.Dados);
            Assert.Null(resultado.Valor.ErroLocal);
            Assert.Null(AACBSFixture.Procurar(servico.RetornoWSXML, "")["darf", AACBSFixture.Namespace]);
            CompararXml(servico.RetornoWSXML.DocumentElement.OuterXml, resultado.Valor.GerarXML().DocumentElement.OuterXml);
            return resultado.Tiquete;
        }

        internal static void ConferirDado(XmlAACBS.DadoInvalidoAACBS dado, string campo, string valor, TipoValorDadoInvalidoAACBS tipo)
        {
            Assert.Equal(campo, dado.Campo);
            Assert.Equal(valor, dado.Valor);
            Assert.Equal(tipo, dado.Tipo);
        }

        private static string ChaveSintetica(int indice, int tamanho = 44) => indice.ToString("D" + tamanho, CultureInfo.InvariantCulture);

        private static void ConferirEnvioInvalido(bool adquirente, string xml)
        {
            var transporte = new AACBSTransporteControlado();
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);
            Assert.Throws<ValidarXMLException>(() =>
            {
                using var servico = CriarDarf(adquirente, CriarConfiguracao(), xml);
                servico.Executar();
            });
            Assert.Empty(transporte.Requisicoes);
        }

        private static void RejeitarResposta(bool adquirente, HttpStatusCode status, string corpo, string tipoMidia)
        {
            var transporte = new AACBSTransporteControlado();
            transporte.Enfileirar(status, corpo, tipoMidia);
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);
            using var servico = CriarDarf(adquirente, ConfiguracaoComToken());
            var erro = Assert.Throws<FormatException>(servico.Executar);

            Assert.Contains(Operacao(adquirente), erro.Message);
            Assert.DoesNotContain("SENTINELA-CORPO-REMOTO", erro.ToString());
            Assert.Equal(status, servico.HttpStatusCode);
            Assert.Null(servico.RetornoWSXML);
            Assert.Equal("SEM_RETORNO", Resultado(servico).Valor.ErroLocal.Codigo);
            ConferirPostFiscal(Assert.Single(transporte.Requisicoes), adquirente ? "rad" : "pcont", Cnpj);
        }

        internal static Configuracao ConfiguracaoComToken()
        {
            var configuracao = CriarConfiguracao();
            configuracao.AACBSToken = Token;
            return configuracao;
        }

        private static void ExecutarEmPtBr(ServicosAACBS.ServicoBase servico)
        {
            var cultura = CultureInfo.CurrentCulture;
            try
            {
                CultureInfo.CurrentCulture = CultureInfo.GetCultureInfo("pt-BR");
                servico.Executar();
            }
            finally
            {
                CultureInfo.CurrentCulture = cultura;
            }
        }

        internal static ServicosAACBS.ServicoBase CriarDarf(bool adquirente, Configuracao configuracao, string xml = null)
        {
            xml ??= AACBSFixture.Carregar(RaizEnvio(adquirente)).DocumentElement.OuterXml;
            return adquirente
                ? new ServicosAACBS.GerarDarfAdquirente(xml, configuracao)
                : new ServicosAACBS.GerarDarfContribuinte(xml, configuracao);
        }

        private static string Operacao(bool adquirente) => adquirente ? "GerarDarfAdquirente" : "GerarDarfContribuinte";
        private static string RaizEnvio(bool adquirente) => adquirente ? "gerarDarfAdquirente" : "gerarDarfContribuinte";

        private static (XmlAACBS.RetornoAACBSBase Valor, string Tiquete, int? Estimativa, string Codigo, string Mensagem,
            System.Collections.Generic.List<XmlAACBS.DadoInvalidoAACBS> Dados) Resultado(ServicosAACBS.ServicoBase servico) =>
            servico switch
            {
                ServicosAACBS.GerarDarfAdquirente rad => (rad.Result, rad.Result.TiqueteSolicitacao,
                    rad.Result.TEASegundos, rad.Result.CodigoErro, rad.Result.MensagemErro, rad.Result.DadosInvalidos),
                ServicosAACBS.GerarDarfContribuinte pcont => (pcont.Result, pcont.Result.TiqueteSolicitacao,
                    pcont.Result.TEASegundos, pcont.Result.CodigoErro, pcont.Result.MensagemErro, pcont.Result.DadosInvalidos),
                _ => throw new ArgumentOutOfRangeException(nameof(servico))
            };
    }
}
