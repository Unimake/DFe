using System;
using System.Collections.Generic;
using System.IO;
using System.Net;
using System.Net.Http;
using System.Text;
using System.Text.Json;
using System.Threading;
using System.Threading.Tasks;
using Unimake.Business.DFe.ConsumirServico.Contracts;
using Unimake.Business.DFe.ConsumirServico.Transport;
using Unimake.Business.DFe.Servicos;
using Unimake.DFe.Test.AACBS.Validacao;
using Xunit;
using ServicosAACBS = Unimake.Business.DFe.Servicos.AACBS;
using XmlAACBS = Unimake.Business.DFe.Xml.AACBS;
using static Unimake.DFe.Test.AACBS.Parsing.AACBSArquivoDarfTest;
using static Unimake.DFe.Test.AACBS.Servicos.AACBSFluxoConsultasTest;
using static Unimake.DFe.Test.AACBS.Servicos.AACBSFluxoDebitosTest;
using static Unimake.DFe.Test.AACBS.Servicos.AACBSDarfTest;

namespace Unimake.DFe.Test.AACBS.Servicos
{
    [Collection(AACBSExecucaoCollection.Nome)]
    [Trait("DFe", "AACBS")]
    public class AACBSDarfContinuidadeTest
    {
        private const string NovoToken = "SENTINELA-TOKEN-DARF-RENOVADO";
        private const string SentinelaCabecalho = "SENTINELA-CABECALHO-DARF";
        private const string SentinelaCorpo = "SENTINELA-CORPO-DARF";
        private const string Sentinela404 = "SENTINELA-CORPO-404";

        [Theory]
        [InlineData(true, DataMaxima)]
        [InlineData(false, Vencimento)]
        public void CicloDarfAvancaSomentePorChamadasExplicitasComMesmoTiquete(bool adquirente, string nomeData)
        {
            const string prefixo = "https://storage.example.test/arquivo.json?z=%2B&signature=TESTE%2F%3D&chave=";
            var url = prefixo + new string('A', 1500 - prefixo.Length);
            var configuracao = ConfiguracaoComToken();
            var transporte = new AACBSTransporteControlado();
            transporte.Enfileirar(HttpStatusCode.Created, AACBSDarfTest.JsonAbertura(-1));
            transporte.Enfileirar(HttpStatusCode.OK, """{"situacao":"EM_PROCESSAMENTO"}""");
            transporte.Enfileirar(HttpStatusCode.OK, """{"situacao":"CONCLUIDA"}""");
            transporte.Enfileirar(HttpStatusCode.OK, JsonSerializer.Serialize(new
            {
                urlAssinada = url,
                urlAssinadaExpiraEm = UrlExpiraEm
            }));
            transporte.Enfileirar(HttpStatusCode.OK, JsonDarf(adquirente, nomeData));
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);
            using var abertura = CriarDarf(adquirente, configuracao);
            Assert.Empty(transporte.Requisicoes);

            abertura.Executar();
            var tiquete = ConferirAbertura(abertura, adquirente, -1);
            Assert.Single(transporte.Requisicoes);

            using var situacao = new ServicosAACBS.ConsultarSituacaoSolicitacao(
                new XmlAACBS.ConsultarSituacaoSolicitacao { TiqueteSolicitacao = tiquete }, configuracao);
            situacao.Executar();
            Assert.Equal(SituacaoSolicitacaoAACBS.EmProcessamento, situacao.Result.Situacao);
            Assert.Equal(2, transporte.Requisicoes.Count);
            situacao.Executar();
            Assert.Equal(SituacaoSolicitacaoAACBS.Concluida, situacao.Result.Situacao);
            ValidarRetorno(situacao, "retConsultarSituacaoSolicitacao");
            Assert.Equal(3, transporte.Requisicoes.Count);

            using var link = new ServicosAACBS.ConsultarLinkDownload(
                new XmlAACBS.ConsultarLinkDownload { TiqueteSolicitacao = tiquete }, configuracao);
            link.Executar();
            Assert.Equal(1500, link.Result.UrlAssinada.Length);
            Assert.Equal(url, link.Result.UrlAssinada);
            Assert.Equal(UrlExpiraEm, link.Result.UrlAssinadaExpiraEmField);
            ValidarRetorno(link, "retConsultarLinkDownload");
            Assert.Equal(4, transporte.Requisicoes.Count);

            using var baixar = new ServicosAACBS.BaixarArquivoRetorno(new XmlAACBS.BaixarArquivoRetorno
            {
                TipoConsulta = adquirente ? TipoConsultaAACBS.DarfAdquirente : TipoConsultaAACBS.DarfContribuinte,
                Cnpj = Cnpj,
                TiqueteSolicitacao = tiquete,
                UrlAssinada = link.Result.UrlAssinada,
                UrlAssinadaExpiraEmField = link.Result.UrlAssinadaExpiraEmField
            }, configuracao);
            baixar.Executar();
            ConferirArquivoDarf(baixar, adquirente, nomeData);

            Assert.Collection(transporte.Requisicoes,
                post => ConferirPostFiscal(post, adquirente ? "rad" : "pcont", Cnpj),
                get => ConferirGetFiscal(get, "situacao", tiquete),
                get => ConferirGetFiscal(get, "situacao", tiquete),
                get => ConferirGetFiscal(get, "download", tiquete),
                get => ConferirGetStorage(get, url));
        }

        [Fact]
        public void TipoConsultaMantemNumerosDaInterfaceCom()
        {
            Assert.Equal(1, (int)TipoConsultaAACBS.Debitos);
            Assert.Equal(2, (int)TipoConsultaAACBS.Creditos);
            Assert.Equal(3, (int)TipoConsultaAACBS.Pagamentos);
            Assert.Equal(4, (int)TipoConsultaAACBS.Recolhimentos);
            Assert.Equal(5, (int)TipoConsultaAACBS.DarfAdquirente);
            Assert.Equal(6, (int)TipoConsultaAACBS.DarfContribuinte);
        }

        [Fact]
        public void RadEPcontComConfiguracaoCompartilhadaRenovamTokenSoAposNovaChamadaExplicita()
        {
            var configuracao = CriarConfiguracao();
            var transporte = new AACBSTransporteControlado();
            transporte.Enfileirar(HttpStatusCode.OK, JsonToken);
            transporte.Enfileirar(HttpStatusCode.Created, AACBSDarfTest.JsonAbertura(-1));
            transporte.Enfileirar(HttpStatusCode.Unauthorized,
                """{"codigoErro":"DADOS_DE_ENTRADA_INVALIDOS","mensagemErro":"Recusa sintética do PCONT","dadosInvalidos":{"pa":"02/2028"}}""");
            transporte.Enfileirar(HttpStatusCode.OK, $$"""{"access_token":"{{NovoToken}}","token_type":"Bearer","expires_in":3600}""");
            transporte.Enfileirar(HttpStatusCode.Created, AACBSDarfTest.JsonAbertura(120));
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);
            using var rad = new ServicosAACBS.GerarDarfAdquirente(XmlEnvio("gerarDarfAdquirente"), configuracao);
            using var pcont = new ServicosAACBS.GerarDarfContribuinte(XmlEnvio("gerarDarfContribuinte"), configuracao);

            rad.Executar();

            ConferirAbertura(rad, true, -1);
            Assert.Equal(2, transporte.Requisicoes.Count);

            pcont.Executar();

            ValidarRetorno(pcont, "retGerarDarfContribuinte");
            Assert.Equal(HttpStatusCode.Unauthorized, pcont.HttpStatusCode);
            Assert.Equal("DADOS_DE_ENTRADA_INVALIDOS", pcont.Result.CodigoErro);
            Assert.Equal("Recusa sintética do PCONT", pcont.Result.MensagemErro);
            Assert.Null(pcont.Result.TiqueteSolicitacao);
            Assert.Equal(3, transporte.Requisicoes.Count);

            pcont.Executar();

            ConferirAbertura(pcont, false, 120);
            Assert.Collection(transporte.Requisicoes,
                ConferirPostToken,
                radPost => ConferirPostFiscal(radPost, "rad", Cnpj),
                pcontPost => ConferirPostFiscal(pcontPost, "pcont", Cnpj),
                ConferirPostToken,
                novoPost =>
                {
                    Assert.Equal("POST", novoPost.Transporte.Method);
                    Assert.Equal(BaseNegocio + "/pcont/" + Cnpj, novoPost.Transporte.RequestUri);
                    Assert.Equal("Bearer " + NovoToken, novoPost.Headers["Authorization"]);
                    Assert.Equal(transporte.Requisicoes[2].Corpo, novoPost.Corpo);
                });
        }

        [Theory]
        [InlineData(false)]
        [InlineData(true)]
        public void CorpoParcialAposSucessoLimpaResultadoPreservaHttpENaoRepetePost(bool timeout)
        {
            var configuracao = CriarConfiguracao();
            configuracao.AACBSToken = Token;
            var transporte = new AACBSTransporteControlado();
            var leitura = new TransporteComCorpoParcial(timeout);
            transporte.Enfileirar(HttpStatusCode.Created, AACBSDarfTest.JsonAbertura(-1));
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);
            using ServicosAACBS.ServicoBase servico = timeout
                ? new ServicosAACBS.GerarDarfContribuinte(XmlEnvio("gerarDarfContribuinte"), configuracao)
                : new ServicosAACBS.GerarDarfAdquirente(XmlEnvio("gerarDarfAdquirente"), configuracao);
            servico.Executar();
            ConferirAbertura(servico, !timeout, -1);
            Assert.Single(transporte.Requisicoes);

            using var executorLeitura = ApiTransportExecutorFactory.Override(() => leitura);
            var erro = Record.Exception(servico.Executar);

            if (timeout) Assert.IsType<TimeoutException>(erro);
            else Assert.IsType<HttpRequestException>(erro);
            Assert.DoesNotContain(SentinelaCabecalho, erro.ToString());
            Assert.DoesNotContain(SentinelaCorpo, erro.ToString());
            Assert.Equal(HttpStatusCode.Created, servico.HttpStatusCode);
            Assert.Null(servico.RetornoWSXML);
            Assert.True(string.IsNullOrEmpty(servico.RetornoWSString));
            Assert.Equal("SEM_RETORNO", servico switch
            {
                ServicosAACBS.GerarDarfAdquirente rad => rad.Result.ErroLocal?.Codigo,
                ServicosAACBS.GerarDarfContribuinte pcont => pcont.Result.ErroLocal?.Codigo,
                _ => throw new ArgumentException(nameof(servico))
            });
            Assert.Equal(2, leitura.Corpo.Leituras);
            Assert.True(leitura.Corpo.Descartado);
            Assert.True(leitura.Descartado);
            var post = Assert.Single(leitura.Requisicoes);
            ConferirPostFiscal(post, timeout ? "pcont" : "rad", Cnpj);
            Assert.True(post.Transporte.ResponseHeadersRead);
        }

        [Theory]
        [InlineData(TipoConsultaAACBS.Pagamentos, "pagamentos", "application/json", "{\"title\":\"" + Sentinela404 + "\",\"status\":404}")]
        [InlineData(TipoConsultaAACBS.Recolhimentos, "recolhimentos", "text/html", "<p>" + Sentinela404 + "</p>")]
        public void AberturaCom404IncompativelPreservaHttpSemCriarTiqueteOuFazerNovaChamada(
            TipoConsultaAACBS familia, string rota, string tipoMidia, string corpo)
        {
            var configuracao = CriarConfiguracao();
            configuracao.AACBSToken = Token;
            var transporte = new AACBSTransporteControlado();
            transporte.Enfileirar(HttpStatusCode.NotFound, corpo, tipoMidia);
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);
            var operacao = "Consultar" + familia;
            var xml = XmlEnvio("consultar" + familia);
            using ServicosAACBS.ServicoBase consulta = familia == TipoConsultaAACBS.Pagamentos
                ? new ServicosAACBS.ConsultarPagamentos(xml, configuracao)
                : new ServicosAACBS.ConsultarRecolhimentos(xml, configuracao);

            var erro = Assert.Throws<FormatException>(consulta.Executar);

            Assert.Contains(operacao, erro.Message);
            Assert.DoesNotContain(Sentinela404, erro.ToString());
            Assert.Equal(HttpStatusCode.NotFound, consulta.HttpStatusCode);
            Assert.Null(consulta.RetornoWSXML);
            Assert.True(string.IsNullOrEmpty(consulta.RetornoWSString));
            var (tiquete, codigoFiscal, erroLocal) = consulta switch
            {
                ServicosAACBS.ConsultarPagamentos pagamentos => (pagamentos.Result.TiqueteSolicitacao, pagamentos.Result.CodigoErro, pagamentos.Result.ErroLocal),
                ServicosAACBS.ConsultarRecolhimentos recolhimentos => (recolhimentos.Result.TiqueteSolicitacao, recolhimentos.Result.CodigoErro, recolhimentos.Result.ErroLocal),
                _ => throw new ArgumentException(nameof(consulta))
            };
            Assert.Null(tiquete);
            Assert.Null(codigoFiscal);
            Assert.Equal("SEM_RETORNO", erroLocal.Codigo);
            var post = Assert.Single(transporte.Requisicoes);
            ConferirPostFiscal(post, rota, Cnpj);
            Assert.Equal("""{"urlRetorno":""}""", post.Corpo);
        }

        private static string XmlEnvio(string raiz) => AACBSFixture.Carregar(raiz).DocumentElement.OuterXml;

        private static void ConferirGetFiscal(AACBSTransporteControlado.Requisicao get, string rota, string tiquete)
        {
            Assert.Equal("GET", get.Transporte.Method);
            Assert.Equal(BaseNegocio + "/" + rota + "/" + Uri.EscapeDataString(tiquete), get.Transporte.RequestUri);
            Assert.Equal("Bearer " + Token, get.Headers["Authorization"]);
            Assert.Equal("application/json", get.Headers["Accept"]);
            Assert.Null(get.Corpo);
        }

        private static void ConferirPostToken(AACBSTransporteControlado.Requisicao post)
        {
            Assert.Equal("POST", post.Transporte.Method);
            Assert.Equal(EndpointToken, post.Transporte.RequestUri);
            Assert.StartsWith("Basic ", post.Headers["Authorization"]);
            Assert.Equal("grant_type=client_credentials", post.Corpo);
        }

        private sealed class TransporteComCorpoParcial(bool timeout) : IApiTransportExecutor, IDisposable
        {
            internal CorpoParcial Corpo { get; } = new(timeout);
            internal bool Descartado { get; private set; }
            internal List<AACBSTransporteControlado.Requisicao> Requisicoes { get; } = new();

            public TransportResponse Execute(TransportRequest request)
            {
                Requisicoes.Add(new AACBSTransporteControlado.Requisicao(request));
                if (Requisicoes.Count != 1)
                    throw new InvalidOperationException("POST adicional durante a leitura de um DARF.");

                var resposta = new HttpResponseMessage(HttpStatusCode.Created) { Content = new StreamContent(Corpo) };
                resposta.Headers.Add("X-Contexto-Privado", SentinelaCabecalho);
                return new TransportResponse { HttpResponseMessage = resposta, ResponseLifetime = this };
            }

            public void Dispose() => Descartado = true;
        }

        private sealed class CorpoParcial(bool timeout) : MemoryStream(Encoding.UTF8.GetBytes("{\"tiqueteSolicitacao\":\"" + SentinelaCorpo))
        {
            internal int Leituras { get; private set; }
            internal bool Descartado { get; private set; }

            public override Task<int> ReadAsync(byte[] buffer, int offset, int count, CancellationToken cancellationToken)
            {
                if (++Leituras == 1)
                    return Task.FromResult(Read(buffer, offset, count));

                var mensagem = SentinelaCabecalho + " " + SentinelaCorpo;
                return Task.FromException<int>(timeout ? new OperationCanceledException(mensagem) : new IOException(mensagem));
            }

            protected override void Dispose(bool disposing)
            {
                Descartado = true;
                base.Dispose(disposing);
            }
        }
    }
}
