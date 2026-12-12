using System;
using System.Collections.Generic;
using System.Globalization;
using System.Linq;
using System.Net;
using System.Net.Http;
using System.Reflection;
using System.Text.Json;
using TreinamentoDLL.AACBS;
using Unimake.Business.DFe.ConsumirServico.Transport;
using Unimake.Business.DFe.Servicos;
using Unimake.DFe.Test.AACBS.Servicos;
using Unimake.DFe.Test.AACBS.Validacao;
using Xunit;
using ServicosAACBS = Unimake.Business.DFe.Servicos.AACBS;
using XmlAACBS = Unimake.Business.DFe.Xml.AACBS;
using static Unimake.DFe.Test.AACBS.Servicos.AACBSFluxoDebitosTest;
using static Unimake.DFe.Test.AACBS.Parsing.AACBSArquivoDarfTest;
using static Unimake.DFe.Test.AACBS.Parsing.AACBSArquivosConsultasTest;

namespace Unimake.DFe.Test.AACBS.Utilitarios
{
    [Collection(AACBSExecucaoCollection.Nome)]
    [Trait("DFe", "AACBS")]
    public class ExemploCSharpAACBSTest
    {
        [Theory]
        [InlineData(TipoAmbiente.Producao, "apuracao-cbs")]
        [InlineData(TipoAmbiente.Homologacao, "prr-apuracao-cbs")]
        public void ExemploMantemAmbienteExplicitoNasQuatroEtapas(TipoAmbiente ambiente, string rota)
        {
            var transporte = TransporteComAberturaDarf();
            transporte.Enfileirar(HttpStatusCode.OK, "{\"situacao\":\"CONCLUIDA\"}");
            transporte.Enfileirar(HttpStatusCode.OK, JsonSerializer.Serialize(new
            {
                urlAssinada = UrlAssinada,
                urlAssinadaExpiraEm = UrlExpiraEm
            }));
            transporte.Enfileirar(HttpStatusCode.OK, ArquivoJson(TipoConsultaAACBS.Pagamentos, true));
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);
            var configuracao = NovaConfiguracao(ambiente);
            Assert.Equal(ambiente, configuracao.TipoAmbiente);
            var tiquete = ExemploAACBS.ConsultarPagamentos(Cnpj, configuracao).Result.TiqueteSolicitacao;
            ExemploAACBS.ConsultarSituacao(tiquete, configuracao);
            var link = ExemploAACBS.ConsultarLink(tiquete, configuracao).Result;
            var arquivo = ExemploAACBS.BaixarArquivo(TipoConsultaAACBS.Pagamentos, Cnpj, tiquete,
                link.UrlAssinada, link.UrlAssinadaExpiraEmField, ambiente);
            Assert.Null(arquivo.Result.ErroLocal);
            Assert.Equal(5, transporte.Requisicoes.Count);
            Assert.Equal(EndpointToken, transporte.Requisicoes[0].Transporte.RequestUri);
            var endpoint = "https://api.receitafederal.gov.br/" + rota + "/v2";
            Assert.Equal(endpoint + "/pagamentos/" + Cnpj, transporte.Requisicoes[1].Transporte.RequestUri);
            Assert.Equal(endpoint + "/situacao/" + Uri.EscapeDataString(tiquete), transporte.Requisicoes[2].Transporte.RequestUri);
            Assert.Equal(endpoint + "/download/" + Uri.EscapeDataString(tiquete), transporte.Requisicoes[3].Transporte.RequestUri);
            ConferirGetStorage(transporte.Requisicoes[4], UrlAssinada);
        }

        [Theory]
        [InlineData((TipoAmbiente)0)]
        [InlineData((TipoAmbiente)3)]
        public void ExemploRecusaAmbienteSemRedirecionarParaPiloto(TipoAmbiente ambiente)
        {
            Assert.Throws<ArgumentException>(() => ExemploAACBS.CriarConfiguracao("CLIENTE", "SEGREDO", ambiente));
            Assert.Throws<ArgumentException>(() => ExemploAACBS.BaixarArquivo(TipoConsultaAACBS.Pagamentos,
                Cnpj, TiqueteArquivo, UrlAssinada, null, ambiente));
        }

        private const string PagamentoTotal = "PAGAMENTO_TOTAL";
        private const string PagamentoParcial = "PAGAMENTO_PARCIAL";

        [Theory]
        [InlineData(TipoConsultaAACBS.Pagamentos, Cnpj, false)]
        [InlineData(TipoConsultaAACBS.Pagamentos, Cnpj, true)]
        [InlineData(TipoConsultaAACBS.Pagamentos, "00000001000002", false)]
        [InlineData(TipoConsultaAACBS.Pagamentos, "00000001000002", true)]
        [InlineData(TipoConsultaAACBS.Recolhimentos, Cnpj, false)]
        [InlineData(TipoConsultaAACBS.Recolhimentos, Cnpj, true)]
        [InlineData(TipoConsultaAACBS.Recolhimentos, "00000001000002", false)]
        [InlineData(TipoConsultaAACBS.Recolhimentos, "00000001000002", true)]
        public void ExemploPagamentosERecolhimentosPercorreFluxoCompletoEPreservaNi(
            TipoConsultaAACBS familia, string ni, bool vazio)
        {
            var transporte = TransporteComAberturaDarf();
            transporte.Enfileirar(HttpStatusCode.OK, """{"situacao":"PENDENTE"}""");
            transporte.Enfileirar(HttpStatusCode.OK, """{"situacao":"CONCLUIDA"}""");
            transporte.Enfileirar(HttpStatusCode.OK, JsonSerializer.Serialize(new
            {
                urlAssinada = UrlAssinada,
                urlAssinadaExpiraEm = UrlExpiraEm
            }));
            transporte.Enfileirar(HttpStatusCode.OK, ArquivoJson(familia, vazio)
                .Replace($"\"ni\": \"{Cnpj}\"", $"\"ni\": \"{ni}\"", StringComparison.Ordinal));
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);
            var configuracao = NovaConfiguracao();

            var tiquete = AbrirConsulta(familia, Cnpj, configuracao);
            Assert.Equal(TiqueteArquivo, tiquete);
            Assert.Equal(2, transporte.Requisicoes.Count); // Só OAuth e abertura, sem polling.
            var post = ConferirPostDarf(transporte, familia == TipoConsultaAACBS.Pagamentos ? "pagamentos" : "recolhimentos");
            using (var corpo = JsonDocument.Parse(post.Corpo))
            {
                Assert.Equal(string.Empty, corpo.RootElement.GetProperty("urlRetorno").GetString());
                Assert.Single(corpo.RootElement.EnumerateObject());
            }

            Assert.Equal(SituacaoSolicitacaoAACBS.Pendente, ExemploAACBS.ConsultarSituacao(tiquete, configuracao).Result.Situacao);
            Assert.Equal(3, transporte.Requisicoes.Count);
            Assert.Equal(SituacaoSolicitacaoAACBS.Concluida, ExemploAACBS.ConsultarSituacao(tiquete, configuracao).Result.Situacao);
            Assert.Equal(4, transporte.Requisicoes.Count);
            var link = ExemploAACBS.ConsultarLink(tiquete, configuracao);
            Assert.Equal(UrlAssinada, link.Result.UrlAssinada);
            Assert.Equal(UrlExpiraEm, link.Result.UrlAssinadaExpiraEmField);
            Assert.Equal(5, transporte.Requisicoes.Count);
            var arquivo = ExemploAACBS.BaixarArquivo(familia, Cnpj, tiquete,
                link.Result.UrlAssinada, link.Result.UrlAssinadaExpiraEmField, TipoAmbiente.Producao);

            Assert.Equal(HttpStatusCode.OK, arquivo.HttpStatusCode);
            Assert.Null(arquivo.Result.ErroLocal);
            string niRecebido;
            int periodos;
            if (familia == TipoConsultaAACBS.Pagamentos)
            {
                Assert.Null(arquivo.Result.ArquivoRecolhimentos);
                niRecebido = arquivo.Result.ArquivoPagamentos.Ni;
                periodos = arquivo.Result.ArquivoPagamentos.Apuracao.Count;
                Assert.Equal(tiquete, arquivo.Result.ArquivoPagamentos.TiqueteSolicitacao);
            }
            else
            {
                Assert.Null(arquivo.Result.ArquivoPagamentos);
                niRecebido = arquivo.Result.ArquivoRecolhimentos.Ni;
                periodos = arquivo.Result.ArquivoRecolhimentos.Apuracao.Count;
                Assert.Equal(tiquete, arquivo.Result.ArquivoRecolhimentos.TiqueteSolicitacao);
            }
            Assert.Equal(ni, niRecebido);
            Assert.Equal(vazio, periodos == 0);
            Assert.Contains("<ni>" + ni + "</ni>", arquivo.Xml);
            Assert.Null(arquivo.Result.ArquivoDebitos);
            Assert.Null(arquivo.Result.ArquivoCreditos);
            Assert.Null(arquivo.Result.ArquivoDarfAdquirente);
            Assert.Null(arquivo.Result.ArquivoDarfContribuinte);
            CompararXml(arquivo.Xml, arquivo.Result.GerarXML().OuterXml);
            Assert.True(AACBSFixture.ValidarSchemaDe(arquivo.Result.GerarXML(), "retBaixarArquivoRetorno").Success);
            var relido = Unimake.Business.DFe.Utility.XMLUtility.Deserializar<XmlAACBS.RetBaixarArquivoRetorno>(arquivo.Xml);
            Assert.Equal(ni, familia == TipoConsultaAACBS.Pagamentos ? relido.ArquivoPagamentos.Ni : relido.ArquivoRecolhimentos.Ni);
            Assert.Equal(6, transporte.Requisicoes.Count);
            Assert.Single(transporte.Requisicoes, request => request.Transporte.RequestUri == EndpointToken);
            for (var indice = 2; indice <= 4; indice++)
            {
                var get = transporte.Requisicoes[indice];
                Assert.Equal("GET", get.Transporte.Method);
                Assert.Equal(BaseNegocio + (indice == 4 ? "/download/" : "/situacao/") +
                    Uri.EscapeDataString(tiquete), get.Transporte.RequestUri);
            }
            ConferirGetStorage(transporte.Requisicoes[5], UrlAssinada);
        }

        [Theory]
        [InlineData(TipoConsultaAACBS.Pagamentos)]
        [InlineData(TipoConsultaAACBS.Recolhimentos)]
        public void ExemploNovasConsultasPreservaFalhaOAuthSemPostFiscal(TipoConsultaAACBS familia)
        {
            var transporte = new AACBSTransporteControlado();
            transporte.Enfileirar(HttpStatusCode.BadRequest, """{"error":"invalid_client"}""");
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);

            var erro = Assert.Throws<ServicosAACBS.AACBSAutenticacaoException>(() => AbrirConsulta(familia, Cnpj, NovaConfiguracao()));

            Assert.Equal(HttpStatusCode.BadRequest, erro.HttpStatusCode);
            Assert.Equal("invalid_client", erro.CodigoOAuth);
            Assert.Equal(EndpointToken, Assert.Single(transporte.Requisicoes).Transporte.RequestUri);
        }

        [Theory]
        [InlineData(TipoConsultaAACBS.Pagamentos)]
        [InlineData(TipoConsultaAACBS.Recolhimentos)]
        public void ExemploNovasConsultasRecusaCnpjCompletoAntesDoTransporte(TipoConsultaAACBS familia)
        {
            var transporte = new AACBSTransporteControlado();
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);

            Assert.Throws<Unimake.Exceptions.ValidarXMLException>(() => AbrirConsulta(familia, "00000001000002", NovaConfiguracao()));

            Assert.Empty(transporte.Requisicoes);
        }

        private static string AbrirConsulta(TipoConsultaAACBS familia, string cnpj, Configuracao configuracao,
            DiagnosticoAACBS diagnostico = null)
        {
            if (familia == TipoConsultaAACBS.Pagamentos)
            {
                var retorno = ExemploAACBS.ConsultarPagamentos(cnpj, configuracao, diagnostico);
                Assert.Equal(HttpStatusCode.Created, retorno.HttpStatusCode);
                Assert.Null(retorno.Result.ErroLocal);
                Assert.Equal(-1, retorno.Result.TEASegundos);
                Assert.Contains("retConsultarPagamentos", retorno.Xml);
                return retorno.Result.TiqueteSolicitacao;
            }
            else
            {
                var retorno = ExemploAACBS.ConsultarRecolhimentos(cnpj, configuracao, diagnostico);
                Assert.Equal(HttpStatusCode.Created, retorno.HttpStatusCode);
                Assert.Null(retorno.Result.ErroLocal);
                Assert.Equal(-1, retorno.Result.TEASegundos);
                Assert.Contains("retConsultarRecolhimentos", retorno.Xml);
                return retorno.Result.TiqueteSolicitacao;
            }
        }

        [Theory]
        [InlineData(PagamentoTotal)]
        [InlineData(PagamentoParcial)]
        public void ExemploRadPreservaLoteEValoresEDevolveSomenteORecibo(string opcao)
        {
            var chaves = new[] { " " + new string('0', 42) + " ", new string('0', 43) + "1" };
            var valores = new[] { 0m, 12.34m };
            var transporte = TransporteComAberturaDarf();
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);

            var retorno = ExemploAACBS.GerarDarfAdquirente(Cnpj, chaves.Select(chave => chave), opcao,
                valores.Select(valor => valor), NovaConfiguracao());

            Assert.Equal(HttpStatusCode.Created, retorno.HttpStatusCode);
            Assert.Equal(TiqueteArquivo, retorno.Result.TiqueteSolicitacao);
            Assert.Equal(-1, retorno.Result.TEASegundos);
            Assert.Null(retorno.Result.ErroLocal);
            Assert.Contains("retGerarDarfAdquirente", retorno.Xml);
            Assert.DoesNotContain("<darf>", retorno.Xml);
            var post = ConferirPostDarf(transporte, "rad");
            using var json = JsonDocument.Parse(post.Corpo);
            var corpo = json.RootElement;
            Assert.Equal(string.Empty, corpo.GetProperty("urlRetorno").GetString());
            Assert.Equal(opcao, corpo.GetProperty("opcaoPagamento").GetString());
            Assert.Equal(chaves, corpo.GetProperty("chaveDFE").EnumerateArray().Select(item => item.GetString()).ToArray());
            if (opcao == PagamentoParcial)
                Assert.Equal(valores, corpo.GetProperty("valorDarfParcial").EnumerateArray().Select(item => item.GetDecimal()).ToArray());
            else
                Assert.False(corpo.TryGetProperty("valorDarfParcial", out _));
            Assert.Equal(opcao == PagamentoParcial ? 4 : 3, corpo.EnumerateObject().Count());
        }

        [Theory]
        [InlineData(PagamentoTotal, null)]
        [InlineData(PagamentoTotal, "12.34")]
        [InlineData(PagamentoParcial, "0")]
        [InlineData(PagamentoParcial, "12.34")]
        public void ExemploPcontPreservaPeriodoEValorParcialOpcional(string opcao, string valor)
        {
            var transporte = TransporteComAberturaDarf();
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);
            decimal? parcela = valor == null ? null : decimal.Parse(valor, CultureInfo.InvariantCulture);

            var retorno = ExemploAACBS.GerarDarfContribuinte(Cnpj, "02/2028", opcao, parcela, NovaConfiguracao());

            Assert.Equal(HttpStatusCode.Created, retorno.HttpStatusCode);
            Assert.Equal(TiqueteArquivo, retorno.Result.TiqueteSolicitacao);
            Assert.Equal(-1, retorno.Result.TEASegundos);
            Assert.Null(retorno.Result.ErroLocal);
            Assert.Contains("retGerarDarfContribuinte", retorno.Xml);
            Assert.DoesNotContain("<darf>", retorno.Xml);
            var post = ConferirPostDarf(transporte, "pcont");
            using var json = JsonDocument.Parse(post.Corpo);
            var corpo = json.RootElement;
            Assert.Equal(string.Empty, corpo.GetProperty("urlRetorno").GetString());
            Assert.Equal("02/2028", corpo.GetProperty("pa").GetString());
            Assert.Equal(opcao, corpo.GetProperty("opcaoPagamento").GetString());
            if (opcao == PagamentoParcial)
                Assert.Equal(parcela.Value, corpo.GetProperty("valorDarfParcial").GetDecimal());
            else
                Assert.False(corpo.TryGetProperty("valorDarfParcial", out _));
            Assert.Equal(opcao == PagamentoParcial ? 4 : 3, corpo.EnumerateObject().Count());
        }

        [Theory]
        [InlineData(TipoConsultaAACBS.DarfAdquirente, null)]
        [InlineData(TipoConsultaAACBS.DarfContribuinte, UrlExpiraEm)]
        public void ExemploDarfAvancaPorChamadasExplicitasEPreservaFamiliaETiquete(
            TipoConsultaAACBS familia, string expiracao)
        {
            var adquirente = familia == TipoConsultaAACBS.DarfAdquirente;
            var transporte = TransporteComAberturaDarf();
            transporte.Enfileirar(HttpStatusCode.OK, """{"situacao":"EM_PROCESSAMENTO"}""");
            transporte.Enfileirar(HttpStatusCode.OK, """{"situacao":"CONCLUIDA"}""");
            var dadosLink = new Dictionary<string, string> { ["urlAssinada"] = UrlAssinada };
            if (expiracao != null)
                dadosLink.Add("urlAssinadaExpiraEm", expiracao);
            transporte.Enfileirar(HttpStatusCode.OK, JsonSerializer.Serialize(dadosLink));
            transporte.Enfileirar(HttpStatusCode.OK, JsonDarf(adquirente, adquirente ? DataMaxima : Vencimento));
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);
            var configuracao = NovaConfiguracao();

            var tiquete = adquirente
                ? ExemploAACBS.GerarDarfAdquirente(Cnpj, new[] { new string('0', 44) }, PagamentoTotal,
                    null, configuracao).Result.TiqueteSolicitacao
                : ExemploAACBS.GerarDarfContribuinte(Cnpj, "02/2028", PagamentoTotal,
                    null, configuracao).Result.TiqueteSolicitacao;
            Assert.Equal(TiqueteArquivo, tiquete);
            Assert.Equal(2, transporte.Requisicoes.Count);

            var emProcessamento = ExemploAACBS.ConsultarSituacao(tiquete, configuracao);
            Assert.Equal(SituacaoSolicitacaoAACBS.EmProcessamento, emProcessamento.Result.Situacao);
            Assert.Equal(3, transporte.Requisicoes.Count);
            var concluida = ExemploAACBS.ConsultarSituacao(tiquete, configuracao);
            Assert.Equal(SituacaoSolicitacaoAACBS.Concluida, concluida.Result.Situacao);
            Assert.Equal(4, transporte.Requisicoes.Count);

            var link = ExemploAACBS.ConsultarLink(tiquete, configuracao);
            Assert.Equal(UrlAssinada, link.Result.UrlAssinada);
            Assert.Equal(expiracao, link.Result.UrlAssinadaExpiraEmField);
            Assert.Equal(5, transporte.Requisicoes.Count);
            var arquivo = ExemploAACBS.BaixarArquivo(familia, Cnpj, tiquete,
                link.Result.UrlAssinada, link.Result.UrlAssinadaExpiraEmField, TipoAmbiente.Producao);

            Assert.Equal(HttpStatusCode.OK, arquivo.HttpStatusCode);
            Assert.Null(arquivo.Result.ErroLocal);
            Assert.Contains("retArquivo" + familia, arquivo.Xml);
            Assert.Null(arquivo.Result.ArquivoDebitos);
            Assert.Null(arquivo.Result.ArquivoCreditos);
            Assert.Null(arquivo.Result.ArquivoPagamentos);
            Assert.Null(arquivo.Result.ArquivoRecolhimentos);
            if (adquirente)
            {
                Assert.Null(arquivo.Result.ArquivoDarfContribuinte);
                var rad = Assert.IsType<XmlAACBS.RetArquivoDarfAdquirente>(arquivo.Result.ArquivoDarfAdquirente);
                Assert.Equal(tiquete, rad.TiqueteSolicitacao);
                Assert.Equal("DARF_GERADO", rad.CdRetorno);
                Assert.Equal("PIX-SINTETICO", rad.Darf.ChavePIX);
                Assert.Equal("00000000000000000001", rad.Darf.CodigoBarras);
                Assert.Equal("https://example.com/a%2Fb?teste=a%2Bb&v=2", rad.Darf.LinkDarfPDF);
                Assert.Equal("2028-02-29", rad.InformacoesPagamento.DataMaximaPagamento);
                Assert.Equal(0m, rad.InformacoesPagamento.ValorDarfTotal);
            }
            else
            {
                Assert.Null(arquivo.Result.ArquivoDarfAdquirente);
                var pcont = Assert.IsType<XmlAACBS.RetArquivoDarfContribuinte>(arquivo.Result.ArquivoDarfContribuinte);
                Assert.Equal(tiquete, pcont.TiqueteSolicitacao);
                Assert.Equal("DARF_GERADO", pcont.CdRetorno);
                Assert.Equal("PIX-SINTETICO", pcont.Darf.ChavePIX);
                Assert.Equal("00000000000000000001", pcont.Darf.CodigoBarras);
                Assert.Equal("https://example.com/a%2Fb?teste=a%2Bb&v=2", pcont.Darf.LinkDarfPDF);
                Assert.Equal("2028-02-29", pcont.InformacoesPagamento.DataVencimento);
                Assert.Equal(0m, pcont.InformacoesPagamento.ValorDarfMulta);
                Assert.Equal(0.01m, pcont.InformacoesPagamento.ValorDarfJuros);
                Assert.Equal(45.67m, pcont.InformacoesPagamento.ValorDarfTotal);
            }
            Assert.Equal(6, transporte.Requisicoes.Count);
            Assert.Single(transporte.Requisicoes, request => request.Transporte.RequestUri == EndpointToken);
            Assert.Equal(BaseNegocio + (adquirente ? "/rad/" : "/pcont/") + Cnpj,
                transporte.Requisicoes[1].Transporte.RequestUri);
            for (var indice = 2; indice <= 4; indice++)
            {
                var get = transporte.Requisicoes[indice];
                Assert.Equal("GET", get.Transporte.Method);
                Assert.Equal(BaseNegocio + (indice == 4 ? "/download/" : "/situacao/") +
                    Uri.EscapeDataString(tiquete), get.Transporte.RequestUri);
                Assert.Equal("Bearer " + Token, get.Headers["Authorization"]);
            }
            ConferirGetStorage(transporte.Requisicoes[5], UrlAssinada);
            var download = transporte.Requisicoes[5].Transporte;
            Assert.False(download.UseDefaultCredentials);
            Assert.False(download.UseProxy);
            Assert.Null(download.Proxy);
            Assert.True(download.DisableAutomaticClientCertificateSelection);
        }

        [Theory]
        [InlineData(true)]
        [InlineData(false)]
        public void ExemploDarfPreservaErroEstruturadoDaAberturaSemContinuar(bool adquirente)
        {
            const string erroJson = """
                {"codigoErro":"DADOS_DE_ENTRADA_INVALIDOS","mensagemErro":"Falha sintética",
                 "dadosInvalidos":{"campo[0]":" 0001 ","valorDarfParcial":-0.00e+02}}
                """;
            var transporte = new AACBSTransporteControlado();
            transporte.Enfileirar(HttpStatusCode.OK, JsonToken);
            transporte.Enfileirar(HttpStatusCode.BadRequest, erroJson);
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);
            var configuracao = NovaConfiguracao();
            if (adquirente)
            {
                var retorno = ExemploAACBS.GerarDarfAdquirente(Cnpj, new[] { new string('0', 44) },
                    PagamentoTotal, null, configuracao);
                Assert.Equal(HttpStatusCode.BadRequest, retorno.HttpStatusCode);
                Assert.Equal("DADOS_DE_ENTRADA_INVALIDOS", retorno.Result.CodigoErro);
                Assert.Equal("Falha sintética", retorno.Result.MensagemErro);
                Assert.Null(retorno.Result.TiqueteSolicitacao);
                ConferirDadosInvalidos(retorno.Result.DadosInvalidos);
                Assert.Contains("retGerarDarfAdquirente", retorno.Xml);
            }
            else
            {
                var retorno = ExemploAACBS.GerarDarfContribuinte(Cnpj, "02/2028", PagamentoTotal, null, configuracao);
                Assert.Equal(HttpStatusCode.BadRequest, retorno.HttpStatusCode);
                Assert.Equal("DADOS_DE_ENTRADA_INVALIDOS", retorno.Result.CodigoErro);
                Assert.Equal("Falha sintética", retorno.Result.MensagemErro);
                Assert.Null(retorno.Result.TiqueteSolicitacao);
                ConferirDadosInvalidos(retorno.Result.DadosInvalidos);
                Assert.Contains("retGerarDarfContribuinte", retorno.Xml);
            }
            ConferirPostDarf(transporte, adquirente ? "rad" : "pcont");
        }

        [Theory]
        [InlineData("ERRO", SituacaoSolicitacaoAACBS.Erro)]
        [InlineData("EXPIRADA", SituacaoSolicitacaoAACBS.Expirada)]
        public void ExemploSituacaoDarfPreservaErroSemObterLinkOuArquivo(string situacao, SituacaoSolicitacaoAACBS esperada)
        {
            var transporte = new AACBSTransporteControlado();
            transporte.Enfileirar(HttpStatusCode.OK, JsonToken);
            transporte.Enfileirar(HttpStatusCode.OK, $$$"""
                {"situacao":"{{{situacao}}}","codigoErro":"DADOS_PAGAMENTO_RAD_INVALIDOS",
                 "mensagemErro":"Falha sintética","dadosInvalidos":{"campo[0]":" 0001 ","valorDarfParcial":-0.00e+02}}
                """);
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);

            var retorno = ExemploAACBS.ConsultarSituacao(TiqueteArquivo, NovaConfiguracao());

            Assert.Equal(HttpStatusCode.OK, retorno.HttpStatusCode);
            Assert.Equal(esperada, retorno.Result.Situacao);
            Assert.Equal("DADOS_PAGAMENTO_RAD_INVALIDOS", retorno.Result.CodigoErro);
            Assert.Equal("Falha sintética", retorno.Result.MensagemErro);
            ConferirDadosInvalidos(retorno.Result.DadosInvalidos);
            Assert.Equal(2, transporte.Requisicoes.Count);
            Assert.Equal(BaseNegocio + "/situacao/" + Uri.EscapeDataString(TiqueteArquivo),
                transporte.Requisicoes[1].Transporte.RequestUri);
        }

        [Theory]
        [InlineData(TipoConsultaAACBS.DarfAdquirente)]
        [InlineData(TipoConsultaAACBS.DarfContribuinte)]
        public void ExemploDarfPreservaErroFinalHttp200SemTratarComoGuia(TipoConsultaAACBS familia)
        {
            var transporte = new AACBSTransporteControlado();
            transporte.Enfileirar(HttpStatusCode.OK, JsonSerializer.Serialize(new
            {
                tiqueteSolicitacao = TiqueteArquivo,
                cdRetorno = "DADOS_DE_ENTRADA_INVALIDOS",
                mensagem = "Erro final sintético",
                dadosInvalidos = new[] { "campo", "valorDarfParcial", "campo" }
            }));
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);

            var retorno = ExemploAACBS.BaixarArquivo(familia, Cnpj, TiqueteArquivo, UrlAssinada, null, TipoAmbiente.Producao);

            Assert.Equal(HttpStatusCode.OK, retorno.HttpStatusCode);
            Assert.Null(retorno.Result.ErroLocal);
            var dados = familia == TipoConsultaAACBS.DarfAdquirente
                ? (retorno.Result.ArquivoDarfAdquirente.TiqueteSolicitacao, retorno.Result.ArquivoDarfAdquirente.CdRetorno,
                    retorno.Result.ArquivoDarfAdquirente.Mensagem, retorno.Result.ArquivoDarfAdquirente.DadosInvalidos,
                    retorno.Result.ArquivoDarfAdquirente.Darf == null, retorno.Result.ArquivoDarfAdquirente.InformacoesPagamento == null)
                : (retorno.Result.ArquivoDarfContribuinte.TiqueteSolicitacao, retorno.Result.ArquivoDarfContribuinte.CdRetorno,
                    retorno.Result.ArquivoDarfContribuinte.Mensagem, retorno.Result.ArquivoDarfContribuinte.DadosInvalidos,
                    retorno.Result.ArquivoDarfContribuinte.Darf == null, retorno.Result.ArquivoDarfContribuinte.InformacoesPagamento == null);
            Assert.Equal(TiqueteArquivo, dados.TiqueteSolicitacao);
            Assert.Equal("DADOS_DE_ENTRADA_INVALIDOS", dados.CdRetorno);
            Assert.Equal("Erro final sintético", dados.Mensagem);
            Assert.Equal(new[] { "campo", "valorDarfParcial", "campo" }, dados.DadosInvalidos);
            Assert.True(dados.Item5);
            Assert.True(dados.Item6);
            Assert.Contains("retArquivo" + familia, retorno.Xml);
            ConferirGetStorage(Assert.Single(transporte.Requisicoes), UrlAssinada);
        }

        [Theory]
        [InlineData(TipoConsultaAACBS.DarfAdquirente, true)]
        [InlineData(TipoConsultaAACBS.DarfContribuinte, true)]
        [InlineData(TipoConsultaAACBS.DarfAdquirente, false)]
        [InlineData(TipoConsultaAACBS.DarfContribuinte, false)]
        public void ExemploDownloadDarfRecusaTiqueteDivergenteOuArquivoDeConsultaSemRepetir(
            TipoConsultaAACBS familia, bool tiqueteDivergente)
        {
            var json = tiqueteDivergente
                ? JsonDarf(familia == TipoConsultaAACBS.DarfAdquirente, Vencimento)
                    .Replace(TiqueteArquivo, "SENTINELA-TIQUETE-DIVERGENTE", StringComparison.Ordinal)
                : ArquivoJson(TipoConsultaAACBS.Creditos);
            var transporte = new AACBSTransporteControlado();
            transporte.Enfileirar(HttpStatusCode.OK, json);
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);

            var erro = Assert.Throws<FormatException>(() =>
                ExemploAACBS.BaixarArquivo(familia, Cnpj, TiqueteArquivo, UrlAssinada, null, TipoAmbiente.Producao));

            Assert.DoesNotContain("SENTINELA", erro.ToString());
            Assert.DoesNotContain(UrlAssinada, erro.ToString());
            ConferirGetStorage(Assert.Single(transporte.Requisicoes), UrlAssinada);
        }

        [Theory]
        [InlineData(TipoConsultaAACBS.DarfAdquirente)]
        [InlineData(TipoConsultaAACBS.DarfContribuinte)]
        public void ExemploDownloadDarfExpiradoNaoEnviaRequisicao(TipoConsultaAACBS familia)
        {
            var transporte = new AACBSTransporteControlado();
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);

            var erro = Assert.Throws<InvalidOperationException>(() => ExemploAACBS.BaixarArquivo(
                familia, Cnpj, TiqueteArquivo, UrlAssinada, "2000-01-01T00:00:00Z", TipoAmbiente.Producao));

            Assert.DoesNotContain(UrlAssinada, erro.ToString());
            Assert.Empty(transporte.Requisicoes);
        }

        [Theory]
        [InlineData(TipoConsultaAACBS.Debitos)]
        [InlineData(TipoConsultaAACBS.Creditos)]
        public void CicloExplicitoPreservaContextoETrazArquivoSemAutenticarOStorage(TipoConsultaAACBS familia)
        {
            var tiquete = familia == TipoConsultaAACBS.Debitos ? Tiquete : TiqueteArquivo;
            var transporte = new AACBSTransporteControlado();
            transporte.Enfileirar(HttpStatusCode.OK, JsonToken);
            transporte.Enfileirar(HttpStatusCode.Created, JsonSerializer.Serialize(new
            {
                tiqueteSolicitacao = tiquete,
                tEASegundos = 0
            }));
            transporte.Enfileirar(HttpStatusCode.OK, """{"situacao":"CONCLUIDA"}""");
            transporte.Enfileirar(HttpStatusCode.OK, JsonSerializer.Serialize(new
            {
                urlAssinada = UrlAssinada,
                urlAssinadaExpiraEm = UrlExpiraEm
            }));
            transporte.Enfileirar(HttpStatusCode.OK,
                familia == TipoConsultaAACBS.Debitos ? JsonArquivo : ArquivoJson(familia));
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);
            var configuracao = NovaConfiguracao();

            string recebido;
            if (familia == TipoConsultaAACBS.Debitos)
            {
                var abertura = ExemploAACBS.ConsultarDebitos(Cnpj, configuracao);
                Assert.Equal(HttpStatusCode.Created, abertura.HttpStatusCode);
                Assert.Contains("retConsultarDebitos", abertura.Xml);
                recebido = abertura.Result.TiqueteSolicitacao;
            }
            else
            {
                var abertura = ExemploAACBS.ConsultarCreditos(Cnpj, configuracao);
                Assert.Equal(HttpStatusCode.Created, abertura.HttpStatusCode);
                Assert.Contains("retConsultarCreditos", abertura.Xml);
                recebido = abertura.Result.TiqueteSolicitacao;
            }
            Assert.Equal(tiquete, recebido);
            Assert.Equal(2, transporte.Requisicoes.Count);

            var situacao = ExemploAACBS.ConsultarSituacao(recebido, configuracao);
            Assert.Equal(SituacaoSolicitacaoAACBS.Concluida, situacao.Result.Situacao);
            Assert.Equal(3, transporte.Requisicoes.Count);

            var link = ExemploAACBS.ConsultarLink(recebido, configuracao);
            Assert.Equal(UrlExpiraEm, link.Result.UrlAssinadaExpiraEmField);
            Assert.Equal(4, transporte.Requisicoes.Count);

            var arquivo = ExemploAACBS.BaixarArquivo(familia, Cnpj, recebido,
                link.Result.UrlAssinada, link.Result.UrlAssinadaExpiraEmField, TipoAmbiente.Producao);
            Assert.Equal(HttpStatusCode.OK, arquivo.HttpStatusCode);
            Assert.Null(arquivo.Result.ErroLocal);
            Assert.Contains("retArquivo" + familia, arquivo.Xml);
            if (familia == TipoConsultaAACBS.Debitos)
            {
                Assert.Equal(Cnpj, arquivo.Result.ArquivoDebitos.Ni);
                Assert.Equal(recebido, arquivo.Result.ArquivoDebitos.TiqueteSolicitacao);
                Assert.NotEmpty(arquivo.Result.ArquivoDebitos.Apuracao);
            }
            else
            {
                Assert.Equal(Cnpj, arquivo.Result.ArquivoCreditos.Ni);
                Assert.Equal(recebido, arquivo.Result.ArquivoCreditos.TiqueteSolicitacao);
                Assert.NotEmpty(arquivo.Result.ArquivoCreditos.Apuracao);
            }

            Assert.Equal(5, transporte.Requisicoes.Count);
            Assert.Equal(EndpointToken, transporte.Requisicoes[0].Transporte.RequestUri);
            var post = transporte.Requisicoes[1];
            Assert.Equal("POST", post.Transporte.Method);
            Assert.Equal(BaseNegocio + "/" + familia.ToString().ToLowerInvariant() + "/" + Cnpj,
                post.Transporte.RequestUri);
            Assert.Equal("{\"urlRetorno\":\"\"}", post.Corpo);
            Assert.All(transporte.Requisicoes.Skip(2), request => Assert.Equal("GET", request.Transporte.Method));
            var download = transporte.Requisicoes[4];
            Assert.Equal(UrlAssinada, download.Transporte.RequestUri);
            Assert.Empty(download.Headers);
            Assert.Null(download.Transporte.Certificate);
            Assert.False(download.Transporte.AllowAutoRedirect);
        }

        [Theory]
        [InlineData(TipoConsultaAACBS.Debitos, null)]
        [InlineData(TipoConsultaAACBS.Creditos, null)]
        [InlineData(TipoConsultaAACBS.Creditos, UrlExpiraEm)]
        public void DownloadAceitaArquivoVazioSemCredencialEExpiracaoOpcional(TipoConsultaAACBS familia, string expiracao)
        {
            var tiquete = familia == TipoConsultaAACBS.Creditos ? TiqueteArquivo : Tiquete;
            var json = familia == TipoConsultaAACBS.Creditos ? ArquivoJson(familia, vazio: true) :
                JsonSerializer.Serialize(new
                {
                    tiqueteSolicitacao = tiquete,
                    ni = Cnpj,
                    niConsumidor = "00000001000001",
                    geradoEm = Instante,
                    apuracao = Array.Empty<object>()
                });
            var transporte = new AACBSTransporteControlado();
            transporte.Enfileirar(HttpStatusCode.OK, json);
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);

            var retorno = ExemploAACBS.BaixarArquivo(familia, Cnpj, tiquete, UrlAssinada, expiracao, TipoAmbiente.Producao);

            Assert.Null(retorno.Result.ErroLocal);
            if (familia == TipoConsultaAACBS.Creditos)
                Assert.Empty(retorno.Result.ArquivoCreditos.Apuracao);
            else
                Assert.Empty(retorno.Result.ArquivoDebitos.Apuracao);
            var download = Assert.Single(transporte.Requisicoes);
            Assert.Equal(UrlAssinada, download.Transporte.RequestUri);
            Assert.Empty(download.Headers);
        }

        [Fact]
        public void FalhaOAuthAuxiliarPreservaTipoCodigoEHttpSemPostFiscal()
        {
            var transporte = new AACBSTransporteControlado();
            transporte.Enfileirar(HttpStatusCode.BadRequest,
                """{"error":"invalid_client","error_description":"SENTINELA-NAO-EXIBIR"}""");
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);

            var falha = Assert.Throws<ServicosAACBS.AACBSAutenticacaoException>(() =>
                ExemploAACBS.ConsultarCreditos(Cnpj, NovaConfiguracao()));

            Assert.Equal("invalid_client", falha.CodigoOAuth);
            Assert.Equal(HttpStatusCode.BadRequest, falha.HttpStatusCode);
            Assert.DoesNotContain("SENTINELA", falha.ToString());
            Assert.Equal(EndpointToken, Assert.Single(transporte.Requisicoes).Transporte.RequestUri);
        }

        [Fact]
        public void ErroFiscalAposAutenticarPermaneceXmlComStatusFiscal()
        {
            var transporte = new AACBSTransporteControlado();
            transporte.Enfileirar(HttpStatusCode.OK, JsonToken);
            transporte.Enfileirar(HttpStatusCode.Forbidden,
                """{"codigoErro":"ERRO-FISCAL-SINTETICO","mensagemErro":"Operacao de teste"}""");
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);

            var retorno = ExemploAACBS.ConsultarCreditos(Cnpj, NovaConfiguracao());

            Assert.Equal(HttpStatusCode.Forbidden, retorno.HttpStatusCode);
            Assert.Equal("ERRO-FISCAL-SINTETICO", retorno.Result.CodigoErro);
            Assert.Contains("<codigoErro>ERRO-FISCAL-SINTETICO</codigoErro>", retorno.Xml);
            Assert.Equal(2, transporte.Requisicoes.Count);
        }

        [Theory]
        [InlineData(HttpStatusCode.BadRequest, "invalid_client", "invalid_client")]
        [InlineData(HttpStatusCode.Unauthorized, "invalid_scope", "invalid_scope")]
        [InlineData(HttpStatusCode.BadRequest, "SENTINELA-ERRO-ARBITRARIO", null)]
        public void ResumoDeAutenticacaoNaoExibeDescricaoOuCodigoArbitrario(
            HttpStatusCode http, string codigo, string esperado)
        {
            var transporte = new AACBSTransporteControlado();
            transporte.Enfileirar(http, JsonSerializer.Serialize(new
            {
                error = codigo,
                error_description = "SENTINELA-DESCRICAO",
                error_uri = "https://example.test/SENTINELA-URI"
            }));
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);

            var resumo = ExemploAACBS.Autenticar(NovaConfiguracao());

            Assert.Equal(http, resumo.HttpStatusCode);
            Assert.Equal(esperado, resumo.CodigoOAuth);
            Assert.False(resumo.TokenDisponivel);
            var texto = TextoResumo(resumo);
            Assert.DoesNotContain("SENTINELA", texto);
            Assert.Single(transporte.Requisicoes);
        }

        [Fact]
        public void ResumoDeSucessoNaoTransportaTokenParaTelaOuArquivo()
        {
            var transporte = new AACBSTransporteControlado();
            transporte.Enfileirar(HttpStatusCode.OK, JsonToken);
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);

            var resumo = ExemploAACBS.Autenticar(NovaConfiguracao());

            Assert.True(resumo.TokenDisponivel);
            Assert.Equal(HttpStatusCode.OK, resumo.HttpStatusCode);
            Assert.Null(resumo.CodigoOAuth);
            Assert.DoesNotContain(Token, TextoResumo(resumo));
            Assert.Equal(new[] { "CodigoOAuth", "HttpStatusCode", "TokenDisponivel" },
                resumo.GetType().GetProperties(BindingFlags.Instance | BindingFlags.Public | BindingFlags.NonPublic)
                    .Select(p => p.Name).OrderBy(n => n).ToArray());
            Assert.Single(transporte.Requisicoes);
        }

        [Fact]
        public void AutenticacaoEmCachePreservaResumoSemInventarStatusHttpOuExporToken()
        {
            var transporte = new AACBSTransporteControlado();
            transporte.Enfileirar(HttpStatusCode.OK, JsonToken);
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);
            var configuracao = NovaConfiguracao();

            var emitido = ExemploAACBS.Autenticar(configuracao);
            var reutilizado = ExemploAACBS.Autenticar(configuracao);

            Assert.True(emitido.TokenDisponivel);
            Assert.True(reutilizado.TokenDisponivel);
            Assert.Equal(HttpStatusCode.OK, emitido.HttpStatusCode);
            Assert.Equal((HttpStatusCode)0, reutilizado.HttpStatusCode);
            Assert.Null(reutilizado.CodigoOAuth);
            Assert.DoesNotContain(Token, TextoResumo(emitido) + TextoResumo(reutilizado));
            Assert.Equal(EndpointToken, Assert.Single(transporte.Requisicoes).Transporte.RequestUri);
        }

        [Theory]
        [InlineData((TipoConsultaAACBS)0)]
        [InlineData((TipoConsultaAACBS)7)]
        public void ExemploRecusaFamiliaInexistenteAntesDoTransporte(TipoConsultaAACBS familia)
        {
            var transporte = new AACBSTransporteControlado();
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);

            Assert.Throws<ArgumentException>(() =>
                ExemploAACBS.BaixarArquivo(familia, Cnpj, Tiquete, UrlAssinada, null, TipoAmbiente.Producao));

            Assert.Empty(transporte.Requisicoes);
        }

        [Theory]
        [InlineData(TipoConsultaAACBS.Pagamentos, HttpStatusCode.BadGateway, true)]
        [InlineData(TipoConsultaAACBS.Pagamentos, HttpStatusCode.BadGateway, false)]
        [InlineData(TipoConsultaAACBS.Recolhimentos, HttpStatusCode.BadGateway, true)]
        [InlineData(TipoConsultaAACBS.Recolhimentos, HttpStatusCode.BadGateway, false)]
        [InlineData(TipoConsultaAACBS.Pagamentos, HttpStatusCode.NotFound, true)]
        [InlineData(TipoConsultaAACBS.Recolhimentos, HttpStatusCode.NotFound, true)]
        [InlineData(TipoConsultaAACBS.Pagamentos, HttpStatusCode.TooManyRequests, false)]
        [InlineData(TipoConsultaAACBS.Recolhimentos, HttpStatusCode.TooManyRequests, false)]
        public void DiagnosticoPreservaHttpFiscalDeRespostaInvalidaSemRepetirAbertura(
            TipoConsultaAACBS familia, HttpStatusCode http, bool html)
        {
            var transporte = new AACBSTransporteControlado();
            transporte.Enfileirar(HttpStatusCode.OK, JsonToken);
            transporte.Enfileirar(http, html ? "<html>SENTINELA-CORPO-PRIVADO</html>" :
                "{\"SENTINELA-CORPO-PRIVADO\":", html ? "text/html" : "application/json");
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);
            var diagnostico = new DiagnosticoAACBS();

            var erro = Assert.Throws<FormatException>(() =>
                AbrirConsulta(familia, Cnpj, NovaConfiguracao(), diagnostico));

            Assert.Equal((int)http, diagnostico.HttpFiscalDownload);
            Assert.Null(diagnostico.HttpOAuth); // O HTTP 200 do token não pertence à falha fiscal.
            Assert.False(diagnostico.FalhaNaAutenticacao);
            Assert.Equal(EtapaExecucaoAACBS.ExecutarServico, diagnostico.Etapa);
            Assert.Contains("ServicoBase.Enviar", erro.StackTrace);
            Assert.Contains("ExemploAACBS", erro.StackTrace);
            var texto = diagnostico.FormatarFalha(erro, abertura: true);
            Assert.Contains(((int)http).ToString(CultureInfo.InvariantCulture), texto);
            Assert.DoesNotContain("200", texto);
            ConferirDiagnosticoSemDadosPrivados(texto);
            Assert.DoesNotContain("SENTINELA", erro.ToString());
            ConferirPostDarf(transporte, familia == TipoConsultaAACBS.Pagamentos ? "pagamentos" : "recolhimentos");
        }

        [Theory]
        [InlineData(TipoConsultaAACBS.Pagamentos)]
        [InlineData(TipoConsultaAACBS.Recolhimentos)]
        public void DiagnosticoSemRespostaFiscalNaoInventaHttpNemReenvia(TipoConsultaAACBS familia)
        {
            var transporte = new AACBSTransporteControlado();
            transporte.Enfileirar(HttpStatusCode.OK, JsonToken);
            transporte.EnfileirarFalha(new TimeoutException("SENTINELA-TIMEOUT-PRIVADO " + UrlAssinada));
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);
            var diagnostico = new DiagnosticoAACBS();

            var erro = Assert.Throws<TimeoutException>(() =>
                AbrirConsulta(familia, Cnpj, NovaConfiguracao(), diagnostico));

            Assert.Null(diagnostico.HttpFiscalDownload);
            Assert.Null(diagnostico.HttpOAuth);
            Assert.False(diagnostico.FalhaNaAutenticacao);
            Assert.Equal(EtapaExecucaoAACBS.ExecutarServico, diagnostico.Etapa);
            var texto = diagnostico.FormatarFalha(erro, abertura: true);
            Assert.DoesNotContain("200", texto);
            ConferirDiagnosticoSemDadosPrivados(texto);
            ConferirPostDarf(transporte, familia == TipoConsultaAACBS.Pagamentos ? "pagamentos" : "recolhimentos");
        }

        [Theory]
        [InlineData(TipoConsultaAACBS.Pagamentos)]
        [InlineData(TipoConsultaAACBS.Recolhimentos)]
        public void DiagnosticoOAuthComHtmlPreservaHttpSemAtribuirRespostaAoFiscal(TipoConsultaAACBS familia)
        {
            var transporte = new AACBSTransporteControlado();
            transporte.Enfileirar(HttpStatusCode.BadRequest, "<html>SENTINELA-OAUTH-PRIVADO</html>", "text/html");
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);
            var diagnostico = new DiagnosticoAACBS();

            var erro = Assert.Throws<FormatException>(() =>
                AbrirConsulta(familia, Cnpj, NovaConfiguracao(), diagnostico));

            Assert.Null(diagnostico.HttpFiscalDownload);
            Assert.Equal(400, diagnostico.HttpOAuth);
            Assert.True(diagnostico.FalhaNaAutenticacao);
            Assert.Equal(EtapaExecucaoAACBS.ExecutarServico, diagnostico.Etapa);
            var texto = diagnostico.FormatarFalha(erro, abertura: true);
            Assert.Contains("400", texto);
            ConferirDiagnosticoSemDadosPrivados(texto);
            Assert.Equal(EndpointToken, Assert.Single(transporte.Requisicoes).Transporte.RequestUri);
        }

        [Theory]
        [InlineData(TipoConsultaAACBS.Pagamentos)]
        [InlineData(TipoConsultaAACBS.Recolhimentos)]
        public void DiagnosticoPreservaExcecaoOAuthTipadaECodigoSemPostFiscal(TipoConsultaAACBS familia)
        {
            var transporte = new AACBSTransporteControlado();
            transporte.Enfileirar(HttpStatusCode.BadRequest,
                """{"error":"invalid_client","error_description":"SENTINELA-OAUTH-PRIVADO"}""");
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);
            var diagnostico = new DiagnosticoAACBS();

            var erro = Assert.Throws<ServicosAACBS.AACBSAutenticacaoException>(() =>
                AbrirConsulta(familia, Cnpj, NovaConfiguracao(), diagnostico));

            Assert.Equal("invalid_client", erro.CodigoOAuth);
            Assert.Equal(HttpStatusCode.BadRequest, erro.HttpStatusCode);
            Assert.Null(diagnostico.HttpFiscalDownload);
            Assert.Equal(400, diagnostico.HttpOAuth);
            Assert.True(diagnostico.FalhaNaAutenticacao);
            ConferirDiagnosticoSemDadosPrivados(diagnostico.FormatarFalha(erro, abertura: true));
            Assert.Equal(EndpointToken, Assert.Single(transporte.Requisicoes).Transporte.RequestUri);
        }

        [Fact]
        public void DiagnosticoAutenticacaoExplicitaMalformadaGuardaSomenteHttpOAuth()
        {
            var transporte = new AACBSTransporteControlado();
            transporte.Enfileirar(HttpStatusCode.BadRequest, "<html>SENTINELA-OAUTH-EXPLICITO</html>", "text/html");
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);
            var diagnostico = new DiagnosticoAACBS();

            var erro = Assert.Throws<FormatException>(() => ExemploAACBS.Autenticar(NovaConfiguracao(), diagnostico));

            Assert.Null(diagnostico.HttpFiscalDownload);
            Assert.Equal(400, diagnostico.HttpOAuth);
            Assert.True(diagnostico.FalhaNaAutenticacao);
            ConferirDiagnosticoSemDadosPrivados(diagnostico.FormatarFalha(erro, abertura: false));
            Assert.Equal(EndpointToken, Assert.Single(transporte.Requisicoes).Transporte.RequestUri);
        }

        [Theory]
        [InlineData(false)]
        [InlineData(true)]
        public void DiagnosticoReutilizadoLimpaHttpEFalhaAnteriorAntesDeValidarEntrada(bool oauth)
        {
            var transporte = new AACBSTransporteControlado();
            if (!oauth) transporte.Enfileirar(HttpStatusCode.OK, JsonToken);
            transporte.Enfileirar(oauth ? HttpStatusCode.BadRequest : HttpStatusCode.BadGateway,
                "<html>SENTINELA-RESPOSTA-ANTERIOR</html>", "text/html");
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);
            var diagnostico = new DiagnosticoAACBS();
            Assert.Throws<FormatException>(() =>
                ExemploAACBS.ConsultarPagamentos(Cnpj, NovaConfiguracao(), diagnostico));
            Assert.Equal(oauth ? null : (int?)502, diagnostico.HttpFiscalDownload);
            Assert.Equal(oauth ? (int?)400 : null, diagnostico.HttpOAuth);
            var chamadas = transporte.Requisicoes.Count;

            var erro = Assert.Throws<ArgumentException>(() => ExemploAACBS.BaixarArquivo(
                (TipoConsultaAACBS)0, Cnpj, Tiquete, UrlAssinada, null, TipoAmbiente.Producao, diagnostico));

            Assert.Null(diagnostico.HttpFiscalDownload);
            Assert.Null(diagnostico.HttpOAuth);
            Assert.False(diagnostico.FalhaNaAutenticacao);
            Assert.Equal(EtapaExecucaoAACBS.Preparar, diagnostico.Etapa);
            ConferirDiagnosticoSemDadosPrivados(diagnostico.FormatarFalha(erro, abertura: false));
            Assert.Equal(chamadas, transporte.Requisicoes.Count);
        }

        [Theory]
        [InlineData(false)]
        [InlineData(true)]
        public void ExecutorDoExemploRelancaMesmaExcecaoSemAlterarDadosOuPilha(bool falhaNaLeitura)
        {
            var transporte = new AACBSTransporteControlado();
            if (falhaNaLeitura)
            {
                transporte.Enfileirar(HttpStatusCode.OK, JsonToken);
                transporte.Enfileirar(HttpStatusCode.Created, JsonAbertura);
            }
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);
            var configuracao = NovaConfiguracao();
            var diagnostico = new DiagnosticoAACBS();
            var original = new FormatException("SENTINELA-EXCECAO-ORIGINAL",
                new InvalidOperationException("SENTINELA-INNER-PRIVADA"));
            original.Data["SENTINELA-CHAVE-ORIGINAL"] = "SENTINELA-VALOR-ORIGINAL";
            Func<ServicosAACBS.ConsultarPagamentos> criar = () => falhaNaLeitura
                ? new ServicosAACBS.ConsultarPagamentos(new XmlAACBS.ConsultarPagamentos { Cnpj = Cnpj }, configuracao)
                : throw original;
            Func<ServicosAACBS.ConsultarPagamentos, object> ler = _ => throw original;
            var metodo = typeof(ExemploAACBS).GetMethod("ExecutarComDiagnostico", BindingFlags.Static | BindingFlags.NonPublic);
            Assert.NotNull(metodo);

            var invocacao = Assert.Throws<TargetInvocationException>(() => metodo.MakeGenericMethod(
                typeof(ServicosAACBS.ConsultarPagamentos), typeof(object)).Invoke(null,
                new object[] { configuracao, criar, ler, diagnostico, false }));

            Assert.Same(original, invocacao.InnerException);
            Assert.Single(original.Data);
            Assert.Equal("SENTINELA-VALOR-ORIGINAL", original.Data["SENTINELA-CHAVE-ORIGINAL"]);
            Assert.Contains(nameof(ExecutorDoExemploRelancaMesmaExcecaoSemAlterarDadosOuPilha), original.StackTrace);
            Assert.Contains("ExecutarComDiagnostico", original.StackTrace);
            Assert.Equal(falhaNaLeitura ? EtapaExecucaoAACBS.LerRetorno : EtapaExecucaoAACBS.CriarServico, diagnostico.Etapa);
            Assert.Equal(falhaNaLeitura ? (int?)201 : null, diagnostico.HttpFiscalDownload);
            Assert.Null(diagnostico.HttpOAuth);
            ConferirDiagnosticoSemDadosPrivados(diagnostico.FormatarFalha(original, abertura: true));
            Assert.Equal(falhaNaLeitura ? 2 : 0, transporte.Requisicoes.Count);
        }

        [Fact]
        public void FormatadorIgnoraMensagensDadosExcecaoInternaENomeDeTipoArbitrario()
        {
            var diagnostico = new DiagnosticoAACBS();
            diagnostico.RegistrarHttp(502, false);
            var primeira = new FormatException("SENTINELA-MENSAGEM " + Token + " " + UrlAssinada,
                new HttpRequestException("SENTINELA-INTERNA " + UrlAssinada));
            primeira.Data["SENTINELA-CHAVE"] = "SENTINELA-VALOR";
            var segunda = new FormatException("SENTINELA-OUTRA-MENSAGEM");

            var texto = diagnostico.FormatarFalha(primeira, abertura: true);

            Assert.Equal(diagnostico.FormatarFalha(segunda, abertura: true), texto);
            Assert.Contains("502", texto);
            ConferirDiagnosticoSemDadosPrivados(texto);
            ConferirDiagnosticoSemDadosPrivados(diagnostico.FormatarFalha(
                new SENTINELA_TipoArbitrarioException(), abertura: false));
        }

        [Theory]
        [InlineData(-1)]
        [InlineData(0)]
        [InlineData(99)]
        [InlineData(600)]
        [InlineData(int.MaxValue)]
        public void DiagnosticoNaoApresentaNumeroForaDaFaixaComoRespostaHttp(int http)
        {
            var diagnostico = new DiagnosticoAACBS();

            diagnostico.RegistrarHttp(http, false);
            diagnostico.RegistrarHttp(http, true);

            Assert.Null(diagnostico.HttpFiscalDownload);
            Assert.Null(diagnostico.HttpOAuth);
        }

        private static void ConferirDiagnosticoSemDadosPrivados(string texto)
        {
            Assert.DoesNotContain("SENTINELA", texto);
            Assert.DoesNotContain(Token, texto);
            Assert.DoesNotContain(UrlAssinada, texto);
            Assert.DoesNotContain("SEGREDO-SINTETICO", texto);
        }

        private sealed class SENTINELA_TipoArbitrarioException : Exception
        {
            public override string Message => throw new InvalidOperationException("O diagnóstico não deve ler Message.");

            public override string ToString() => throw new InvalidOperationException("O diagnóstico não deve chamar ToString.");
        }

        private static Configuracao NovaConfiguracao(TipoAmbiente ambiente = TipoAmbiente.Producao) =>
            ExemploAACBS.CriarConfiguracao("CLIENTE-EXEMPLO-" + Guid.NewGuid().ToString("N"), "SEGREDO-SINTETICO", ambiente);

        private static AACBSTransporteControlado TransporteComAberturaDarf()
        {
            var transporte = new AACBSTransporteControlado();
            transporte.Enfileirar(HttpStatusCode.OK, JsonToken);
            transporte.Enfileirar(HttpStatusCode.Created, JsonSerializer.Serialize(new
            {
                tiqueteSolicitacao = TiqueteArquivo,
                tEASegundos = -1
            }));
            return transporte;
        }

        private static AACBSTransporteControlado.Requisicao ConferirPostDarf(AACBSTransporteControlado transporte, string rota)
        {
            Assert.Equal(2, transporte.Requisicoes.Count);
            Assert.Equal(EndpointToken, transporte.Requisicoes[0].Transporte.RequestUri);
            var post = transporte.Requisicoes[1];
            Assert.Equal("POST", post.Transporte.Method);
            Assert.Equal(BaseNegocio + "/" + rota + "/" + Cnpj, post.Transporte.RequestUri);
            Assert.Equal("Bearer " + Token, post.Headers["Authorization"]);
            Assert.Equal("application/json", post.TipoMidia);
            return post;
        }

        private static void ConferirDadosInvalidos(IEnumerable<XmlAACBS.DadoInvalidoAACBS> dados) =>
            Assert.Collection(dados,
                primeiro =>
                {
                    Assert.Equal("campo[0]", primeiro.Campo);
                    Assert.Equal(" 0001 ", primeiro.Valor);
                    Assert.Equal(TipoValorDadoInvalidoAACBS.Texto, primeiro.Tipo);
                },
                segundo =>
                {
                    Assert.Equal("valorDarfParcial", segundo.Campo);
                    Assert.Equal("-0.00e+02", segundo.Valor);
                    Assert.Equal(TipoValorDadoInvalidoAACBS.Numero, segundo.Tipo);
                });

        private static string TextoResumo(object resumo) => JsonSerializer.Serialize(
            resumo.GetType().GetProperties(BindingFlags.Instance | BindingFlags.Public | BindingFlags.NonPublic)
                .ToDictionary(p => p.Name, p => p.GetValue(resumo))) + resumo;
    }
}
