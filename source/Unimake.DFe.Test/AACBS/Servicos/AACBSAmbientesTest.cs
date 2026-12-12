using System;
using System.Net;
using System.Reflection;
using System.Text.Json;
using Unimake.Business.DFe.ConsumirServico.Transport;
using Unimake.Business.DFe.Servicos;
using Unimake.DFe.Test.AACBS.Validacao;
using Xunit;
using ServicosAACBS = Unimake.Business.DFe.Servicos.AACBS;
using XmlAACBS = Unimake.Business.DFe.Xml.AACBS;
using static Unimake.DFe.Test.AACBS.Servicos.AACBSFluxoDebitosTest;

namespace Unimake.DFe.Test.AACBS.Servicos
{
    [Collection(AACBSExecucaoCollection.Nome)]
    [Trait("DFe", "AACBS")]
    public class AACBSAmbientesTest
    {
        private const string BaseHomologacao = "https://api.receitafederal.gov.br/prr-apuracao-cbs/v2";
        private const string TokenHomologacao = "SENTINELA-TOKEN-PRR";
        private const string JsonTokenHomologacao =
            """{"access_token":"SENTINELA-TOKEN-PRR","token_type":"Bearer","expires_in":3600}""";

        public static TheoryData<TipoAmbiente, string, string, string> Rotas
        {
            get
            {
                var dados = new TheoryData<TipoAmbiente, string, string, string>();
                foreach (var ambiente in new[] { TipoAmbiente.Producao, TipoAmbiente.Homologacao })
                {
                    dados.Add(ambiente, "ConsultarDebitos", "debitos/" + Cnpj, "POST");
                    dados.Add(ambiente, "ConsultarCreditos", "creditos/" + Cnpj, "POST");
                    dados.Add(ambiente, "ConsultarPagamentos", "pagamentos/" + Cnpj, "POST");
                    dados.Add(ambiente, "ConsultarRecolhimentos", "recolhimentos/" + Cnpj, "POST");
                    dados.Add(ambiente, "GerarDarfAdquirente", "rad/" + Cnpj, "POST");
                    dados.Add(ambiente, "GerarDarfContribuinte", "pcont/" + Cnpj, "POST");
                    dados.Add(ambiente, "ConsultarSituacaoSolicitacao", "situacao/" + SegmentoTiquete, "GET");
                    dados.Add(ambiente, "ConsultarLinkDownload", "download/" + SegmentoTiquete, "GET");
                }

                return dados;
            }
        }

        [Fact]
        public void NumerosPublicosDeAmbientePermanecemCompativeis()
        {
            Assert.Equal(1, (int)TipoAmbiente.Producao);
            Assert.Equal(2, (int)TipoAmbiente.Homologacao);
        }

        [Theory]
        [MemberData(nameof(Rotas))]
        public void CadaOperacaoSelecionaRotaEMetodoDoAmbienteSemFallback(
            TipoAmbiente ambiente, string operacao, string rota, string metodo)
        {
            var configuracao = CriarConfiguracao(ambiente);
            var transporte = new AACBSTransporteControlado();
            transporte.Enfileirar(HttpStatusCode.OK, JsonToken);
            transporte.Enfileirar(metodo == "POST" ? HttpStatusCode.Created : HttpStatusCode.OK,
                RespostaDaOperacao(operacao));
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);
            using var servico = CriarServico(operacao, configuracao);

            Assert.Empty(transporte.Requisicoes);

            servico.Executar();

            ValidarRetorno(servico, "ret" + operacao);
            Assert.Collection(transporte.Requisicoes,
                ConferirToken,
                requisicao =>
                {
                    Assert.Equal(metodo, requisicao.Transporte.Method);
                    Assert.Equal(BaseDoAmbiente(ambiente) + "/" + rota, requisicao.Transporte.RequestUri);
                    Assert.Equal("Bearer " + Token, requisicao.Headers["Authorization"]);
                    Assert.Equal("application/json", requisicao.Headers["Accept"]);
                    Assert.False(requisicao.Transporte.UseCertificate);
                    Assert.False(requisicao.Transporte.UseDefaultCredentials);
                    Assert.False(requisicao.Transporte.AllowAutoRedirect);
                    if (metodo == "GET")
                    {
                        Assert.Null(requisicao.Corpo);
                        Assert.Null(requisicao.TipoMidia);
                    }
                    else
                    {
                        Assert.Equal("application/json", requisicao.TipoMidia);
                        using var corpo = JsonDocument.Parse(requisicao.Corpo);
                        Assert.Equal(JsonValueKind.Object, corpo.RootElement.ValueKind);
                    }
                });
        }

        [Theory]
        [InlineData(TipoAmbiente.Producao)]
        [InlineData(TipoAmbiente.Homologacao)]
        public void AutenticarUsaEndpointTokenExplicitoNosDoisAmbientes(TipoAmbiente ambiente)
        {
            var transporte = new AACBSTransporteControlado();
            transporte.Enfileirar(HttpStatusCode.OK, JsonToken);
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);
            using var autenticar = new ServicosAACBS.Autenticar(new XmlAACBS.Autenticar(), CriarConfiguracao(ambiente));

            autenticar.Executar();

            Assert.Equal(Token, autenticar.Result.AccessToken);
            ValidarRetorno(autenticar, "retAutenticar");
            ConferirToken(Assert.Single(transporte.Requisicoes));
        }

        [Theory]
        [InlineData(TipoAmbiente.Producao)]
        [InlineData(TipoAmbiente.Homologacao)]
        public void DownloadDiretoPreservaUrlAssinadaESegregaCredenciaisNosDoisAmbientes(TipoAmbiente ambiente)
        {
            var configuracao = CriarConfiguracao(ambiente);
            configuracao.AACBSToken = Token;
            var transporte = new AACBSTransporteControlado();
            transporte.Enfileirar(HttpStatusCode.OK, JsonArquivo);
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);
            using var baixar = new ServicosAACBS.BaixarArquivoRetorno(CriarPedidoDownload(), configuracao);

            baixar.Executar();

            Assert.Equal(Tiquete, baixar.Result.ArquivoDebitos.TiqueteSolicitacao);
            ValidarRetorno(baixar, "retBaixarArquivoRetorno");
            ConferirStorage(Assert.Single(transporte.Requisicoes));
        }

        [Theory]
        [InlineData("00000001")]
        [InlineData("00000001000002")]
        public void CicloHomologacaoMantemTiqueteXmlUmENiDeOitoOuQuatorzeDigitos(string ni)
        {
            var transporte = new AACBSTransporteControlado();
            transporte.Enfileirar(HttpStatusCode.OK, JsonTokenHomologacao);
            transporte.Enfileirar(HttpStatusCode.Created, JsonAbertura);
            transporte.Enfileirar(HttpStatusCode.OK, """{"situacao":"EM_PROCESSAMENTO"}""");
            transporte.Enfileirar(HttpStatusCode.OK, """{"situacao":"CONCLUIDA"}""");
            transporte.Enfileirar(HttpStatusCode.OK, JsonLink());
            transporte.Enfileirar(HttpStatusCode.OK,
                JsonArquivo.Replace("\"ni\": \"00000001\"", "\"ni\": \"" + ni + "\"", StringComparison.Ordinal));
            var configuracao = CriarConfiguracao(TipoAmbiente.Homologacao);
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);
            using var abertura = new ServicosAACBS.ConsultarDebitos(new XmlAACBS.ConsultarDebitos { Cnpj = Cnpj }, configuracao);

            abertura.Executar();

            Assert.Equal(Tiquete, abertura.Result.TiqueteSolicitacao);
            Assert.Equal(2, transporte.Requisicoes.Count);
            ValidarRetorno(abertura, "retConsultarDebitos");
            using var situacao = new ServicosAACBS.ConsultarSituacaoSolicitacao(
                new XmlAACBS.ConsultarSituacaoSolicitacao { TiqueteSolicitacao = abertura.Result.TiqueteSolicitacao }, configuracao);
            situacao.Executar();
            Assert.Equal(SituacaoSolicitacaoAACBS.EmProcessamento, situacao.Result.Situacao);
            Assert.Equal(3, transporte.Requisicoes.Count);
            situacao.Executar();
            Assert.Equal(SituacaoSolicitacaoAACBS.Concluida, situacao.Result.Situacao);
            Assert.Equal(4, transporte.Requisicoes.Count);
            ValidarRetorno(situacao, "retConsultarSituacaoSolicitacao");

            using var link = new ServicosAACBS.ConsultarLinkDownload(
                new XmlAACBS.ConsultarLinkDownload { TiqueteSolicitacao = abertura.Result.TiqueteSolicitacao }, configuracao);
            link.Executar();
            Assert.Equal(UrlAssinada, link.Result.UrlAssinada);
            Assert.Equal(5, transporte.Requisicoes.Count);
            ValidarRetorno(link, "retConsultarLinkDownload");
            var pedido = CriarPedidoDownload();
            pedido.TiqueteSolicitacao = abertura.Result.TiqueteSolicitacao;
            pedido.UrlAssinada = link.Result.UrlAssinada;
            pedido.UrlAssinadaExpiraEmField = link.Result.UrlAssinadaExpiraEmField;
            using var baixar = new ServicosAACBS.BaixarArquivoRetorno(pedido, configuracao);
            baixar.Executar();

            Assert.Equal(ni, baixar.Result.ArquivoDebitos.Ni);
            Assert.Equal("00000001000001", baixar.Result.ArquivoDebitos.NiConsumidor);
            Assert.Equal(Tiquete, baixar.Result.ArquivoDebitos.TiqueteSolicitacao);
            ValidarRetorno(baixar, "retBaixarArquivoRetorno");
            Assert.Collection(transporte.Requisicoes,
                ConferirToken,
                requisicao => ConferirNegocioHomologacao(requisicao, "POST", "debitos/" + Cnpj),
                requisicao => ConferirNegocioHomologacao(requisicao, "GET", "situacao/" + SegmentoTiquete),
                requisicao => ConferirNegocioHomologacao(requisicao, "GET", "situacao/" + SegmentoTiquete),
                requisicao => ConferirNegocioHomologacao(requisicao, "GET", "download/" + SegmentoTiquete),
                ConferirStorage);
        }

        [Theory]
        [InlineData(TipoAmbiente.Producao, TipoAmbiente.Homologacao, "Autenticar")]
        [InlineData(TipoAmbiente.Homologacao, TipoAmbiente.Producao, "Autenticar")]
        [InlineData(TipoAmbiente.Producao, TipoAmbiente.Homologacao, "ConsultarDebitos")]
        [InlineData(TipoAmbiente.Homologacao, TipoAmbiente.Producao, "ConsultarDebitos")]
        [InlineData(TipoAmbiente.Producao, TipoAmbiente.Homologacao, "BaixarArquivoRetorno")]
        [InlineData(TipoAmbiente.Homologacao, TipoAmbiente.Producao, "BaixarArquivoRetorno")]
        public void AlteracaoDeAmbienteDepoisDoConstrutorImpedeAutenticacaoNegocioEDownload(
            TipoAmbiente original, TipoAmbiente alterado, string operacao)
        {
            var configuracao = CriarConfiguracao(original);
            var transporte = new AACBSTransporteControlado();
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);
            using var servico = CriarServico(operacao, configuracao);
            configuracao.TipoAmbiente = alterado;

            Assert.Throws<InvalidOperationException>(servico.Executar);

            Assert.Empty(transporte.Requisicoes);
            Assert.Null(servico.RetornoWSXML);
            Assert.Equal((HttpStatusCode)0, servico.HttpStatusCode);
        }

        [Theory]
        [InlineData(TipoAmbiente.Producao, TipoAmbiente.Homologacao)]
        [InlineData(TipoAmbiente.Homologacao, TipoAmbiente.Producao)]
        public void ConfiguracaoReutilizadaEmOutroAmbienteExigeReinicializarInstanciaAnterior(
            TipoAmbiente original, TipoAmbiente alterado)
        {
            var configuracao = CriarConfiguracao(original);
            configuracao.AACBSToken = Token;
            var transporte = new AACBSTransporteControlado();
            transporte.Enfileirar(HttpStatusCode.Created, JsonAbertura);
            transporte.Enfileirar(HttpStatusCode.Created, JsonAbertura);
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);
            using var anterior = new ServicosAACBS.ConsultarDebitos(new XmlAACBS.ConsultarDebitos { Cnpj = Cnpj }, configuracao);
            configuracao.TipoAmbiente = alterado;
            using var atual = new ServicosAACBS.ConsultarDebitos(new XmlAACBS.ConsultarDebitos { Cnpj = Cnpj }, configuracao);

            Assert.Throws<InvalidOperationException>(anterior.Executar);
            Assert.Empty(transporte.Requisicoes);
            Assert.Null(anterior.RetornoWSXML);
            Assert.Equal("SEM_RETORNO", anterior.Result.ErroLocal.Codigo);

            atual.Executar();
            Assert.Equal(BaseDoAmbiente(alterado) + "/debitos/" + Cnpj,
                Assert.Single(transporte.Requisicoes).Transporte.RequestUri);

            anterior.InicializarServico(new XmlAACBS.ConsultarDebitos { Cnpj = Cnpj }, configuracao);
            anterior.Executar();
            Assert.Equal(2, transporte.Requisicoes.Count);
            Assert.All(transporte.Requisicoes, requisicao =>
                Assert.Equal(BaseDoAmbiente(alterado) + "/debitos/" + Cnpj, requisicao.Transporte.RequestUri));
        }

        [Theory]
        [InlineData(TipoAmbiente.Producao, TipoAmbiente.Homologacao)]
        [InlineData(TipoAmbiente.Homologacao, TipoAmbiente.Producao)]
        public void AlteracaoDuranteRespostaDoTokenImpedeTransporteFiscalOuFallback(
            TipoAmbiente original, TipoAmbiente alterado)
        {
            var configuracao = CriarConfiguracao(original);
            var transporte = new AACBSTransporteControlado();
            transporte.Enfileirar(HttpStatusCode.OK, JsonToken, antesDeResponder: () => configuracao.TipoAmbiente = alterado);
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);
            using var abertura = new ServicosAACBS.ConsultarDebitos(new XmlAACBS.ConsultarDebitos { Cnpj = Cnpj }, configuracao);

            Assert.Throws<InvalidOperationException>(abertura.Executar);

            ConferirToken(Assert.Single(transporte.Requisicoes));
            Assert.Equal((HttpStatusCode)0, abertura.HttpStatusCode);
            Assert.Null(abertura.RetornoWSXML);
            Assert.Equal("SEM_RETORNO", abertura.Result.ErroLocal.Codigo);
            Assert.Throws<InvalidOperationException>(abertura.Executar);
            Assert.Single(transporte.Requisicoes);
        }

        [Theory]
        [InlineData(0, "Autenticar")]
        [InlineData(3, "Autenticar")]
        [InlineData(0, "ConsultarDebitos")]
        [InlineData(3, "ConsultarDebitos")]
        [InlineData(0, "BaixarArquivoRetorno")]
        [InlineData(3, "BaixarArquivoRetorno")]
        public void AmbienteForaDoEnumFalhaLocalmenteSemIO(int ambiente, string operacao)
        {
            var transporte = new AACBSTransporteControlado();
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);

            Assert.Throws<InvalidOperationException>(() =>
            {
                using var servico = CriarServico(operacao, CriarConfiguracao((TipoAmbiente)ambiente));
                servico.Executar();
            });

            Assert.Empty(transporte.Requisicoes);
        }

        [Theory]
        [InlineData(false, null)]
        [InlineData(false, " ")]
        [InlineData(true, null)]
        [InlineData(true, " ")]
        public void EndpointHomologacaoAusenteFalhaLocalmenteSemUsarProducao(bool login, string homologacao)
        {
            var configuracao = CriarConfiguracao(TipoAmbiente.Homologacao);
            configuracao.RequestURIProducao = BaseNegocio + "/debitos/{cnpj}";
            configuracao.RequestURIHomologacao = homologacao;
            configuracao.RequestURILoginProducao = EndpointToken;
            configuracao.RequestURILoginHomologacao = homologacao;
            var transporte = new AACBSTransporteControlado();
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);
            var selecionar = typeof(ServicosAACBS.ServicoBase).GetMethod("SelecionarEndereco",
                BindingFlags.NonPublic | BindingFlags.Static);
            Assert.NotNull(selecionar);

            var falha = Assert.Throws<TargetInvocationException>(() => selecionar.Invoke(null, new object[]
            {
                configuracao.TipoAmbiente,
                login ? configuracao.RequestURILoginProducao : configuracao.RequestURIProducao,
                login ? configuracao.RequestURILoginHomologacao : configuracao.RequestURIHomologacao
            }));

            Assert.IsType<InvalidOperationException>(falha.InnerException);
            Assert.Empty(transporte.Requisicoes);
        }

        [Fact]
        public void CacheSeparaRevisoesPorAmbienteEPartilhaCotaDoEmissorECliente()
        {
            var producao = CriarConfiguracao(TipoAmbiente.Producao);
            var homologacao = CriarConfiguracao(TipoAmbiente.Homologacao);
            homologacao.ClientID = producao.ClientID;
            homologacao.ClientSecret = producao.ClientSecret;
            var transporte = new AACBSTransporteControlado();
            transporte.Enfileirar(HttpStatusCode.OK, JsonToken);
            transporte.Enfileirar(HttpStatusCode.OK, JsonTokenHomologacao);
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);
            using var autenticarProducao = new ServicosAACBS.Autenticar(new XmlAACBS.Autenticar(), producao);
            using var autenticarHomologacao = new ServicosAACBS.Autenticar(new XmlAACBS.Autenticar(), homologacao);

            autenticarProducao.Executar();
            autenticarHomologacao.Executar();
            Assert.Equal(Token, autenticarProducao.Result.AccessToken);
            Assert.Equal(TokenHomologacao, autenticarHomologacao.Result.AccessToken);
            Assert.Equal(2, transporte.Requisicoes.Count);

            autenticarProducao.Executar();
            autenticarHomologacao.Executar();
            Assert.Equal(Token, autenticarProducao.Result.AccessToken);
            Assert.Equal(TokenHomologacao, autenticarHomologacao.Result.AccessToken);
            Assert.Equal(2, transporte.Requisicoes.Count);
            Assert.Equal((HttpStatusCode)0, autenticarProducao.HttpStatusCode);
            Assert.Equal((HttpStatusCode)0, autenticarHomologacao.HttpStatusCode);

            homologacao.ClientSecret = "REVISAO-SINTETICA-PRR";
            var limite = Assert.Throws<InvalidOperationException>(autenticarHomologacao.Executar);
            Assert.Contains("limite local de duas tentativas", limite.Message);
            Assert.Equal("SEM_RETORNO", autenticarHomologacao.Result.ErroLocal.Codigo);
            Assert.Equal(2, transporte.Requisicoes.Count);
            Assert.All(transporte.Requisicoes, ConferirToken);
        }

        private static Configuracao CriarConfiguracao(TipoAmbiente ambiente)
        {
            var configuracao = AACBSFluxoDebitosTest.CriarConfiguracao();
            configuracao.TipoAmbiente = ambiente;
            return configuracao;
        }

        private static string BaseDoAmbiente(TipoAmbiente ambiente) =>
            ambiente == TipoAmbiente.Producao ? BaseNegocio : BaseHomologacao;

        private static ServicosAACBS.ServicoBase CriarServico(string operacao, Configuracao configuracao)
        {
            var raiz = char.ToLowerInvariant(operacao[0]) + operacao[1..];
            var xml = AACBSFixture.Carregar(raiz);
            var tiquete = xml.DocumentElement["tiqueteSolicitacao", AACBSFixture.Namespace];
            if (tiquete != null) tiquete.InnerText = Tiquete;
            return operacao switch
            {
                "Autenticar" => new ServicosAACBS.Autenticar(xml.OuterXml, configuracao),
                "ConsultarDebitos" => new ServicosAACBS.ConsultarDebitos(xml.OuterXml, configuracao),
                "ConsultarCreditos" => new ServicosAACBS.ConsultarCreditos(xml.OuterXml, configuracao),
                "ConsultarPagamentos" => new ServicosAACBS.ConsultarPagamentos(xml.OuterXml, configuracao),
                "ConsultarRecolhimentos" => new ServicosAACBS.ConsultarRecolhimentos(xml.OuterXml, configuracao),
                "GerarDarfAdquirente" => new ServicosAACBS.GerarDarfAdquirente(xml.OuterXml, configuracao),
                "GerarDarfContribuinte" => new ServicosAACBS.GerarDarfContribuinte(xml.OuterXml, configuracao),
                "ConsultarSituacaoSolicitacao" => new ServicosAACBS.ConsultarSituacaoSolicitacao(xml.OuterXml, configuracao),
                "ConsultarLinkDownload" => new ServicosAACBS.ConsultarLinkDownload(xml.OuterXml, configuracao),
                "BaixarArquivoRetorno" => new ServicosAACBS.BaixarArquivoRetorno(xml.OuterXml, configuracao),
                _ => throw new ArgumentOutOfRangeException(nameof(operacao))
            };
        }

        private static string RespostaDaOperacao(string operacao) => operacao switch
        {
            "ConsultarSituacaoSolicitacao" => """{"situacao":"CONCLUIDA"}""",
            "ConsultarLinkDownload" => JsonLink(),
            _ => JsonAbertura
        };

        private static string JsonLink() => JsonSerializer.Serialize(new
        {
            urlAssinada = UrlAssinada,
            urlAssinadaExpiraEm = UrlExpiraEm
        });

        private static void ConferirToken(AACBSTransporteControlado.Requisicao requisicao)
        {
            Assert.Equal("POST", requisicao.Transporte.Method);
            Assert.Equal(EndpointToken, requisicao.Transporte.RequestUri);
            Assert.StartsWith("Basic ", requisicao.Headers["Authorization"]);
            Assert.Equal("grant_type=client_credentials", requisicao.Corpo);
            Assert.Equal("application/x-www-form-urlencoded", requisicao.TipoMidia);
        }

        private static void ConferirNegocioHomologacao(AACBSTransporteControlado.Requisicao requisicao,
            string metodo, string rota)
        {
            Assert.Equal(metodo, requisicao.Transporte.Method);
            Assert.Equal(BaseHomologacao + "/" + rota, requisicao.Transporte.RequestUri);
            Assert.Equal("Bearer " + TokenHomologacao, requisicao.Headers["Authorization"]);
        }

        private static void ConferirStorage(AACBSTransporteControlado.Requisicao requisicao)
        {
            Assert.Equal("GET", requisicao.Transporte.Method);
            Assert.Equal(UrlAssinada, requisicao.Transporte.RequestUri);
            Assert.Empty(requisicao.Headers);
            Assert.Null(requisicao.Corpo);
            Assert.Null(requisicao.TipoMidia);
            Assert.Null(requisicao.Transporte.Certificate);
            Assert.Null(requisicao.Transporte.Cookies);
            Assert.False(requisicao.Transporte.UseCertificate);
            Assert.False(requisicao.Transporte.UseDefaultCredentials);
            Assert.False(requisicao.Transporte.AllowAutoRedirect);
            Assert.False(requisicao.Transporte.UseCookies);
        }
    }
}
