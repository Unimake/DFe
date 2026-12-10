using System;
using System.IO;
using System.Net;
using System.Net.Http;
using System.Net.Sockets;
using System.Text;
using System.Threading;
using System.Threading.Tasks;
using Unimake.Business.DFe.ConsumirServico.Contracts;
using Unimake.Business.DFe.ConsumirServico.Transport;
using Unimake.Business.DFe.Lookup;
using Unimake.Business.DFe.Servicos;
using Xunit;

namespace Unimake.DFe.Test.Utility.Rede
{
    [CollectionDefinition("Configuracao HTTP global", DisableParallelization = true)]
    public class ConfiguracaoHttpGlobalCollection
    {
    }

    [Collection("Configuracao HTTP global")]
    [Trait("Utility", "Rede")]
    public class ConsultaCnpjReceitaWSTest
    {
        private const string CnpjUnimake = "06117473000150";

        [Fact]
        public void ConsultaCnpjDaUnimakeComMascaraEMapeiaDadosFederais()
        {
            var transporte = new TransporteSimulado(HttpStatusCode.OK, """
                {
                    "status": "OK",
                    "cnpj": "06.117.473/0001-50",
                    "nome": "UNIMAKE SOLUCOES CORPORATIVAS LTDA",
                    "fantasia": "UNIMAKE",
                    "situacao": "ATIVA",
                    "atividade_principal": [{"code": "62.01-5-01"}],
                    "atividades_secundarias": [{"code": "62.09-1-00"}],
                    "logradouro": "RUA EXEMPLO",
                    "numero": "10",
                    "complemento": "",
                    "bairro": "CENTRO",
                    "municipio": "PARANAVAI",
                    "uf": "PR",
                    "cep": "87.701-000",
                    "ultima_atualizacao": "2026-10-15T15:08:21.000Z"
                }
                """);
            var consulta = new ConsultaCnpjReceitaWS(transporte);

            var resultado = consulta.Consultar(" 06.117.473/0001-50 ");

            Assert.Equal("GET", transporte.Requisicao.Method);
            Assert.Equal("https://receitaws.com.br/v1/cnpj/" + CnpjUnimake, transporte.Requisicao.RequestUri);
            Assert.Equal("application/json", transporte.Requisicao.Headers["Accept"]);
            Assert.False(transporte.Requisicao.UseProxy);
            Assert.Null(transporte.Requisicao.Proxy);
            Assert.True(transporte.Requisicao.DisableAutomaticClientCertificateSelection);
            Assert.False(transporte.Requisicao.UseCertificate);
            Assert.Equal(60000, transporte.Requisicao.Timeout);
            Assert.Equal(CnpjUnimake, resultado.Cnpj);
            Assert.Equal("UNIMAKE SOLUCOES CORPORATIVAS LTDA", resultado.RazaoSocial);
            Assert.Equal("UNIMAKE", resultado.NomeFantasia);
            Assert.Equal("ATIVA", resultado.SituacaoCadastralFederal);
            Assert.Equal("6201501", resultado.CnaePrincipal);
            Assert.Equal("RUA EXEMPLO", resultado.Endereco.Logradouro);
            Assert.Equal("10", resultado.Endereco.Numero);
            Assert.Null(resultado.Endereco.Complemento);
            Assert.Equal("CENTRO", resultado.Endereco.Bairro);
            Assert.Equal("PARANAVAI", resultado.Endereco.Municipio);
            Assert.Equal("PR", resultado.Endereco.Uf);
            Assert.Equal("87701000", resultado.Endereco.Cep);
            Assert.Equal(new DateTimeOffset(2026, 10, 15, 15, 8, 21, TimeSpan.Zero), resultado.UltimaAtualizacao);
        }

        [Fact]
        public void AceitaCnpjAlfanumericoEDeixaDadosAusentesNulos()
        {
            var transporte = new TransporteSimulado(HttpStatusCode.OK,
                """{"status":"OK","cnpj":"12.ABC.345/01DE-35","atividade_principal":[]}""");
            var consulta = new ConsultaCnpjReceitaWS(transporte);

            var resultado = consulta.Consultar("12.abc.345/01de-35");

            Assert.EndsWith("/12ABC34501DE35", transporte.Requisicao.RequestUri);
            Assert.Equal("12ABC34501DE35", resultado.Cnpj);
            Assert.Null(resultado.Endereco);
            Assert.Null(resultado.CnaePrincipal);
            Assert.Null(resultado.SituacaoCadastralFederal);
            Assert.Null(resultado.UltimaAtualizacao);
        }

        [Theory]
        [InlineData(null)]
        [InlineData("123")]
        [InlineData("061174730001AB")]
        [InlineData("06117473000150?x")]
        public void RejeitaFormatoInvalidoAntesDeConsultar(string cnpj)
        {
            var transporte = new TransporteSimulado(HttpStatusCode.OK, "{}");
            var consulta = new ConsultaCnpjReceitaWS(transporte);

            Assert.Throws<ArgumentException>(() => consulta.Consultar(cnpj));
            Assert.Null(transporte.Requisicao);
        }

        [Theory]
        [InlineData(HttpStatusCode.OK, """{"status":"ERROR","message":"CNPJ rejeitado"}""", "ERROR")]
        [InlineData(HttpStatusCode.OK, """{"status":"OK","cnpj":"00000000000191"}""", "")]
        [InlineData(HttpStatusCode.OK, "<html>Indisponível</html>", "")]
        [InlineData(HttpStatusCode.OK, "", "")]
        [InlineData((HttpStatusCode)429, "", "429")]
        [InlineData(HttpStatusCode.GatewayTimeout, "", "504")]
        public void ReportaFalhasDaReceitaWs(HttpStatusCode status, string corpo, string codigoEsperado)
        {
            var consulta = new ConsultaCnpjReceitaWS(new TransporteSimulado(status, corpo));

            var erro = Assert.Throws<PessoaLookupException>(() => consulta.Consultar(CnpjUnimake));

            Assert.Equal(codigoEsperado, erro.CodigoErro);
        }

        [Theory]
        [InlineData(false)]
        [InlineData(true)]
        public void RespeitaDecisaoDeProxyETimeout(bool usarProxy)
        {
            var transporte = new TransporteSimulado(HttpStatusCode.OK,
                """{"status":"OK","cnpj":"06117473000150"}""");
            var configuracao = new Configuracao
            {
                HasProxy = usarProxy,
                ProxyServer = "proxy.example.test",
                ProxyPort = 8080,
                TimeOutWebServiceConnect = 2000
            };

            new ConsultaCnpjReceitaWS(transporte, configuracao).Consultar(CnpjUnimake);

            Assert.Equal(usarProxy, transporte.Requisicao.UseProxy);
            Assert.Equal(2000, transporte.Requisicao.Timeout);
            if (usarProxy)
            {
                var proxy = Assert.IsType<WebProxy>(transporte.Requisicao.Proxy);
                Assert.Equal(new Uri("http://proxy.example.test:8080"), proxy.Address);
                Assert.Null(proxy.Credentials);
            }
            else
            {
                Assert.Null(transporte.Requisicao.Proxy);
            }
        }

        [Theory]
        [InlineData(true)]
        [InlineData(false)]
        public async Task ExecutorRealPreservaConfiguracaoGlobalSomenteNaReceitaWs(bool usarReceitaWs)
        {
            using var listener = new TcpListener(IPAddress.Loopback, 0);
            listener.Start();
            var porta = ((IPEndPoint)listener.LocalEndpoint).Port;
            var urlLocal = "http://127.0.0.1:" + porta + "/v1/cnpj/" + CnpjUnimake;
            using var timeout = CancellationTokenSource.CreateLinkedTokenSource(TestContext.Current.CancellationToken);
            timeout.CancelAfter(TimeSpan.FromSeconds(10));
            var servidor = ResponderCadastroLocalmente(listener, timeout.Token);

#pragma warning disable SYSLIB0014 // O teste verifica a compatibilidade com a configuração global legada.
            var expectOriginal = ServicePointManager.Expect100Continue;
            var tlsOriginal = ServicePointManager.SecurityProtocol;
            try
            {
                ServicePointManager.Expect100Continue = true;
                ServicePointManager.SecurityProtocol = SecurityProtocolType.Tls12;

                if (usarReceitaWs)
                {
                    var consulta = new ConsultaCnpjReceitaWS(new TransporteLocal(urlLocal),
                        new Configuracao { TimeOutWebServiceConnect = 5000 });
                    var resultado = await Task.Run(() => consulta.Consultar(CnpjUnimake), timeout.Token);
                    Assert.Equal("PR", resultado.Endereco.Uf);
                }
                else
                {
                    using var resposta = await Task.Run(() => new ApiTransportExecutor().Execute(new TransportRequest
                    {
                        Method = "GET",
                        RequestUri = urlLocal,
                        Timeout = 5000,
                        UseProxy = false
                    }), timeout.Token);
                    Assert.Equal(HttpStatusCode.OK, resposta.StatusCode);
                }

                await servidor;
                Assert.Equal(usarReceitaWs, ServicePointManager.Expect100Continue);
                var tlsEsperado = usarReceitaWs
                    ? SecurityProtocolType.Tls12
                    : SecurityProtocolType.Tls12 | SecurityProtocolType.Tls11 | SecurityProtocolType.Tls;
                Assert.Equal(tlsEsperado, ServicePointManager.SecurityProtocol);
            }
            finally
            {
                ServicePointManager.Expect100Continue = expectOriginal;
                ServicePointManager.SecurityProtocol = tlsOriginal;
            }
#pragma warning restore SYSLIB0014
        }

        private static async Task ResponderCadastroLocalmente(TcpListener listener, CancellationToken cancellationToken)
        {
            using var cliente = await listener.AcceptTcpClientAsync(cancellationToken);
            using var stream = cliente.GetStream();
            using var leitor = new StreamReader(stream, Encoding.ASCII, false, 1024, true);
            while (!string.IsNullOrEmpty(await leitor.ReadLineAsync(cancellationToken)))
            {
            }

            var corpo = """{"status":"OK","cnpj":"06117473000150","uf":"PR"}""";
            var resposta = $"HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: {corpo.Length}\r\nConnection: close\r\n\r\n{corpo}";
            await stream.WriteAsync(Encoding.ASCII.GetBytes(resposta), cancellationToken);
        }

        private sealed class TransporteLocal : IApiTransportExecutor
        {
            private readonly string url;

            public TransporteLocal(string url) => this.url = url;

            public TransportResponse Execute(TransportRequest request)
            {
                request.RequestUri = url;
                return new ApiTransportExecutor().Execute(request);
            }
        }

        private sealed class TransporteSimulado : IApiTransportExecutor
        {
            private readonly HttpStatusCode status;
            private readonly string corpo;

            public TransportRequest Requisicao { get; private set; }

            public TransporteSimulado(HttpStatusCode status, string corpo)
            {
                this.status = status;
                this.corpo = corpo;
            }

            public TransportResponse Execute(TransportRequest request)
            {
                Requisicao = request;
                return new TransportResponse
                {
                    StatusCode = status,
                    HttpResponseMessage = new HttpResponseMessage(status) { Content = new StringContent(corpo) }
                };
            }
        }
    }
}
