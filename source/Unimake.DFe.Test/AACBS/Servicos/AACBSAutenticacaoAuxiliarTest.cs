using System;
using System.Diagnostics;
using System.IO;
using System.Net;
using System.Text.Json;
using Unimake.Business.DFe.ConsumirServico.Transport;
using Unimake.Business.DFe.Servicos;
using Unimake.Business.DFe.Utility;
using Xunit;
using ServicosAACBS = Unimake.Business.DFe.Servicos.AACBS;
using XmlAACBS = Unimake.Business.DFe.Xml.AACBS;
using static Unimake.DFe.Test.AACBS.Servicos.AACBSFluxoDebitosTest;

namespace Unimake.DFe.Test.AACBS.Servicos
{
    [Collection(AACBSExecucaoCollection.Nome)]
    [Trait("DFe", "AACBS")]
    public class AACBSAutenticacaoAuxiliarTest
    {
        private const string MensagemAutenticacao = "AACBS: autenticação sem token Bearer utilizável.";
        private const string CodigoDesconhecido = "SENTINELA-CODIGO-OAUTH-DESCONHECIDO";
        private const string Descricao = "SENTINELA-DESCRICAO-OAUTH";
        private const string UriErro = "https://oauth.example.test/SENTINELA-URI-OAUTH";

        [Theory]
        [InlineData(HttpStatusCode.BadRequest, "invalid_request")]
        [InlineData(HttpStatusCode.BadRequest, "invalid_client")]
        [InlineData(HttpStatusCode.BadRequest, "invalid_grant")]
        [InlineData(HttpStatusCode.BadRequest, "unauthorized_client")]
        [InlineData(HttpStatusCode.BadRequest, "unsupported_grant_type")]
        [InlineData(HttpStatusCode.BadRequest, "invalid_scope")]
        [InlineData(HttpStatusCode.Unauthorized, "invalid_client")]
        public void ErroOAuthAuxiliarExpoeCodigoPermitidoEHttpEImpedePostFiscal(HttpStatusCode status, string codigo)
        {
            var configuracao = CriarConfiguracao();
            configuracao.ColetarTelemetriaDisponibilidade = true;
            var transporte = new AACBSTransporteControlado();
            transporte.Enfileirar(status, RespostaErro(codigo));
            var canal = new CanalObservacoesDisponibilidade();
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);
            using var abertura = CriarAbertura(configuracao);

            using (var sessao = canal.IniciarOperacao(configuracao, Guid.NewGuid(), Guid.NewGuid()))
            {
                var falha = Assert.Throws<ServicosAACBS.AACBSAutenticacaoException>(abertura.Executar);

                Assert.IsAssignableFrom<InvalidOperationException>(falha);
                Assert.Equal(codigo, falha.CodigoOAuth);
                Assert.Equal(status, falha.HttpStatusCode);
                VerificarExcecaoSegura(falha, configuracao);
                VerificarAusenciaDeRetornoFiscal(abertura);
                sessao.Falhar(falha, abertura.HttpStatusCode);
            }

            VerificarUmaTentativaOAuth(transporte);
            var observacao = LerObservacaoUnica(canal);
            Assert.Equal((int)status, observacao.HttpStatusCode);
            Assert.Equal(status == HttpStatusCode.Unauthorized ? TipoFalhaDisponibilidade.Autenticacao :
                TipoFalhaDisponibilidade.HTTP, observacao.TipoFalha);
            Assert.Equal("Autenticacao", observacao.Etapa);
        }

        [Fact]
        public void CodigoDesconhecidoNaoVazaExcecaoTraceOuObservacaoEPreservaHttp()
        {
            var configuracao = CriarConfiguracao();
            configuracao.ColetarTelemetriaDisponibilidade = true;
            var transporte = new AACBSTransporteControlado();
            transporte.Enfileirar(HttpStatusCode.BadRequest, RespostaErro(CodigoDesconhecido));
            var canal = new CanalObservacoesDisponibilidade();
            using var textoTrace = new StringWriter();
            using var trace = new TextWriterTraceListener(textoTrace);
            Trace.Listeners.Add(trace);
            try
            {
                using var executor = ApiTransportExecutorFactory.Override(() => transporte);
                using var abertura = CriarAbertura(configuracao);
                using (var sessao = canal.IniciarOperacao(configuracao, Guid.NewGuid(), Guid.NewGuid()))
                {
                    var falha = Assert.Throws<ServicosAACBS.AACBSAutenticacaoException>(abertura.Executar);

                    Assert.Null(falha.CodigoOAuth);
                    Assert.Equal(HttpStatusCode.BadRequest, falha.HttpStatusCode);
                    VerificarExcecaoSegura(falha, configuracao, CodigoDesconhecido);
                    VerificarAusenciaDeRetornoFiscal(abertura);
                    sessao.Falhar(falha, abertura.HttpStatusCode);
                }
            }
            finally
            {
                Trace.Listeners.Remove(trace);
            }

            trace.Flush();
            var observacao = LerObservacaoUnica(canal);
            Assert.Equal(400, observacao.HttpStatusCode);
            Assert.Equal(TipoFalhaDisponibilidade.HTTP, observacao.TipoFalha);
            VerificarTextoSeguro(textoTrace.ToString(), configuracao, CodigoDesconhecido);
            VerificarTextoSeguro(JsonSerializer.Serialize(observacao), configuracao, CodigoDesconhecido);
            VerificarUmaTentativaOAuth(transporte);
        }

        [Theory]
        [InlineData("<html>SENTINELA-CORPO-OAUTH</html>", "text/html")]
        [InlineData("{SENTINELA-CORPO-OAUTH", "application/json")]
        [InlineData("", "application/json")]
        [InlineData("{}", "application/json")]
        [InlineData("[]", "application/json")]
        [InlineData("{\"error\":123,\"error_description\":\"SENTINELA-CORPO-OAUTH\"}", "application/json")]
        public void RespostaOAuthInvalidaContinuaTecnicaComHttpPreservadoNaObservacao(string corpo, string tipoMidia)
        {
            var configuracao = CriarConfiguracao();
            configuracao.ColetarTelemetriaDisponibilidade = true;
            var transporte = new AACBSTransporteControlado();
            transporte.Enfileirar(HttpStatusCode.BadRequest, corpo, tipoMidia);
            var canal = new CanalObservacoesDisponibilidade();
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);
            using var abertura = CriarAbertura(configuracao);
            using (var sessao = canal.IniciarOperacao(configuracao, Guid.NewGuid(), Guid.NewGuid()))
            {
                var falha = Assert.Throws<FormatException>(abertura.Executar);

                Assert.IsNotType<ServicosAACBS.AACBSAutenticacaoException>(falha);
                VerificarTextoSeguro(falha.ToString(), configuracao, "SENTINELA-CORPO-OAUTH");
                VerificarAusenciaDeRetornoFiscal(abertura);
                sessao.Falhar(falha, abertura.HttpStatusCode);
            }

            VerificarUmaTentativaOAuth(transporte);
            var observacao = LerObservacaoUnica(canal);
            Assert.Equal(400, observacao.HttpStatusCode);
            Assert.Equal("Autenticacao", observacao.Etapa);
            Assert.Equal(0, observacao.CodigoRespostaAplicacao);
            VerificarTextoSeguro(JsonSerializer.Serialize(observacao), configuracao, "SENTINELA-CORPO-OAUTH");
        }

        [Theory]
        [InlineData("invalid_client")]
        [InlineData(CodigoDesconhecido)]
        public void AutenticarExplicitoMantemRetornoOAuthDeErroSemNovaExcecao(string codigo)
        {
            var transporte = new AACBSTransporteControlado();
            transporte.Enfileirar(HttpStatusCode.BadRequest, RespostaErro(codigo));
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);
            using var autenticar = new ServicosAACBS.Autenticar(new XmlAACBS.Autenticar(), CriarConfiguracao());

            autenticar.Executar();

            Assert.Equal(HttpStatusCode.BadRequest, autenticar.HttpStatusCode);
            Assert.Equal(codigo, autenticar.Result.Error);
            Assert.Equal(Descricao, autenticar.Result.ErrorDescription);
            Assert.Equal(UriErro, autenticar.Result.ErrorUri);
            Assert.Null(autenticar.Result.AccessToken);
            ValidarRetorno(autenticar, "retAutenticar");
            VerificarUmaTentativaOAuth(transporte);
        }

        [Fact]
        public void ErroFiscalPreservaSeuHttpEOAuthSoFalhaNaProximaExecucaoExplicita()
        {
            var configuracao = CriarConfiguracao();
            configuracao.ColetarTelemetriaDisponibilidade = true;
            var transporte = new AACBSTransporteControlado();
            transporte.Enfileirar(HttpStatusCode.OK, JsonToken);
            transporte.Enfileirar(HttpStatusCode.Unauthorized,
                """{"codigoErro":"NAO_AUTORIZADO","mensagemErro":"Falha fiscal sintética"}""");
            transporte.Enfileirar(HttpStatusCode.BadRequest, RespostaErro("invalid_client"));
            var canal = new CanalObservacoesDisponibilidade();
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);
            using var abertura = CriarAbertura(configuracao);

            using (var sessao = canal.IniciarOperacao(configuracao, Guid.NewGuid(), Guid.NewGuid()))
            {
                abertura.Executar();

                Assert.Equal(HttpStatusCode.Unauthorized, abertura.HttpStatusCode);
                Assert.Equal("NAO_AUTORIZADO", abertura.Result.CodigoErro);
                ValidarRetorno(abertura, "retConsultarCreditos");
                Assert.Equal(2, transporte.Requisicoes.Count);
                Assert.Equal(EndpointToken, transporte.Requisicoes[0].Transporte.RequestUri);
                Assert.Equal(BaseNegocio + "/creditos/" + Cnpj, transporte.Requisicoes[1].Transporte.RequestUri);
                sessao.Concluir(abertura.RetornoWSXML, abertura.HttpStatusCode);
            }

            var fiscal = LerObservacaoUnica(canal);
            Assert.Equal(401, fiscal.HttpStatusCode);
            Assert.Equal("Servico", fiscal.Etapa);
            Assert.Equal(2, fiscal.EntradasTransporte);

            using (var sessao = canal.IniciarOperacao(configuracao, Guid.NewGuid(), Guid.NewGuid()))
            {
                var falha = Assert.Throws<ServicosAACBS.AACBSAutenticacaoException>(abertura.Executar);

                Assert.Equal("invalid_client", falha.CodigoOAuth);
                Assert.Equal(HttpStatusCode.BadRequest, falha.HttpStatusCode);
                VerificarAusenciaDeRetornoFiscal(abertura);
                sessao.Falhar(falha, abertura.HttpStatusCode);
            }

            Assert.Equal(3, transporte.Requisicoes.Count);
            Assert.Equal(EndpointToken, transporte.Requisicoes[2].Transporte.RequestUri);
            var oauth = LerObservacaoUnica(canal);
            Assert.Equal(400, oauth.HttpStatusCode);
            Assert.Equal("Autenticacao", oauth.Etapa);
            Assert.Equal(1, oauth.EntradasTransporte);
        }

        [Fact]
        public void RejeicoesOAuthAuxiliaresContinuamConsumindoACotaDeTentativas()
        {
            var transporte = new AACBSTransporteControlado();
            transporte.Enfileirar(HttpStatusCode.BadRequest, RespostaErro("invalid_client"));
            transporte.Enfileirar(HttpStatusCode.BadRequest, RespostaErro("invalid_client"));
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);
            using var abertura = CriarAbertura(CriarConfiguracao());

            Assert.Throws<ServicosAACBS.AACBSAutenticacaoException>(abertura.Executar);
            Assert.Single(transporte.Requisicoes);
            Assert.Throws<ServicosAACBS.AACBSAutenticacaoException>(abertura.Executar);
            Assert.Equal(2, transporte.Requisicoes.Count);

            var limite = Assert.Throws<InvalidOperationException>(abertura.Executar);
            Assert.Contains("limite local de duas tentativas", limite.Message);
            Assert.Equal(2, transporte.Requisicoes.Count);
            Assert.All(transporte.Requisicoes, requisicao => Assert.Equal(EndpointToken, requisicao.Transporte.RequestUri));
            VerificarAusenciaDeRetornoFiscal(abertura);
        }

        private static ServicosAACBS.ConsultarCreditos CriarAbertura(Configuracao configuracao) =>
            new(new XmlAACBS.ConsultarCreditos { Cnpj = Cnpj }, configuracao);

        private static string RespostaErro(string codigo) => JsonSerializer.Serialize(new
        {
            error = codigo,
            error_description = Descricao,
            error_uri = UriErro
        });

        private static void VerificarUmaTentativaOAuth(AACBSTransporteControlado transporte)
        {
            var requisicao = Assert.Single(transporte.Requisicoes);
            Assert.Equal(EndpointToken, requisicao.Transporte.RequestUri);
            Assert.Equal("POST", requisicao.Transporte.Method);
        }

        private static void VerificarAusenciaDeRetornoFiscal(ServicosAACBS.ConsultarCreditos abertura)
        {
            Assert.Equal((HttpStatusCode)0, abertura.HttpStatusCode);
            Assert.Null(abertura.RetornoWSXML);
            Assert.True(string.IsNullOrEmpty(abertura.RetornoWSString));
            Assert.True(string.IsNullOrEmpty(abertura.RetornoWSRawString));
            Assert.Null(abertura.RetornoWSStream);
            Assert.Equal("SEM_RETORNO", abertura.Result.ErroLocal.Codigo);
        }

        private static ObservacaoDisponibilidade LerObservacaoUnica(CanalObservacoesDisponibilidade canal)
        {
            Assert.True(canal.TentarLer(out var observacao));
            Assert.False(canal.TentarLer(out _));
            return observacao;
        }

        private static void VerificarExcecaoSegura(ServicosAACBS.AACBSAutenticacaoException falha,
            Configuracao configuracao, params string[] adicionais)
        {
            Assert.Equal(MensagemAutenticacao, falha.Message);
            Assert.Null(falha.InnerException);
            Assert.Empty(falha.Data);
            VerificarTextoSeguro(falha.Message, configuracao, adicionais);
            VerificarTextoSeguro(falha.ToString(), configuracao, adicionais);
        }

        private static void VerificarTextoSeguro(string texto, Configuracao configuracao, params string[] adicionais)
        {
            Assert.DoesNotContain(configuracao.ClientID, texto);
            Assert.DoesNotContain(configuracao.ClientSecret, texto);
            Assert.DoesNotContain(Descricao, texto);
            Assert.DoesNotContain(UriErro, texto);
            foreach (var sentinela in adicionais)
            {
                Assert.DoesNotContain(sentinela, texto);
            }
        }
    }
}
