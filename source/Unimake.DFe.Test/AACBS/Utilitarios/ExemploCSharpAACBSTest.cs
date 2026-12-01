using System;
using System.Linq;
using System.Net;
using System.Reflection;
using System.Text.Json;
using TreinamentoDLL.AACBS;
using Unimake.Business.DFe.ConsumirServico.Transport;
using Unimake.Business.DFe.Servicos;
using Unimake.DFe.Test.AACBS.Servicos;
using Xunit;
using ServicosAACBS = Unimake.Business.DFe.Servicos.AACBS;
using static Unimake.DFe.Test.AACBS.Servicos.AACBSFluxoDebitosTest;
using static Unimake.DFe.Test.AACBS.Parsing.AACBSArquivosConsultasTest;

namespace Unimake.DFe.Test.AACBS.Utilitarios
{
    [Collection(AACBSExecucaoCollection.Nome)]
    [Trait("DFe", "AACBS")]
    public class ExemploCSharpAACBSTest
    {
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
                link.Result.UrlAssinada, link.Result.UrlAssinadaExpiraEmField);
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

            var retorno = ExemploAACBS.BaixarArquivo(familia, Cnpj, tiquete, UrlAssinada, expiracao);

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
        [InlineData(TipoConsultaAACBS.Pagamentos)]
        [InlineData(TipoConsultaAACBS.Recolhimentos)]
        public void ExemploNaoDisponibilizaFamiliasPendentesDeComprovacaoReal(TipoConsultaAACBS familia)
        {
            var transporte = new AACBSTransporteControlado();
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);

            Assert.Throws<ArgumentException>(() =>
                ExemploAACBS.BaixarArquivo(familia, Cnpj, Tiquete, UrlAssinada, null));

            Assert.Empty(transporte.Requisicoes);
        }

        private static Configuracao NovaConfiguracao() =>
            ExemploAACBS.CriarConfiguracao("CLIENTE-EXEMPLO-" + Guid.NewGuid().ToString("N"), "SEGREDO-SINTETICO");

        private static string TextoResumo(object resumo) => JsonSerializer.Serialize(
            resumo.GetType().GetProperties(BindingFlags.Instance | BindingFlags.Public | BindingFlags.NonPublic)
                .ToDictionary(p => p.Name, p => p.GetValue(resumo))) + resumo;
    }
}
