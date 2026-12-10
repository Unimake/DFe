using System;
using System.Net;
using System.Net.Http;
using Unimake.Business.DFe;
using Unimake.Business.DFe.ConsumirServico.Contracts;
using Unimake.Business.DFe.ConsumirServico.Transport;
using Unimake.Business.DFe.Servicos;
using Unimake.Business.DFe.Servicos.NFe;
using Unimake.Business.DFe.Utility;
using Unimake.Business.DFe.Xml.NFe;
using Xunit;

namespace Unimake.DFe.Test.NFe.Servicos
{
    [Trait("DFe", "NFe")]
    public class ConsultaCadastroCnpjWsTest
    {
        private const string Cnpj = "06117473000150";
        private const string NamespaceNFe = "http://www.portalfiscal.inf.br/nfe";

        [Theory]
        [InlineData(UFBrasil.SE)]
        [InlineData(UFBrasil.MA)]
        [InlineData(UFBrasil.AM)]
        [InlineData(UFBrasil.AL)]
        public void DesviaUfSemRotaEEntregaDadosParciaisQuandoIeForDeOutraUf(UFBrasil uf)
        {
            using var soap = SoapTransportExecutorFactory.Override(() => throw new InvalidOperationException("A UF não tem rota SOAP."));
            var api = new ApiSimulada("""{"inscricao_estadual":"9032000301","ativo":true,"estado":{"sigla":"PR"}}""");
            using var apiScope = ApiTransportExecutorFactory.Override(() => api);
            using var servico = new ConsultaCadastro(uf, Cnpj, new Configuracao());

            servico.Executar();

            var infCons = servico.Result.InfCons;
            var cadastro = Assert.Single(infCons.InfCad);
            Assert.Equal(0, infCons.CStat);
            Assert.Contains("inscrição estadual e situação não confirmadas", infCons.XMotivo);
            Assert.Equal(string.Empty, cadastro.IE);
            Assert.Equal(-1, cadastro.CSit);
            Assert.DoesNotContain("<cSit>", servico.RetornoWSString);
            Assert.DoesNotContain("<cSit>", servico.Result.GerarXML().OuterXml);
            Assert.Equal("UNIMAKE SOLUCOES CORPORATIVAS LTDA", cadastro.XNome);
            Assert.Equal(UFBrasil.PR, cadastro.UF);
            Assert.Equal(uf, infCons.UF);
            Assert.Equal(4118402, cadastro.Ender.CMun);
            Assert.Equal("PARANAVAI", cadastro.Ender.XMun);
            Assert.Equal(1, api.Chamadas);
        }

        [Theory]
        [InlineData("true", 111, 1)]
        [InlineData("false", 111, 0)]
        [InlineData("null", 0, null)]
        [InlineData("\"true\"", 0, null)]
        public void UsaSomenteSituacaoBooleanaDaIeNaUfConsultada(string ativo, int cStat, int? cSit)
        {
            var api = new ApiSimulada($$$"""{"inscricao_estadual":"9032000301","ativo":{{{ativo}}},"estado":{"sigla":"PR"}}""");
            using var apiScope = ApiTransportExecutorFactory.Override(() => api);
            using var soap = SoapTransportExecutorFactory.Override(() => new SoapSimulado(HttpStatusCode.BadGateway, "<html/>"));
            var config = new Configuracao { UsaCertificadoDigital = false, HasProxy = false, ColetarTelemetriaDisponibilidade = true };
            var canal = new CanalObservacoesDisponibilidade();
            using var sessao = canal.IniciarOperacao(config, Guid.NewGuid(), Guid.NewGuid());
            using var servico = new ConsultaCadastro(UFBrasil.PR, Cnpj, config);
            sessao.DefinirConfiguracao(config);

            servico.Executar();
            sessao.Concluir(servico.RetornoWSXML, servico.HttpStatusCode);

            var infCons = servico.Result.InfCons;
            var registro = Assert.Single(infCons.InfCad);
            Assert.Equal(cStat, infCons.CStat);
            Assert.Equal("CNPJ.ws", infCons.VerAplic);
            Assert.Equal(servico.RetornoWSXML.OuterXml, servico.RetornoWSString);
            Assert.Equal(1, api.Chamadas);
            if (cSit.HasValue)
            {
                Assert.Equal("9032000301", registro.IE);
                Assert.Equal(cSit.Value, registro.CSit);
                Assert.Equal(4, registro.IndCredNFe);
                var schema = new ValidarSchema();
                schema.Validar(servico.RetornoWSXML, "NFe.retConsCad_v2.00.xsd", NamespaceNFe);
                Assert.True(schema.Success, schema.ErrorMessage);
            }
            else
            {
                Assert.Equal(string.Empty, registro.IE);
                Assert.Equal(-1, registro.CSit);
                Assert.DoesNotContain("<cSit>", servico.RetornoWSString);
            }
            Assert.True(canal.TentarLer(out var observacao));
            Assert.Equal(502, observacao.HttpStatusCode);
            Assert.False(canal.TentarLer(out _));
        }

        [Theory]
        [InlineData(111)]
        [InlineData(259)]
        [InlineData(656)]
        [InlineData(678)]
        public void PreservaRespostaFiscalSemChamarApi(int cStat)
        {
            using var api = ApiTransportExecutorFactory.Override(() => throw new InvalidOperationException("O retorno fiscal tem precedência."));
            using var soap = SoapTransportExecutorFactory.Override(() => new SoapSimulado(HttpStatusCode.OK, $"""
                <nfeResultMsg><retConsCad xmlns="{NamespaceNFe}" versao="2.00"><infCons><verAplic>SEFAZ</verAplic><cStat>{cStat}</cStat><xMotivo>Rejeição fiscal</xMotivo></infCons></retConsCad></nfeResultMsg>
                """));
            using var servico = new ConsultaCadastro(UFBrasil.PR, Cnpj, new Configuracao { UsaCertificadoDigital = false });

            servico.Executar();

            Assert.Equal(cStat, servico.Result.InfCons.CStat);
            Assert.Equal("SEFAZ", servico.Result.InfCons.VerAplic);
        }

        [Fact]
        public void LimiteDaApiSemRotaFiscalRetornaConsultaInconclusiva()
        {
            using var api = ApiTransportExecutorFactory.Override(() => new ApiSimulada("", (HttpStatusCode)429));
            using var servico = new ConsultaCadastro(UFBrasil.SE, Cnpj, new Configuracao());

            servico.Executar();

            Assert.Equal(0, servico.Result.InfCons.CStat);
            Assert.Contains("Consulta inconclusiva", servico.Result.InfCons.XMotivo);
            Assert.Empty(servico.Result.InfCons.InfCad);
        }

        [Theory]
        [InlineData(HttpStatusCode.BadGateway, "<html/>")]
        [InlineData(HttpStatusCode.OK, "<nfeResultMsg><retConsCad xmlns=\"http://www.portalfiscal.inf.br/nfe\"><infCons><cStat>108</cStat></infCons></retConsCad></nfeResultMsg>")]
        public void FalhaNasDuasFontesRetornaConsultaInconclusiva(HttpStatusCode statusSefaz, string xml)
        {
            var api = new ApiSimulada("", (HttpStatusCode)429);
            using var apiScope = ApiTransportExecutorFactory.Override(() => api);
            using var soap = SoapTransportExecutorFactory.Override(() => new SoapSimulado(statusSefaz, xml));
            var config = new Configuracao { UsaCertificadoDigital = false, ColetarTelemetriaDisponibilidade = true };
            var canal = new CanalObservacoesDisponibilidade();
            using var sessao = canal.IniciarOperacao(config, Guid.NewGuid(), Guid.NewGuid());
            using var servico = new ConsultaCadastro(UFBrasil.PR, Cnpj, config);
            sessao.DefinirConfiguracao(config);

            servico.Executar();
            sessao.Concluir(servico.RetornoWSXML, servico.HttpStatusCode);

            var retorno = servico.Result.InfCons;
            Assert.Equal(0, retorno.CStat);
            Assert.Contains("Consulta inconclusiva", retorno.XMotivo);
            Assert.Equal(Cnpj, retorno.CNPJ);
            Assert.Empty(retorno.InfCad);
            Assert.Equal(servico.RetornoWSXML.OuterXml, servico.RetornoWSString);
            Assert.Equal(1, api.Chamadas);
            Assert.True(canal.TentarLer(out var observacao));
            Assert.Equal((int)statusSefaz, observacao.HttpStatusCode);
            Assert.Equal(statusSefaz == HttpStatusCode.OK ? 108 : 0, observacao.CStat);
            Assert.False(canal.TentarLer(out _));
        }

        [Fact]
        public void Http200SemTagDoRetornoAcionaCnpjWsUmaVez()
        {
            var api = new ApiSimulada("""{"inscricao_estadual":"9032000301","ativo":true,"estado":{"sigla":"PR"}}""");
            using var apiScope = ApiTransportExecutorFactory.Override(() => api);
            using var soap = SoapTransportExecutorFactory.Override(() => new SoapSimulado(HttpStatusCode.OK, "<html><body>Erro de integração</body></html>"));
            using var servico = new ConsultaCadastro(UFBrasil.PR, Cnpj, new Configuracao { UsaCertificadoDigital = false });

            servico.Executar();

            Assert.Equal(111, servico.Result.InfCons.CStat);
            Assert.Equal("9032000301", Assert.Single(servico.Result.InfCons.InfCad).IE);
            Assert.Equal(1, api.Chamadas);
        }

        private sealed class ApiSimulada(string inscricao, HttpStatusCode status = HttpStatusCode.OK) : IApiTransportExecutor
        {
            public int Chamadas { get; private set; }

            public TransportResponse Execute(TransportRequest request)
            {
                Chamadas++;
                Assert.Equal("https://publica.cnpj.ws/cnpj/" + Cnpj, request.RequestUri);
                Assert.False(request.ConfigureServicePointManager);
                Assert.False(request.UseProxy);
                return new TransportResponse
                {
                    StatusCode = status,
                    HttpResponseMessage = new HttpResponseMessage(status)
                    {
                        Content = new StringContent($$"""
                            {
                              "razao_social":"UNIMAKE SOLUCOES CORPORATIVAS LTDA",
                              "estabelecimento":{
                                "cnpj":"{{Cnpj}}","bairro":"JARDIM SIMARA","cep":"87707210",
                                "cidade":{"nome":"PARANAVAI","ibge_id":4118402},"estado":{"sigla":"PR"},
                                "atividade_principal":{"id":"6202300"},
                                "inscricoes_estaduais":[{{inscricao}}]
                              }
                            }
                            """)
                    }
                };
            }
        }

        private sealed class SoapSimulado(HttpStatusCode status, string xml) : ISoapTransportExecutor
        {
            public TransportResponse Execute(TransportRequest request) => new TransportResponse
            {
                StatusCode = status,
                Content = xml
            };
        }
    }
}
