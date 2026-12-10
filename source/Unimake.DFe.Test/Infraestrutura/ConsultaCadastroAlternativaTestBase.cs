using System;
using System.Net;
using System.Net.Http;
using Unimake.Business.DFe.ConsumirServico.Contracts;
using Unimake.Business.DFe.ConsumirServico.Transport;
using Unimake.Business.DFe.Servicos;
using Unimake.Business.DFe.Servicos.NFe;
using Unimake.Business.DFe.Utility;
using Unimake.Business.DFe.Xml.NFe;
using Unimake.Exceptions;
using Xunit;

namespace Unimake.DFe.Test.Infraestrutura
{
    public abstract class ConsultaCadastroAlternativaTestBase
    {
        private const string Cnpj = "06117473000150";
        private const string Inscricao = "9032000301";
        private const string UrlParana = "https://nfe.sefa.pr.gov.br/nfe/CadConsultaCadastro4";
        private const string RespostaFiscal = """
            <soap:Envelope xmlns:soap="http://www.w3.org/2003/05/soap-envelope">
              <soap:Body>
                <nfeResultMsg xmlns="http://www.portalfiscal.inf.br/nfe/wsdl/CadConsultaCadastro4">
                  <retConsCad xmlns="http://www.portalfiscal.inf.br/nfe" versao="2.00">
                    <infCons>
                      <verAplic>SEFAZ</verAplic>
                      <cStat>111</cStat>
                      <xMotivo>Consulta cadastro com uma ocorrência</xMotivo>
                    </infCons>
                  </retConsCad>
                </nfeResultMsg>
              </soap:Body>
            </soap:Envelope>
            """;

        protected abstract TipoDFe TipoDocumento { get; }

        protected abstract ConsultaCadastro CriarServico(ConsCad xml, Configuracao configuracao);

        [Fact]
        public void UsaRotaFiscalQuandoSefazResponde() => VerificarRotaFiscal(UFBrasil.PR, UrlParana);

        protected void VerificarRotaFiscal(UFBrasil uf, string url)
        {
            using var api = ApiTransportExecutorFactory.Override(() =>
                throw new InvalidOperationException("Uma resposta fiscal válida tem precedência."));
            var soap = new SoapSimulado(HttpStatusCode.OK, RespostaFiscal);
            using var soapScope = SoapTransportExecutorFactory.Override(() => soap);
            var config = CriarConfiguracao();
            using var servico = CriarServico(CriarConsulta(uf, cnpj: Cnpj), config);

            servico.Executar();

            Assert.Equal(TipoDocumento, config.TipoDFe);
            Assert.Equal(url, soap.Url);
            Assert.Equal(1, soap.Chamadas);
            Assert.Equal(111, servico.Result.InfCons.CStat);
            Assert.Equal("SEFAZ", servico.Result.InfCons.VerAplic);
        }

        [Theory]
        [InlineData(false)]
        [InlineData(true)]
        public void ConsultaCnpjWsQuandoSefazFalha(bool usarTipoPadrao)
        {
            var soap = new SoapSimulado(HttpStatusCode.BadGateway, "<html/>");
            var api = new ApiSimulada();
            using var soapScope = SoapTransportExecutorFactory.Override(() => soap);
            using var apiScope = ApiTransportExecutorFactory.Override(() => api);
            var config = CriarConfiguracao();
            if (usarTipoPadrao)
            {
                config.TipoDFe = TipoDFe.NFe;
            }

            config.ColetarTelemetriaDisponibilidade = true;
            var canal = new CanalObservacoesDisponibilidade();
            using var sessao = canal.IniciarOperacao(config, Guid.NewGuid(), Guid.NewGuid());
            using var servico = CriarServico(CriarConsulta(UFBrasil.PR, cnpj: Cnpj), config);
            sessao.DefinirConfiguracao(config);

            servico.Executar();
            sessao.Concluir(servico.RetornoWSXML, servico.HttpStatusCode);

            Assert.Equal(UrlParana, soap.Url);
            Assert.Equal(1, soap.Chamadas);
            Assert.Equal(1, api.Chamadas);
            var retorno = servico.Result.InfCons;
            Assert.Equal("CNPJ.ws", retorno.VerAplic);
            Assert.Equal(111, retorno.CStat);
            var cadastro = Assert.Single(retorno.InfCad);
            Assert.Equal(Inscricao, cadastro.IE);
            Assert.Equal(1, cadastro.CSit);
            Assert.True(canal.TentarLer(out var observacao));
            Assert.Equal(502, observacao.HttpStatusCode);
            Assert.False(canal.TentarLer(out _));
        }

        [Fact]
        public void SemRotaFiscalNaUfEComIeDeOutraUfRetornaCadastroParcial()
        {
            using var soap = SoapTransportExecutorFactory.Override(() =>
                throw new InvalidOperationException("A UF não tem rota fiscal neste documento."));
            var api = new ApiSimulada();
            using var apiScope = ApiTransportExecutorFactory.Override(() => api);
            using var servico = CriarServico(CriarConsulta(UFBrasil.SE, cnpj: Cnpj), CriarConfiguracao());

            servico.Executar();

            Assert.Equal(1, api.Chamadas);
            var retorno = servico.Result.InfCons;
            Assert.Equal(0, retorno.CStat);
            Assert.Equal(UFBrasil.SE, retorno.UF);
            Assert.Contains("inscrição estadual e situação não confirmadas", retorno.XMotivo);
            var cadastro = Assert.Single(retorno.InfCad);
            Assert.Equal(Cnpj, cadastro.CNPJ);
            Assert.Equal("UNIMAKE SOLUCOES CORPORATIVAS LTDA", cadastro.XNome);
            Assert.Equal(string.Empty, cadastro.IE);
            Assert.Equal(-1, cadastro.CSit);
            Assert.DoesNotContain("<cSit>", servico.RetornoWSString);
        }

        [Theory]
        [InlineData("12345678909", null)]
        [InlineData(null, Inscricao)]
        public void ConsultaPorCpfOuIeNaoAcionaCnpjWs(string cpf, string ie)
        {
            using var api = ApiTransportExecutorFactory.Override(() =>
                throw new InvalidOperationException("A consulta por CPF ou IE deve usar apenas o fluxo fiscal."));
            var soap = new SoapSimulado(HttpStatusCode.BadGateway, "");
            using var soapScope = SoapTransportExecutorFactory.Override(() => soap);
            using var servico = CriarServico(CriarConsulta(UFBrasil.PR, cpf: cpf, ie: ie), CriarConfiguracao());

            Assert.Throws<ValidarXMLRetornoException>(() => servico.Executar());
            Assert.Equal(UrlParana, soap.Url);
            Assert.Equal(1, soap.Chamadas);
        }

        private Configuracao CriarConfiguracao() => new() { TipoDFe = TipoDocumento, UsaCertificadoDigital = false };

        private static ConsCad CriarConsulta(UFBrasil uf, string cnpj = null, string cpf = null, string ie = null) => new()
        {
            Versao = "2.00",
            InfCons = new InfCons { UF = uf, CNPJ = cnpj, CPF = cpf, IE = ie }
        };

        private sealed class ApiSimulada : IApiTransportExecutor
        {
            public int Chamadas { get; private set; }

            public TransportResponse Execute(TransportRequest request)
            {
                Chamadas++;
                Assert.Equal("https://publica.cnpj.ws/cnpj/" + Cnpj, request.RequestUri);
                return new TransportResponse
                {
                    StatusCode = HttpStatusCode.OK,
                    HttpResponseMessage = new HttpResponseMessage(HttpStatusCode.OK)
                    {
                        Content = new StringContent($$$"""
                            {
                              "razao_social": "UNIMAKE SOLUCOES CORPORATIVAS LTDA",
                              "estabelecimento": {
                                "cnpj": "{{{Cnpj}}}",
                                "estado": {"sigla":"PR"},
                                "inscricoes_estaduais": [
                                  {"inscricao_estadual":"{{{Inscricao}}}","ativo":true,"estado":{"sigla":"PR"}}
                                ]
                              }
                            }
                            """)
                    }
                };
            }
        }

        private sealed class SoapSimulado(HttpStatusCode status, string xml) : ISoapTransportExecutor
        {
            public string Url { get; private set; }
            public int Chamadas { get; private set; }

            public TransportResponse Execute(TransportRequest request)
            {
                Url = request.RequestUri;
                Chamadas++;
                return new TransportResponse { StatusCode = status, Content = xml };
            }
        }
    }
}
