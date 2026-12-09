using System;
using System.IO;
using System.Net;
using System.Net.Http;
using System.Security.Cryptography;
using System.Security.Cryptography.X509Certificates;
using System.Text;
using System.Xml;
using Newtonsoft.Json;
using Unimake.Business.DFe.ConsumirServico.Contracts;
using Unimake.Business.DFe.ConsumirServico.Transport;
using Unimake.Business.DFe.Servicos;
using Unimake.Business.DFe.Servicos.NFSe;
using Unimake.Business.DFe.Utility;
using Unimake.Business.DFe.Xml.NFSe.NACIONAL;
using Xunit;
using ConsultaEventosXml = Unimake.Business.DFe.Xml.NFSe.NACIONAL.Consulta.ConsultaEventosNFSeChaveAcesso;
using DistribuicaoXml = Unimake.Business.DFe.Xml.NFSe.NACIONAL.Consulta.DistribuicaoNFSe;
using ServicoNFSe = Unimake.Business.DFe.Servicos.NFSe.ServicoBase;

namespace Unimake.DFe.Test.NFSe.Servicos
{
    [Trait("DFe", "NFSe")]
    public class ConsultasNacionais102Test
    {
        [Theory]
        [InlineData(typeof(ConsultarNfsePorRps), Servico.NFSeConsultarNfsePorRps, "ConsultarNfseRpsEnvio-ped-sitnfserps.xml")]
        [InlineData(typeof(ConsultarNfse), Servico.NFSeConsultarNfse, "ConsultarNfseEnvio-ped-sitnfse.xml")]
        [InlineData(typeof(ConsultarEvento), Servico.NFSeConsultarEventosDiversos, "ConsultarEventosNfse-ped-consevennfse.xml")]
        [InlineData(typeof(ConsultarConvenioMunicipal), Servico.NFSeConsultarConvenioMunicipal, "ConsultarConvenioMunicipalEnvio-ped-convenio.xml")]
        [InlineData(typeof(ConsultarAliquotasMunicipais), Servico.NFSeConsultarAliquotasMunicipais, "ConsultarAliquotasMunicipaisEnvio-ped-aliquotas.xml")]
        [InlineData(typeof(ConsultarHistoricoAliquotasMunicipais), Servico.NFSeConsultarHistoricoAliquotasMunicipais, "ConsultarHistoricoAliquotasMunicipaisEnvio-ped-historico.xml")]
        [InlineData(typeof(ConsultarRegimesEspeciaisMunicipais), Servico.NFSeConsultarRegimesEspeciaisMunicipais, "ConsultarRegimesEspeciaisMunicipaisEnvio-ped-regimes.xml")]
        [InlineData(typeof(ConsultarRetencoesMunicipais), Servico.NFSeConsultarRetencoesMunicipais, "ConsultarRetencoesMunicipaisEnvio-ped-retencoes.xml")]
        [InlineData(typeof(ConsultarBeneficioMunicipal), Servico.NFSeConsultarBeneficioMunicipal, "ConsultarBeneficioMunicipalEnvio-ped-beneficio.xml")]
        [InlineData(typeof(ConsultarDistribuicaoNFSeNSU), Servico.NFSeConsultarDistribuicaoNFSeNSU, "ConsultarDistribuicaoNFSeNSU-cons-nsunfse.xml")]
        [InlineData(typeof(ConsultaEventosNFSeChaveAcesso), Servico.NFSeConsultarEventosNFSeChaveAcesso, "ConsultarEventosNFSeChaveAcesso-cons-chaveacesso.xml")]
        public void DeveManterXmlESelecionarEndpointDaConsultaNaVersao102(Type tipoServico, Servico operacao, string arquivo)
        {
            var xml101 = CarregarXml("1.01", arquivo);
            var xml102 = CarregarXml("1.02", arquivo);
            Assert.Equal("1.02", xml102.DocumentElement.GetAttribute("versao"));
            Assert.Equal(xml101.DocumentElement.InnerXml, xml102.DocumentElement.InnerXml);
            Assert.Equal(xml101.DocumentElement.Name, xml102.DocumentElement.Name);
            Assert.Equal(xml101.DocumentElement.NamespaceURI, xml102.DocumentElement.NamespaceURI);
            var envelope102 = xml102.OuterXml;

            foreach (var ambiente in new[] { TipoAmbiente.Homologacao, TipoAmbiente.Producao })
            {
                using var legado = CriarServico(tipoServico, (XmlDocument)xml101.CloneNode(true), CriarConfiguracao(ambiente, operacao));
                using var atual = CriarServico(tipoServico, (XmlDocument)xml102.CloneNode(true), CriarConfiguracao(ambiente, operacao));

                Assert.Equal("1.02", atual.Configuracoes.SchemaVersao);
                Assert.Equal("get", atual.Configuracoes.MetodoAPI);
                var rotaLegada = legado.Configuracoes.RequestURI;
                var rota102 = operacao switch
                {
                    Servico.NFSeConsultarNfse or Servico.NFSeConsultarNfsePorRps or Servico.NFSeConsultarEventosDiversos
                        when ambiente == TipoAmbiente.Producao => rotaLegada.Replace("/sefinnacional/", "/v2/", StringComparison.Ordinal),
                    Servico.NFSeConsultarEventosDiversos => rotaLegada.Replace("/API/SefinNacional/", "/SefinNacional/", StringComparison.Ordinal),
                    _ => rotaLegada
                };
                Assert.Equal(rota102, atual.Configuracoes.RequestURI);
                Assert.StartsWith("https://", atual.Configuracoes.RequestURI);
                Assert.DoesNotContain("{", atual.Configuracoes.RequestURI);
                Assert.Equal(envelope102, atual.ConteudoXMLAssinado.OuterXml);
            }
        }

        [Theory]
        [InlineData(typeof(ConsultarNfse), Servico.NFSeConsultarNfse, "ConsultarNfseEnvio-ped-sitnfse.xml", "infNFSe", "nDFSe")]
        [InlineData(typeof(ConsultarNfse), Servico.NFSeConsultarNfse, "ConsultarNfseEnvio-ped-sitnfse.xml", "infNFSe", "nNFSe")]
        [InlineData(typeof(ConsultarNfsePorRps), Servico.NFSeConsultarNfsePorRps, "ConsultarNfseRpsEnvio-ped-sitnfserps.xml", "infDPS", "nDPS")]
        [InlineData(typeof(ConsultarNfsePorRps), Servico.NFSeConsultarNfsePorRps, "ConsultarNfseRpsEnvio-ped-sitnfserps.xml", "infDPS", "tpAmb")]
        public void DeveAceitarConsultaExplicitaComDadosAdicionais(Type tipoServico, Servico operacao,
            string arquivo, string grupo, string campo)
        {
            var xml101 = CarregarXml("1.01", arquivo);
            var xml102 = (XmlDocument)xml101.CloneNode(true);
            xml102.DocumentElement.SetAttribute("versao", "1.02");
            var ns = xml102.DocumentElement.NamespaceURI;
            var elemento = xml102.CreateElement(campo, ns);
            elemento.InnerText = "2";
            xml102.DocumentElement[grupo, ns].AppendChild(elemento);
            var original = xml102.OuterXml;
            using var legado = CriarServico(tipoServico, xml101, CriarConfiguracao(TipoAmbiente.Homologacao, operacao));
            using var atual = CriarServico(tipoServico, xml102, CriarConfiguracao(TipoAmbiente.Homologacao, operacao));

            Assert.Equal("1.02", atual.Configuracoes.SchemaVersao);
            Assert.Equal(legado.Configuracoes.RequestURI, atual.Configuracoes.RequestURI);
            Assert.Equal(original, atual.ConteudoXMLAssinado.OuterXml);
        }

        [Fact]
        public void DeveResolverVersaoEChaveAoReutilizarConfiguracaoDaConsulta()
        {
            var configuracao = CriarConfiguracao(TipoAmbiente.Homologacao, Servico.NFSeConsultarNfse);
            const string arquivo = "ConsultarNfseEnvio-ped-sitnfse.xml";
            using var legado = new ConsultarNfse(CarregarXml("1.01", arquivo), configuracao);
            var url101 = configuracao.RequestURI;
            var versao101 = configuracao.SchemaVersao;

            var xml102 = CarregarXml("1.02", arquivo);
            var grupo = xml102.DocumentElement["infNFSe", xml102.DocumentElement.NamespaceURI];
            var chave = new string('9', 50);
            grupo.SetAttribute("Id", "NFS" + chave);
            using var atual = new ConsultarNfse(xml102, configuracao);

            Assert.Equal("1.02", configuracao.SchemaVersao);
            Assert.EndsWith("/" + chave, configuracao.RequestURI);

            using var legadoNovamente = new ConsultarNfse(CarregarXml("1.01", arquivo), configuracao);
            Assert.Equal(versao101, configuracao.SchemaVersao);
            Assert.Equal(url101, configuracao.RequestURI);
        }

        [Theory]
        [InlineData("1.01", "1.02")]
        [InlineData("1.02", "1.01")]
        [InlineData("1.02", "1.02")]
        public void DeveEnviarCadaConsultaParaSuaRotaComConfiguracaoCompartilhada(string versaoInicial, string versaoSeguinte)
        {
            const string arquivo = "ConsultarNfseEnvio-ped-sitnfse.xml";
            using var rsa = RSA.Create(2048);
            var pedido = new CertificateRequest("CN=Consulta NFSe offline", rsa, HashAlgorithmName.SHA256, RSASignaturePadding.Pkcs1);
            var agora = DateTimeOffset.UtcNow;
            using var certificado = pedido.CreateSelfSigned(agora.AddDays(-1), agora.AddDays(1));
            var configuracao = CriarConfiguracao(TipoAmbiente.Producao, Servico.NFSeConsultarNfse);
            configuracao.CertificadoDigital = certificado;
            var transporte = new TransporteCaptura();
            using var escopo = ApiTransportExecutorFactory.Override(() => transporte);
            using var primeira = new ConsultarNfse(CarregarXml(versaoInicial, arquivo), configuracao);
            var primeiraUri = configuracao.RequestURI;
            var primeiroSchema = configuracao.SchemaVersao;
            var outroXml = CarregarXml(versaoSeguinte, arquivo);
            outroXml.DocumentElement["infNFSe", outroXml.DocumentElement.NamespaceURI].SetAttribute("Id", "NFS" + new string('8', 50));
            using var segunda = new ConsultarNfse(outroXml, configuracao);
            var segundaUri = configuracao.RequestURI;
            var segundoSchema = configuracao.SchemaVersao;
            Assert.NotEqual(primeiraUri, segundaUri);

            primeira.Executar();
            Assert.Equal(primeiraUri, transporte.UriCapturada);
            Assert.Equal(primeiroSchema, configuracao.SchemaVersao);

            segunda.Executar();
            Assert.Equal(segundaUri, transporte.UriCapturada);
            Assert.Equal(segundoSchema, configuracao.SchemaVersao);
        }

        [Fact]
        public void DeveSelecionarVersao102PeloObjetoDeConsultaAdn()
        {
            var distribuicao = new DistribuicaoXml { NSU = "1" };
            var eventos = new ConsultaEventosXml { ChaveNFSe = new string('1', 50) };
            Assert.False(distribuicao.GerarXML().DocumentElement.HasAttribute("versao"));
            Assert.False(eventos.GerarXML().DocumentElement.HasAttribute("versao"));

            distribuicao.Versao = "1.02";
            eventos.Versao = "1.02";
            using var consultaNsu = new ConsultarDistribuicaoNFSeNSU(distribuicao,
                CriarConfiguracao(TipoAmbiente.Homologacao, Servico.NFSeConsultarDistribuicaoNFSeNSU));
            using var consultaEventos = new ConsultaEventosNFSeChaveAcesso(eventos,
                CriarConfiguracao(TipoAmbiente.Homologacao, Servico.NFSeConsultarEventosNFSeChaveAcesso));

            Assert.Equal("1.02", consultaNsu.Configuracoes.SchemaVersao);
            Assert.Equal("1.02", consultaEventos.Configuracoes.SchemaVersao);
        }

        private static XmlDocument CarregarXml(string versao, string arquivo)
        {
            var xml = new XmlDocument();
            xml.Load(Path.Combine(@"..\..\..\NFSe\Resources\NACIONAL", versao, arquivo));
            return xml;
        }

        private static Configuracao CriarConfiguracao(TipoAmbiente ambiente, Servico operacao) => new Configuracao
        {
            TipoDFe = TipoDFe.NFSe,
            CodigoMunicipio = 1001058,
            TipoAmbiente = ambiente,
            Servico = operacao,
            SchemaVersao = "1.01"
        };

        private static ServicoNFSe CriarServico(Type tipo, XmlDocument xml, Configuracao configuracao) =>
            (ServicoNFSe)Activator.CreateInstance(tipo, xml, configuracao);

        private sealed class TransporteCaptura : IApiTransportExecutor
        {
            internal string UriCapturada { get; private set; }

            public TransportResponse Execute(TransportRequest request)
            {
                UriCapturada = request.RequestUri;
                var nfse = new XmlDocument();
                var raiz = nfse.AppendChild(nfse.CreateElement("NFSe", NfseNs.Ns));
                var info = raiz.AppendChild(nfse.CreateElement("infNFSe", NfseNs.Ns));
                info.AppendChild(nfse.CreateElement("nNFSe", NfseNs.Ns)).InnerText = "1";
                var json = JsonConvert.SerializeObject(new { nfseXmlGZipB64 = Compress.GZIPCompress(nfse) });
                return new TransportResponse
                {
                    StatusCode = HttpStatusCode.OK,
                    HttpResponseMessage = new HttpResponseMessage(HttpStatusCode.OK)
                    {
                        Content = new StringContent(json, Encoding.UTF8, "application/json")
                    }
                };
            }
        }
    }
}
