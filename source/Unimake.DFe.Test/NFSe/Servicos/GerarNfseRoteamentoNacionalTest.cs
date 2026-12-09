using System;
using System.IO;
using System.Linq;
using System.Net;
using System.Security.Cryptography;
using System.Security.Cryptography.X509Certificates;
using System.Xml;
using Unimake.Business.DFe.Servicos;
using Unimake.Business.DFe.Servicos.NFSe;
using Unimake.Business.DFe.Xml.NFSe.NACIONAL;
using Xunit;
using Xunit.Sdk;

namespace Unimake.DFe.Test.NFSe.Servicos
{
    [Trait("DFe", "NFSe")]
    public class GerarNfseRoteamentoNacionalTest : IDisposable
    {
        private const string ProducaoLegada = "https://producao.example.test/nfse";
        private const string HomologacaoLegada = "https://homologacao.example.test/nfse";
        private const string Producao102 = "https://producao.example.test/1.02/nfse";
        private const string Homologacao102 = "https://homologacao.example.test/1.02/nfse";
        private readonly DirectoryInfo pasta = Directory.CreateTempSubdirectory();

        [Theory]
        [InlineData(TipoAmbiente.Producao, "1.01", ProducaoLegada)]
        [InlineData(TipoAmbiente.Homologacao, "1.01", HomologacaoLegada)]
        [InlineData(TipoAmbiente.Producao, "1.02", Producao102)]
        [InlineData(TipoAmbiente.Homologacao, "1.02", Homologacao102)]
        public void DeveSelecionarUriPelaVersaoDaDps(TipoAmbiente ambiente, string versao, string uriEsperada)
        {
            using var certificado = CriarCertificado();
            var configuracao = CriarConfiguracao(ambiente, certificado);

            var dps = CriarDps(ambiente, versao);
            _ = new GerarNfse(dps, configuracao);

            Assert.Equal(XmlConvert.ToString((int)ambiente), dps.DocumentElement["infDPS", NfseNs.Ns]["tpAmb", NfseNs.Ns].InnerText);
            Assert.Equal(versao, configuracao.SchemaVersao);
            Assert.Equal(uriEsperada, configuracao.RequestURI);
        }

        [Fact]
        public void DeveRecalcularRotaAoReutilizarConfiguracao()
        {
            using var certificado = CriarCertificado();
            var configuracao = CriarConfiguracao(TipoAmbiente.Homologacao, certificado);
            configuracao.SchemaVersao = "1.01";
            configuracao.Load(nameof(GerarNfse));
            configuracao.Definida = true;

            _ = new GerarNfse(CriarDps(TipoAmbiente.Homologacao, "1.02"), configuracao);
            Assert.Equal(Homologacao102, configuracao.RequestURI);

            configuracao.TipoAmbiente = TipoAmbiente.Producao;
            _ = new GerarNfse(CriarDps(TipoAmbiente.Producao, "1.02"), configuracao);
            Assert.Equal(Producao102, configuracao.RequestURI);

            _ = new GerarNfse(CriarDps(TipoAmbiente.Producao, "1.01"), configuracao);
            Assert.Equal(ProducaoLegada, configuracao.RequestURI);
        }

        [Theory]
        [InlineData(TipoAmbiente.Producao, "produção")]
        [InlineData(TipoAmbiente.Homologacao, "homologação")]
        public void DeveIndicarUrlAusenteNoAmbienteSelecionado(TipoAmbiente ambiente, string nomeAmbiente)
        {
            using var certificado = CriarCertificado();
            var configuracao = CriarConfiguracao(ambiente, certificado, "", "");
            _ = new GerarNfse(CriarDps(ambiente, "1.01"), configuracao);

            var erro = Assert.Throws<Exception>(() => new GerarNfse(CriarDps(ambiente, "1.02"), configuracao));

            Assert.Contains("1.02", erro.Message);
            Assert.Contains(nomeAmbiente, erro.Message);
            Assert.True(string.IsNullOrWhiteSpace(configuracao.RequestURI));
        }

        [Theory]
        [InlineData(TipoAmbiente.Homologacao, TipoAmbiente.Producao, "", Homologacao102, "produção")]
        [InlineData(TipoAmbiente.Producao, TipoAmbiente.Homologacao, Producao102, "", "homologação")]
        public void DeveRejeitarTrocaParaAmbienteSemUrlNaMesmaVersao(TipoAmbiente origem, TipoAmbiente destino,
            string urlProducao, string urlHomologacao, string nomeAmbiente)
        {
            using var certificado = CriarCertificado();
            var configuracao = CriarConfiguracao(origem, certificado, urlProducao, urlHomologacao);
            _ = new GerarNfse(CriarDps(origem, "1.02"), configuracao);
            var uriOrigem = configuracao.RequestURI;
            Assert.False(string.IsNullOrWhiteSpace(uriOrigem));

            configuracao.TipoAmbiente = destino;
            var erro = Assert.Throws<Exception>(() => new GerarNfse(CriarDps(destino, "1.02"), configuracao));

            Assert.Contains("1.02", erro.Message);
            Assert.Contains(nomeAmbiente, erro.Message);
            Assert.True(string.IsNullOrWhiteSpace(configuracao.RequestURI));

            configuracao.TipoAmbiente = origem;
            _ = new GerarNfse(CriarDps(origem, "1.02"), configuracao);
            Assert.Equal(uriOrigem, configuracao.RequestURI);
        }

        [Theory]
        [InlineData(TipoAmbiente.Homologacao, TipoAmbiente.Producao, "1", "2")]
        [InlineData(TipoAmbiente.Producao, TipoAmbiente.Homologacao, "2", "1")]
        public void DeveRejeitarAmbienteDivergenteNaDps102AntesDaAssinatura(TipoAmbiente ambienteConfigurado,
            TipoAmbiente ambienteXml, string tpAmbXml, string tpAmbConfigurado)
        {
            using var certificado = CriarCertificado();
            var urlProducao = ambienteConfigurado == TipoAmbiente.Homologacao ? "" : Producao102;
            var configuracao = CriarConfiguracao(ambienteConfigurado, certificado, urlProducao);
            var dps = CriarDps(ambienteXml, "1.02");

            var erro = Assert.Throws<Unimake.Exceptions.ValidarXMLException>(() => new GerarNfse(dps, configuracao));

            Assert.Contains($"tpAmb da DPS 1.02 ('{tpAmbXml}')", erro.Message);
            Assert.Contains($"ambiente configurado ({tpAmbConfigurado})", erro.Message);
            Assert.Empty(configuracao.RequestURI);
            Assert.Equal(0, dps.GetElementsByTagName("Signature", "http://www.w3.org/2000/09/xmldsig#").Count);
        }

        [Theory]
        [InlineData(false)]
        [InlineData(true)]
        public void DeveSelecionarCenariosNacionaisDeIntegracaoConformeAmbiente(bool producaoHabilitada)
        {
            var homologacao101 = new object[] { TipoAmbiente.Homologacao, PadraoNFSe.NACIONAL, "1.01", 1001058 };
            var homologacao102 = new object[] { TipoAmbiente.Homologacao, PadraoNFSe.NACIONAL, "1.02", 1001058 };
            var producao101 = new object[] { TipoAmbiente.Producao, PadraoNFSe.NACIONAL, "1.01", 1001058 };
            var outroPadrao = new object[] { TipoAmbiente.Producao, PadraoNFSe.GINFES, "3.01", 3509502 };
            var cenarios = GerarNfseTest.SelecionarCenarios(
                new[] { homologacao101, homologacao102, producao101, outroPadrao }, producaoHabilitada).ToArray();

            Assert.Equal(producaoHabilitada ? new[] { homologacao102, producao101, outroPadrao } : new[] { homologacao102, outroPadrao },
                cenarios);
        }

        [Fact]
        public void DeveAjustarAmbienteDaMassaDeIntegracaoNacional101()
        {
            var dps = GerarNfseTest.CarregarXmlEnvio(TipoAmbiente.Producao, PadraoNFSe.NACIONAL, "1.01");

            Assert.Equal("1.01", dps.DocumentElement.GetAttribute("versao"));
            Assert.Equal("1", dps.DocumentElement["infDPS", NfseNs.Ns]["tpAmb", NfseNs.Ns].InnerText);
        }

        [Theory]
        [InlineData(HttpStatusCode.BadRequest, "E0718")]
        [InlineData(HttpStatusCode.OK, null)]
        public void DeveReprovarRespostaSemNfseAutorizada(HttpStatusCode status, string codigo)
        {
            var retorno = new XmlDocument();
            retorno.LoadXml("<temp><tipoAmbiente>2</tipoAmbiente></temp>");

            var erro = Assert.Throws<TrueException>(() => GerarNfseTest.VerificarAutorizacao102(status, retorno, codigo));

            Assert.Contains($"HTTP {(int)status}", erro.Message);
            Assert.Contains(codigo ?? "indisponível", erro.Message);
        }

        [Fact]
        public void DeveAceitarNfseAutorizadaNoRetornoDaIntegracao102()
        {
            var retorno = new XmlDocument();
            retorno.LoadXml($"<NFSe xmlns=\"{NfseNs.Ns}\"><infNFSe Id=\"NFS{new string('1', 50)}\" /></NFSe>");

            GerarNfseTest.VerificarAutorizacao102(HttpStatusCode.Created, retorno, null);
        }

        [Theory]
        [InlineData(false, TipoAmbiente.Homologacao, "https://sefin.producaorestrita.nfse.gov.br/SefinNacional/decisao-judicial/nfse")]
        [InlineData(true, TipoAmbiente.Homologacao, "https://sefin.producaorestrita.nfse.gov.br/SefinNacional/decisao-judicial/nfse")]
        [InlineData(false, TipoAmbiente.Producao, "https://sefin.nfse.gov.br/v2/decisao-judicial/nfse")]
        [InlineData(true, TipoAmbiente.Producao, "https://sefin.nfse.gov.br/v2/decisao-judicial/nfse")]
        public void DeveRotearEAssinarDecisaoJudicial102(bool usarClasseLegada, TipoAmbiente ambiente, string urlEsperada)
        {
            using var certificado = CriarCertificado();
            var configuracao = new Configuracao
            {
                TipoDFe = TipoDFe.NFSe,
                CodigoMunicipio = 1001058,
                TipoAmbiente = ambiente,
                Servico = usarClasseLegada ? Servico.NFSeGerarNfse : Servico.NFSeGerarNfseIndicativoDecisaoJudicial,
                SchemaVersao = "1.01",
                CertificadoDigital = certificado
            };

            var xml = CarregarDecisaoJudicial();
            xml.GetElementsByTagName("tpAmb", NfseNs.Ns)[0].InnerText = XmlConvert.ToString((int)ambiente);
            using var servico = CriarServicoJudicial(xml, configuracao, usarClasseLegada);

            Assert.Equal("1.02", configuracao.SchemaVersao);
            Assert.Equal(urlEsperada, configuracao.RequestURI);
            Assert.Equal("xmlGZipB64", configuracao.WebActionProducao);
            const string ds = "http://www.w3.org/2000/09/xmldsig#";
            var nfse = servico.ConteudoXMLAssinado.DocumentElement;
            Assert.NotNull(nfse["Signature", ds]);
            Assert.NotNull(nfse["infNFSe", NfseNs.Ns]["DPS", NfseNs.Ns]["Signature", ds]);

        }

        [Theory]
        [InlineData(TipoAmbiente.Producao, "https://sefin.nfse.gov.br/v2/nfse")]
        [InlineData(TipoAmbiente.Homologacao, "https://sefin.producaorestrita.nfse.gov.br/SefinNacional/nfse")]
        public void DeveSelecionarRotaOficialDaEmissao102(TipoAmbiente ambiente, string urlEsperada)
        {
            using var certificado = CriarCertificado();
            var configuracao = new Configuracao
            {
                TipoDFe = TipoDFe.NFSe,
                CodigoMunicipio = 1001058,
                TipoAmbiente = ambiente,
                Servico = Servico.NFSeGerarNfse,
                CertificadoDigital = certificado
            };
            using var servico = new GerarNfse(CriarDps(ambiente, "1.02"), configuracao);
            Assert.Equal(urlEsperada, configuracao.RequestURI);
            Assert.Equal("dpsXmlGZipB64", configuracao.WebActionProducao);
        }

        [Fact]
        public void DeveBloquearProducaoJudicial102ComVersaoAlteradaEmConfiguracaoLegada()
        {
            using var certificado = CriarCertificado();
            var configuracao = CriarConfiguracao(TipoAmbiente.Producao, certificado, bloquearProducaoJudicial102: true);
            configuracao.Servico = Servico.NFSeGerarNfseIndicativoDecisaoJudicial;
            var legado = CarregarDecisaoJudicial("1.01");
            legado.GetElementsByTagName("tpAmb", NfseNs.Ns)[0].InnerText = "1";
            using var emissao101 = new GerarNfse(legado, configuracao);
            Assert.False(string.IsNullOrWhiteSpace(configuracao.RequestURIProducao));

            configuracao.SchemaVersao = "1.02";
            var atual = CarregarDecisaoJudicial();
            atual.GetElementsByTagName("tpAmb", NfseNs.Ns)[0].InnerText = "1";
            var erro = Assert.Throws<Exception>(() => new GerarNfse(atual, configuracao));

            Assert.Contains("produção", erro.Message);
            Assert.True(string.IsNullOrWhiteSpace(configuracao.RequestURI));
            Assert.Equal(0, atual.GetElementsByTagName("Signature", "http://www.w3.org/2000/09/xmldsig#").Count);
        }

        [Fact]
        public void DeveCarregarRotaJudicialAoReutilizarConfiguracaoDaEmissaoComum102()
        {
            using var certificado = CriarCertificado();
            var configuracao = CriarConfiguracao(TipoAmbiente.Homologacao, certificado);
            using var emissaoComum = new GerarNfse(CriarDps(TipoAmbiente.Homologacao, "1.02"), configuracao);
            Assert.Equal(Homologacao102, configuracao.RequestURI);
            Assert.Equal("dpsXmlGZipB64", configuracao.WebActionProducao);

            configuracao.Servico = Servico.NFSeGerarNfseIndicativoDecisaoJudicial;
            using var emissaoJudicial = new GerarNfse(CarregarDecisaoJudicial(), configuracao);

            Assert.EndsWith("/decisao-judicial/nfse", configuracao.RequestURI);
            Assert.Equal("xmlGZipB64", configuracao.WebActionProducao);
        }

        [Fact]
        public void DeveRejeitarNfseJudicial102NoServicoDeDps()
        {
            using var certificado = CriarCertificado();
            var configuracao = CriarConfiguracao(TipoAmbiente.Homologacao, certificado);

            var erro = Assert.Throws<Unimake.Exceptions.ValidarXMLException>(() =>
                new GerarNfse(CarregarDecisaoJudicial(), configuracao));

            Assert.Contains("raiz DPS", erro.Message);
        }

        private static GerarNfse CriarServicoJudicial(XmlDocument xml, Configuracao configuracao, bool usarClasseLegada)
        {
#pragma warning disable CS0618 // O ProgID legado continua disponível para os consumidores COM.
            return usarClasseLegada ? new GerarNfseIndicativoDecisaoJudicial(xml, configuracao) : new GerarNfse(xml, configuracao);
#pragma warning restore CS0618
        }

        private static XmlDocument CarregarDecisaoJudicial(string versao = "1.02")
        {
            var xml = new XmlDocument();
            xml.Load(Path.Combine(@"..\..\..\NFSe\Resources\NACIONAL", versao, "GerarNfseEnvio_IndicativoDecisaoJudicial-env-loterps.xml"));
            return xml;
        }

        [Fact]
        public void DeveExigirIndDestApenasNaVersao102()
        {
            using var certificado = CriarCertificado();
            var configuracao = CriarConfiguracao(TipoAmbiente.Homologacao, certificado);
            var dps = CriarDps(TipoAmbiente.Homologacao, "1.02");
            var infDps = dps.DocumentElement["infDPS", NfseNs.Ns];
            infDps.RemoveChild(infDps["indDest", NfseNs.Ns]);

            var erro = Assert.Throws<Unimake.Exceptions.ValidarXMLException>(() => new GerarNfse(dps, configuracao));
            Assert.Contains("indDest", erro.Message);

            var legado = CriarDps(TipoAmbiente.Homologacao, "1.01");
            infDps = legado.DocumentElement["infDPS", NfseNs.Ns];
            infDps.RemoveChild(infDps["indDest", NfseNs.Ns]);
            _ = new GerarNfse(legado, configuracao);
            Assert.Equal(HomologacaoLegada, configuracao.RequestURI);
        }

        private static XmlDocument CriarDps(TipoAmbiente ambiente, string versao)
        {
            var dps = GerarNfseTest.CarregarXmlEnvio(ambiente, PadraoNFSe.NACIONAL, "1.02");
            dps.DocumentElement.SetAttribute("versao", versao);
            return dps;
        }

        private Configuracao CriarConfiguracao(TipoAmbiente ambiente, X509Certificate2 certificado,
            string urlProducao102 = Producao102, string urlHomologacao102 = Homologacao102, bool bloquearProducaoJudicial102 = false)
        {
            var arquivo = Path.Combine(pasta.FullName, "NACIONAL.xml");
            var xml = new XmlDocument();
            xml.Load(@"..\..\..\..\.NET Standard\Unimake.Business.DFe\Servicos\Config\NFSe\NACIONAL.xml");
            var versaoConfiguracao = xml.DocumentElement["VersaoConfiguracao"] ??
                (XmlElement)xml.DocumentElement.PrependChild(xml.CreateElement("VersaoConfiguracao"));
            versaoConfiguracao.InnerText = "999999999999";
            var legado = xml.SelectSingleNode("//GerarNfse[@versao='1.01']");
            legado["RequestURIProducao"].InnerText = ProducaoLegada;
            legado["RequestURIHomologacao"].InnerText = HomologacaoLegada;
            var atual = xml.SelectSingleNode("//GerarNfse[@versao='1.02']");
            atual["RequestURIProducao"].InnerText = urlProducao102;
            atual["RequestURIHomologacao"].InnerText = urlHomologacao102;
            if (bloquearProducaoJudicial102)
            {
                xml.SelectSingleNode("//GerarNfseIndicativoDecisaoJudicial[@versao='1.02']")["RequestURIProducao"].InnerText = "";
            }
            xml.Save(arquivo);

            return new Configuracao
            {
                TipoDFe = TipoDFe.NFSe,
                TipoAmbiente = ambiente,
                CodigoMunicipio = 1001058,
                Servico = Servico.NFSeGerarNfse,
                CertificadoDigital = certificado,
                BuscarConfiguracaoPastaBase = true,
                PastaArquivoConfiguracao = pasta.FullName
            };
        }

        public void Dispose()
        {
            File.Delete(Path.Combine(pasta.FullName, "NACIONAL.xml"));
            pasta.Delete();
        }

        private static X509Certificate2 CriarCertificado()
        {
            using var rsa = RSA.Create(2048);
            var pedido = new CertificateRequest("CN=Roteamento NFSe offline", rsa, HashAlgorithmName.SHA256, RSASignaturePadding.Pkcs1);
            return pedido.CreateSelfSigned(DateTimeOffset.UtcNow.AddDays(-1), DateTimeOffset.UtcNow.AddDays(1));
        }
    }
}
