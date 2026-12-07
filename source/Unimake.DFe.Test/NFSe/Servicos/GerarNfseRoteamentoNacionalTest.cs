using System;
using System.IO;
using System.Security.Cryptography;
using System.Security.Cryptography.X509Certificates;
using Unimake.Business.DFe.Servicos;
using Unimake.Business.DFe.Servicos.NFSe;
using Unimake.Business.DFe.Xml.NFSe.NACIONAL;
using Xunit;

namespace Unimake.DFe.Test.NFSe.Servicos
{
    [Trait("DFe", "NFSe")]
    public class GerarNfseRoteamentoNacionalTest
    {
        private const string ProducaoLegada = "https://producao.example.test/nfse";
        private const string HomologacaoLegada = "https://homologacao.example.test/nfse";
        private const string ProducaoNT009 = "https://producao.example.test/nt009/nfse";
        private const string HomologacaoNT009 = "https://homologacao.example.test/nt009/nfse";

        [Theory]
        [InlineData(TipoAmbiente.Producao, "<finNFSe>0</finNFSe>", ProducaoNT009)]
        [InlineData(TipoAmbiente.Homologacao, "<n:finNFSe>0</n:finNFSe>", HomologacaoNT009)]
        [InlineData(TipoAmbiente.Producao, "", ProducaoLegada)]
        [InlineData(TipoAmbiente.Homologacao, "<IBSCBS><finNFSe>0</finNFSe></IBSCBS>", HomologacaoLegada)]
        [InlineData(TipoAmbiente.Homologacao, "<finNFSe xmlns=\"urn:outro\">0</finNFSe>", HomologacaoLegada)]
        public void DeveSelecionarUriDeAcordoComODps(TipoAmbiente ambiente, string complemento, string uriEsperada)
        {
            using var certificado = CriarCertificado();
            var configuracao = CarregarConfiguracao(ambiente, certificado, HomologacaoNT009);

            _ = new GerarNfse(CriarDps(ambiente, complemento), configuracao);

            Assert.Equal(uriEsperada, configuracao.RequestURI);
        }

        [Fact]
        public void DeveRecalcularRotaAoReutilizarConfiguracao()
        {
            using var certificado = CriarCertificado();
            var configuracao = CarregarConfiguracao(TipoAmbiente.Homologacao, certificado, HomologacaoNT009);

            _ = new GerarNfse(CriarDps(TipoAmbiente.Homologacao, "<finNFSe>0</finNFSe>"), configuracao);
            Assert.Equal(HomologacaoNT009, configuracao.RequestURI);

            _ = new GerarNfse(CriarDps(TipoAmbiente.Homologacao, ""), configuracao);
            Assert.Equal(HomologacaoLegada, configuracao.RequestURI);
        }

        [Fact]
        public void DeveIndicarUrlAusenteNoAmbienteSelecionado()
        {
            var configuracao = CarregarConfiguracao(TipoAmbiente.Homologacao, null, "");

            var erro = Assert.Throws<InvalidOperationException>(() =>
                new GerarNfse(CriarDps(TipoAmbiente.Homologacao, "<finNFSe>0</finNFSe>"), configuracao));

            Assert.Contains("NT 009", erro.Message);
            Assert.Contains("Homologacao", erro.Message);
        }

        private static string CriarDps(TipoAmbiente ambiente, string complemento) =>
            $"""
            <DPS versao="1.01" xmlns="{NfseNs.Ns}" xmlns:n="{NfseNs.Ns}">
                <infDPS Id="DPS41069021234567800001000001000000000000001">
                    <tpAmb>{(int)ambiente}</tpAmb>
                    {complemento}
                </infDPS>
            </DPS>
            """;

        private static Configuracao CarregarConfiguracao(TipoAmbiente ambiente, X509Certificate2 certificado, string homologacaoNT009)
        {
            var pasta = Directory.CreateTempSubdirectory();
            var arquivo = Path.Combine(pasta.FullName, "NACIONAL.xml");
            try
            {
                File.WriteAllText(arquivo, $"""
                    <Configuracoes>
                        <VersaoConfiguracao>999999999999</VersaoConfiguracao>
                        <Servicos ID="NFSe">
                            <GerarNfse versao="1.01">
                                <RequestURIProducao>{ProducaoLegada}</RequestURIProducao>
                                <RequestURIHomologacao>{HomologacaoLegada}</RequestURIHomologacao>
                                <RequestURIProducaoNT009>{ProducaoNT009}</RequestURIProducaoNT009>
                                <RequestURIHomologacaoNT009>{homologacaoNT009}</RequestURIHomologacaoNT009>
                            </GerarNfse>
                        </Servicos>
                    </Configuracoes>
                    """);
                var configuracao = new Configuracao
                {
                    TipoDFe = TipoDFe.NFSe,
                    TipoAmbiente = ambiente,
                    CodigoMunicipio = 1001058,
                    Servico = Servico.NFSeGerarNfse,
                    SchemaVersao = "1.01",
                    CertificadoDigital = certificado,
                    BuscarConfiguracaoPastaBase = true,
                    PastaArquivoConfiguracao = pasta.FullName
                };

                configuracao.Load(nameof(GerarNfse));
                configuracao.Definida = true;
                return configuracao;
            }
            finally
            {
                File.Delete(arquivo);
                pasta.Delete();
            }
        }

        private static X509Certificate2 CriarCertificado()
        {
            using var rsa = RSA.Create(2048);
            var pedido = new CertificateRequest("CN=Roteamento NFSe offline", rsa, HashAlgorithmName.SHA256, RSASignaturePadding.Pkcs1);
            return pedido.CreateSelfSigned(DateTimeOffset.UtcNow.AddDays(-1), DateTimeOffset.UtcNow.AddDays(1));
        }
    }
}
