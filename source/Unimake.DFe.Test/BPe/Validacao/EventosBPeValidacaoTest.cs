using System;
using System.Security.Cryptography;
using System.Security.Cryptography.X509Certificates;
using System.Xml;
using Unimake.Business.DFe;
using Unimake.Business.DFe.Servicos;
using Xunit;

namespace Unimake.DFe.Test.BPe.Validacao
{
    public class EventosBPeValidacaoTest
    {
        private static XmlDocument LerEvento(string codigo)
        {
            var xml = new XmlDocument();
            var arquivo = codigo switch
            {
                "110130" => "eventoBPe-110130-confirmacao-embarque.xml",
                "110131" => "eventoBPe-110131-cancelamento-confirmacao-embarque.xml",
                "110301" => "eventoBPe-110301-canc-vinc-pgto.xml",
                "112140" => "eventoBPe-112140-fornecimento-nao-realizado.xml",
                "412140" => "eventoBPe-412140-tributacao-sn.xml",
                "412141" => "eventoBPe-412141-canc-tributacao-sn.xml",
                _ => throw new ArgumentOutOfRangeException(nameof(codigo))
            };
            xml.Load(System.IO.Path.Combine(@"..\..\..\BPe\Resources", arquivo));
            return xml;
        }

        private static ValidarEstruturaXML.ResultadoValidacao Validar(XmlDocument xml)
        {
            using (var rsa = RSA.Create(2048))
            {
                var request = new CertificateRequest("CN=EventosBPeValidacaoTest", rsa,
                    HashAlgorithmName.SHA256, RSASignaturePadding.Pkcs1);

                using (var certificado = request.CreateSelfSigned(DateTimeOffset.UtcNow.AddDays(-1), DateTimeOffset.UtcNow.AddDays(1)))
                {
                    var configuracao = new Configuracao
                    {
                        TipoDFe = TipoDFe.BPe,
                        TipoAmbiente = TipoAmbiente.Homologacao,
                        CodigoUF = 35,
                        PadraoNFSe = PadraoNFSe.None,
                        CertificadoDigital = certificado
                    };

                    return new ValidarEstruturaXML().ValidarServico(xml, configuracao);
                }
            }
        }

        [Theory]
        [Trait("DFe", "BPe")]
        [InlineData("412140")]
        [InlineData("412141")]
        [InlineData("110301")]
        [InlineData("112140")]
        [InlineData("110130")]
        [InlineData("110131")]
        public void DeveValidarEventoPeloCatalogoCentralizado(string codigo)
        {
            var xml = LerEvento(codigo);
            var resultado = Validar(xml);

            Assert.True(resultado.Validado, resultado.MensagemRetorno);
            Assert.Equal("1", resultado.StatusValidacao);
            Assert.Same(xml, resultado.XmlAssinado);
        }

        [Theory]
        [Trait("DFe", "BPe")]
        [InlineData("412140")]
        [InlineData("412141")]
        [InlineData("112140")]
        [InlineData("110130")]
        [InlineData("110131")]
        public void DeveRejeitarPayloadInvalidoPeloSchemaEspecifico(string codigo)
        {
            var xml = LerEvento(codigo);
            xml.GetElementsByTagName("nProt", "http://www.portalfiscal.inf.br/bpe")[0].InnerText = "INVALIDO";

            var resultado = Validar(xml);

            Assert.False(resultado.Validado);
            Assert.Contains("Erro ao validar schema específico:", resultado.MensagemRetorno);
            Assert.Contains("nProt", resultado.MensagemRetorno);
            Assert.Contains("INVALIDO", resultado.MensagemRetorno);
        }

        [Theory]
        [Trait("DFe", "BPe")]
        [InlineData("412140")]
        [InlineData("412141")]
        public void DeveRejeitarEnvelopeInvalidoPeloSchemaGeral(string codigo)
        {
            var xml = LerEvento(codigo);
            xml.GetElementsByTagName("nSeqEvento", "http://www.portalfiscal.inf.br/bpe")[0].InnerText = "1000";

            var resultado = Validar(xml);

            Assert.False(resultado.Validado);
            Assert.Contains("Erro ao validar schema geral:", resultado.MensagemRetorno);
            Assert.Contains("nSeqEvento", resultado.MensagemRetorno);
        }
    }
}
