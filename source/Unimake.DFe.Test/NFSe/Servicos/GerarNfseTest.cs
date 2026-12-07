using System.Collections.Generic;
using System.IO;
using System.Xml;
using Unimake.Business.DFe.Servicos;
using Unimake.Business.DFe.Servicos.NFSe;
using Unimake.Business.DFe.Xml.NFSe.NACIONAL;
using Unimake.DFe.Test.NFSe.Utilitarios;
using Xunit;

namespace Unimake.DFe.Test.NFSe.Servicos
{
    /// <summary>
    /// Testar o serviço: GerarNfse
    /// </summary>
    public class GerarNfseTest
    {
        /// <summary>
        /// Monta o parâmetros, de forma dinâmica, para o cenário de testes
        /// </summary>
        public static IEnumerable<object[]> Parametros => TestUtility.PreparaDadosCenario("GerarNfse");

        /// <summary>
        /// Gerar Nfse Envio para saber se a conexão com o webservice está ocorrendo corretamente.
        /// </summary>
        /// <param name="tipoAmbiente">Ambiente para onde deve ser enviado o XML</param>
        [Theory]
        [Trait("DFe", "NFSe")]
        [MemberData(nameof(Parametros))]
        public void GerarNfse(TipoAmbiente tipoAmbiente, PadraoNFSe padraoNFSe, string versaoSchema, int codMunicipio)
        {
            var nomeXMLEnvio = "GerarNfseEnvio-env-loterps.xml";
            var arqXML = "..\\..\\..\\NFSe\\Resources\\" + padraoNFSe.ToString() + "\\" + versaoSchema + "\\" + nomeXMLEnvio;

            Assert.True(File.Exists(arqXML), "Arquivo " + arqXML + " não foi localizado.");

            var conteudoXML = new XmlDocument();
            conteudoXML.Load(arqXML);

            const string namespaceNFSe = NfseNs.Ns;
            var raiz = conteudoXML.DocumentElement;
            if (padraoNFSe == PadraoNFSe.NACIONAL &&
                raiz?.LocalName == "DPS" && raiz.NamespaceURI == namespaceNFSe &&
                raiz["infDPS", namespaceNFSe]?["finNFSe", namespaceNFSe] != null)
            {
                var configuracaoRota = new Configuracao
                {
                    TipoDFe = TipoDFe.NFSe,
                    TipoAmbiente = tipoAmbiente,
                    CodigoMunicipio = codMunicipio,
                    Servico = Servico.NFSeGerarNfse,
                    SchemaVersao = versaoSchema
                };
                configuracaoRota.Load(nameof(GerarNfse));

                var uriNT009 = tipoAmbiente == TipoAmbiente.Homologacao
                    ? configuracaoRota.RequestURIHomologacaoNT009
                    : configuracaoRota.RequestURIProducaoNT009;
                Assert.SkipWhen(string.IsNullOrWhiteSpace(uriNT009),
                    $"A URL de emissão da NFS-e Nacional para a NT 009 não está configurada para o ambiente {tipoAmbiente}.");
            }

            var configuracao = new Configuracao
            {
                TipoDFe = TipoDFe.NFSe,
                CertificadoDigital = PropConfig.CertificadoDigital,
                TipoAmbiente = tipoAmbiente,
                CodigoMunicipio = codMunicipio,
                Servico = Servico.NFSeGerarNfse,
                SchemaVersao = versaoSchema,
                MunicipioToken = "99n0556af8e4218e05b88e266fhca55be17b14a4495c269d1db0af57f925f04e77c38f9870842g5g60b6827a9fje8ec9", //Tem município que exige token, então já vamos deixar algo definido para que utilize nos padrões necessários durante o teste unitário. Não é obrigatório para todos os padrões e será utilizado somente nos que solicitam.
                MunicipioSenha = "123456",
                MunicipioUsuario = "01001001000113"
            };

            var gerarNfse = new GerarNfse(conteudoXML, configuracao);

            Assert.Multiple(() => TestUtility.AnalisaResultado(gerarNfse));
        }
    }
}
