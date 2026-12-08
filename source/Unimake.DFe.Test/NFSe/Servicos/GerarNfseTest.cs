using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Net;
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
        /// Monta os cenários dos serviços configurados. A emissão nacional em produção exige
        /// UNIMAKE_DFE_TEST_NFSE_GERAR_PRODUCAO=true.
        /// </summary>
        public static IEnumerable<object[]> Parametros => SelecionarCenarios(TestUtility.PreparaDadosCenario("GerarNfse"),
            string.Equals(Environment.GetEnvironmentVariable("UNIMAKE_DFE_TEST_NFSE_GERAR_PRODUCAO"), "true", StringComparison.OrdinalIgnoreCase));

        // O endpoint compartilhado de homologação nacional está habilitado para emissão 1.02.
        internal static IEnumerable<object[]> SelecionarCenarios(IEnumerable<object[]> cenarios, bool producaoNacionalHabilitada) =>
            cenarios.Where(cenario => (PadraoNFSe)cenario[1] != PadraoNFSe.NACIONAL ||
                ((TipoAmbiente)cenario[0] == TipoAmbiente.Homologacao && (string)cenario[2] == "1.02") ||
                ((TipoAmbiente)cenario[0] == TipoAmbiente.Producao && producaoNacionalHabilitada));

        /// <summary>
        /// Gerar Nfse Envio para saber se a conexão com o webservice está ocorrendo corretamente.
        /// </summary>
        /// <param name="tipoAmbiente">Ambiente para onde deve ser enviado o XML</param>
        [Theory]
        [Trait("DFe", "NFSe")]
        [MemberData(nameof(Parametros))]
        public void GerarNfse(TipoAmbiente tipoAmbiente, PadraoNFSe padraoNFSe, string versaoSchema, int codMunicipio)
        {
            var nacional102 = padraoNFSe == PadraoNFSe.NACIONAL && versaoSchema == "1.02";
            var conteudoXML = nacional102
                ? CarregarXml102ParaIntegracao(tipoAmbiente, judicial: false)
                : CarregarXmlEnvio(tipoAmbiente, padraoNFSe, versaoSchema);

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

            using var gerarNfse = new GerarNfse(conteudoXML, configuracao);
            if (nacional102)
            {
                gerarNfse.Executar();
                VerificarAutorizacao102(gerarNfse.HttpStatusCode, gerarNfse.RetornoWSXML, gerarNfse.ResultErro?.Erro?.Codigo);
                return;
            }

            Assert.Multiple(() => TestUtility.AnalisaResultado(gerarNfse));
        }

        internal static XmlDocument CarregarXml102ParaIntegracao(TipoAmbiente tipoAmbiente, bool judicial)
        {
            var documento = judicial ? "NFSE_JUDICIAL" : "DPS";
            var variavel = $"UNIMAKE_DFE_TEST_NFSE_102_{documento}_{tipoAmbiente.ToString().ToUpperInvariant()}";
            var arquivo = Environment.GetEnvironmentVariable(variavel);
            Assert.SkipWhen(string.IsNullOrWhiteSpace(arquivo),
                $"Configure {variavel} com o caminho de um XML 1.02 cujo emitente possa ser representado pelo certificado de teste.");
            Assert.True(File.Exists(arquivo), $"O arquivo indicado por {variavel} não foi localizado.");

            var xml = new XmlDocument();
            xml.Load(arquivo);
            var raiz = xml.DocumentElement;
            Assert.Equal(judicial ? "NFSe" : "DPS", raiz.LocalName);
            Assert.Equal(NfseNs.Ns, raiz.NamespaceURI);
            Assert.Equal("1.02", raiz.GetAttribute("versao"));
            var dps = judicial ? raiz["infNFSe", NfseNs.Ns]?["DPS", NfseNs.Ns] : raiz;
            Assert.Equal(XmlConvert.ToString((int)tipoAmbiente), dps?["infDPS", NfseNs.Ns]?["tpAmb", NfseNs.Ns]?.InnerText);
            return xml;
        }

        internal static void VerificarAutorizacao102(HttpStatusCode status, XmlDocument retorno, string codigoErro)
        {
            var raiz = retorno?.DocumentElement;
            var id = raiz?.LocalName == "NFSe" && raiz.NamespaceURI == NfseNs.Ns
                ? raiz["infNFSe", NfseNs.Ns]?.GetAttribute("Id")
                : null;
            var http = (int)status;
            var codigo = string.IsNullOrWhiteSpace(codigoErro) || codigoErro == "0" ? "indisponível" : codigoErro;
            Assert.True(http >= 200 && http < 300 && id?.Length == 53 && id.StartsWith("NFS", StringComparison.Ordinal),
                $"A SEFIN não retornou uma NFS-e autorizada para a emissão 1.02. HTTP {http}. Código de retorno {codigo}.");
        }

        internal static XmlDocument CarregarXmlEnvio(TipoAmbiente tipoAmbiente, PadraoNFSe padraoNFSe, string versaoSchema)
        {
            var arquivo = Path.Combine(@"..\..\..\NFSe\Resources", padraoNFSe.ToString(), versaoSchema, "GerarNfseEnvio-env-loterps.xml");
            Assert.True(File.Exists(arquivo), $"Arquivo {arquivo} não foi localizado.");

            var xml = new XmlDocument();
            xml.Load(arquivo);
            if (padraoNFSe == PadraoNFSe.NACIONAL)
            {
                xml.DocumentElement["infDPS", NfseNs.Ns]["tpAmb", NfseNs.Ns].InnerText = XmlConvert.ToString((int)tipoAmbiente);
            }

            return xml;
        }
    }
}
