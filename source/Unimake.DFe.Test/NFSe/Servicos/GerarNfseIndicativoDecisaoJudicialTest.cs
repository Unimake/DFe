using System;
using System.Collections.Generic;
using System.IO;
using System.Xml;
using Unimake.Business.DFe.Servicos;
using Unimake.Business.DFe.Servicos.NFSe;
using Unimake.Business.DFe.Utility;
using Unimake.DFe.Test.NFSe.Utilitarios;
using Xunit;

namespace Unimake.DFe.Test.NFSe.Servicos
{
    /// <summary>
    /// Testar o serviço: GerarNfse
    /// </summary>
    public class GerarNfseIndicativoDecisaoJudicialTest
    {
        /// <summary>
        /// Monta o parâmetros, de forma dinâmica, para o cenário de testes
        /// </summary>
        public static IEnumerable<object[]> Parametros => TestUtility.PreparaDadosCenario("GerarNfseIndicativoDecisaoJudicial");

        /// <summary>
        /// Gerar Nfse Envio para saber se a conexão com o webservice está ocorrendo corretamente.
        /// </summary>
        /// <param name="tipoAmbiente">Ambiente para onde deve ser enviado o XML</param>
        [Theory]
        [Trait("DFe", "NFSe")]
        [MemberData(nameof(Parametros))]
        public void GerarNfseIndicativoDecisaoJudicial(TipoAmbiente tipoAmbiente, PadraoNFSe padraoNFSe, string versaoSchema, int codMunicipio)
        {
            var nacional102 = padraoNFSe == PadraoNFSe.NACIONAL && versaoSchema == "1.02";
            var conteudoXML = nacional102
                ? GerarNfseTest.CarregarXml102ParaIntegracao(tipoAmbiente, judicial: true)
                : CarregarXmlEnvio(padraoNFSe, versaoSchema);

            var configuracao = new Configuracao
            {
                TipoDFe = TipoDFe.NFSe,
                CertificadoDigital = PropConfig.CertificadoDigital,
                TipoAmbiente = tipoAmbiente,
                CodigoMunicipio = codMunicipio,
                Servico = Servico.NFSeGerarNfseIndicativoDecisaoJudicial,
                SchemaVersao = versaoSchema,
                MunicipioToken = "99n0556af8e4218e05b88e266fhca55be17b14a4495c269d1db0af57f925f04e77c38f9870842g5g60b6827a9fje8ec9", //Tem município que exige token, então já vamos deixar algo definido para que utilize nos padrões necessários durante o teste unitário. Não é obrigatório para todos os padrões e será utilizado somente nos que solicitam.
                MunicipioSenha = "123456",
                MunicipioUsuario = "01001001000113"
            };

            using var servico = new GerarNfse(conteudoXML, configuracao);
            if (nacional102)
            {
                servico.Executar();
                GerarNfseTest.VerificarAutorizacao102(servico.HttpStatusCode, servico.RetornoWSXML, servico.ResultErro?.Erro?.Codigo);
                return;
            }

            Assert.Multiple(() => TestUtility.AnalisaResultado(servico));
        }

        private static XmlDocument CarregarXmlEnvio(PadraoNFSe padrao, string versao)
        {
            var arquivo = Path.Combine(@"..\..\..\NFSe\Resources", padrao.ToString(), versao,
                "GerarNfseEnvio_IndicativoDecisaoJudicial-env-loterps.xml");
            Assert.True(File.Exists(arquivo), $"Arquivo {arquivo} não foi localizado.");
            var xml = new XmlDocument();
            xml.Load(arquivo);
            return xml;
        }
    }
}
