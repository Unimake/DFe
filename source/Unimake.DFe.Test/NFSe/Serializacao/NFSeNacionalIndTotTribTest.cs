using System.IO;
using System.Xml;
using Unimake.Business.DFe;
using Unimake.Business.DFe.Servicos;
using Unimake.Business.DFe.Utility;
using Unimake.Business.DFe.Xml.NFSe.NACIONAL;
using Xunit;

namespace Unimake.DFe.Test.NFSe.Serializacao
{
    [Trait("DFe", "NFSe")]
    public class NFSeNacionalIndTotTribTest
    {
        private const string Ns = "http://www.sped.fazenda.gov.br/nfse";

        [Theory]
        [InlineData(@"..\..\..\NFSe\Resources\NACIONAL\1.01\DPS-AjusteBC.xml", "NFSe.NACIONAL.DPS_v1.01.xsd")]
        [InlineData(@"..\..\..\NFSe\Resources\NACIONAL\1.02\GerarNfseEnvio-env-loterps.xml", "NFSe.NACIONAL.1.02.DPS_v1.02.xsd")]
        public void DeveValidarDpsDoMeiComIndicadorZeroERejeitarTotTribVazio(string caminho, string schema)
        {
            var dps = XMLUtility.Deserializar<DPS>(File.ReadAllText(caminho));
            dps.InfDPS.Prest.RegTrib.OpSimpNac = OptSimplesNacional.MEI;
            dps.InfDPS.Valores.Trib.TotTrib = new TotTrib { IndTotTrib = 0 };

            var xml = dps.GerarXML();
            var indicador = SelecionarIndicador(xml);
            Assert.Equal("0", indicador?.InnerText);

            var validadorComIndicador = new ValidarSchema();
            validadorComIndicador.Validar(xml, schema, Ns, PadraoNFSe.NACIONAL);
            Assert.True(validadorComIndicador.Success, validadorComIndicador.ErrorMessage);

            var relido = dps.LerXML<DPS>(xml);
            Assert.Equal("0", SelecionarIndicador(relido.GerarXML())?.InnerText);

            indicador.ParentNode.RemoveChild(indicador);
            var validadorSemIndicador = new ValidarSchema();
            validadorSemIndicador.Validar(xml, schema, Ns, PadraoNFSe.NACIONAL);
            Assert.False(validadorSemIndicador.Success);
            Assert.Contains("totTrib", validadorSemIndicador.ErrorMessage);
        }

        [Fact]
        public void DeveOmitirIndicadorQuandoApenasPercentualDoSimplesForInformado()
        {
            var dps = XMLUtility.Deserializar<DPS>(File.ReadAllText(@"..\..\..\NFSe\Resources\NACIONAL\1.01\GerarNfseEnvio-env-loterps.xml"));
            dps.InfDPS.Valores.Trib.TotTrib = new TotTrib { PTotTribSN = 4 };

            var xml = dps.GerarXML();
            Assert.Null(SelecionarIndicador(xml));

            var relido = dps.LerXML<DPS>(xml);
            Assert.Equal(4, relido.InfDPS.Valores.Trib.TotTrib.PTotTribSN);
            Assert.Null(SelecionarIndicador(relido.GerarXML()));
        }

        private static XmlNode SelecionarIndicador(XmlDocument xml)
        {
            var namespaces = new XmlNamespaceManager(xml.NameTable);
            namespaces.AddNamespace("nfse", Ns);
            return xml.SelectSingleNode("/nfse:DPS/nfse:infDPS/nfse:valores/nfse:trib/nfse:totTrib/nfse:indTotTrib", namespaces);
        }
    }
}
