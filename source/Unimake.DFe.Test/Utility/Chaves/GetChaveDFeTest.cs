using System.IO;
using System.Linq;
using System.Xml;
using System.Xml.Linq;
using Unimake.Business.DFe;
using Unimake.Business.DFe.Servicos;
using Unimake.Business.DFe.Utility;
using Xunit;

namespace Unimake.DFe.Test.Utility.Chaves
{
    [Trait("Utility", "ChaveDFe")]
    public class GetChaveDFeTest
    {
        [Theory]
        [InlineData(TipoDFe.NFe, "NFe/Resources/35240411111111111111550010000011111000001119-Nfe.xml", "35240411111111111111550010000011111000001119")]
        [InlineData(TipoDFe.NFCe, "NFe/Resources/99999999999999999999999999999999999999999999-procNFe.xml", "31200999999999999999650010000002491999999990")]
        [InlineData(TipoDFe.NFe, "NFe/Resources/enviNFe.xml", "11170706117473000150550010000000011123456781")]
        [InlineData(TipoDFe.CTe, "CTe/Resources/4_00_CTe_ModalAereo.xml", "11201206117473000150570010000000011000000019")]
        [InlineData(TipoDFe.CTe, "CTe/Resources/4_00_CTe_ModalAquaviario.xml", "11201206117473000150570010000000011000000019")]
        [InlineData(TipoDFe.CTe, "CTe/Resources/4_00_CTe_ModalDutoviario.xml", "11201206117473000150570010000000011000000019")]
        [InlineData(TipoDFe.CTe, "CTe/Resources/4_00_CTe_ModalFerroviario.xml", "11201206117473000150570010000000011000000019")]
        [InlineData(TipoDFe.CTe, "CTe/Resources/4_00_CTe_ModalMultiModal.xml", "11201206117473000150570010000000011000000019")]
        [InlineData(TipoDFe.CTe, "CTe/Resources/4_00_CTe_ModalRodoviario.xml", "11201206117473000150570010000000011000000019")]
        [InlineData(TipoDFe.CTe, "CTeSimp/Resources/CTeSimp.xml", "50230500000000000000570010000008611099999999")]
        [InlineData(TipoDFe.CTe, "CTeSimp/Resources/CTeSimp_AtualizacaoSchemas.xml", "50230500000000000000570010000008611099999999")]
        [InlineData(TipoDFe.CTeOS, "CTeOS/Resources/4_00_CTeOS_ModalRodoOS.xml", "11201206117473000150670010000000011000000011")]
        [InlineData(TipoDFe.MDFe, "MDFe/Resources/enviMDFe_ModalAereo.xml", "50170800000000000000580010000011311421039561")]
        [InlineData(TipoDFe.NF3e, "NF3e/Resources/procNF3e.xml", "41241106117473000150661230000000011014896575")]
        [InlineData(TipoDFe.NFCom, "NFCom/Resources/nfcom.xml", "41250306117473000150620010000001231012345675")]
        [InlineData(TipoDFe.BPe, "BPe/Resources/BPe_AtualizacaoSchemas.xml", "35260712345678000195630010000000011234567890")]
        [InlineData(TipoDFe.BPe, "BPe/Resources/BPeTA_AtualizacaoSchemas.xml", "35260712345678000195630010000000011234567890")]
        [InlineData(TipoDFe.BPe, "BPe/Resources/bpeTMProc.xml", "35260712345678000195630010000000011234567890")]
        [InlineData(TipoDFe.NFeABI, "NFeABI/Resources/NFeABI-minima.xml", "41260912345678000123770010000000011012345670")]
        [InlineData(TipoDFe.NFGas, "NFGas/Resources/nfgasProc.xml", "35260512345678000195760010000000100000001000")]
        [InlineData(TipoDFe.NFSe, "NFSe/Resources/NACIONAL/1.01/ConsultarNfseEnvio-ped-sitnfse.xml", "99999999999999999999999999999999999999999999999999")]
        [InlineData(TipoDFe.NFSe, "NFSe/Resources/NACIONAL/1.02/GerarNfseEnvio_IndicativoDecisaoJudicial-env-loterps.xml", "410690221234567800019500000000000001261000001A1Z20")]
        public void ExtrairChaveCompletaDoDocumento(TipoDFe tipo, string arquivo, string esperada)
        {
            Assert.Equal(esperada, XMLUtility.GetChaveDFe(LerRecurso(arquivo), tipo));
        }

        [Theory]
        [InlineData(TipoDFe.NFGas, "NFGas/Resources/nfgas-atualizacao-schema.xml", "infNFGas", "NFGas", "41260912345678000123760010000000011012345677")]
        [InlineData(TipoDFe.NFCe, "NFe/Resources/RTC/NFCe_CST550.xml", "infNFe", "NFe", "41260206117473000150653000000000011002222229")]
        [InlineData(TipoDFe.DCe, "DCe/Resources/dce.xml", "infDCe", "DCe", "35260500000000000199599000000000110012345671")]
        public void PreservarTodosOsCaracteresDoId(TipoDFe tipo, string arquivo, string grupo, string prefixo, string esperada)
        {
            var documento = XDocument.Parse(LerRecurso(arquivo));
            documento.Descendants().First(elemento => elemento.Name.LocalName == grupo)
                .SetAttributeValue("Id", prefixo + esperada);

            Assert.Equal(esperada, XMLUtility.GetChaveDFe(documento.ToString(), tipo));
        }

        [Fact]
        public void ExtrairChaveAlfanumericaDeNFeABIValida()
        {
            const string esperada = "41260912ABC34501DE35770010000000011012345671";
            var documento = new XmlDocument();
            documento.LoadXml(LerRecurso("NFeABI/Resources/NFeABI-minima.xml"));
            var ns = documento.DocumentElement.NamespaceURI;
            var namespaces = new XmlNamespaceManager(documento.NameTable);
            namespaces.AddNamespace("abi", ns);

            var inf = (XmlElement)documento.SelectSingleNode("/abi:NFeABI/abi:infNFeABI", namespaces);
            inf.SetAttribute("Id", "NFeABI" + esperada);
            inf.SelectSingleNode("abi:emit/abi:CNPJ", namespaces).InnerText = "12ABC34501DE35";
            inf.SelectSingleNode("abi:ide/abi:cDV", namespaces).InnerText = "1";

            var schema = new ValidarSchema();
            schema.Validar(documento, "NFeABI.NFeABI_v1.00.xsd", ns);

            Assert.True(schema.Success, schema.ErrorMessage);
            Assert.Equal(esperada, XMLUtility.GetChaveDFe(documento.OuterXml, TipoDFe.NFeABI));
        }

        [Theory]
        [InlineData(TipoDFe.CFe)]
        [InlineData(TipoDFe.SAT)]
        public void ExtrairChaveDoCupomFiscal(TipoDFe tipo)
        {
            const string chave = "35260212345678000123599000000000110012345678";
            var xml = $"<CFe><infCFe Id='CFe{chave}' /></CFe>";

            Assert.Equal(chave, XMLUtility.GetChaveDFe(xml, tipo));
        }

        [Fact]
        public void RetornarNuloParaNfseMunicipal()
        {
            const string xml = """
                <NFSe xmlns="http://www.abrasf.org.br/nfse.xsd">
                  <infNFSe Id="NFS410690221234567800019500000000000001261000001A1Z20" />
                </NFSe>
                """;

            Assert.Null(XMLUtility.GetChaveDFe(xml, TipoDFe.NFSe));
        }

        [Fact]
        public void IgnorarIdDeOutrosElementosEDeOutroNamespace()
        {
            const string esperada = "41260206117473000150653000000000011002222229";
            var xml = $"""
                <n:NFe xmlns:n="http://www.portalfiscal.inf.br/nfe" xmlns:x="urn:outro">
                  <x:infNFe Id="NFe00000000000000000000000000000000000000000000" />
                  <outro Id="NFe11111111111111111111111111111111111111111111" />
                  <n:infNFe Id = 'NFe{esperada}' />
                </n:NFe>
                """;

            Assert.Equal(esperada, XMLUtility.GetChaveDFe(xml, TipoDFe.NFCe));
        }

        [Fact]
        public void PreservarDeteccaoAutomaticaDaNFCe()
        {
            var xml = LerRecurso("NFe/Resources/RTC/NFCe_CST550.xml");

            Assert.Equal("32250611697594000310650010001990211010238838", XMLUtility.GetChaveDFe(xml));
        }

        [Theory]
        [InlineData("<NFCom><infNFCom /></NFCom>")]
        [InlineData("<NFCom><infNFCom Id='NFCom1234' /></NFCom>")]
        [InlineData("<Evento><infEvento Id='NFCom41250306117473000150620010000001231012345675' /></Evento>")]
        public void RetornarNuloQuandoDocumentoNaoTemChave(string xml)
        {
            Assert.Null(XMLUtility.GetChaveDFe(xml, TipoDFe.NFCom));
        }

        [Fact]
        public void RejeitarXmlComDtd()
        {
            const string xml = "<!DOCTYPE NFe [<!ENTITY chave '41260206117473000150653000000000011002222229'>]>"
                + "<NFe><infNFe Id='NFe&chave;' /></NFe>";

            Assert.Throws<XmlException>(() => XMLUtility.GetChaveDFe(xml, TipoDFe.NFCe));
        }

        private static string LerRecurso(string caminho) =>
            File.ReadAllText(Path.Combine("..", "..", "..", caminho));
    }
}
