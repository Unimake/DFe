using System;
using System.Collections.Generic;
using System.Linq;
using System.Xml;
using System.Xml.Linq;
using Unimake.Business.DFe;
using Unimake.Business.DFe.Servicos;
using Unimake.Business.DFe.Utility;
using Unimake.Business.DFe.Xml.NFe;
using Xunit;
using NotaFiscal = Unimake.Business.DFe.Xml.NFe.NFe;

namespace Unimake.DFe.Test.NFe.Serializacao
{
    [Trait("DFe", "NFe")]
    public class ICMS90Test
    {
        private static readonly XNamespace Ns = "http://www.portalfiscal.inf.br/nfe";

        [Theory]
        [InlineData("PR000001", false)]
        [InlineData("PR00000001", true)]
        public void SerializaSeteTagsNaOrdemDoLeiaute(string codigoBeneficio, bool nfce)
        {
            var icms = CriarICMSProprio();
            icms.PRedBC = 10;
            icms.CBenefRBC = codigoBeneficio;
            icms.VICMSOp = 18.25;
            icms.PDif = 25.125;
            icms.VICMSDif = 4.59;
            icms.VBCFCP = 100;
            icms.PFCP = 2;
            icms.VFCP = 2;
            icms.PFCPDif = 50.125;
            icms.VFCPDif = 1;
            icms.VFCPEfet = 1;
            icms.ModBCST = ModalidadeBaseCalculoICMSST.MargemValorAgregado;
            icms.VBCST = 150;
            icms.PICMSST = 18;
            icms.VICMSST = 9;

            var xml = CriarLote(icms, nfce).GerarXML();

            var esperado = new (string Nome, string Valor)[]
            {
                ("orig", "0"), ("CST", "90"), ("modBC", "3"), ("vBC", "100.00"),
                ("pRedBC", "10.0000"), ("cBenefRBC", codigoBeneficio), ("pICMS", "18.0000"),
                ("vICMSOp", "18.25"), ("pDif", "25.1250"), ("vICMSDif", "4.59"),
                ("vICMS", "18.00"), ("vBCFCP", "100.00"), ("pFCP", "2.0000"), ("vFCP", "2.00"),
                ("pFCPDif", "50.1250"), ("vFCPDif", "1.00"), ("vFCPEfet", "1.00"),
                ("modBCST", "4"), ("vBCST", "150.00"), ("pICMSST", "18.0000"), ("vICMSST", "9.00")
            };
            Assert.Equal(esperado.Select(campo => (Ns + campo.Nome, campo.Valor)), Campos(GrupoICMS90(xml)));
            ValidarLote(xml);
        }

        [Fact]
        public void LeXMLComSeteTagsERegravaOsValores()
        {
            var entrada = XDocument.Parse(CriarLote(CriarICMSProprio()).GerarXML().OuterXml);
            var grupo = GrupoICMS90(entrada);
            grupo.Element(Ns + "pICMS").AddBeforeSelf(new XElement(Ns + "cBenefRBC", "PR000001"));
            grupo.Element(Ns + "vICMS").AddBeforeSelf(
                new XElement(Ns + "vICMSOp", "18.25"),
                new XElement(Ns + "pDif", "25.1250"),
                new XElement(Ns + "vICMSDif", "4.59"));
            grupo.Add(new XElement(Ns + "pFCPDif", "50.1250"),
                new XElement(Ns + "vFCPDif", "1.10"), new XElement(Ns + "vFCPEfet", "0.90"));

            var lido = XMLUtility.Deserializar<EnviNFe>(entrada.ToString(SaveOptions.DisableFormatting));
            var icms = lido.NFe[0].InfNFeField.Det[0].Imposto.ICMS.ICMS90;

            Assert.Equal("PR000001", icms.CBenefRBC);
            Assert.Equal(18.25, icms.VICMSOp);
            Assert.Equal(25.125, icms.PDif);
            Assert.Equal(4.59, icms.VICMSDif);
            Assert.Equal(50.125, icms.PFCPDif);
            Assert.Equal(1.10, icms.VFCPDif);
            Assert.Equal(0.90, icms.VFCPEfet);
            var regravado = lido.GerarXML();
            Assert.Equal(Campos(grupo), Campos(GrupoICMS90(regravado)));
            ValidarLote(regravado);
        }

        [Theory]
        [InlineData("abc")]
        [InlineData("12abc")]
        [InlineData("1,25")]
        [InlineData("NaN")]
        [InlineData("-1")]
        public void RejeitaPercentualDeDiferimentoInvalidoNaLeitura(string percentual)
        {
            var entrada = XDocument.Parse(CriarLote(CriarICMSProprio()).GerarXML().OuterXml);
            GrupoICMS90(entrada).Element(Ns + "vICMS").AddBeforeSelf(
                new XElement(Ns + "vICMSOp", "18.00"),
                new XElement(Ns + "pDif", percentual),
                new XElement(Ns + "vICMSDif", "0.00"));

            var erro = Assert.Throws<XmlException>(
                () => XMLUtility.Deserializar<EnviNFe>(entrada.ToString(SaveOptions.DisableFormatting)));
            Assert.Contains("<pDif>", erro.Message);
            var formato = Assert.IsType<FormatException>(erro.GetBaseException());
            Assert.Contains($"valor '{percentual}' inválido para PDif", formato.Message);
        }

        [Theory]
        [InlineData(null)]
        [InlineData("")]
        [InlineData("   ")]
        public void PreservaXMLSemCamposNovos(string codigoBeneficio)
        {
            var icms = CriarICMSProprio();
            icms.CBenefRBC = codigoBeneficio;

            var xml = CriarLote(icms).GerarXML();

            Assert.Equal(new[] { "orig", "CST", "modBC", "vBC", "pICMS", "vICMS" },
                GrupoICMS90(xml).Elements().Select(tag => tag.Name.LocalName));
            Assert.Equal(new[] { "0", "90", "3", "100.00", "18.0000", "18.00" },
                GrupoICMS90(xml).Elements().Select(tag => tag.Value));
            ValidarLote(xml);
        }

        [Fact]
        public void PreservaICMS90SomenteComOrigemECST()
        {
            var xml = CriarLote(new ICMS90()).GerarXML();

            Assert.Equal(new[] { "orig", "CST" }, GrupoICMS90(xml).Elements().Select(tag => tag.Name.LocalName));
            ValidarLote(xml);
        }

        [Theory]
        [InlineData(null)]
        [InlineData(0.0)]
        public void DistingueFcpEfetivoAusenteEZeroComDiferimentosZerados(double? fcpEfetivo)
        {
            var icms = CriarICMSProprio();
            icms.VICMSOp = 0;
            icms.PDif = 0;
            icms.VICMSDif = 0;
            icms.PFCPDif = 0;
            icms.VFCPDif = 0;
            icms.VFCPEfet = ValorOpcional(fcpEfetivo);

            var xml = CriarLote(icms).GerarXML();
            var grupo = GrupoICMS90(xml);

            Assert.Equal("0.00", grupo.Element(Ns + "vICMSOp")?.Value);
            Assert.Equal("0.0000", grupo.Element(Ns + "pDif")?.Value);
            Assert.Equal("0.00", grupo.Element(Ns + "vICMSDif")?.Value);
            Assert.Equal("0.0000", grupo.Element(Ns + "pFCPDif")?.Value);
            Assert.Equal("0.00", grupo.Element(Ns + "vFCPDif")?.Value);
            Assert.Equal(fcpEfetivo.HasValue ? "0.00" : null, grupo.Element(Ns + "vFCPEfet")?.Value);
            Assert.Null(grupo.Element(Ns + "vBCFCP"));
            ValidarLote(xml);

            var lido = XMLUtility.Deserializar<EnviNFe>(xml);
            Assert.Equal(ValorOpcional(fcpEfetivo), lido.NFe[0].InfNFeField.Det[0].Imposto.ICMS.ICMS90.VFCPEfet);
            Assert.Equal(Campos(grupo), Campos(GrupoICMS90(lido.GerarXML())));
        }

        [Theory]
        [InlineData(0.0, null, null)]
        [InlineData(null, 0.0, 0.0)]
        [InlineData(0.0, null, 0.0)]
        [InlineData(0.0, 0.0, null)]
        public void RejeitaDiferimentoParcialDoICMS(double? operacao, double? percentual, double? diferido)
        {
            var icms = CriarICMSProprio();
            icms.VICMSOp = ValorOpcional(operacao);
            icms.PDif = ValorOpcional(percentual);
            icms.VICMSDif = ValorOpcional(diferido);
            VerificarErro(icms, "informe vICMSOp, pDif e vICMSDif em conjunto");
        }

        [Theory]
        [InlineData(0.0, null, null)]
        [InlineData(null, 0.0, null)]
        [InlineData(null, null, 0.0)]
        public void RejeitaDiferimentoParcialDoFCP(double? percentual, double? diferido, double? efetivo)
        {
            var icms = CriarICMSProprio();
            icms.PFCPDif = ValorOpcional(percentual);
            icms.VFCPDif = ValorOpcional(diferido);
            icms.VFCPEfet = ValorOpcional(efetivo);
            VerificarErro(icms, "informe pFCPDif e vFCPDif em conjunto");
        }

        [Fact]
        public void CampoNumericoAuxiliarEmBrancoNaoCompletaSequencia()
        {
            var icms = CriarICMSProprio();
            icms.VICMSOp = 0;
            icms.PDifField = " ";
            icms.VICMSDif = 0;
            Assert.Equal(ValorOpcional(null), icms.PDif);
            VerificarErro(icms, "informe vICMSOp, pDif e vICMSDif em conjunto");
        }

        [Fact]
        public void CamposNovosExigemModalidadeDoICMSProprio()
        {
            VerificarErro(new ICMS90 { CBenefRBC = "PR000001" }, "informe modBC");
            VerificarErro(new ICMS90 { VICMSOp = 0, PDif = 0, VICMSDif = 0 }, "informe modBC");
            VerificarErro(new ICMS90 { PFCPDif = 0, VFCPDif = 0 }, "informe modBC");
        }

#if INTEROP
        private static double ValorOpcional(double? valor) => valor ?? -1;
#else
        private static double? ValorOpcional(double? valor) => valor;
#endif

        private static ICMS90 CriarICMSProprio() => new()
        {
            Orig = OrigemMercadoria.Nacional,
            ModBC = ModalidadeBaseCalculoICMS.ValorOperacao,
            VBC = 100,
            PICMS = 18,
            VICMS = 18
        };

        private static EnviNFe CriarLote(ICMS90 icms, bool nfce = true)
        {
            var recurso = new XmlDocument();
            recurso.Load(@"..\..\..\NFe\Resources\99999999999999999999999999999999999999999999-procNFe.xml");
            var nfe = XMLUtility.Deserializar<NotaFiscal>(recurso.GetElementsByTagName("NFe")[0].OuterXml);
            if (nfce)
            {
                nfe.InfNFeSupl.QrCode = "https://www.exemplo.gov.br/qrcode?p=41250899999999999900000000000000009000000000|3|2|01|0.00|1|12345678901|YWJjZA==";
            }
            else
            {
                nfe.InfNFeField.Ide.Mod = ModeloDFe.NFe;
                nfe.InfNFeSupl = null;
            }
            nfe.InfNFeField.Det[0].Imposto.ICMS = new ICMS { ICMS90 = icms };
            return new EnviNFe { Versao = "4.00", IdLote = "1", IndSinc = SimNao.Sim, NFe = new List<NotaFiscal> { nfe } };
        }

        private static XElement GrupoICMS90(XmlDocument xml) => GrupoICMS90(XDocument.Parse(xml.OuterXml));

        private static XElement GrupoICMS90(XDocument xml)
        {
            return xml.Element(Ns + "enviNFe")?.Element(Ns + "NFe")?.Element(Ns + "infNFe")
                ?.Element(Ns + "det")?.Element(Ns + "imposto")?.Element(Ns + "ICMS")?.Element(Ns + "ICMS90")
                ?? throw new InvalidOperationException("ICMS90 ausente no caminho esperado do lote.");
        }

        private static (XName Nome, string Valor)[] Campos(XElement grupo) =>
            grupo.Elements().Select(tag => (tag.Name, tag.Value)).ToArray();

        private static void VerificarErro(ICMS90 icms, string mensagem)
        {
            var erro = Assert.Throws<InvalidOperationException>(() => CriarLote(icms).GerarXML());
            Assert.Contains(mensagem, erro.GetBaseException().Message);
        }

        private static void ValidarLote(XmlDocument xml)
        {
            foreach (var schema in new[] { "NFe.enviNFe_v4.00.xsd", "NFe.enviNFe_v4.00_monofasia_legado.xsd" })
            {
                var validacao = new ValidarSchema();
                validacao.Validar(xml, schema, Ns.NamespaceName);
                Assert.True(validacao.Success, $"{schema}: {validacao.ErrorMessage}");
            }
        }
    }
}
