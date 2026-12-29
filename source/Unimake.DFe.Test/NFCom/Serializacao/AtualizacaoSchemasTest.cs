using System;
using System.Collections.Generic;
using System.Globalization;
using System.IO;
using System.Xml;
using Unimake.Business.DFe;
using Unimake.Business.DFe.Servicos;
using Unimake.Business.DFe.Utility;
using Unimake.Business.DFe.Xml.NFCom;
using Xunit;
using ModeloNFCom = Unimake.Business.DFe.Xml.NFCom.NFCom;

namespace Unimake.DFe.Test.NFCom.Serializacao
{
    public class AtualizacaoSchemasTest
    {
        private const string NamespaceNFCom = "http://www.portalfiscal.inf.br/nfcom";
        private const string ArquivoModelo = @"..\..\..\NFCom\Resources\NFCom_AtualizacaoSchemas.xml";
        private const string EmailValido = "contato+nfcom@sub.example.com";

        private static ModeloNFCom LerModelo() => XMLUtility.Deserializar<ModeloNFCom>(File.ReadAllText(ArquivoModelo));

        private static XmlNode Selecionar(XmlDocument xml, string caminho)
        {
            var namespaces = new XmlNamespaceManager(xml.NameTable);
            namespaces.AddNamespace("n", NamespaceNFCom);
            return xml.SelectSingleNode(caminho, namespaces);
        }

        private static void Validar(XmlDocument xml, string schema = "NFCom.nfcom_v1.00.xsd")
        {
            var validador = new ValidarSchema();
            validador.Validar(xml, schema, NamespaceNFCom);
            Assert.True(validador.Success, validador.ErrorMessage);
        }

        private static ModeloNFCom CriarModeloComEmails(string emailOpcional)
        {
            var modelo = LerModelo();
            var inf = modelo.InfNFCom;
            inf.Emit.EnderEmit.Email = emailOpcional;
            inf.Dest.EnderDest.Email = emailOpcional;
            inf.GFat = new GFat
            {
                CompetFat = "202610",
                DVencFatField = "2026-10-20",
                CodBarras = "1234567890",
                EnderCorresp = new EnderCorresp
                {
                    XLgr = "RUA EXEMPLO",
                    Nro = "1",
                    XBairro = "CENTRO",
                    CMun = "4106902",
                    XMun = "CURITIBA",
                    CEP = "80000000",
                    UF = UFBrasil.PR,
                    Email = emailOpcional
                }
            };
            inf.GRespTec = new GRespTec
            {
                CNPJ = "00000000000000",
                XContato = "CONTATO TESTE",
                Email = EmailValido,
                Fone = "41999999999"
            };
            return modelo;
        }

        [Theory]
        [Trait("DFe", "NFCom")]
        [InlineData(EmailValido)]
        [InlineData(null)]
        public void EmailsValidosPreservamOsGruposEOmissaoDosOpcionais(string emailOpcional)
        {
            var modelo = CriarModeloComEmails(emailOpcional);
            var xml = modelo.GerarXML();
            Validar(xml);

            const string caminho = "/n:NFCom/n:infNFCom";
            Assert.Equal(emailOpcional, Selecionar(xml, caminho + "/n:emit/n:enderEmit/n:email")?.InnerText);
            Assert.Equal(emailOpcional, Selecionar(xml, caminho + "/n:dest/n:enderDest/n:email")?.InnerText);
            Assert.Equal(emailOpcional, Selecionar(xml, caminho + "/n:gFat/n:enderCorresp/n:email")?.InnerText);
            Assert.Equal(EmailValido, Selecionar(xml, caminho + "/n:gRespTec/n:email")?.InnerText);

            var processada = CriarNFComProcessada(modelo).GerarXML();
            Validar(processada, "NFCom.procNFCom_v1.00.xsd");
            var inf = XMLUtility.Deserializar<NFComProc>(processada).NFCom.InfNFCom;
            Assert.Equal(emailOpcional, inf.Emit.EnderEmit.Email);
            Assert.Equal(emailOpcional, inf.Dest.EnderDest.Email);
            Assert.Equal(emailOpcional, inf.GFat.EnderCorresp.Email);
            Assert.Equal(EmailValido, inf.GRespTec.Email);
        }

        [Theory]
        [Trait("DFe", "NFCom")]
        [InlineData("n:emit/n:enderEmit", "nome sobrenome@example.com")]
        [InlineData("n:dest/n:enderDest", "contato@sub .example.com")]
        [InlineData("n:gFat/n:enderCorresp", "contato@example.c")]
        [InlineData("n:gRespTec", "contato@example.com@teste")]
        public void SchemaRejeitaEmailInvalidoNoGrupoInformado(string grupo, string email)
        {
            var original = CriarModeloComEmails(EmailValido).GerarXML();
            var caminho = $"/n:NFCom/n:infNFCom/{grupo}/n:email";
            Selecionar(original, caminho).InnerText = email;

            var modelo = XMLUtility.Deserializar<ModeloNFCom>(original);
            var xml = modelo.GerarXML();
            Assert.Equal(email, Selecionar(xml, caminho)?.InnerText);
            ValidarRejeicaoDeEmail(xml, "NFCom.nfcom_v1.00.xsd");

            var processada = CriarNFComProcessada(modelo).GerarXML();
            Assert.Equal(email, Selecionar(processada, "/n:nfcomProc" + caminho)?.InnerText);
            ValidarRejeicaoDeEmail(processada, "NFCom.procNFCom_v1.00.xsd");
        }

        private static void ValidarRejeicaoDeEmail(XmlDocument xml, string schema)
        {
            var validador = new ValidarSchema();
            validador.Validar(xml, schema, NamespaceNFCom);
            Assert.False(validador.Success);
            Assert.Contains("email", validador.ErrorMessage);
        }

        [Fact]
        [Trait("DFe", "NFCom")]
        public void NovoLeiautePreservaConteudoNoRoundTrip()
        {
            var original = new XmlDocument();
            original.Load(ArquivoModelo);
            Validar(original);

            var modelo = XMLUtility.Deserializar<ModeloNFCom>(original);
            Assert.Equal(4106902, modelo.InfNFCom.Assinante.CMunPrinc);
            Assert.Equal(80.12345678m, modelo.InfNFCom.Det[0].Prod.VItemLiq);
            Assert.Equal(80.12345678m, modelo.InfNFCom.Det[0].Prod.VProdLiq);
            Assert.Equal(80.12d, modelo.InfNFCom.Total.VProdLiq);
            Assert.Equal(18.25d, modelo.InfNFCom.Det[0].Imposto.GICMSPrevistoPagtoAntecip.VICMSPrevisto);
            Assert.Equal(100.12d, modelo.InfNFCom.Det[0].GProcRef.GIBSCBS.VBC);
            Assert.Equal(0.10d, modelo.InfNFCom.Det[0].GProcRef.GIBSCBS.VIBSUF);
            Assert.Equal(0d, modelo.InfNFCom.Det[0].GProcRef.GIBSCBS.VIBSMun);
            Assert.Equal(0.90d, modelo.InfNFCom.Det[0].GProcRef.GIBSCBS.VCBS);
            Assert.Equal(2, modelo.InfNFCom.Assinante.TerminaisAdicionais.Count);
            Assert.Equal(2, modelo.InfNFCom.Det[0].GProcRef.GProc.Count);

            var gerado = modelo.GerarXML();
            Assert.Equal(original.InnerText, gerado.InnerText);
            Assert.Equal(gerado.InnerText, XMLUtility.Deserializar<ModeloNFCom>(gerado).GerarXML().InnerText);
            Validar(gerado);
        }

        [Theory]
        [Trait("DFe", "NFCom")]
        [InlineData(0)]
        [InlineData(4106902)]
        public void MunicipioPrincipalPreservaAusenciaOrdemETerminaisAdicionais(int municipio)
        {
            var modelo = LerModelo();
            modelo.InfNFCom.Assinante.CMunPrinc = municipio;
            var xml = modelo.GerarXML();
            var campo = Selecionar(xml, "/n:NFCom/n:infNFCom/n:assinante/n:cMunPrinc");
            Assert.Equal(municipio > 0, campo != null);
            if (campo != null)
            {
                Assert.Equal("cUFPrinc", campo.PreviousSibling.LocalName);
                Assert.Equal("NroTermAdic", campo.NextSibling.LocalName);
            }
            var lido = XMLUtility.Deserializar<ModeloNFCom>(xml);
            Assert.Equal(municipio, lido.InfNFCom.Assinante.CMunPrinc);
            Assert.Equal(2, lido.InfNFCom.Assinante.TerminaisAdicionais.Count);
            Validar(xml);
        }

        [Theory]
        [Trait("DFe", "NFCom")]
        [InlineData(null)]
        [InlineData("0.00")]
        [InlineData("1234567890123.12345678")]
        public void ValoresLiquidosDoItemPreservamAusenciaZeroPrecisaoEOrdem(string valor)
        {
            var modelo = LerModelo();
            decimal? numero = valor == null ? (decimal?)null : decimal.Parse(valor, CultureInfo.InvariantCulture);
#if INTEROP
            var numeroEsperado = numero ?? -1;
#else
            var numeroEsperado = numero;
#endif
            modelo.InfNFCom.Det[0].Prod.VItemLiq = numeroEsperado;
            modelo.InfNFCom.Det[0].Prod.VProdLiq = numeroEsperado;
            var xml = modelo.GerarXML();
            var item = Selecionar(xml, "/n:NFCom/n:infNFCom/n:det/n:prod/n:vItemLiq");
            var produto = Selecionar(xml, "/n:NFCom/n:infNFCom/n:det/n:prod/n:vProdLiq");
            Assert.Equal(numero.HasValue, item != null);
            Assert.Equal(numero.HasValue, produto != null);
            if (numero.HasValue)
            {
                Assert.Equal(valor, item.InnerText);
                Assert.Equal(valor, produto.InnerText);
                Assert.Equal("vProd", item.PreviousSibling.LocalName);
                Assert.Same(produto, item.NextSibling);
                Assert.Equal("dExpiracao", produto.NextSibling.LocalName);
            }
            var lido = XMLUtility.Deserializar<ModeloNFCom>(xml);
            Assert.Equal(numeroEsperado, lido.InfNFCom.Det[0].Prod.VItemLiq);
            Assert.Equal(numeroEsperado, lido.InfNFCom.Det[0].Prod.VProdLiq);
            Validar(xml);
        }

        [Theory]
        [Trait("DFe", "NFCom")]
        [InlineData(null)]
        [InlineData(0d)]
        [InlineData(100.25d)]
        public void TotalLiquidoPreservaAusenciaZeroEOrdem(double? valor)
        {
            var modelo = LerModelo();
#if INTEROP
            var valorEsperado = valor ?? -1;
#else
            var valorEsperado = valor;
#endif
            modelo.InfNFCom.Total.VProdLiq = valorEsperado;
            var xml = modelo.GerarXML();
            var campo = Selecionar(xml, "/n:NFCom/n:infNFCom/n:total/n:vProdLiq");
            Assert.Equal(valor.HasValue, campo != null);
            if (campo != null)
            {
                Assert.Equal(valor.Value.ToString("F2", CultureInfo.InvariantCulture), campo.InnerText);
                Assert.Equal("vProd", campo.PreviousSibling.LocalName);
                Assert.Equal("ICMSTot", campo.NextSibling.LocalName);
            }
            Assert.Equal(valorEsperado, XMLUtility.Deserializar<ModeloNFCom>(xml).InfNFCom.Total.VProdLiq);
            Validar(xml);
        }

        [Theory]
        [Trait("DFe", "NFCom")]
        [InlineData(0d)]
        [InlineData(125.25d)]
        public void ICMSPrevistoSerializaAlternativaComZero(double valor)
        {
            var modelo = LerModelo();
            modelo.InfNFCom.Det[0].Imposto.GICMSPrevistoPagtoAntecip.VICMSPrevisto = valor;
            var xml = modelo.GerarXML();
            var grupo = Selecionar(xml, "/n:NFCom/n:infNFCom/n:det/n:imposto/n:gICMSPrevistoPagtoAntecip");
            Assert.NotNull(grupo);
            Assert.Equal(valor.ToString("F2", CultureInfo.InvariantCulture), grupo.FirstChild.InnerText);
            Assert.Null(Selecionar(xml, "/n:NFCom/n:infNFCom/n:det/n:imposto/n:ICMS00"));
            Assert.Equal(valor, XMLUtility.Deserializar<ModeloNFCom>(xml).InfNFCom.Det[0].Imposto.GICMSPrevistoPagtoAntecip.VICMSPrevisto);
            Validar(xml);
        }

        [Theory]
        [Trait("DFe", "NFCom")]
        [InlineData(false)]
        [InlineData(true)]
        public void IBSCBSDoProcessoPreservaAusenciaZeroEOrdem(bool informar)
        {
            var modelo = LerModelo();
            modelo.InfNFCom.Det[0].GProcRef.GIBSCBS = informar ? new GIBSCBSProcRef() : null;
            var xml = modelo.GerarXML();
            var grupo = Selecionar(xml, "/n:NFCom/n:infNFCom/n:det/n:gProcRef/n:gIBSCBS");
            Assert.Equal(informar, grupo != null);
            if (grupo != null)
            {
                Assert.Equal("vProd", grupo.PreviousSibling.LocalName);
                Assert.Equal("gProc", grupo.NextSibling.LocalName);
                Assert.Equal(4, grupo.ChildNodes.Count);
                Assert.Equal("vBC", grupo.ChildNodes[0].LocalName);
                Assert.Equal("vIBSUF", grupo.ChildNodes[1].LocalName);
                Assert.Equal("vIBSMun", grupo.ChildNodes[2].LocalName);
                Assert.Equal("vCBS", grupo.ChildNodes[3].LocalName);
                foreach (XmlNode filho in grupo.ChildNodes)
                {
                    Assert.Equal("0.00", filho.InnerText);
                    Assert.Equal(NamespaceNFCom, filho.NamespaceURI);
                }
            }
            Assert.Equal(informar, XMLUtility.Deserializar<ModeloNFCom>(xml).InfNFCom.Det[0].GProcRef.GIBSCBS != null);
            Assert.Null(Selecionar(xml, "/n:NFCom/n:infNFCom/n:det/n:imposto/n:IBSCBS/n:gIBSCBS"));
            Validar(xml);
        }

        [Theory]
        [Trait("DFe", "NFCom")]
        [InlineData("ICMS20")]
        [InlineData("ICMS40")]
        [InlineData("ICMS51")]
        [InlineData("ICMS90")]
        [InlineData("ICMSUFDest")]
        public void BeneficiosFiscaisRespeitamComprimentosOitoEDez(string grupo)
        {
            foreach (var codigo in new[] { "PR123456", "PR12345678", "PR1234567", "PR12345", "PR123456789", "PR12 456" })
            {
                var modelo = LerModelo();
                var imposto = new Imposto();
                switch (grupo)
                {
                    case "ICMS20":
                        imposto.ICMS20 = new ICMS20 { CST = "20", VICMSDeson = 1, CBenef = codigo };
                        break;
                    case "ICMS40":
                        imposto.ICMS40 = new ICMS40 { CST = "40", VICMSDeson = 1, CBenef = codigo };
                        break;
                    case "ICMS51":
                        imposto.ICMS51 = new ICMS51 { CST = "51", VICMSDeson = 1, CBenef = codigo };
                        break;
                    case "ICMS90":
                        imposto.ICMS90 = new ICMS90 { CST = "90", VICMSDeson = 1, CBenef = codigo };
                        break;
                    case "ICMSUFDest":
                        imposto.ICMS00 = new ICMS00 { CST = "00" };
                        imposto.ICMSUFDest = new List<ICMSUFDest> { new ICMSUFDest { CUFDest = UFBrasil.PR, CBenefUFDest = codigo } };
                        break;
                }
                modelo.InfNFCom.Det[0].Imposto = imposto;
                var xml = modelo.GerarXML();
                var validador = new ValidarSchema();
                validador.Validar(xml, "NFCom.nfcom_v1.00.xsd", NamespaceNFCom);
                var valido = codigo == "PR123456" || codigo == "PR12345678";
                Assert.True(validador.Success == valido, validador.ErrorMessage);
                if (!valido)
                {
                    Assert.Contains(grupo == "ICMSUFDest" ? "cBenefUFDest" : "cBenef", validador.ErrorMessage);
                }
                var lido = XMLUtility.Deserializar<ModeloNFCom>(xml).GerarXML();
                Assert.Equal(codigo, Selecionar(lido, "/n:NFCom/n:infNFCom/n:det/n:imposto/n:" + grupo + "/n:" + (grupo == "ICMSUFDest" ? "cBenefUFDest" : "cBenef")).InnerText);
            }
        }

        [Theory]
        [Trait("DFe", "NFCom")]
        [InlineData(true)]
        [InlineData(false)]
        public void SchemaRejeitaSequenciaLiquidaIncompleta(bool informarUnitario)
        {
            var modelo = LerModelo();
#if INTEROP
            modelo.InfNFCom.Det[0].Prod.VItemLiq = informarUnitario ? 0 : -1;
            modelo.InfNFCom.Det[0].Prod.VProdLiq = informarUnitario ? -1 : 0;
#else
            modelo.InfNFCom.Det[0].Prod.VItemLiq = informarUnitario ? (decimal?)0 : null;
            modelo.InfNFCom.Det[0].Prod.VProdLiq = informarUnitario ? null : (decimal?)0;
#endif
            var validador = new ValidarSchema();
            validador.Validar(modelo.GerarXML(), "NFCom.nfcom_v1.00.xsd", NamespaceNFCom);
            Assert.False(validador.Success);
            Assert.Contains(informarUnitario ? "vProdLiq" : "vItemLiq", validador.ErrorMessage);
        }

        [Fact]
        [Trait("DFe", "NFCom")]
        public void SchemaRejeitaICMSPrevistoComOutraAlternativaDeICMS()
        {
            var modelo = LerModelo();
            modelo.InfNFCom.Det[0].Imposto.ICMS00 = new ICMS00 { CST = "00" };
            var validador = new ValidarSchema();
            validador.Validar(modelo.GerarXML(), "NFCom.nfcom_v1.00.xsd", NamespaceNFCom);
            Assert.False(validador.Success);
            Assert.Contains("gICMSPrevistoPagtoAntecip", validador.ErrorMessage);
        }

        [Fact]
        [Trait("DFe", "NFCom")]
        public void NFComProcessadaTambemPreservaNovosGrupos()
        {
            var xml = CriarNFComProcessada(LerModelo()).GerarXML();
            var lido = XMLUtility.Deserializar<NFComProc>(xml);
            Assert.Equal(80.12345678m, lido.NFCom.InfNFCom.Det[0].Prod.VItemLiq);
            Assert.NotNull(lido.NFCom.InfNFCom.Det[0].Imposto.GICMSPrevistoPagtoAntecip);
            Assert.Equal(100.12d, lido.NFCom.InfNFCom.Det[0].GProcRef.GIBSCBS.VBC);
            Assert.Equal(xml.InnerText, lido.GerarXML().InnerText);
            Validar(xml, "NFCom.procNFCom_v1.00.xsd");
        }

        [Fact]
        [Trait("DFe", "NFCom")]
        public void CashbackMunicipioEValoresFinaisSaoPreservadosNaNotaENoProcessamento()
        {
            var modelo = LerModelo();
            var inf = modelo.InfNFCom;
            inf.Ide.IndCashBackPrePago = IndicadorCashBackPrePago.DevolucaoCashBackPrePago;
            var produto = inf.Det[0].Prod;
            produto.VDesc = 1d;
            produto.VDescLiq = 0d;
            produto.VDescFinal = 1.25d;
            produto.VOutro = 2d;
            produto.VOutroLiq = 2.50d;
            produto.VOutroFinal = 2.75d;
            produto.VItemFinal = 101.12345678m;
            produto.VProdFinal = 0m;
            produto.CMunTer = "4106902";
            inf.Total.VProdFinal = 101.12345678m;
            inf.Total.VDescLiq = 0d;
            inf.Total.VDescFinal = 1.25d;
            inf.Total.VOutroLiq = 2.50d;
            inf.Total.VOutroFinal = 2.75d;

            var xml = modelo.GerarXML();
            Validar(xml);
            const string caminho = "/n:NFCom/n:infNFCom";
            Assert.Equal("1", Selecionar(xml, caminho + "/n:ide/n:indCashBackPrePago")?.InnerText);
            Assert.Equal("4106902", Selecionar(xml, caminho + "/n:det/n:prod/n:cMunTer")?.InnerText);
            Assert.Equal("101.12345678", Selecionar(xml, caminho + "/n:det/n:prod/n:vItemFinal")?.InnerText);
            Assert.Equal("0.00", Selecionar(xml, caminho + "/n:det/n:prod/n:vProdFinal")?.InnerText);
            Assert.Equal("101.12345678", Selecionar(xml, caminho + "/n:total/n:vProdFinal")?.InnerText);
            Assert.Equal("0.00", Selecionar(xml, caminho + "/n:det/n:prod/n:vDescLiq")?.InnerText);
            Assert.Equal("0.00", Selecionar(xml, caminho + "/n:total/n:vDescLiq")?.InnerText);

            var lido = XMLUtility.Deserializar<ModeloNFCom>(xml);
            VerificarCamposDeCashback(lido.InfNFCom);
            Assert.Equal(xml.InnerText, lido.GerarXML().InnerText);

            var processada = CriarNFComProcessada(modelo).GerarXML();
            Validar(processada, "NFCom.procNFCom_v1.00.xsd");
            var processadaLida = XMLUtility.Deserializar<NFComProc>(processada);
            VerificarCamposDeCashback(processadaLida.NFCom.InfNFCom);
            Assert.Equal(processada.InnerText, processadaLida.GerarXML().InnerText);
        }

        [Fact]
        [Trait("DFe", "NFCom")]
        public void CamposDeCashbackSaoOmitidosQuandoAusentes()
        {
            var xml = LerModelo().GerarXML();
            foreach (var campo in new[] { "indCashBackPrePago", "cMunTer", "vItemFinal", "vProdFinal",
                "vDescLiq", "vDescFinal", "vOutroLiq", "vOutroFinal" })
            {
                Assert.Empty(xml.GetElementsByTagName(campo, NamespaceNFCom));
            }
            Validar(xml);
        }

        [Theory]
        [Trait("DFe", "NFCom")]
        [InlineData(true)]
        [InlineData(false)]
        public void SchemaRejeitaSequenciaFinalIncompleta(bool informarUnitario)
        {
            var modelo = LerModelo();
            var produto = modelo.InfNFCom.Det[0].Prod;
            if (informarUnitario)
            {
                produto.VItemFinal = 0m;
            }
            else
            {
                produto.VProdFinal = 0m;
            }

            var validador = new ValidarSchema();
            validador.Validar(modelo.GerarXML(), "NFCom.nfcom_v1.00.xsd", NamespaceNFCom);
            Assert.False(validador.Success);
            Assert.Contains(informarUnitario ? "vProdFinal" : "vItemFinal", validador.ErrorMessage);
        }

        private static void VerificarCamposDeCashback(InfNFCom inf)
        {
            Assert.Equal(IndicadorCashBackPrePago.DevolucaoCashBackPrePago, inf.Ide.IndCashBackPrePago);
            var produto = inf.Det[0].Prod;
            Assert.Equal("4106902", produto.CMunTer);
            Assert.Equal(0d, produto.VDescLiq);
            Assert.Equal(1.25d, produto.VDescFinal);
            Assert.Equal(2.50d, produto.VOutroLiq);
            Assert.Equal(2.75d, produto.VOutroFinal);
            Assert.Equal(101.12345678m, produto.VItemFinal);
            Assert.Equal(0m, produto.VProdFinal);
            Assert.Equal(101.12345678m, inf.Total.VProdFinal);
            Assert.Equal(0d, inf.Total.VDescLiq);
            Assert.Equal(1.25d, inf.Total.VDescFinal);
            Assert.Equal(2.50d, inf.Total.VOutroLiq);
            Assert.Equal(2.75d, inf.Total.VOutroFinal);
        }

        private static NFComProc CriarNFComProcessada(ModeloNFCom nfcom)
        {
            return new NFComProc
            {
                Versao = "1.00",
                NFCom = nfcom,
                ProtNFCom = new ProtNFCom
                {
                    Versao = "1.00",
                    InfProt = new InfProt
                    {
                        TpAmb = TipoAmbiente.Homologacao,
                        VerAplic = "TESTE",
                        ChNFCom = nfcom.InfNFCom.Chave,
#if INTEROP
                        DhRecbto = new DateTime(2026, 10, 10, 10, 0, 1),
#else
                        DhRecbto = new DateTimeOffset(2026, 10, 10, 10, 0, 1, TimeSpan.FromHours(-3)),
#endif
                        NProt = "1412600000000001",
                        DigVal = "AA==",
                        CStat = 100,
                        XMotivo = "Autorizado o uso da NFCom"
                    }
                }
            };
        }
    }
}
