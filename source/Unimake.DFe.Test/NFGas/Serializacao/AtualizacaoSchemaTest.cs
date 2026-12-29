using System.Globalization;
using System.IO;
using System.Linq;
using System.Xml;
using Unimake.Business.DFe;
using Unimake.Business.DFe.Servicos;
using Unimake.Business.DFe.Utility;
using Unimake.Business.DFe.Xml.NFGas;
using Xunit;
using NFGasXml = Unimake.Business.DFe.Xml.NFGas.NFGas;

namespace Unimake.DFe.Test.NFGas.Serializacao
{
    public class AtualizacaoSchemaTest
    {
        private const string NamespaceNFGas = "http://www.portalfiscal.inf.br/nfgas";
        private const string CaminhoXML = @"..\..\..\NFGas\Resources\nfgas-atualizacao-schema.xml";

        [Fact]
        [Trait("DFe", "NFGas")]
        public void DevePreservarNovosCamposEValidarSchemaDaNFGas()
        {
            var original = new XmlDocument();
            original.Load(CaminhoXML);
            var modelo = XMLUtility.Deserializar<NFGasXml>(original);

            ConferirNovosCampos(modelo);

            var gerado = modelo.GerarXML();
            Assert.Equal(original.InnerText, gerado.InnerText);
            ConferirOrdemENamespace(gerado);
            Validar(gerado, "nfgas_v1.00.xsd");
            ConferirNovosCampos(XMLUtility.Deserializar<NFGasXml>(gerado));
        }

        [Fact]
        [Trait("DFe", "NFGas")]
        public void DevePreservarNovosCamposNoDocumentoProcessado()
        {
            var modelo = LerModelo();
            var processo = XMLUtility.Deserializar<NFGasProc>(File.ReadAllText(@"..\..\..\NFGas\Resources\nfgasProc.xml"));
            processo.NFGas = modelo;
            processo.ProtNFGas.InfProt.ChNFGas = modelo.InfNFGas.Chave;
            processo.ProtNFGas.InfProt.NProt = "1352600000000001";

            var gerado = processo.GerarXML();
            var relido = XMLUtility.Deserializar<NFGasProc>(gerado);

            ConferirNovosCampos(relido.NFGas);
            Assert.Equal(gerado.InnerText, relido.GerarXML().InnerText);
            Validar(gerado, "procNFGas_v1.00.xsd");
        }

        [Theory]
        [Trait("DFe", "NFGas")]
        [InlineData(false)]
        [InlineData(true)]
        public void DeveOmitirTotalizacaoDoSimplesNacionalQuandoAusente(bool processado)
        {
            var modelo = LerModelo();
            modelo.InfNFGas.Total.IBSCBSTot.GTribSN = null;

            var gerado = GerarDocumento(modelo, processado);
            Assert.Equal(0, gerado.GetElementsByTagName("gTribSN", NamespaceNFGas).Count);
            Assert.Equal(1, gerado.GetElementsByTagName("gEstornoCred", NamespaceNFGas).Count);
            var relido = processado ? XMLUtility.Deserializar<NFGasProc>(gerado).NFGas : XMLUtility.Deserializar<NFGasXml>(gerado);
            Assert.Null(relido.InfNFGas.Total.IBSCBSTot.GTribSN);
            Validar(gerado, processado ? "procNFGas_v1.00.xsd" : "nfgas_v1.00.xsd");
        }

        [Theory]
        [Trait("DFe", "NFGas")]
        [InlineData("fiscal+teste@contato.example.com", true)]
        [InlineData("fiscal teste@example.com", false)]
        [InlineData("fiscal@contato example.com", false)]
        [InlineData("fiscal@example.c", false)]
        [InlineData("fiscal@example.com@outro.com", false)]
        public void DeveAplicarNovoFormatoDeEmailNosGruposQueUsamTEmail(string email, bool valido)
        {
            foreach (var processado in new[] { false, true })
            {
                var modelo = LerModelo();
                modelo.InfNFGas.Emit.EnderEmit.Email = email;
                modelo.InfNFGas.Dest.EnderDest.Email = email;
                modelo.InfNFGas.GFat.EnderCorresp.Email = email;
                modelo.InfNFGas.GRespTec.Email = email;

                var gerado = GerarDocumento(modelo, processado);
                var schema = processado ? "procNFGas_v1.00.xsd" : "nfgas_v1.00.xsd";
                var emails = gerado.GetElementsByTagName("email", NamespaceNFGas).Cast<XmlElement>().ToArray();
                Assert.Equal(new[] { "enderEmit", "enderDest", "enderCorresp", "gRespTec" },
                    emails.Select(x => x.ParentNode.LocalName));

                // Valida um e-mail por vez para identificar qual grupo aceitou ou rejeitou o valor.
                foreach (var elemento in emails)
                {
                    Assert.Equal(email, elemento.InnerText);
                    elemento.InnerText = "teste@example.com";
                }

                foreach (var elemento in emails)
                {
                    elemento.InnerText = email;
                    var validador = CriarValidador(gerado, schema);
                    Assert.True(validador.Success == valido, elemento.ParentNode.LocalName + ": " + validador.ErrorMessage);
                    if (!valido)
                    {
                        Assert.Contains("email", validador.ErrorMessage);
                    }

                    elemento.InnerText = "teste@example.com";
                }
            }
        }

        [Theory]
        [Trait("DFe", "NFGas")]
        [InlineData(null)]
        [InlineData("")]
        [InlineData("0.00")]
        public void DeveDistinguirAusenciaEZeroNosValoresLiquidos(string valor)
        {
            var modelo = LerModelo();
            var normal = modelo.InfNFGas.Det[0].GNormal;
            normal.Prod.VItemLiq = valor;
            normal.Prod.VProdLiq = valor;
            modelo.InfNFGas.Total.VProdLiq = valor;
            normal.GProcRef.GIBSCBS = null;
            normal.Imposto.GICMSPrevistoPagtoAntecip = null;
            normal.Imposto.Orig = (OrigemMercadoria)(-1);
            normal.Imposto.IndSemCST = "1";

            var gerado = modelo.GerarXML();
            var presente = !string.IsNullOrEmpty(valor);
            Assert.Equal(presente ? 1 : 0, gerado.GetElementsByTagName("vItemLiq", NamespaceNFGas).Count);
            Assert.Equal(presente ? 2 : 0, gerado.GetElementsByTagName("vProdLiq", NamespaceNFGas).Count);
            Assert.Empty(gerado.GetElementsByTagName("gICMSPrevistoPagtoAntecip", NamespaceNFGas).Cast<XmlNode>());
            Assert.DoesNotContain(gerado.GetElementsByTagName("gProcRef", NamespaceNFGas)[0].ChildNodes.Cast<XmlNode>(), x => x.LocalName == "gIBSCBS");

            var relido = XMLUtility.Deserializar<NFGasXml>(gerado);
            Assert.Equal(presente ? valor : null, relido.InfNFGas.Det[0].GNormal.Prod.VItemLiq);
            Assert.Equal(presente ? valor : null, relido.InfNFGas.Total.VProdLiq);
            Validar(gerado, "nfgas_v1.00.xsd");
        }

        [Theory]
        [Trait("DFe", "NFGas")]
        [InlineData(null, null, null, true)]
        [InlineData("", "", "", true)]
        [InlineData("0.00", "0.00", null, true)]
        [InlineData(null, null, "0.00", true)]
        [InlineData("0.00", null, null, false)]
        [InlineData(null, "0.00", null, false)]
        public void DeveRespeitarASequenciaOpcionalDosValoresFinais(string valorItem, string valorProduto, string valorTotal, bool valido)
        {
            var modelo = LerModelo();
            var produto = modelo.InfNFGas.Det[0].GNormal.Prod;
            produto.VItemFinal = valorItem;
            produto.VProdFinal = valorProduto;
            modelo.InfNFGas.Total.VProdFinal = valorTotal;

            foreach (var processado in new[] { false, true })
            {
                var gerado = GerarDocumento(modelo, processado);
                var prod = (XmlElement)gerado.GetElementsByTagName("prod", NamespaceNFGas)[0];
                var total = (XmlElement)gerado.GetElementsByTagName("total", NamespaceNFGas)[0];
                Assert.Equal(string.IsNullOrEmpty(valorItem) ? null : valorItem, prod["vItemFinal", NamespaceNFGas]?.InnerText);
                Assert.Equal(string.IsNullOrEmpty(valorProduto) ? null : valorProduto, prod["vProdFinal", NamespaceNFGas]?.InnerText);
                Assert.Equal(string.IsNullOrEmpty(valorTotal) ? null : valorTotal, total["vProdFinal", NamespaceNFGas]?.InnerText);

                var validador = CriarValidador(gerado, processado ? "procNFGas_v1.00.xsd" : "nfgas_v1.00.xsd");
                Assert.True(validador.Success == valido, validador.ErrorMessage);
                if (!valido)
                {
                    Assert.Contains(string.IsNullOrEmpty(valorItem) ? "vItemFinal" : "vProdFinal", validador.ErrorMessage);
                }
            }
        }

        [Theory]
        [Trait("DFe", "NFGas")]
        [InlineData(false)]
        [InlineData(true)]
        public void DeveOmitirValoresFinaisNaoInformadosNaDevolucao(bool processado)
        {
            var modelo = LerModelo();
            var produto = modelo.InfNFGas.Det[0].GNormal.Prod;
            produto.IndDevolucao = "1";
            produto.VItemLiq = null;
            produto.VProdLiq = null;
            produto.VItemFinal = null;
            produto.VProdFinal = null;
            modelo.InfNFGas.Total.VProdLiq = null;
            modelo.InfNFGas.Total.VProdFinal = null;

            var gerado = GerarDocumento(modelo, processado);
            var prod = (XmlElement)gerado.GetElementsByTagName("prod", NamespaceNFGas)[0];
            var total = (XmlElement)gerado.GetElementsByTagName("total", NamespaceNFGas)[0];
            Assert.Equal("1", prod["indDevolucao", NamespaceNFGas]?.InnerText);
            Assert.Null(prod["vItemFinal", NamespaceNFGas]);
            Assert.Null(prod["vProdFinal", NamespaceNFGas]);
            Assert.Null(total["vProdFinal", NamespaceNFGas]);

            var relido = processado ? XMLUtility.Deserializar<NFGasProc>(gerado).NFGas : XMLUtility.Deserializar<NFGasXml>(gerado);
            var produtoRelido = relido.InfNFGas.Det[0].GNormal.Prod;
            Assert.Equal("1", produtoRelido.IndDevolucao);
            Assert.Null(produtoRelido.VItemFinal);
            Assert.Null(produtoRelido.VProdFinal);
            Assert.Null(relido.InfNFGas.Total.VProdFinal);
            Validar(gerado, processado ? "procNFGas_v1.00.xsd" : "nfgas_v1.00.xsd");
        }

        [Theory]
        [Trait("DFe", "NFGas")]
        [InlineData(0)]
        [InlineData(6)]
        [InlineData(7)]
        [InlineData(20)]
        [InlineData(21)]
        public void DeveAplicarNovoLimiteDeTarifas(int quantidade)
        {
            var modelo = LerModelo();
            var normal = modelo.InfNFGas.Det[0].GNormal;
            var tarifas = normal.GTarif;
            normal.GTarif = Enumerable.Range(0, quantidade).Select(x => tarifas[x % tarifas.Count]).ToList();

            var gerado = modelo.GerarXML();
            Assert.Equal(quantidade, gerado.GetElementsByTagName("gTarif", NamespaceNFGas).Count);
            var relido = XMLUtility.Deserializar<NFGasXml>(gerado);
            Assert.Equal(quantidade, relido.InfNFGas.Det[0].GNormal.GTarif?.Count ?? 0);

            var validador = CriarValidador(gerado, "nfgas_v1.00.xsd");
            Assert.True(validador.Success == (quantidade <= 20), validador.ErrorMessage);
            if (quantidade > 20)
            {
                Assert.Contains("gTarif", validador.ErrorMessage);
            }
        }

        [Theory]
        [Trait("DFe", "NFGas")]
        [InlineData(1)]
        [InlineData(2)]
        [InlineData(3)]
        [InlineData(4)]
        [InlineData(5)]
        [InlineData(6)]
        [InlineData(7)]
        [InlineData(8)]
        public void DevePreservarDominiosAnteriorENovoDaOrigemQuantidade(int codigo)
        {
            var modelo = LerModelo();
            modelo.InfNFGas.Det[0].GNormal.Prod.IndOrigemQtd = (OrigemQuantidadeFaturadaNFGas)codigo;
            var gerado = modelo.GerarXML();

            Assert.Equal(codigo.ToString(), gerado.GetElementsByTagName("indOrigemQtd", NamespaceNFGas)[0].InnerText);
            Assert.Equal((OrigemQuantidadeFaturadaNFGas)codigo, XMLUtility.Deserializar<NFGasXml>(gerado).InfNFGas.Det[0].GNormal.Prod.IndOrigemQtd);
            Validar(gerado, "nfgas_v1.00.xsd");
        }

        [Theory]
        [Trait("DFe", "NFGas")]
        [InlineData("PR123456", true)]
        [InlineData("PR12345678", true)]
        [InlineData("PR12345", false)]
        [InlineData("PR1234567", false)]
        [InlineData("PR123456789", false)]
        [InlineData("PR 23456", false)]
        public void DeveValidarNovoFormatoDoBeneficioNosCincoGruposICMS(string codigo, bool valido)
        {
            foreach (var grupo in new[] { "ICMS20", "ICMS40", "ICMS51", "ICMS60", "ICMS90" })
            {
                var xml = new XmlDocument();
                xml.Load(CaminhoXML);
                var imposto = (XmlElement)xml.GetElementsByTagName("imposto", NamespaceNFGas)[0];
                imposto.RemoveChild(imposto.GetElementsByTagName("gICMSPrevistoPagtoAntecip", NamespaceNFGas)[0]);
                var icms = xml.CreateElement(grupo, NamespaceNFGas);
                imposto.InsertBefore(icms, imposto.GetElementsByTagName("IBSCBS", NamespaceNFGas)[0]);
                Adicionar(icms, "CST", grupo.Substring(4));

                if (grupo == "ICMS20")
                {
                    Adicionar(icms, "pRedBC", "0.00");
                }

                if (grupo == "ICMS20" || grupo == "ICMS51" || grupo == "ICMS90")
                {
                    Adicionar(icms, "vBC", "100.00");
                    Adicionar(icms, "pICMS", "18.00");
                    Adicionar(icms, "vICMS", "18.00");
                }

                if (grupo == "ICMS51")
                {
                    Adicionar(icms, "pDif", "0.00");
                    Adicionar(icms, "vICMSOp", "18.00");
                    Adicionar(icms, "vICMSDif", "0.00");
                }
                else
                {
                    if (grupo == "ICMS60")
                    {
                        Adicionar(icms, "pRedBCEfet", "0.00");
                        Adicionar(icms, "vBCEfet", "100.00");
                        Adicionar(icms, "pICMSEfet", "18.00");
                        Adicionar(icms, "vICMSEfet", "18.00");
                    }

                    Adicionar(icms, "vICMSDeson", "1.00");
                }

                Adicionar(icms, "cBenef", codigo);
                var validador = CriarValidador(xml, "nfgas_v1.00.xsd");
                Assert.True(validador.Success == valido, grupo + ": " + validador.ErrorMessage);
                if (!valido)
                {
                    Assert.Contains("cBenef", validador.ErrorMessage);
                }
            }
        }

        [Theory]
        [Trait("DFe", "NFGas")]
        [InlineData(false)]
        [InlineData(true)]
        public void DevePreservarProximaLeituraEPontoDeConsumo(bool processado)
        {
            var modelo = LerModelo();
            modelo.InfNFGas.GMed = new System.Collections.Generic.List<GMed>
            {
                CriarMedicao("01"), CriarMedicao("02")
            };
            modelo.InfNFGas.GMed[0].DMedProx = new System.DateTime(2026, 6, 18, 14, 30, 0);
            modelo.InfNFGas.GMed[0].DescPontoCons = "PONTO DE CONSUMO TESTE";

            var gerado = GerarDocumento(modelo, processado);
            var medicoes = gerado.GetElementsByTagName("gMed", NamespaceNFGas).Cast<XmlElement>().ToList();
            Assert.Equal(2, medicoes.Count);
            Assert.Equal(new[] { "idEqp", "dMedAnt", "vMedAnt", "dMedAtu", "vMedAtu", "dMedProx", "tpEqp", "tpMedidor", "descPontoCons" },
                medicoes[0].ChildNodes.Cast<XmlNode>().Select(x => x.LocalName));
            Assert.All(medicoes[0].ChildNodes.Cast<XmlNode>(), x => Assert.Equal(NamespaceNFGas, x.NamespaceURI));
            Assert.Null(medicoes[1]["dMedProx"]);
            Assert.Null(medicoes[1]["descPontoCons"]);

            var relido = processado ? XMLUtility.Deserializar<NFGasProc>(gerado).NFGas : XMLUtility.Deserializar<NFGasXml>(gerado);
            Assert.Equal("2026-06-18", medicoes[0]["dMedProx"].InnerText);
            Assert.Equal(new System.DateTime(2026, 6, 18), relido.InfNFGas.GMed[0].DMedProx.Date);
            Assert.Equal("2026-06-18", relido.InfNFGas.GMed[0].DMedProxField);
            Assert.Equal("PONTO DE CONSUMO TESTE", relido.InfNFGas.GMed[0].DescPontoCons);
            Assert.False(relido.InfNFGas.GMed[1].ShouldSerializeDMedProxField());
            Assert.Null(relido.InfNFGas.GMed[1].DescPontoCons);
            Assert.Equal(medicoes[0].OuterXml, relido.GerarXML().GetElementsByTagName("gMed", NamespaceNFGas)[0].OuterXml);
            Validar(gerado, processado ? "procNFGas_v1.00.xsd" : "nfgas_v1.00.xsd");
        }

        [Theory]
        [Trait("DFe", "NFGas")]
        [InlineData(null, null)]
        [InlineData(null, "")]
        [InlineData("2026-06-18", null)]
        [InlineData(null, "PONTO TESTE")]
        public void DeveOmitirCamposOpcionaisDaMedicaoNaoInformados(string data, string descricao)
        {
            var modelo = LerModelo();
            var medicao = CriarMedicao("01");
            if (data != null)
            {
                medicao.DMedProxField = data;
            }
            medicao.DescPontoCons = descricao;
            modelo.InfNFGas.GMed = new System.Collections.Generic.List<GMed> { medicao };
            var gerado = modelo.GerarXML();
            Assert.Equal(string.IsNullOrEmpty(data) ? 0 : 1, gerado.GetElementsByTagName("dMedProx", NamespaceNFGas).Count);
            Assert.Equal(string.IsNullOrEmpty(descricao) ? 0 : 1, gerado.GetElementsByTagName("descPontoCons", NamespaceNFGas).Count);
            Validar(gerado, "nfgas_v1.00.xsd");
        }

        [Theory]
        [Trait("DFe", "NFGas")]
        [InlineData(9, false)]
        [InlineData(10, true)]
        [InlineData(99, true)]
        [InlineData(100, true)]
        [InlineData(999, true)]
        [InlineData(1000, true)]
        [InlineData(9999, true)]
        [InlineData(10000, false)]
        [InlineData(-1, false)]
        public void DeveValidarQuantidadeDeDiasComDoisAQuatroDigitos(int quantidade, bool valido)
        {
            foreach (var processado in new[] { false, true })
            {
                var modelo = LerModelo();
                modelo.InfNFGas.GAgencia.GHistCons[0].GCons[0].QtdDias = quantidade;
                var gerado = GerarDocumento(modelo, processado);
                Assert.Equal(quantidade.ToString(System.Globalization.CultureInfo.InvariantCulture), gerado.GetElementsByTagName("qtdDias", NamespaceNFGas)[0].InnerText);
                var relido = processado ? XMLUtility.Deserializar<NFGasProc>(gerado).NFGas : XMLUtility.Deserializar<NFGasXml>(gerado);
                Assert.Equal(quantidade, relido.InfNFGas.GAgencia.GHistCons[0].GCons[0].QtdDias);
                var validador = CriarValidador(gerado, processado ? "procNFGas_v1.00.xsd" : "nfgas_v1.00.xsd");
                Assert.True(validador.Success == valido, validador.ErrorMessage);
                if (!valido)
                {
                    Assert.Contains("qtdDias", validador.ErrorMessage);
                }
            }
        }

        private static GMed CriarMedicao(string numero) => new GMed
        {
            NMed = numero,
            IdEqp = "MEDIDOR-TESTE",
            DMedAnt = "2026-04-18",
            VMedAnt = "100.00",
            DMedAtu = "2026-05-18",
            VMedAtu = "130.00",
            TpEqp = "1",
            TpMedidor = "1"
        };

        private static XmlDocument GerarDocumento(NFGasXml modelo, bool processado)
        {
            if (!processado)
            {
                return modelo.GerarXML();
            }

            var processo = XMLUtility.Deserializar<NFGasProc>(File.ReadAllText(@"..\..\..\NFGas\Resources\nfgasProc.xml"));
            processo.NFGas = modelo;
            processo.ProtNFGas.InfProt.ChNFGas = modelo.InfNFGas.Chave;
            processo.ProtNFGas.InfProt.NProt = "1352600000000001";
            return processo.GerarXML();
        }

        private static NFGasXml LerModelo() => XMLUtility.Deserializar<NFGasXml>(File.ReadAllText(CaminhoXML));

        private static void ConferirNovosCampos(NFGasXml modelo)
        {
            var normal = modelo.InfNFGas.Det[0].GNormal;
            Assert.Equal(OrigemQuantidadeFaturadaNFGas.Minimo, normal.Prod.IndOrigemQtd);
            Assert.Equal("8.1234567890", normal.Prod.VItemLiq);
            Assert.Equal("81.2345678900", normal.Prod.VProdLiq);
            Assert.Equal("81.23", modelo.InfNFGas.Total.VProdLiq);
            Assert.Null(normal.Prod.IndDevolucao);
            Assert.Equal("10.8530000000", normal.Prod.VItemFinal);
            Assert.Equal("108.53", normal.Prod.VProdFinal);
            Assert.Equal(normal.Prod.VProdFinal, modelo.InfNFGas.Total.VProdFinal);

            var culturaXML = CultureInfo.InvariantCulture;
            var tributos = normal.Imposto.IBSCBS.GIBSCBS;
            var valorFinal = decimal.Parse(normal.Prod.VProdFinal, culturaXML);
            var quantidade = decimal.Parse(normal.Prod.QFaturada, culturaXML);
            var valorUnitario = decimal.Parse(normal.Prod.VItemFinal, culturaXML);
            var valorBruto = decimal.Parse(normal.Prod.VProd, culturaXML);
            var ibs = decimal.Parse(tributos.VIBS, culturaXML);
            var cbs = decimal.Parse(tributos.GCBS.VCBS, culturaXML);
            Assert.Equal(valorUnitario * quantidade, valorFinal);
            Assert.Equal(valorBruto + ibs + cbs, valorFinal);

            Assert.Equal("0.00", modelo.InfNFGas.Total.IBSCBSTot.GTribSN.VIBSSN);
            Assert.Equal("3.45", modelo.InfNFGas.Total.IBSCBSTot.GTribSN.VCBSSN);
            Assert.Equal("18.25", normal.Imposto.GICMSPrevistoPagtoAntecip.VICMSPrevisto);
            Assert.Equal("100.12", normal.GProcRef.GIBSCBS.VBC);
            Assert.Equal("1.23", normal.GProcRef.GIBSCBS.VIBSUF);
            Assert.Equal("0.45", normal.GProcRef.GIBSCBS.VIBSMun);
            Assert.Equal("8.76", normal.GProcRef.GIBSCBS.VCBS);
            Assert.Equal(20, normal.GTarif.Count);
        }

        private static void ConferirOrdemENamespace(XmlDocument xml)
        {
            var ns = new XmlNamespaceManager(xml.NameTable);
            ns.AddNamespace("n", NamespaceNFGas);
            var prod = xml.SelectSingleNode("/n:NFGas/n:infNFGas/n:det/n:gNormal/n:prod", ns);
            Assert.Equal("vItemLiq", prod["vProd"].NextSibling.LocalName);
            Assert.Equal("vProdLiq", prod["vItemLiq"].NextSibling.LocalName);
            Assert.Same(prod["vItemFinal", NamespaceNFGas], prod["vProdLiq"].NextSibling);
            Assert.Same(prod["vProdFinal", NamespaceNFGas], prod["vItemFinal"].NextSibling);
            Assert.Null(prod["indDevolucao", NamespaceNFGas]);
            var processo = xml.SelectSingleNode("/n:NFGas/n:infNFGas/n:det/n:gNormal/n:gProcRef", ns);
            Assert.Equal("gIBSCBS", processo["indDevolucao"].NextSibling.LocalName);
            Assert.Equal("gProc", processo["gIBSCBS"].NextSibling.LocalName);
            Assert.Equal(new[] { "vBC", "vIBSUF", "vIBSMun", "vCBS" }, processo["gIBSCBS"].ChildNodes.Cast<XmlNode>().Select(x => x.LocalName));
            var imposto = xml.SelectSingleNode("/n:NFGas/n:infNFGas/n:det/n:gNormal/n:imposto", ns);
            Assert.Equal("gICMSPrevistoPagtoAntecip", imposto["orig"].NextSibling.LocalName);
            Assert.Equal("IBSCBS", imposto["gICMSPrevistoPagtoAntecip"].NextSibling.LocalName);
            var total = xml.SelectSingleNode("/n:NFGas/n:infNFGas/n:total", ns);
            Assert.Equal("vProdLiq", total["vProd"].NextSibling.LocalName);
            Assert.Same(total["vProdFinal", NamespaceNFGas], total["vProdLiq"].NextSibling);
            Assert.Equal("ICMSTot", total["vProdFinal"].NextSibling.LocalName);
            var totalRtc = total["IBSCBSTot"];
            Assert.Equal(new[] { "vBCIBSCBS", "gIBS", "gCBS", "gTribSN", "gEstornoCred" },
                totalRtc.ChildNodes.Cast<XmlNode>().Select(x => x.LocalName));
            var tribSN = totalRtc["gTribSN"];
            Assert.Equal(NamespaceNFGas, tribSN.NamespaceURI);
            Assert.Equal(new[] { "vIBSSN", "vCBSSN" }, tribSN.ChildNodes.Cast<XmlNode>().Select(x => x.LocalName));
            Assert.All(tribSN.ChildNodes.Cast<XmlNode>(), x => Assert.Equal(NamespaceNFGas, x.NamespaceURI));
            Assert.All(processo["gIBSCBS"].ChildNodes.Cast<XmlNode>(), x => Assert.Equal(NamespaceNFGas, x.NamespaceURI));
        }

        private static void Adicionar(XmlElement pai, string nome, string valor)
        {
            var filho = pai.OwnerDocument.CreateElement(nome, NamespaceNFGas);
            filho.InnerText = valor;
            pai.AppendChild(filho);
        }

        private static ValidarSchema CriarValidador(XmlDocument xml, string schema)
        {
            var validador = new ValidarSchema();
            validador.Validar(xml, "NFGas." + schema, NamespaceNFGas);
            return validador;
        }

        private static void Validar(XmlDocument xml, string schema)
        {
            var validador = CriarValidador(xml, schema);
            Assert.True(validador.Success, validador.ErrorMessage);
        }
    }
}
