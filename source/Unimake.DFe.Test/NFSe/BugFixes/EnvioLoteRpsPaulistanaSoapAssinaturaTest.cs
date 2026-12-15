using System;
using System.Collections.Generic;
using System.Linq;
using System.Net;
using System.Net.Sockets;
using System.Security.Cryptography;
using System.Security.Cryptography.X509Certificates;
using System.Security.Cryptography.Xml;
using System.Text;
using System.Threading.Tasks;
using System.Xml;
using Unimake.Business.DFe;
using Unimake.Business.DFe.Servicos;
using Unimake.Business.DFe.Servicos.NFSe;
using Unimake.Business.DFe.Utility;
using Xunit;

namespace Unimake.DFe.Test.NFSe.BugFixes
{
    /// <summary>
    /// Regressões do envio SOAP da PAULISTANA.
    /// </summary>
    public class EnvioLoteRpsPaulistanaSoapAssinaturaTest
    {
        private const string AssinaturaOriginal = "673853970    00000000014320260804TNN00000000008612800000000000000003159248780395000119";
        private const string NamespaceMunicipal = "http://www.prefeitura.sp.gov.br/nfe";
        private const string CaminhoIBSCBS = "/*/RPS/IBSCBS";
        private const string CaminhoComExt = CaminhoIBSCBS + "/valores/comExt";
        private const string NifLongo = "TESTE12345678901234567890123456789012345";
        private const string ValoresECodigoServico = "000000000010000" + "000000000000000" + "01001";
        private const string InicioCadeiaV2 = "000000000001" + "TESTE" + "000000000001" + "20261201";
        private const string CadeiaV2 = InicioCadeiaV2 + "PNN" + ValoresECodigoServico + "400000000000000";
        private const string SchemaLoteV2 = "PedidoEnvioLoteRPS_v02.xsd";

        [Theory]
        [Trait("DFe", "NFSe")]
        [InlineData("NIF", "TESTE123", false)]
        [InlineData("NIF", NifLongo, false)]
        [InlineData("NIF", NifLongo, true)]
        [InlineData("NaoNIF", "2", false)]
        public void DeveAssinarCadeiaV2ComIdentificacaoEstrangeira(string tag, string identificacao, bool intermediario)
        {
            using var certificado = CriarCertificado();
            var xml = CriarPedidoV2(true, true, tag, identificacao);
            var cadeia = CadeiaV2 + (intermediario ? "212345678000100N" : "") + identificacao;
            if (intermediario)
            {
                var grupo = xml.CreateElement("CPFCNPJIntermediario");
                grupo.InnerXml = "<CNPJ>12345678000100</CNPJ>";
                var rps = xml.SelectSingleNode("/*/RPS");
                rps.InsertBefore(grupo, rps.SelectSingleNode("Discriminacao"));
                var issRetido = xml.CreateElement("ISSRetidoIntermediario");
                issRetido.InnerText = "N";
                rps.InsertAfter(issRetido, grupo);
                rps.SelectSingleNode("Assinatura").InnerText = cadeia;
            }
            if (identificacao == NifLongo)
            {
                Assert.Equal(40, identificacao.Length);
                Assert.True(cadeia.Length > 120);
            }

            XMLUtility.EncryptTagAssinaturaNFSe(PadraoNFSe.PAULISTANA, xml, certificado);
            ValidarAssinaturaRps(xml, certificado, cadeia);
            var primeiraLeitura = xml.OuterXml;
            XMLUtility.EncryptTagAssinaturaNFSe(PadraoNFSe.PAULISTANA, xml, certificado);
            Assert.Equal(primeiraLeitura, xml.OuterXml);
        }

        [Theory]
        [Trait("DFe", "NFSe")]
        [InlineData(Servico.NFSeEnvioRps, "EnvioRPSRequest", "PedidoEnvioRPS_v02.xsd", true, "2")]
        [InlineData(Servico.NFSeEnvioLoteRps, "EnvioLoteRPSRequest", SchemaLoteV2, true, "2")]
        [InlineData(Servico.NFSeEnvioLoteRps, "EnvioLoteRPSRequest", SchemaLoteV2, true, "02")]
        [InlineData(Servico.NFSeEnvioLoteRps, "EnvioLoteRPSRequest", SchemaLoteV2, true, " 2 ")]
        [InlineData(Servico.NFSeTesteEnvioLoteRps, "TesteEnvioLoteRPSRequest", SchemaLoteV2, true, "2")]
        [InlineData(Servico.NFSeEnvioLoteRps, "EnvioLoteRPSRequest", SchemaLoteV2, false, "2")]
        public async Task DevePreservarRpsV2NaMensagemSoap(Servico servico, string operacao, string schema, bool exportacao, string versaoCabecalho)
        {
            using var certificado = CriarCertificado();
            using var servidor = new ServidorSoapLocal();
            var xml = CriarPedidoV2(servico != Servico.NFSeEnvioRps, exportacao);
            xml.SelectSingleNode("/*/Cabecalho/@Versao").Value = versaoCabecalho;
            var grupoOriginal = xml.SelectSingleNode(CaminhoComExt)?.OuterXml;
            var cadeia = xml.SelectSingleNode("/*/RPS/Assinatura").InnerText;
            var configuracao = CriarConfiguracao(false, certificado);
            configuracao.Servico = servico;
            configuracao.TipoAmbiente = servico == Servico.NFSeTesteEnvioLoteRps
                ? TipoAmbiente.Homologacao : TipoAmbiente.Producao;
            var envio = new GerarNfse(xml, configuracao);
            envio.Configuracoes.WebEnderecoProducao = servidor.Url;
            envio.Configuracoes.WebEnderecoHomologacao = servidor.Url;

            var requisicao = servidor.AguardarRequisicaoAsync();
            envio.Executar();

            var soap = new XmlDocument();
            soap.LoadXml(await requisicao.WaitAsync(TimeSpan.FromSeconds(5), TestContext.Current.CancellationToken));
            var ns = new XmlNamespaceManager(soap.NameTable);
            ns.AddNamespace("soap", "http://schemas.xmlsoap.org/soap/envelope/");
            ns.AddNamespace("nfe", NamespaceMunicipal);
            var pedido = soap.SelectSingleNode("/soap:Envelope/soap:Body/nfe:" + operacao, ns);
            Assert.NotNull(pedido);
            Assert.Equal("2", pedido.SelectSingleNode("*[local-name()='VersaoSchema']").InnerText);
            var mensagem = new XmlDocument { PreserveWhitespace = true };
            mensagem.LoadXml(pedido.SelectSingleNode("nfe:MensagemXML", ns).InnerText);

            Assert.Equal(versaoCabecalho, mensagem.SelectSingleNode("/*/Cabecalho/@Versao").Value);
            Assert.Equal(grupoOriginal, mensagem.SelectSingleNode(CaminhoComExt)?.OuterXml);
            if (exportacao)
            {
                Assert.Equal("1234567890", mensagem.SelectSingleNode(CaminhoComExt + "/nFatura").InnerText);
            }

            ValidarAssinaturaRps(mensagem, certificado, cadeia);
            Assert.True(ValidarAssinaturaXmlDSig(mensagem, configuracao));
            var validador = ValidarSchemaMunicipal(mensagem, schema);
            Assert.True(validador.Success, validador.ErrorMessage);
            if (exportacao && servico == Servico.NFSeEnvioLoteRps)
            {
                var asyncSchema = ValidarSchemaMunicipal(mensagem, "PedidoEnvioLoteRPSAsync_v02.xsd");
                Assert.True(asyncSchema.Success, asyncSchema.ErrorMessage);
            }

            var primeiraLeitura = envio.ConteudoXMLAssinado.OuterXml;
            Assert.Equal(primeiraLeitura, envio.ConteudoXMLAssinado.OuterXml);
        }

        [Theory]
        [Trait("DFe", "NFSe")]
        [InlineData(CaminhoComExt + "/nFatura", "1", true)]
        [InlineData(CaminhoComExt + "/nFatura", "12345678901234567890", true)]
        [InlineData(CaminhoComExt + "/nFatura", "", false)]
        [InlineData(CaminhoComExt + "/nFatura", "123456789012345678901", false)]
        [InlineData(CaminhoComExt + "/nFatura", "12345A7890", false)]
        [InlineData(CaminhoComExt + "/nContCambio", "1", true)]
        [InlineData(CaminhoComExt + "/nContCambio", "12345678901234567890", true)]
        [InlineData(CaminhoComExt + "/nContCambio", "", false)]
        [InlineData(CaminhoComExt + "/nContCambio", "123456789012345678901", false)]
        [InlineData(CaminhoComExt + "/nContCambio", "12345-7890", false)]
        [InlineData(CaminhoComExt + "/mecAFComexP", "08", true)]
        [InlineData(CaminhoComExt + "/mecAFComexP", "09", false)]
        [InlineData(CaminhoComExt + "/mecAFComexP", "0", false)]
        [InlineData(CaminhoComExt + "/mecAFComexP", "008", false)]
        [InlineData(CaminhoComExt + "/mecAFComexT", "09", true)]
        [InlineData(CaminhoComExt + "/mecAFComexT", "26", true)]
        [InlineData(CaminhoComExt + "/mecAFComexT", "27", false)]
        [InlineData(CaminhoComExt + "/mecAFComexT", "0", false)]
        [InlineData(CaminhoComExt + "/mecAFComexT", "026", false)]
        [InlineData(CaminhoComExt + "/nDUIMP", "12345678901234", false)]
        [InlineData(CaminhoComExt + "/nDUE", "1234567890123", false)]
        [InlineData(CaminhoIBSCBS + "/gPgtoVinc/pgto/idTransacao", "a1", true)]
        [InlineData(CaminhoIBSCBS + "/gPgtoVinc/pgto/idTransacao", "abcde12345abcde12345abcde12345abcde", true)]
        [InlineData(CaminhoIBSCBS + "/gPgtoVinc/pgto/idTransacao", "abcde12345abcde12345abcde12345abcde1", false)]
        [InlineData(CaminhoIBSCBS + "/gPgtoVinc/pgto/idTransacao", "a", false)]
        [InlineData(CaminhoIBSCBS + "/gPgtoVinc/pgto/idTransacao", "abc-123", false)]
        public void DeveValidarLimitesDoPacoteV029(string caminho, string valor, bool valido)
        {
            using var certificado = CriarCertificado();
            var xml = CriarPedidoV2(true, true);
            var campo = xml.SelectSingleNode(caminho);
            campo.InnerText = valor;
            var mensagem = new GerarNfse(xml, CriarConfiguracao(false, certificado)).ConteudoXMLAssinado;

            var validador = ValidarSchemaMunicipal(mensagem, SchemaLoteV2);
            if (valido)
            {
                Assert.True(validador.Success, validador.ErrorMessage);
            }
            else
            {
                Assert.False(validador.Success);
                Assert.Contains(campo.LocalName, validador.ErrorMessage);
            }
        }

        [Theory]
        [Trait("DFe", "NFSe")]
        [InlineData("comExt")]
        [InlineData("tpMoeda")]
        public void DeveRejeitarComExtInvalidoNoSchemaMunicipal(string tagInvalida)
        {
            using var certificado = CriarCertificado();
            var xml = new GerarNfse(CriarPedidoV2(true, true), CriarConfiguracao(false, certificado)).ConteudoXMLAssinado;
            var grupo = xml.SelectSingleNode(CaminhoComExt);
            var moeda = grupo.SelectSingleNode("tpMoeda");
            if (tagInvalida == "comExt")
            {
                grupo.ParentNode.AppendChild(grupo);
            }
            else
            {
                grupo.RemoveChild(moeda);
            }

            var validador = ValidarSchemaMunicipal(xml, SchemaLoteV2);
            Assert.False(validador.Success);
            Assert.Contains(tagInvalida, validador.ErrorMessage);
        }

        [Fact]
        [Trait("DFe", "NFSe")]
        public void DevePreservarAssinaturaDoRpsV1EDoCancelamento()
        {
            using var certificado = CriarCertificado();
            var xml = CriarPedidoV2(true, false);
            xml.SelectSingleNode("/*/Cabecalho/@Versao").Value = "1";
            var totalServicos = xml.CreateElement("ValorTotalServicos");
            totalServicos.InnerText = "100.00";
            xml.SelectSingleNode("/*/Cabecalho").AppendChild(totalServicos);
            var rps = xml.SelectSingleNode("/*/RPS");
            var cadeia = "00000001" + "TESTE" + "000000000001" + "20261201TNN" +
                ValoresECodigoServico + "212345678000100";
            rps.SelectSingleNode("Assinatura").InnerText = cadeia;
            var valorServicos = xml.CreateElement("ValorServicos");
            valorServicos.InnerText = "100.00";
            rps.InsertBefore(valorServicos, rps.SelectSingleNode("ValorDeducoes"));
            foreach (var nome in new[] { "ValorInicialCobrado", "ValorIPI", "ExigibilidadeSuspensa", "NBS", "cLocPrestacao", "IBSCBS" })
            {
                rps.RemoveChild(rps.SelectSingleNode(nome));
            }

            var configuracao = CriarConfiguracao(false, certificado);
            configuracao.SchemaVersao = "1.00";
            xml = new GerarNfse(xml, configuracao).ConteudoXMLAssinado;
            ValidarAssinaturaRps(xml, certificado, cadeia);
            Assert.True(ValidarAssinaturaXmlDSig(xml, configuracao));
            var validador = ValidarSchemaMunicipal(xml, "PedidoEnvioLoteRPS_v01.xsd");
            Assert.True(validador.Success, validador.ErrorMessage);

            const string cadeiaCancelamento = "00000001000000000001";
            xml.LoadXml("<PedidoCancelamentoNFe><AssinaturaCancelamento>" + cadeiaCancelamento +
                "</AssinaturaCancelamento></PedidoCancelamentoNFe>");
            XMLUtility.EncryptTagAssinaturaNFSe(PadraoNFSe.PAULISTANA, xml, certificado);
            var assinatura = xml.DocumentElement.FirstChild.InnerText;
            using var rsa = certificado.GetRSAPublicKey();
            Assert.True(rsa.VerifyData(Encoding.ASCII.GetBytes(cadeiaCancelamento), Convert.FromBase64String(assinatura),
                HashAlgorithmName.SHA1, RSASignaturePadding.Pkcs1));
            XMLUtility.EncryptTagAssinaturaNFSe(PadraoNFSe.PAULISTANA, xml, certificado);
            Assert.Equal(assinatura, xml.DocumentElement.FirstChild.InnerText);
        }

        /// <summary>
        /// Verifica se a XMLDSig final cobre a tag Assinatura já transformada pela PAULISTANA.
        /// </summary>
        [Fact]
        [Trait("DFe", "NFSe")]
        public void DeveManterXmlDSigValidaDepoisDeEncriptarAssinatura()
        {
            var conteudoXML = new XmlDocument();
            conteudoXML.Load(@"..\..\..\NFSe\Resources\PAULISTANA\2.00\EnvioLoteRps-env-loterps.xml");

            using var certificado = CriarCertificado();
            var configuracao = CriarConfiguracao(false, certificado);
            var envioLoteRps = new GerarNfse(conteudoXML, configuracao);

            var xmlAssinado = envioLoteRps.ConteudoXMLAssinado;
            var primeiraLeitura = xmlAssinado.OuterXml;

            Assert.DoesNotContain("<Assinatura>" + AssinaturaOriginal + "</Assinatura>", primeiraLeitura);
            Assert.NotNull(ObterAssinaturaXmlDSig(xmlAssinado));
            Assert.True(ValidarAssinaturaXmlDSig(xmlAssinado, configuracao), "A XMLDSig deve permanecer válida após a criptografia da tag Assinatura.");

            var segundaLeitura = envioLoteRps.ConteudoXMLAssinado.OuterXml;

            Assert.Equal(primeiraLeitura, segundaLeitura);
            Assert.True(ValidarAssinaturaXmlDSig(xmlAssinado, configuracao), "Uma nova leitura de ConteudoXMLAssinado não deve invalidar a XMLDSig.");
        }

        /// <summary>
        /// Verifica se o transporte SOAP recebe o XML com a assinatura transformada pela PAULISTANA.
        /// </summary>
        /// <param name="coletarTelemetriaDisponibilidade">Indica se a telemetria passiva deve ficar habilitada.</param>
        [Theory]
        [Trait("DFe", "NFSe")]
        [InlineData(false)]
        [InlineData(true)]
        public async Task DeveEnviarConteudoXMLAssinadoNoSoap(bool coletarTelemetriaDisponibilidade)
        {
            using (var servidor = new ServidorSoapLocal())
            {
                var conteudoXML = new XmlDocument();
                conteudoXML.Load(@"..\..\..\NFSe\Resources\PAULISTANA\2.00\EnvioLoteRps-env-loterps.xml");

                using var certificado = CriarCertificado();
                var configuracao = CriarConfiguracao(coletarTelemetriaDisponibilidade, certificado);

                var envioLoteRps = new GerarNfse(conteudoXML, configuracao);
                envioLoteRps.Configuracoes.WebEnderecoProducao = servidor.Url;

                var requisicao = servidor.AguardarRequisicaoAsync();

                envioLoteRps.Executar();

                var envelopeSoap = await requisicao;

                Assert.Contains("<Assinatura>", envelopeSoap);
                Assert.DoesNotContain("<Assinatura>" + AssinaturaOriginal + "</Assinatura>", envelopeSoap);
            }
        }

        private static Configuracao CriarConfiguracao(bool coletarTelemetriaDisponibilidade, X509Certificate2 certificado) => new Configuracao
        {
            TipoDFe = TipoDFe.NFSe,
            CertificadoDigital = certificado,
            TipoAmbiente = TipoAmbiente.Producao,
            CodigoMunicipio = 3550308,
            Servico = Servico.NFSeEnvioLoteRps,
            SchemaVersao = "2.00",
            ColetarTelemetriaDisponibilidade = coletarTelemetriaDisponibilidade,
            TimeOutWebServiceConnect = 5000
        };

        private static X509Certificate2 CriarCertificado()
        {
            using var rsa = RSA.Create(2048);
            var pedido = new CertificateRequest("CN=Paulistana Teste Offline", rsa, HashAlgorithmName.SHA256, RSASignaturePadding.Pkcs1);
            return pedido.CreateSelfSigned(DateTimeOffset.UtcNow.AddDays(-1), DateTimeOffset.UtcNow.AddDays(1));
        }

        private static XmlDocument CriarPedidoV2(bool lote, bool exportacao, string tag = "NIF", string identificacao = NifLongo)
        {
            var xml = new XmlDocument();
            xml.Load(@"..\..\..\NFSe\Resources\PAULISTANA\2.00\EnvioLoteRps-comExt-sintetico.xml");
            var rps = xml.SelectSingleNode("/*/RPS");
            var tomador = rps.SelectSingleNode("CPFCNPJTomador");
            tomador.RemoveAll();
            var documento = xml.CreateElement(exportacao ? tag : "CNPJ");
            documento.InnerText = exportacao ? identificacao : "12345678000100";
            tomador.AppendChild(documento);
            rps.SelectSingleNode("Assinatura").InnerText = exportacao
                ? CadeiaV2 + identificacao
                : InicioCadeiaV2 + "TNN" + ValoresECodigoServico + "212345678000100";

            if (!exportacao)
            {
                rps.SelectSingleNode("TributacaoRPS").InnerText = "T";
                var prestacao = xml.CreateElement("cLocPrestacao");
                prestacao.InnerText = "3550308";
                rps.ReplaceChild(prestacao, rps.SelectSingleNode("cPaisPrestacao"));
                var grupo = xml.SelectSingleNode(CaminhoComExt);
                grupo.ParentNode.RemoveChild(grupo);
            }

            if (!lote)
            {
                var avulso = xml.CreateElement("PedidoEnvioRPS", NamespaceMunicipal);
                avulso.AppendChild(xml.SelectSingleNode("/*/Cabecalho"));
                avulso.AppendChild(rps);
                xml.ReplaceChild(avulso, xml.DocumentElement);
                foreach (var nome in new[] { "dtInicio", "dtFim", "QtdRPS" })
                {
                    var cabecalho = avulso.SelectSingleNode("Cabecalho");
                    cabecalho.RemoveChild(cabecalho.SelectSingleNode(nome));
                }
            }

            return xml;
        }

        private static void ValidarAssinaturaRps(XmlDocument xml, X509Certificate2 certificado, string cadeia)
        {
            var assinatura = xml.SelectSingleNode("/*/RPS/Assinatura").InnerText;
            using var rsa = certificado.GetRSAPublicKey();
            Assert.True(rsa.VerifyData(Encoding.ASCII.GetBytes(cadeia), Convert.FromBase64String(assinatura),
                HashAlgorithmName.SHA1, RSASignaturePadding.Pkcs1));
        }

        private static ValidarSchema ValidarSchemaMunicipal(XmlDocument xml, string schema)
        {
            var validador = new ValidarSchema();
            validador.Validar(xml, "NFSe.PAULISTANA." + schema, NamespaceMunicipal, PadraoNFSe.PAULISTANA);
            return validador;
        }

        private static XmlElement ObterAssinaturaXmlDSig(XmlDocument xml) => xml.GetElementsByTagName("Signature", SignedXml.XmlDsigNamespaceUrl)[0] as XmlElement;

        private static bool ValidarAssinaturaXmlDSig(XmlDocument xml, Configuracao configuracao)
        {
            var assinatura = ObterAssinaturaXmlDSig(xml);
            Assert.NotNull(assinatura);

            var signedXml = new SignedXml(xml);
            signedXml.LoadXml(assinatura);

            return signedXml.CheckSignature(configuracao.CertificadoDigital, true);
        }

        private sealed class ServidorSoapLocal : System.IDisposable
        {
            private readonly TcpListener listener;

            public ServidorSoapLocal()
            {
                listener = new TcpListener(IPAddress.Loopback, 0);
                listener.Start();

                var endpoint = (IPEndPoint)listener.LocalEndpoint;
                Url = "http://127.0.0.1:" + endpoint.Port + "/";
            }

            public string Url { get; }

            public async Task<string> AguardarRequisicaoAsync()
            {
                using (var client = await listener.AcceptTcpClientAsync())
                using (var stream = client.GetStream())
                {
                    var request = await LerRequisicaoAsync(stream);
                    var responseBody = "<Resposta>&lt;RetornoEnvioLoteRPS xmlns=\"http://www.prefeitura.sp.gov.br/nfe\" Versao=\"2\" /&gt;</Resposta>";
                    var responseBytes = Encoding.UTF8.GetBytes(responseBody);
                    var responseHeader =
                        "HTTP/1.1 200 OK\r\n" +
                        "Content-Type: text/xml; charset=utf-8\r\n" +
                        "Content-Length: " + responseBytes.Length + "\r\n" +
                        "Connection: close\r\n\r\n";

                    var headerBytes = Encoding.ASCII.GetBytes(responseHeader);
                    await stream.WriteAsync(headerBytes, 0, headerBytes.Length);
                    await stream.WriteAsync(responseBytes, 0, responseBytes.Length);

                    return request.Body;
                }
            }

            public void Dispose() => listener.Stop();

            private static async Task<RequisicaoHttp> LerRequisicaoAsync(NetworkStream stream)
            {
                var bytes = new List<byte>();
                var buffer = new byte[4096];
                var fimCabecalho = -1;

                while (fimCabecalho < 0)
                {
                    var lidos = await stream.ReadAsync(buffer, 0, buffer.Length);
                    Assert.True(lidos > 0, "A conexão foi encerrada antes do cabeçalho HTTP.");

                    bytes.AddRange(buffer.Take(lidos));
                    fimCabecalho = EncontrarFimCabecalho(bytes);
                }

                var headerText = Encoding.ASCII.GetString(bytes.Take(fimCabecalho).ToArray());
                var contentLength = ObterContentLength(headerText);
                var inicioBody = fimCabecalho + 4;

                while (bytes.Count - inicioBody < contentLength)
                {
                    var lidos = await stream.ReadAsync(buffer, 0, buffer.Length);
                    Assert.True(lidos > 0, "A conexão foi encerrada antes do corpo HTTP.");

                    bytes.AddRange(buffer.Take(lidos));
                }

                var body = Encoding.UTF8.GetString(bytes.Skip(inicioBody).Take(contentLength).ToArray());
                return new RequisicaoHttp { Body = body };
            }

            private static int EncontrarFimCabecalho(List<byte> bytes)
            {
                for (var i = 3; i < bytes.Count; i++)
                {
                    if (bytes[i - 3] == '\r' && bytes[i - 2] == '\n' && bytes[i - 1] == '\r' && bytes[i] == '\n')
                    {
                        return i - 3;
                    }
                }

                return -1;
            }

            private static int ObterContentLength(string headerText)
            {
                foreach (var line in headerText.Split('\n'))
                {
                    var parts = line.Split(new[] { ':' }, 2);
                    if (parts.Length == 2 && parts[0].Trim().Equals("Content-Length", System.StringComparison.OrdinalIgnoreCase))
                    {
                        return int.Parse(parts[1].Trim());
                    }
                }

                return 0;
            }

            private sealed class RequisicaoHttp
            {
                public string Body { get; set; }
            }
        }
    }
}
