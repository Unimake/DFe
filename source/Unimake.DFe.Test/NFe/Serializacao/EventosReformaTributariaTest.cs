using System;
using System.Linq;
using System.Security.Cryptography;
using System.Security.Cryptography.X509Certificates;
using System.Xml;
using Unimake.Business.DFe;
using Unimake.Business.DFe.Servicos;
using Unimake.Business.DFe.Utility;
using Unimake.Business.DFe.Xml.NFe;
using Xunit;

namespace Unimake.DFe.Test.NFe.Serializacao
{
    [Trait("DFe", "NFe")]
    public class EventosReformaTributariaTest
    {
        private const string Ns = "http://www.portalfiscal.inf.br/nfe";

        [Fact]
        public void LoteMistoPreservaGruposDeCreditoPorEventoEObservacaoOpcional()
        {
            var primeiro = CriarCredito(TipoAutor.EmpresaEmitente, (1, 3.25), (2, 0));
            var segundo = CriarCredito(TipoAutor.EmpresaDestinataria, (3, 50));
            var apresentacao = new DetEventoApresentacaoDesembaracoFiscal { XObs = "Conferência A & B < 3" };
            var conclusao = new DetEventoConclusaoDesembaracoFiscal();
            var aceite = new DetEventoAceiteCreditoApuracaoEmissaoNotaDebito { IndAceitacao = SimNao.Sim };
            var lote = CriarLote(TipoDFe.NFe,
                (TipoEventoNFe.SolicitacaoApropriacaoCreditoCBSDevolucao, primeiro),
                (TipoEventoNFe.ApresentacaoDesembaracoFiscal, apresentacao),
                (TipoEventoNFe.SolicitacaoApropriacaoCreditoCBSDevolucao, segundo),
                (TipoEventoNFe.AceiteCreditoApuracaoEmissaoNotaDebito, aceite),
                (TipoEventoNFe.ConclusaoDesembaracoFiscal, conclusao));

            var xml = lote.GerarXML();
            var referencia = new XmlDocument();
            referencia.Load(@"..\..\..\NFe\Resources\envEvento-reforma-tributaria.xml");
            Assert.Equal(referencia.InnerText, xml.InnerText);
            Assert.Equal(referencia.InnerText, XMLUtility.Deserializar<EnvEvento>(referencia).GerarXML().InnerText);

            var detalhes = xml.GetElementsByTagName("detEvento", Ns).Cast<XmlElement>().ToArray();
            for (var i = 0; i < detalhes.Length; i++)
            {
                var codigo = (int)lote.Evento[i].InfEvento.TpEvento;
                Assert.Equal("1.00", detalhes[i].GetAttribute("versao"));
                ValidarDetalhe(detalhes[i], codigo);
            }
            Assert.Equal(new[] { "descEvento", "cOrgaoAutor", "tpAutor", "verAplic", "gCreditoCBS", "gCreditoCBS" },
                detalhes[0].ChildNodes.Cast<XmlElement>().Select(e => e.LocalName));
            Assert.Equal("0.00", detalhes[0].GetElementsByTagName("vCredCBS", Ns)[1].InnerText);
            Assert.Equal(apresentacao.XObs, detalhes[1]["xObs", Ns].InnerText);
            Assert.Null(detalhes[4]["xObs", Ns]);

            // O prefixo do detalhe e de seus filhos pode variar no XML recebido.
            foreach (XmlElement elemento in detalhes[2].SelectNodes("descendant-or-self::*"))
            {
                elemento.Prefix = "nfe";
            }

            var eventos = XMLUtility.Deserializar<EnvEvento>(xml).Evento;
            var itens = Assert.IsType<DetEventoSolicitacaoApropriacaoCreditoCBSDevolucao>(eventos[0].InfEvento.DetEvento).GCreditoCBS;
            Assert.Collection(itens, item => Assert.Equal((1, 3.25), (item.NItem, item.VCredCBS)),
                item => Assert.Equal((2, 0d), (item.NItem, item.VCredCBS)));
            Assert.Equal(apresentacao.XObs, Assert.IsType<DetEventoApresentacaoDesembaracoFiscal>(eventos[1].InfEvento.DetEvento).XObs);
            var creditoLido = Assert.IsType<DetEventoSolicitacaoApropriacaoCreditoCBSDevolucao>(eventos[2].InfEvento.DetEvento);
            Assert.Equal(TipoAutor.EmpresaDestinataria, creditoLido.TpAutor);
            Assert.Equal("TESTE", creditoLido.VerAplic);
            Assert.Equal(UFBrasil.PR, creditoLido.COrgaoAutor);
            Assert.Equal(3, Assert.Single(creditoLido.GCreditoCBS).NItem);
            Assert.Equal(SimNao.Sim, Assert.IsType<DetEventoAceiteCreditoApuracaoEmissaoNotaDebito>(eventos[3].InfEvento.DetEvento).IndAceitacao);
            Assert.Null(Assert.IsType<DetEventoConclusaoDesembaracoFiscal>(eventos[4].InfEvento.DetEvento).XObs);
        }

        [Theory]
        [InlineData(TipoDFe.NFe, TipoEventoNFe.SolicitacaoApropriacaoCreditoCBSDevolucao)]
        [InlineData(TipoDFe.NFe, TipoEventoNFe.AceiteCreditoApuracaoEmissaoNotaDebito)]
        [InlineData(TipoDFe.NFe, TipoEventoNFe.ApresentacaoDesembaracoFiscal)]
        [InlineData(TipoDFe.NFe, TipoEventoNFe.ConclusaoDesembaracoFiscal)]
        [InlineData(TipoDFe.NFCe, TipoEventoNFe.SolicitacaoApropriacaoCreditoCBSDevolucao)]
        [InlineData(TipoDFe.NFCe, TipoEventoNFe.AceiteCreditoApuracaoEmissaoNotaDebito)]
        [InlineData(TipoDFe.NFCe, TipoEventoNFe.ApresentacaoDesembaracoFiscal)]
        [InlineData(TipoDFe.NFCe, TipoEventoNFe.ConclusaoDesembaracoFiscal)]
        public void ValidadorCentralCarregaXsdEspecifico(TipoDFe tipoDFe, TipoEventoNFe tipo)
        {
            DetEventoReformaTributariaNFe detalhe = tipo switch
            {
                TipoEventoNFe.SolicitacaoApropriacaoCreditoCBSDevolucao => CriarCredito(TipoAutor.EmpresaDestinataria, (1, 2)),
                TipoEventoNFe.AceiteCreditoApuracaoEmissaoNotaDebito => new DetEventoAceiteCreditoApuracaoEmissaoNotaDebito(),
                TipoEventoNFe.ApresentacaoDesembaracoFiscal => new DetEventoApresentacaoDesembaracoFiscal(),
                _ => new DetEventoConclusaoDesembaracoFiscal()
            };
            var xml = CriarLote(tipoDFe, (tipo, detalhe)).GerarXML();
            using var rsa = RSA.Create(2048);
            var pedido = new CertificateRequest("CN=EventoNFeTest", rsa, HashAlgorithmName.SHA256, RSASignaturePadding.Pkcs1);
            var agora = DateTimeOffset.UtcNow;
            using var certificado = pedido.CreateSelfSigned(agora.AddDays(-1), agora.AddDays(1));
            var configuracao = new Configuracao
            {
                TipoDFe = tipoDFe, TipoAmbiente = TipoAmbiente.Homologacao, CodigoUF = 41,
                PadraoNFSe = PadraoNFSe.None, CertificadoDigital = certificado
            };
            var validador = new ValidarEstruturaXML();
            var resultado = validador.ValidarServico(xml, configuracao);
            Assert.True(resultado.Validado, resultado.MensagemRetorno);

            var invalido = CriarLote(tipoDFe, (tipo, detalhe)).GerarXML();
            invalido.GetElementsByTagName("tpAutor", Ns)[0].InnerText = "9";
            resultado = validador.ValidarServico(invalido, configuracao);
            Assert.False(resultado.Validado);
            Assert.Contains("Erro ao validar schema específico:", resultado.MensagemRetorno);
            Assert.Contains("tpAutor", resultado.MensagemRetorno);
        }

        [Fact]
        public void Evento211122RejeitaNumeroDeItemDuplicado()
        {
            var detalhe = CriarCredito(TipoAutor.EmpresaDestinataria, (2, 1), (2, 3));
            var xml = CriarLote(TipoDFe.NFe, (TipoEventoNFe.SolicitacaoApropriacaoCreditoCBSDevolucao, detalhe)).GerarXML();
            var validar = new ValidarSchema();
            validar.Validar(CopiarDetalhe((XmlElement)xml.GetElementsByTagName("detEvento", Ns)[0]), "NFe.e211122_v1.00.xsd", Ns);
            Assert.False(validar.Success);
            Assert.Contains("pk_nItem", validar.ErrorMessage);
        }

        private static DetEventoSolicitacaoApropriacaoCreditoCBSDevolucao CriarCredito(TipoAutor autor, params (int Numero, double Valor)[] itens)
        {
            var detalhe = new DetEventoSolicitacaoApropriacaoCreditoCBSDevolucao { TpAutor = autor };
            foreach (var (numero, valor) in itens)
            {
                var item = new GCreditoCBS { NItem = numero, VCredCBS = valor };
#if INTEROP
                detalhe.AddGCreditoCBS(item);
#else
                detalhe.GCreditoCBS.Add(item);
#endif
            }
#if INTEROP
            Assert.Equal(itens.Length, detalhe.GetGCreditoCBSCount);
            Assert.Equal(itens[0].Numero, detalhe.GetGCreditoCBS(0).NItem);
#endif
            return detalhe;
        }

        private static EnvEvento CriarLote(TipoDFe tipoDFe, params (TipoEventoNFe Codigo, DetEventoReformaTributariaNFe Detalhe)[] dados)
        {
            var chave = tipoDFe == TipoDFe.NFe
                ? "41261100000000000191550010000000011000000010"
                : "41261100000000000191650010000000011000000010";
            return new EnvEvento
            {
                Versao = "1.00",
                IdLote = "1",
                Evento = dados.Select((dado, indice) =>
                {
                    dado.Detalhe.COrgaoAutor = UFBrasil.PR;
                    dado.Detalhe.VerAplic = "TESTE";
                    return new Evento
                    {
                        Versao = "1.00",
                        InfEvento = new InfEvento
                        {
                            TpEvento = dado.Codigo, TpAmb = TipoAmbiente.Homologacao, COrgao = UFBrasil.PR,
                            CNPJ = "00000000000191", ChNFe = chave, NSeqEvento = indice + 1,
                            DhEventoField = "2026-11-13T10:00:00-03:00", VerEvento = "1.00", DetEvento = dado.Detalhe
                        }
                    };
                }).ToList()
            };
        }

        private static XmlDocument CopiarDetalhe(XmlElement detalhe)
        {
            var xml = new XmlDocument();
            xml.AppendChild(xml.ImportNode(detalhe, true));
            return xml;
        }

        private static void ValidarDetalhe(XmlElement detalhe, int codigo)
        {
            var validar = new ValidarSchema();
            validar.Validar(CopiarDetalhe(detalhe), $"NFe.e{codigo}_v1.00.xsd", Ns);
            Assert.True(validar.Success, validar.ErrorMessage);
        }
    }
}
