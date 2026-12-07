#pragma warning disable CS1591

#if INTEROP
using System.Runtime.InteropServices;
#endif
using System;
using System.Collections.Generic;
using System.Globalization;
using System.Reflection;
using System.Text;
using System.Xml;
using System.Xml.Schema;
using System.Xml.Serialization;
using Unimake.Business.DFe.Servicos;
using Unimake.Business.DFe.Utility;

namespace Unimake.Business.DFe.Xml.NFe
{
    /// <summary>
    /// Classe para envio dos eventos da NFe/NFCe
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.EnvEvento")]
    [ComVisible(true)]
#endif
    [Serializable()]
    [XmlRoot("envEvento", Namespace = "http://www.portalfiscal.inf.br/nfe", IsNullable = false)]
    public class EnvEvento : XMLBase
    {
        private void SignEvent(Evento evento, XmlElement xmlEl)
        {
            var signature = xmlEl.GetElementsByTagName("Signature")[0];
            if (signature != null)
            {
                var signatureEvento = new XmlDocument();

                signatureEvento.LoadXml(signature.OuterXml);
                evento.Signature = XMLUtility.Deserializar<Signature>(signatureEvento);
            }
        }

        /// <summary>
        /// Eventos da NFe/NFCe
        /// </summary>
        [XmlElement("evento", Order = 2)]
        public List<Evento> Evento { get; set; } = new List<Evento>();

        /// <summary>
        /// Número do lote de eventos
        /// </summary>
        [XmlElement("idLote", Order = 1)]
        public string IdLote { get; set; }

        /// <summary>
        /// Versão schema do XML de lote de eventos
        /// </summary>
        [XmlAttribute(AttributeName = "versao", DataType = "token")]
        public string Versao { get; set; }

        public override void ReadXml(XmlDocument document)
        {
            base.ReadXml(document);

            PreparaItemPedido(document);
            PreparaDetPag(document);
            PrepararGConsumo(document);
            PrepararGPerecimentoAdquirente(document);
            PrepararGPerecimento(document);
            PrepararGItemNaoFornecido(document);
            PrepararGCredPres(document);
            PrepararGImobilizado(document);
            PrepararGConsumoComb(document);
            PrepararGCredito(document);
        }

        private XmlNodeList ObterGruposDoEvento(XmlDocument xmlDoc, Evento evento, string nomeGrupo)
        {
            var namespaces = new XmlNamespaceManager(xmlDoc.NameTable);
            namespaces.AddNamespace("nfe", "http://www.portalfiscal.inf.br/nfe");

            // A desserialização mantém a ordem dos eventos. A posição distingue também
            // entradas repetidas, sem buscar grupos de outro evento com o mesmo tipo.
            var posicao = Evento.IndexOf(evento) + 1;
            return xmlDoc.SelectNodes("/nfe:envEvento/nfe:evento[" + posicao +
                "]/nfe:infEvento/nfe:detEvento/nfe:" + nomeGrupo, namespaces);
        }

        public void PreparaDetPag(XmlDocument xmlDoc)
        {
            foreach (var evento in Evento)
            {
                if (evento.InfEvento.DetEvento is DetEventoConciliacaoFinanceira detEvento)
                {
                    var detPags = ObterGruposDoEvento(xmlDoc, evento, "detPag");

                    detEvento.DetPag = new List<DetPagECONF>();

                    foreach (var nodeDetPag in detPags)
                    {
                        var elementDetPag = (XmlElement)nodeDetPag;

                        detEvento.DetPag.Add(new DetPagECONF
                        {
#if INTEROP
                            IndPag = elementDetPag.GetElementsByTagName("indPag").Count > 0 ? (IndicadorPagamento)Convert.ToInt32(elementDetPag.GetElementsByTagName("indPag")[0].InnerText) : (IndicadorPagamento)(-1),
#else
                            IndPag = elementDetPag.GetElementsByTagName("indPag").Count > 0 ? (IndicadorPagamento?)Convert.ToInt32(elementDetPag.GetElementsByTagName("indPag")[0].InnerText) : null,
#endif
                            TPag = (MeioPagamento)Convert.ToInt32(elementDetPag.GetElementsByTagName("tPag")[0].InnerText),
                            XPag = elementDetPag.GetElementsByTagName("xPag").Count > 0 ? elementDetPag.GetElementsByTagName("xPag")[0].InnerText : "",
                            VPag = Convert.ToDouble(elementDetPag.GetElementsByTagName("vPag")[0].InnerText, CultureInfo.InvariantCulture),
                            DPag = Convert.ToDateTime(elementDetPag.GetElementsByTagName("dPag")[0].InnerText, CultureInfo.InvariantCulture),
                            CNPJPag = elementDetPag.GetElementsByTagName("CNPJPag").Count > 0 ? elementDetPag.GetElementsByTagName("CNPJPag")[0].InnerText : "",
                            UFPag = elementDetPag.GetElementsByTagName("CNPJPag").Count > 0 ? (UFBrasil)Enum.Parse(typeof(UFBrasil), elementDetPag.GetElementsByTagName("UFPag")[0].InnerText) : UFBrasil.AN,
                            CNPJIF = elementDetPag.GetElementsByTagName("CNPJIF").Count > 0 ? elementDetPag.GetElementsByTagName("CNPJIF")[0].InnerText : "",
#if INTEROP
                            TBand = elementDetPag.GetElementsByTagName("tBand").Count > 0 ? (BandeiraOperadoraCartao)Convert.ToInt32(elementDetPag.GetElementsByTagName("tBand")[0].InnerText) : (BandeiraOperadoraCartao)(-1),
#else
                            TBand = elementDetPag.GetElementsByTagName("tBand").Count > 0 ? (BandeiraOperadoraCartao?)Convert.ToInt32(elementDetPag.GetElementsByTagName("tBand")[0].InnerText) : null,
#endif
                            CAut = elementDetPag.GetElementsByTagName("cAut").Count > 0 ? elementDetPag.GetElementsByTagName("cAut")[0].InnerText : "",
                            CNPJReceb = elementDetPag.GetElementsByTagName("CNPJReceb").Count > 0 ? elementDetPag.GetElementsByTagName("CNPJReceb")[0].InnerText : "",
                            UFReceb = elementDetPag.GetElementsByTagName("CNPJReceb").Count > 0 ? (UFBrasil)Enum.Parse(typeof(UFBrasil), elementDetPag.GetElementsByTagName("UFReceb")[0].InnerText) : UFBrasil.AN,
                        });
                    }
                }
            }
        }

        public void PreparaItemPedido(XmlDocument xmlDoc)
        {
            foreach (var evento in Evento)
            {
                if (evento.InfEvento.DetEvento is DetEventoPedidoProrrogPrazoICMS detEvento)
                {
                    var itensPedidos = ObterGruposDoEvento(xmlDoc, evento, "itemPedido");

                    detEvento.ItemPedido = new List<ItemPedidoProrrogPrazoICMS>();

                    foreach (var nodeItemPedido in itensPedidos)
                    {
                        var elementItemPedido = (XmlElement)nodeItemPedido;

                        detEvento.ItemPedido.Add(new ItemPedidoProrrogPrazoICMS
                        {
                            NumItem = Convert.ToInt32(elementItemPedido.GetAttribute("numItem")),
                            QtdeItem = Convert.ToDouble(elementItemPedido.GetElementsByTagName("qtdeItem")[0].InnerText, CultureInfo.InvariantCulture)
                        });
                    }
                }
            }
        }

        public void PrepararGConsumo(XmlDocument xmlDoc)
        {
            foreach (var evento in Evento)
            {
                if (evento.InfEvento.DetEvento is DetEventoImportacaoALCZFMNaoConvertidaIsencao detEvento)
                {
                    var gConsumos = ObterGruposDoEvento(xmlDoc, evento, "gConsumo");

                    detEvento.GConsumo = new List<GConsumo>();

                    foreach (var nodeGConsumo in gConsumos)
                    {
                        var elementGConsumo = (XmlElement)nodeGConsumo;

                        detEvento.GConsumo.Add(new GConsumo
                        {
                            NItem = Convert.ToInt32(elementGConsumo.GetAttribute("nItem")),
                            VIBS = Convert.ToDouble(elementGConsumo.GetElementsByTagName("vIBS")[0].InnerText, CultureInfo.InvariantCulture),
                            VCBS = Convert.ToDouble(elementGConsumo.GetElementsByTagName("vCBS")[0].InnerText, CultureInfo.InvariantCulture),
                        });

                        if (elementGConsumo.GetElementsByTagName("gControleEstoque").Count > 0)
                        {
                            var elementGControleEstoque = (XmlElement)elementGConsumo.GetElementsByTagName("gControleEstoque")[0];

                            detEvento.GConsumo[detEvento.GConsumo.Count - 1].GControleEstoque = new GControleEstoque
                            {
                                Qtde = Convert.ToDouble(elementGControleEstoque.GetElementsByTagName("qtde")[0].InnerText, CultureInfo.InvariantCulture),
                                Unidade = elementGControleEstoque.GetElementsByTagName("unidade")[0].InnerText
                            };
                        }
                    }
                }
            }
        }

        public void PrepararGPerecimento(XmlDocument xmlDoc)
        {
            foreach (var evento in Evento)
            {
                if (evento.InfEvento.DetEvento is DetEventoPerecimentoDuranteTransporteContratadoFornecedor detEvento)
                {
                    var gPerecimento = ObterGruposDoEvento(xmlDoc, evento, "gPerecimento");

                    detEvento.GPerecimento = new List<GPerecimento>();

                    foreach (var nodeGPerecimento in gPerecimento)
                    {
                        var elementGPerecimento = (XmlElement)nodeGPerecimento;

                        detEvento.GPerecimento.Add(new GPerecimento
                        {
                            NItem = Convert.ToInt32(elementGPerecimento.GetAttribute("nItem")),
                            VIBS = Convert.ToDouble(elementGPerecimento.GetElementsByTagName("vIBS")[0].InnerText, CultureInfo.InvariantCulture),
                            VCBS = Convert.ToDouble(elementGPerecimento.GetElementsByTagName("vCBS")[0].InnerText, CultureInfo.InvariantCulture),
                        });

                        if (elementGPerecimento.GetElementsByTagName("gControleEstoque").Count > 0)
                        {
                            var elementGControleEstoque = (XmlElement)elementGPerecimento.GetElementsByTagName("gControleEstoque")[0];

                            detEvento.GPerecimento[detEvento.GPerecimento.Count - 1].GControleEstoque = new GControleEstoquePerecimento
                            {
                                QPerecimento = Convert.ToDouble(elementGControleEstoque.GetElementsByTagName("qPerecimento")[0].InnerText, CultureInfo.InvariantCulture),
                                UPerecimento = elementGControleEstoque.GetElementsByTagName("uPerecimento")[0].InnerText,
                                VIBS = Convert.ToDouble(elementGControleEstoque.GetElementsByTagName("vIBS")[0].InnerText, CultureInfo.InvariantCulture),
                                VCBS = Convert.ToDouble(elementGControleEstoque.GetElementsByTagName("vCBS")[0].InnerText, CultureInfo.InvariantCulture)
                            };
                        }
                    }
                }
            }
        }

        public void PrepararGPerecimentoAdquirente(XmlDocument xmlDoc)
        {
            foreach (var evento in Evento)
            {
                if (evento.InfEvento.DetEvento is DetEventoPerecimentoDuranteTransporteContratadoAdquirente detEvento)
                {
                    var gPerecimento = ObterGruposDoEvento(xmlDoc, evento, "gPerecimento");

                    detEvento.GPerecimento = new List<GPerecimentoAdquirente>();

                    foreach (var nodeGPerecimento in gPerecimento)
                    {
                        var elementGPerecimento = (XmlElement)nodeGPerecimento;

                        detEvento.GPerecimento.Add(new GPerecimentoAdquirente
                        {
                            NItem = Convert.ToInt32(elementGPerecimento.GetAttribute("nItem")),
                            VIBS = Convert.ToDouble(elementGPerecimento.GetElementsByTagName("vIBS")[0].InnerText, CultureInfo.InvariantCulture),
                            VCBS = Convert.ToDouble(elementGPerecimento.GetElementsByTagName("vCBS")[0].InnerText, CultureInfo.InvariantCulture),
                        });

                        if (elementGPerecimento.GetElementsByTagName("gControleEstoque").Count > 0)
                        {
                            var elementGControleEstoque = (XmlElement)elementGPerecimento.GetElementsByTagName("gControleEstoque")[0];

                            detEvento.GPerecimento[detEvento.GPerecimento.Count - 1].GControleEstoque = new GControleEstoquePerecimentoAdquirente
                            {
                                QPerecimento = Convert.ToDouble(elementGControleEstoque.GetElementsByTagName("qPerecimento")[0].InnerText, CultureInfo.InvariantCulture),
                                UPerecimento = elementGControleEstoque.GetElementsByTagName("uPerecimento")[0].InnerText
                            };
                        }
                    }
                }
            }
        }
        public void PrepararGItemNaoFornecido(XmlDocument xmlDoc)
        {
            foreach (var evento in Evento)
            {
                if (evento.InfEvento.DetEvento is DetEventoFornecimentoNaoRealizadoComPagamentoAntecipado detEvento)
                {
                    var gItemNaoFornecido = ObterGruposDoEvento(xmlDoc, evento, "gItemNaoFornecido");

                    detEvento.GItemNaoFornecido = new List<GItemNaoFornecido>();

                    foreach (var nodeGItemNaoFornecido in gItemNaoFornecido)
                    {
                        var elementGItemNaoFornecido = (XmlElement)nodeGItemNaoFornecido;

                        detEvento.GItemNaoFornecido.Add(new GItemNaoFornecido
                        {
                            NItem = Convert.ToInt32(elementGItemNaoFornecido.GetAttribute("nItem")),
                            VIBS = Convert.ToDouble(elementGItemNaoFornecido.GetElementsByTagName("vIBS")[0].InnerText, CultureInfo.InvariantCulture),
                            VCBS = Convert.ToDouble(elementGItemNaoFornecido.GetElementsByTagName("vCBS")[0].InnerText, CultureInfo.InvariantCulture),
                        });

                        if (elementGItemNaoFornecido.GetElementsByTagName("gControleEstoque").Count > 0)
                        {
                            var elementGControleEstoque = (XmlElement)elementGItemNaoFornecido.GetElementsByTagName("gControleEstoque")[0];

                            detEvento.GItemNaoFornecido[detEvento.GItemNaoFornecido.Count - 1].GControleEstoque = new GControleEstoqueFornecimento
                            {
                                QNaoFornecida = Convert.ToDouble(elementGControleEstoque.GetElementsByTagName("qNaoFornecida")[0].InnerText, CultureInfo.InvariantCulture),
                                UNaoFornecida = elementGControleEstoque.GetElementsByTagName("uNaoFornecida")[0].InnerText,
                            };
                        }
                    }
                }
            }
        }

        public void PrepararGCredPres(XmlDocument xmlDoc)
        {
            foreach (var evento in Evento)
            {
                if (evento.InfEvento.DetEvento is DetEventoSolicitacaoApropriacaoCreditoPresumido detEvento)
                {
                    var gCredPresOper = ObterGruposDoEvento(xmlDoc, evento, "gCredPresOper");

                    detEvento.GCredPresOper = new List<GCredPresOperEvento>();

                    foreach (var nodeGCredPresOper in gCredPresOper)
                    {
                        var elementGCredPresOper = (XmlElement)nodeGCredPresOper;

                        detEvento.GCredPresOper.Add(new GCredPresOperEvento
                        {
                            NItem = Convert.ToInt32(elementGCredPresOper.GetAttribute("nItem")),
                            VBCCredPres = Convert.ToDouble(elementGCredPresOper.GetElementsByTagName("vBCCredPres")[0].InnerText, CultureInfo.InvariantCulture),
                            CCredPres = elementGCredPresOper.GetElementsByTagName("cCredPres")[0].InnerText,
                        });

                        var indice = detEvento.GCredPresOper.Count - 1;

                        if (elementGCredPresOper.GetElementsByTagName("gIBSCredPres").Count > 0)
                        {
                            var elementGIBSCredPres = (XmlElement)elementGCredPresOper.GetElementsByTagName("gIBSCredPres")[0];

                            detEvento.GCredPresOper[indice].GIBSCredPres = new GIBSCredPresEvento
                            {
                                PCredPres = Convert.ToDouble(elementGIBSCredPres.GetElementsByTagName("pCredPres")[0].InnerText, CultureInfo.InvariantCulture),
                                VCredPres = Convert.ToDouble(elementGIBSCredPres.GetElementsByTagName("vCredPres")[0].InnerText, CultureInfo.InvariantCulture)
                            };
                        }

                        if (elementGCredPresOper.GetElementsByTagName("gCBSCredPres").Count > 0)
                        {
                            var elementGCBSCredPres = (XmlElement)elementGCredPresOper.GetElementsByTagName("gCBSCredPres")[0];

                            detEvento.GCredPresOper[indice].GCBSCredPres = new GCBSCredPresEvento
                            {
                                PCredPres = Convert.ToDouble(elementGCBSCredPres.GetElementsByTagName("pCredPres")[0].InnerText, CultureInfo.InvariantCulture),
                                VCredPres = Convert.ToDouble(elementGCBSCredPres.GetElementsByTagName("vCredPres")[0].InnerText, CultureInfo.InvariantCulture)
                            };
                        }
                    }
                }
            }
        }

        public void PrepararGImobilizado(XmlDocument xmlDoc)
        {
            foreach (var evento in Evento)
            {
                if (evento.InfEvento.DetEvento is DetEventoImobilizacaoItem detEvento)
                {
                    var gImobilizacao = ObterGruposDoEvento(xmlDoc, evento, "gImobilizacao");

                    detEvento.GImobilizacao = new List<GImobilizacao>();

                    foreach (var nodeGImobilizacao in gImobilizacao)
                    {
                        var elementGImobilizacao = (XmlElement)nodeGImobilizacao;

                        detEvento.GImobilizacao.Add(new GImobilizacao
                        {
                            NItem = Convert.ToInt32(elementGImobilizacao.GetAttribute("nItem")),
                            VIBS = Convert.ToDouble(elementGImobilizacao.GetElementsByTagName("vIBS")[0].InnerText, CultureInfo.InvariantCulture),
                            VCBS = Convert.ToDouble(elementGImobilizacao.GetElementsByTagName("vCBS")[0].InnerText, CultureInfo.InvariantCulture),
                        });

                        if (elementGImobilizacao.GetElementsByTagName("gControleEstoque").Count > 0)
                        {
                            var elementGControleEstoque = (XmlElement)elementGImobilizacao.GetElementsByTagName("gControleEstoque")[0];

                            detEvento.GImobilizacao[detEvento.GImobilizacao.Count - 1].GControleEstoque = new GControleEstoqueImobilizacao
                            {
                                QImobilizado = Convert.ToDouble(elementGControleEstoque.GetElementsByTagName("qImobilizado")[0].InnerText, CultureInfo.InvariantCulture),
                                UImobilizado = elementGControleEstoque.GetElementsByTagName("uImobilizado")[0].InnerText
                            };
                        }
                    }
                }
            }
        }

        public void PrepararGConsumoComb(XmlDocument xmlDoc)
        {
            foreach (var evento in Evento)
            {
                if (evento.InfEvento.DetEvento is DetEventoSolicitacaoApropriacaoCreditoCombustivel detEvento)
                {
                    var gConsumoComb = ObterGruposDoEvento(xmlDoc, evento, "gConsumoComb");

                    detEvento.GConsumoComb = new List<GConsumoComb>();

                    foreach (var nodeGConsumoComb in gConsumoComb)
                    {
                        var elementGConsumoComb = (XmlElement)nodeGConsumoComb;

                        detEvento.GConsumoComb.Add(new GConsumoComb
                        {
                            NItem = Convert.ToInt32(elementGConsumoComb.GetAttribute("nItem")),
                            VIBS = Convert.ToDouble(elementGConsumoComb.GetElementsByTagName("vIBS")[0].InnerText, CultureInfo.InvariantCulture),
                            VCBS = Convert.ToDouble(elementGConsumoComb.GetElementsByTagName("vCBS")[0].InnerText, CultureInfo.InvariantCulture),
                        });

                        if (elementGConsumoComb.GetElementsByTagName("gControleEstoque").Count > 0)
                        {
                            var elementGControleEstoque = (XmlElement)elementGConsumoComb.GetElementsByTagName("gControleEstoque")[0];

                            detEvento.GConsumoComb[detEvento.GConsumoComb.Count - 1].GControleEstoque = new GControleEstoqueConsumoComb
                            {
                                QComb = Convert.ToDouble(elementGControleEstoque.GetElementsByTagName("qComb")[0].InnerText, CultureInfo.InvariantCulture),
                                UComb = elementGControleEstoque.GetElementsByTagName("uComb")[0].InnerText
                            };
                        }
                    }
                }
            }
        }

        public void PrepararGCredito(XmlDocument xmlDoc)
        {
            foreach (var evento in Evento)
            {
                if (evento.InfEvento.DetEvento is DetEventoSolicitacaoApropriacaoCreditoBensServicosAdquirente detEvento)
                {
                    var gCredito = ObterGruposDoEvento(xmlDoc, evento, "gCredito");

                    detEvento.GCredito = new List<GCredito>();

                    foreach (var nodeGCredito in gCredito)
                    {
                        var elementGCredito = (XmlElement)nodeGCredito;

                        detEvento.GCredito.Add(new GCredito
                        {
                            NItem = Convert.ToInt32(elementGCredito.GetAttribute("nItem")),
                            VCredIBS = Convert.ToDouble(elementGCredito.GetElementsByTagName("vCredIBS")[0].InnerText, CultureInfo.InvariantCulture),
                            VCredCBS = Convert.ToDouble(elementGCredito.GetElementsByTagName("vCredCBS")[0].InnerText, CultureInfo.InvariantCulture),
                        });
                    }
                }
            }
        }

#if INTEROP
        /// <summary>
        /// Adicionar novo elemento a lista
        /// </summary>
        /// <param name="evento">Elemento</param>
        public void AddEvento(Evento evento)
        {
            if (Evento == null)
            {
                Evento = new List<Evento>();
            }

            Evento.Add(evento);
        }

        /// <summary>
        /// Retorna o elemento da lista Evento (Utilizado para linguagens diferentes do CSharp que não conseguem pegar o conteúdo da lista)
        /// </summary>
        /// <param name="index">Índice da lista a ser retornado (Começa com 0 (zero))</param>
        /// <returns>Conteúdo do index passado por parâmetro da Evento</returns>
        public Evento GetEvento(int index)
        {
            if ((Evento?.Count ?? 0) == 0)
            {
                return default;
            }

            return Evento[index];
        }

        /// <summary>
        /// Retorna a quantidade de elementos existentes na lista Evento
        /// </summary>
        public int GetEventoCount => (Evento != null ? Evento.Count : 0);
#endif

        public override XmlDocument GerarXML()
        {
            var xmlDocument = base.GerarXML();

            #region Adicionar o atributo de namespace que falta nas tags "evento"

            var attribute = GetType().GetCustomAttribute<XmlRootAttribute>();

            for (var i = 0; i < xmlDocument.GetElementsByTagName("evento").Count; i++)
            {
                var xmlElement = (XmlElement)xmlDocument.GetElementsByTagName("evento")[i];
                xmlElement.SetAttribute("xmlns", attribute.Namespace);
            }

            #endregion Adicionar o atributo de namespace que falta nas tags "evento"

            return xmlDocument;
        }

        public override T LerXML<T>(XmlDocument doc)
        {
            if (typeof(T) != typeof(EnvEvento))
            {
                throw new InvalidCastException($"Cannot cast type '{typeof(T).Name}' into type '{typeof(EnvEvento).Name}'.");
            }

            var retornar = base.LerXML<T>(doc) as EnvEvento;

            var eventos = doc.GetElementsByTagName("evento");

            if ((eventos?.Count ?? 0) > 0)
            {
                retornar.Evento = new List<Evento>();

                foreach (XmlElement xmlEl in eventos)
                {
                    var xml = new StringBuilder();
                    xml.Append("<?xml version=\"1.0\" encoding=\"utf-8\"?>");
                    xml.Append($"<envEvento xmlns=\"{xmlEl.NamespaceURI}\">");
                    xml.Append($"{xmlEl.OuterXml}</envEvento>");

                    var envEvt = XMLUtility.Deserializar<EnvEvento>(xml.ToString());
                    var evt = envEvt.Evento[0];
                    SignEvent(evt, xmlEl);
                    retornar.Evento.Add(evt);
                }
            }

            return (T)(object)retornar;
        }

        /// <summary>
        /// Desserializar o XML no objeto EnvEvento
        /// </summary>
        /// <param name="filename">Localização do arquivo XML do envEvento</param>
        /// <returns>Objeto do EnvEvento</returns>
        public EnvEvento LoadFromFile(string filename)
        {
            var doc = new XmlDocument();
            doc.LoadXml(System.IO.File.ReadAllText(filename, Encoding.UTF8));
            return XMLUtility.Deserializar<EnvEvento>(doc);
        }

        /// <summary>
        /// Desserializar o XML envEvento no objeto EnvEvento
        /// </summary>
        /// <param name="xml">string do XML envEvento</param>
        /// <returns>Objeto da EnvEvento</returns>
        public EnvEvento LoadFromXML(string xml) => XMLUtility.Deserializar<EnvEvento>(xml);
    }

    /// <summary>
    /// Classe do evento da NFe/NFCe
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.Evento")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlType(Namespace = "http://www.portalfiscal.inf.br/nfe")]
    [XmlRoot("evento", Namespace = "http://www.portalfiscal.inf.br/nfe", IsNullable = false)]
    public class Evento : XMLBase
    {
        /// <summary>
        /// Informações do evento
        /// </summary>
        [XmlElement("infEvento", Order = 0)]
        public InfEvento InfEvento { get; set; }

        [XmlElement("Signature", Namespace = "http://www.w3.org/2000/09/xmldsig#", Order = 1)]
        public Signature Signature { get; set; }

        /// <summary>
        /// Versão do schema do XML do evento
        /// </summary>
        [XmlAttribute(AttributeName = "versao", DataType = "token")]
        public string Versao { get; set; }
    }

    /// <summary>
    /// Classe de informações do evento
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.InfEvento")]
    [ComVisible(true)]
#endif
    [Serializable()]
    [XmlType(AnonymousType = true, Namespace = "http://www.portalfiscal.inf.br/nfe")]
    public class InfEvento
    {
        #region Private Fields

        private EventoDetalhe _detEvento;

        #endregion Private Fields

        #region Public Properties

        /// <summary>
        /// Chave da NFe/NFCe vinculada ao evento
        /// </summary>
        [XmlElement("chNFe", Order = 4)]
        public string ChNFe { get; set; }

        /// <summary>
        /// CNPJ do autor do evento
        /// </summary>
        [XmlElement("CNPJ", Order = 2)]
        public string CNPJ { get; set; }

        /// <summary>
        /// Código do órgão de recepção do Evento.
        /// Utilizar a Tabela do IBGE extendida, utilizar 91 para identificar o Ambiente Nacional
        /// </summary>
        [XmlIgnore]
        public UFBrasil COrgao { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade COrgao para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("cOrgao", Order = 0)]
        public int COrgaoField
        {
            get => (int)COrgao;
            set => COrgao = (UFBrasil)Enum.Parse(typeof(UFBrasil), value.ToString());
        }

        /// <summary>
        /// CPF do autor do evento
        /// </summary>
        [XmlElement("CPF", Order = 3)]
        public string CPF { get; set; }

        /// <summary>
        /// Detalhamento do evento
        /// </summary>
        [XmlElement("detEvento", Order = 9)]
        public EventoDetalhe DetEvento
        {
            get => _detEvento;
            set
            {
                switch (TpEvento)
                {
                    case 0:
                        _detEvento = value;
                        break;

                    case TipoEventoNFe.CartaCorrecao:
                        _detEvento = new DetEventoCCE();
                        break;

                    case TipoEventoNFe.Cancelamento:
                        _detEvento = new DetEventoCanc();
                        break;

                    case TipoEventoNFe.ManifestacaoConfirmacaoOperacao:
                    case TipoEventoNFe.ManifestacaoCienciaOperacao:
                    case TipoEventoNFe.ManifestacaoDesconhecimentoOperacao:
                    case TipoEventoNFe.ManifestacaoOperacaoNaoRealizada:
                        _detEvento = new DetEventoManif();
                        break;

                    case TipoEventoNFe.AtorInteressadoNFe:
                        COrgao = UFBrasil.AN; //Sempre será 91, somente o ambiente nacional vai autorizar este evento
                        _detEvento = new DetEventoAtorInteressadoNFe();
                        break;

                    case TipoEventoNFe.CancelamentoPorSubstituicao:
                        _detEvento = new DetEventoCancSubst();
                        break;

                    case TipoEventoNFe.EPEC:
                        _detEvento = new DetEventoEPEC();
                        break;

                    case TipoEventoNFe.ComprovanteEntregaNFe:
                        _detEvento = new DetEventoCompEntregaNFe();
                        break;

                    case TipoEventoNFe.CancelamentoComprovanteEntregaNFe:
                        _detEvento = new DetEventoCancCompEntregaNFe();
                        break;

                    case TipoEventoNFe.PedidoProrrogacaoPrazo1:
                    case TipoEventoNFe.PedidoProrrogacaoPrazo2:
                        _detEvento = new DetEventoPedidoProrrogPrazoICMS();
                        break;

                    case TipoEventoNFe.CancelamentoPedidoProrrogacaoPrazo1:
                    case TipoEventoNFe.CancelamentoPedidoProrrogacaoPrazo2:
                        _detEvento = new DetEventoCancPedidoProrrogPrazoICMS();
                        break;

                    case TipoEventoNFe.CTeAutorizado:
                        _detEvento = new DetEventoCTeAutorizado();
                        break;

                    case TipoEventoNFe.MDFeAutorizadoComCTe:
                        _detEvento = new DetEventoMDFeAutorizadoComCTe();
                        break;

                    case TipoEventoNFe.ComprovantedeEntregaCTe:
                        _detEvento = new DetEventoComprovanteEntregaCTe();
                        break;

                    case TipoEventoNFe.CancelamentoComprovantedeEntregaCTe:
                        _detEvento = new DetEventoCancelamentoComprovanteEntregaCTe();
                        break;

                    case TipoEventoNFe.AverbacaoDeExportacao:
                        _detEvento = new DetEventoAverbacaoExportacao();
                        break;

                    case TipoEventoNFe.VistoriaSUFRAMASEFAZ:
                        _detEvento = new DetEventoVistoriaSuframaSEFAZ();
                        break;

                    case TipoEventoNFe.VistoriaSUFRAMA:
                        _detEvento = new DetEventoVistoriaSuframa();
                        break;

                    case TipoEventoNFe.InternalizacaoSUFRAMA:
                        _detEvento = new DetEventoInternalizacaoSUFRAMA();
                        break;

                    case TipoEventoNFe.InsucessoEntregaNFe:
                        COrgao = UFBrasil.SVRS; //Sempre será 92 no caso de Insucesso da Entrega da NFe, somente SVRS vai autorizar este evento.
                        _detEvento = new DetEventoInsucessoEntregaNFe();
                        break;

                    case TipoEventoNFe.CancelamentoInsucessoEntregaNFe:
                        COrgao = UFBrasil.SVRS; //Sempre será 92 no caso de Insucesso da Entrega da NFe, somente SVRS vai autorizar este evento.
                        _detEvento = new DetEventoCancelamentoInsucessoEntregaNFe();
                        break;

                    case TipoEventoNFe.ConciliacaoFinanceira:
                        _detEvento = new DetEventoConciliacaoFinanceira();
                        break;

                    case TipoEventoNFe.CancelamentoConciliacaoFinanceira:
                        _detEvento = new DetEventoCancelamentoConciliacaoFinanceira();
                        break;

                    case TipoEventoNFe.VinculacaoPagamento:
                        _detEvento = new DetEventoVinculacaoPagamento();
                        break;

                    case TipoEventoNFe.CancelamentoDeEvento:
                        _detEvento = new DetEventoCancelamentoDeEvento();
                        break;

                    case TipoEventoNFe.InformacaoEfetivoPagamentoIntegral:
                        _detEvento = new DetEventoInformacaoEfetivoPagamentoIntegral();
                        break;

                    case TipoEventoNFe.ImportacaoALCZFMNaoConvertidaIsencao:
                        _detEvento = new DetEventoImportacaoALCZFMNaoConvertidaIsencao();
                        break;

                    case TipoEventoNFe.AtualizacaoDataPrevisaoEntrega:
                        _detEvento = new DetEventoAtualizacaoDataPrevisaoEntrega();
                        break;

                    case TipoEventoNFe.AceiteDebitoApuracaoEmissaoNotaCredito:
                        _detEvento = new DetEventoAceiteDebitoApuracaoEmissaoNotaCredito();
                        break;

                    case TipoEventoNFe.ManifestacaoPedidoTransferenciaCreditoIBSOperacaoSucessao:
                        _detEvento = new DetEventoManifestacaoPedidoTransferenciaCreditoIBSOperacaoSucessao();
                        break;

                    case TipoEventoNFe.ManifestacaoPedidoTransferenciaCreditoCBSOperacaoSucessao:
                        _detEvento = new DetEventoManifestacaoPedidoTransferenciaCreditoCBSOperacaoSucessao();
                        break;

                    case TipoEventoNFe.ManifestacaoFiscoPedidoTransferenciaCreditoIBSOperacaoSucessao:
                        _detEvento = new DetEventoManifestacaoFiscoPedidoTransferenciaCreditoIBSOperacaoSucessao();
                        break;

                    case TipoEventoNFe.ManifestacaoFiscoPedidoTransferenciaCreditoCBSOperacaoSucessao:
                        _detEvento = new DetEventoManifestacaoFiscoPedidoTransferenciaCreditoCBSOperacaoSucessao();
                        break;

                    case TipoEventoNFe.PerecimentoDuranteTransporteContratadoFornecedor:
                        _detEvento = new DetEventoPerecimentoDuranteTransporteContratadoFornecedor();
                        break;

                    case TipoEventoNFe.FornecimentoNaoRealizadoComPagamentoAntecipado:
                        _detEvento = new DetEventoFornecimentoNaoRealizadoComPagamentoAntecipado();
                        break;

                    case TipoEventoNFe.SolicitacaoApropriacaoCreditoPresumido:
                        _detEvento = new DetEventoSolicitacaoApropriacaoCreditoPresumido();
                        break;

                    case TipoEventoNFe.PerecimentoDuranteTransporteContratadoAdquirente:
                        _detEvento = new DetEventoPerecimentoDuranteTransporteContratadoAdquirente();
                        break;

                    case TipoEventoNFe.ImobilizacaoItem:
                        _detEvento = new DetEventoImobilizacaoItem();
                        break;

                    case TipoEventoNFe.SolicitacaoApropriacaoCreditoCombustivel:
                        _detEvento = new DetEventoSolicitacaoApropriacaoCreditoCombustivel();
                        break;

                    case TipoEventoNFe.SolicitacaoApropriacaoCreditoBensServicosAdquirente:
                        _detEvento = new DetEventoSolicitacaoApropriacaoCreditoBensServicosAdquirente();
                        break;                        

                    case TipoEventoNFe.SolicitacaoApropriacaoCreditoCBSDevolucao:
                        _detEvento = value as DetEventoSolicitacaoApropriacaoCreditoCBSDevolucao
                            ?? new DetEventoSolicitacaoApropriacaoCreditoCBSDevolucao();
                        break;

                    case TipoEventoNFe.AceiteCreditoApuracaoEmissaoNotaDebito:
                        _detEvento = value as DetEventoAceiteCreditoApuracaoEmissaoNotaDebito
                            ?? new DetEventoAceiteCreditoApuracaoEmissaoNotaDebito();
                        break;

                    case TipoEventoNFe.ApresentacaoDesembaracoFiscal:
                        _detEvento = value as DetEventoApresentacaoDesembaracoFiscal
                            ?? new DetEventoApresentacaoDesembaracoFiscal();
                        break;

                    case TipoEventoNFe.ConclusaoDesembaracoFiscal:
                        _detEvento = value as DetEventoConclusaoDesembaracoFiscal
                            ?? new DetEventoConclusaoDesembaracoFiscal();
                        break;

                    case TipoEventoNFe.Evento412140:
                        _detEvento = new DetEventoTributacaoSN();
                        break;

                    default:
                        throw new NotImplementedException($"O tipo de evento '{TpEvento}' não está implementado.");
                }

                _detEvento.XmlReader = value.XmlReader;
                _detEvento.ProcessReader();
            }
        }

        /// <summary>
        /// Data e Hora do Evento, formato UTC (AAAA-MM-DDThh:mm:ssTZD, onde TZD = +hh:mm ou -hh:mm)
        /// </summary>
        [XmlIgnore]
#if INTEROP
        public DateTime DhEvento { get; set; }
#else
        public DateTimeOffset DhEvento { get; set; }
#endif

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade DhEvento para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("dhEvento", Order = 5)]
        public string DhEventoField
        {
            get => DhEvento.ToString("yyyy-MM-ddTHH:mm:sszzz");
#if INTEROP
            set => DhEvento = DateTime.Parse(value);
#else
            set => DhEvento = DateTimeOffset.Parse(value);
#endif

        }

        /// <summary>
        /// ID do evento.
        /// Composto por: ID + chNFe + nSeqEvento
        /// </summary>
        [XmlAttribute(DataType = "ID")]
        public string Id
        {
            get => "ID" + ((int)TpEvento).ToString() + ChNFe + NSeqEvento.ToString("00");
            set => _ = value;
        }

        /// <summary>
        /// Sequencial do evento para o mesmo tipo de evento.
        /// Para maioria dos eventos será 1, nos casos em que possa existir mais de um evento, 
        /// como é o caso da carta de correção, o autor do evento deve numerar de forma seqüencial
        /// </summary>
        [XmlElement("nSeqEvento", Order = 7)]
        public int NSeqEvento { get; set; }

        /// <summary>
        /// Tipo de ambiente
        /// </summary>
        [XmlElement("tpAmb", Order = 1)]
        public TipoAmbiente TpAmb { get; set; }

        /// <summary>
        /// Tipo do evento da NFe/NFCe
        /// </summary>
        [XmlElement("tpEvento", Order = 6)]
        public TipoEventoNFe TpEvento { get; set; }

        /// <summary>
        /// Versão do tipo do evento
        /// </summary>
        [XmlElement("verEvento", Order = 8)]
        public string VerEvento { get; set; }

        #endregion Public Properties

        #region Public Constructors

        public InfEvento()
        {
        }

        public InfEvento(EventoDetalhe detEvento) => DetEvento = detEvento ?? throw new ArgumentNullException(nameof(detEvento));

        #endregion Public Constructors

        #region Public Methods

        public bool ShouldSerializeCNPJ() => !string.IsNullOrWhiteSpace(CNPJ);

        public bool ShouldSerializeCPF() => !string.IsNullOrWhiteSpace(CPF);

        #endregion Public Methods
    }

    /// <summary>
    /// Classe de detalhamento do evento
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.EventoDetalhe")]
    [ComVisible(true)]
#endif
    [Serializable()]
    [XmlInclude(typeof(DetEventoCanc))]
    [XmlInclude(typeof(DetEventoCCE))]
    [XmlInclude(typeof(DetEventoCancSubst))]
    public class EventoDetalhe : IXmlSerializable
    {
        #region Internal Properties

        internal XmlReader XmlReader { get; set; }

        private static readonly List<string> hasField = new List<string>
        {
            "COrgaoAutor",
        };

        private static readonly BindingFlags bindingFlags = BindingFlags.Public |
            BindingFlags.Instance |
            BindingFlags.IgnoreCase;

        #endregion Internal Properties

        #region Internal Methods

        internal virtual void ProcessReader()
        {
            if (XmlReader == null)
            {
                return;
            }

            var type = GetType();

            if (XmlReader.HasAttributes)
            {
                if (XmlReader.GetAttribute("versao") != "")
                {
                    var pi = type.GetProperty("versao", BindingFlags.Public | BindingFlags.Instance | BindingFlags.IgnoreCase);
                    pi?.SetValue(this, XmlReader.GetAttribute("versao"));
                }
            }

            while (XmlReader.Read())
            {
                if (XmlReader.NodeType != XmlNodeType.Element)
                {
                    continue;
                }

                SetValue(type);
            }
        }

        internal virtual void SetValue(Type type)
        {
            var pi = GetPropertyInfo(type);

            if (pi == null)
            {
                return;
            }

            SetValue(pi);
        }

        internal virtual void SetValue(PropertyInfo pi) =>
            pi?.SetValue(this, Converter.ToAny(XmlReader.GetValue<object>(XmlReader.Name), pi.PropertyType));

        protected internal PropertyInfo GetPropertyInfo(Type type)
        {
            var pi = hasField.Exists(w => w.ToLower() == XmlReader.Name.ToLower()) ?
                                type.GetProperty(XmlReader.Name + "Field", bindingFlags) :
                                type.GetProperty(XmlReader.Name, bindingFlags);
            return pi;
        }

        #endregion Internal Methods

        #region Public Properties

        /// <summary>
        /// Descrição do evento
        /// </summary>
        [XmlElement("descEvento", Order = 0)]
        public virtual string DescEvento { get; set; }

        /// <summary>
        /// Versão do schema do XML do evento
        /// </summary>
        [XmlAttribute(AttributeName = "versao", DataType = "token")]
        public virtual string Versao { get; set; }

        #endregion Public Properties

        #region Public Methods

        public XmlSchema GetSchema() => default;

        public virtual void ReadXml(XmlReader reader)
        {
            if (reader == null)
            {
                XmlReader = null;
                return;
            }

            // O leitor do detalhe não pode consumir os eventos ou assinaturas seguintes do lote.
            var documento = new XmlDocument { XmlResolver = null };
            var detalhe = documento.ReadNode(reader);
            XmlReader = new XmlNodeReader(detalhe);
            XmlReader.MoveToContent();
        }

        public virtual void WriteXml(XmlWriter writer) => writer.WriteAttributeString("versao", Versao);

        #endregion Public Methods
    }

    /// <summary>
    /// Classe de detalhamento do evento de cancelamento da NFe/NFCe
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoCanc")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot(ElementName = "detEvento")]
    public class DetEventoCanc : EventoDetalhe
    {
        #region Public Properties

        /// <summary>
        /// Descrição do evento.
        /// Padrão = Cancelamento
        /// </summary>
        [XmlElement("descEvento", Order = 0)]
        public override string DescEvento { get; set; } = "Cancelamento";

        /// <summary>
        /// Número do protocolo de status da NFe/NFCe
        /// </summary>
        [XmlElement("nProt", Order = 1)]
        public string NProt { get; set; }

        /// <summary>
        /// Justificativa do cancelamento da NFe/NFCe
        /// </summary>
        [XmlElement("xJust", Order = 2)]
        public string XJust { get; set; }

        #endregion Public Properties

        #region Public Methods

        public override void WriteXml(XmlWriter writer)
        {
            base.WriteXml(writer);

            writer.WriteRaw($@"
            <descEvento>{DescEvento}</descEvento>
            <nProt>{NProt}</nProt>
            <xJust>{XJust}</xJust>");
        }

        #endregion Public Methods
    }

    /// <summary>
    /// Classe de detalhamento do evento de cancelamento por substituição da NFe/NFCe
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoCancSubst")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot(ElementName = "detEvento")]
    public class DetEventoCancSubst : EventoDetalhe
    {
        #region Public Properties

        /// <summary>
        /// Descrição do evento.
        /// Padrão = Cancelamento por substituicao
        /// </summary>
        [XmlElement("descEvento", Order = 0)]
        public override string DescEvento { get; set; } = "Cancelamento por substituicao";

        /// <summary>
        /// Código do órgão autor do evento. Informar o código da UF para este evento.
        /// </summary>
        [XmlIgnore]
        public UFBrasil COrgaoAutor { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade COrgaoAutor para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("cOrgaoAutor", Order = 1)]
        public string COrgaoAutorField
        {
            get => ((int)COrgaoAutor).ToString();
            set => COrgaoAutor = Converter.ToAny<UFBrasil>(value);
        }

        /// <summary>
        /// Tipo do autor
        /// </summary>
        [XmlElement("tpAutor", Order = 2)]
        public TipoAutor TpAutor { get; set; }

        /// <summary>
        /// Versão do aplicativo que recebeu o evento
        /// </summary>
        [XmlElement("verAplic", Order = 3)]
        public string VerAplic { get; set; }

        /// <summary>
        /// Número do protocolo de status da NFe/NFCe
        /// </summary>
        [XmlElement("nProt", Order = 4)]
        public string NProt { get; set; }

        /// <summary>
        /// Justificativa do cancelamento por substituição
        /// </summary>
        [XmlElement("xJust", Order = 5)]
        public string XJust { get; set; }

        /// <summary>
        /// Chave de acesso da NFe/NFCe vinculada
        /// </summary>
        [XmlElement("chNFeRef", Order = 6)]
        public string ChNFeRef { get; set; }

        #endregion Public Properties

        #region Public Methods

        public override void WriteXml(XmlWriter writer)
        {
            base.WriteXml(writer);

            writer.WriteRaw($@"<descEvento>{DescEvento}</descEvento>" +
                $@"<cOrgaoAutor>{(int)COrgaoAutor}</cOrgaoAutor>" +
                $@"<tpAutor>{(int)TpAutor}</tpAutor>" +
                $@"<verAplic>{VerAplic}</verAplic>" +
                $@"<nProt>{NProt}</nProt>" +
                $@"<xJust>{XJust}</xJust>" +
                $@"<chNFeRef>{ChNFeRef}</chNFeRef>");
        }

        #endregion Public Methods
    }

    /// <summary>
    /// Classe de detalhamento do evento da carta de correção da NFe/NFCe
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoCCE")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot(ElementName = "detEvento")]
    public class DetEventoCCE : EventoDetalhe
    {
        #region Public Properties

        /// <summary>
        /// Descrição do evento.
        /// Padrão = Carta de Correcao
        /// </summary>
        [XmlElement("descEvento", Order = 0)]
        public override string DescEvento { get; set; } = "Carta de Correcao";

        /// <summary>
        /// Texto fixo com as condições de uso da Carta de Correção
        /// </summary>
        [XmlElement("xCondUso", Order = 2)]
        public string XCondUso { get; set; } = "A Carta de Correcao e disciplinada pelo paragrafo 1o-A do art. 7o do Convenio S/N, de 15 de dezembro de 1970 e pode ser utilizada para regularizacao de erro ocorrido na emissao de documento fiscal, desde que o erro nao esteja relacionado com: I - as variaveis que determinam o valor do imposto tais como: base de calculo, aliquota, diferenca de preco, quantidade, valor da operacao ou da prestacao; II - a correcao de dados cadastrais que implique mudanca do remetente ou do destinatario; III - a data de emissao ou de saida.";

        /// <summary>
        /// Correção a ser considerada
        /// </summary>
        [XmlElement("xCorrecao", Order = 1)]
        public string XCorrecao { get; set; }

        #endregion Public Properties

        #region Public Methods

        public override void WriteXml(XmlWriter writer)
        {
            base.WriteXml(writer);

            var xcorrecao = XCorrecao;

            xcorrecao = xcorrecao.Replace("&", "&amp;");
            xcorrecao = xcorrecao.Replace("<", "&lt;");
            xcorrecao = xcorrecao.Replace(">", "&gt;");
            xcorrecao = xcorrecao.Replace("\"", "&quot;");
            xcorrecao = xcorrecao.Replace("'", "&#39;");

            writer.WriteRaw($@"<descEvento>{DescEvento}</descEvento><xCorrecao>{xcorrecao}</xCorrecao><xCondUso>{XCondUso}</xCondUso>");
        }

        #endregion Public Methods
    }

    /// <summary>
    /// Classe de detalhamento do evento de manifestação da NFe/NFCe
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoManif")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot(ElementName = "detEvento")]
    public class DetEventoManif : EventoDetalhe
    {
        #region Public Properties

        private string DescEventoField;

        /// <summary>
        /// Informe, inclusive obdecendo letras maiúscuas e minúsculas um dos seguintes textos:
        /// </summary>
        [XmlElement("descEvento", Order = 0)]
        public override string DescEvento
        {
            get => DescEventoField;
            set
            {
                DescEventoField = value;
            }
        }

        /// <summary>
        /// Justificativa da manifestação
        /// </summary>
        [XmlElement("xJust", Order = 1)]
        public string XJust { get; set; }

        #endregion Public Properties

        #region Public Methods

        public override void WriteXml(XmlWriter writer)
        {
            base.WriteXml(writer);

            if (string.IsNullOrWhiteSpace(XJust) ||
                DescEvento.Equals("Ciencia da Operacao") ||
                DescEvento.Equals("Confirmacao da Operacao"))
            {
                writer.WriteRaw($@"<descEvento>{DescEvento}</descEvento>");
            }
            else
            {
                writer.WriteRaw($@"<descEvento>{DescEvento}</descEvento><xJust>{XJust}</xJust>");
            }
        }

        #endregion Public Methods
    }

    /// <summary>
    /// Classe de detalhamento do evento de EPEC
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoEPEC")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot(ElementName = "detEvento")]
    public class DetEventoEPEC : EventoDetalhe
    {
        internal override void SetValue(PropertyInfo pi)
        {
            if (pi.Name == nameof(Dest))
            {
                XmlReader.Read();
                Dest = new DetEventoEPECDest();
                Dest.UF = XmlReader.GetValue<UFBrasil>(nameof(Dest.UF));
                Dest.CNPJ = XmlReader.GetValue<string>(nameof(Dest.CNPJ));
                Dest.CPF = XmlReader.GetValue<string>(nameof(Dest.CPF));
                Dest.IdEstrangeiro = XmlReader.GetValue<string>(nameof(Dest.IdEstrangeiro));
                Dest.IE = XmlReader.GetValue<string>(nameof(Dest.IE));
                Dest.VNF = UConvert.ToDouble(XmlReader.GetValue<string>(nameof(Dest.VNF)), true);
                Dest.VICMS = UConvert.ToDouble(XmlReader.GetValue<string>(nameof(Dest.VICMS)), true);
                Dest.VST = UConvert.ToDouble(XmlReader.GetValue<string>(nameof(Dest.VST)), true);
                return;
            }

            base.SetValue(pi);
        }

        /// <summary>
        /// Descrição do evento.
        /// Padrão = EPEC
        /// </summary>
        [XmlElement("descEvento", Order = 0)]
        public override string DescEvento { get; set; } = "EPEC";

        /// <summary>
        /// Código do órgão autor do evento. Informar o código da UF para este evento.
        /// </summary>
        [XmlIgnore]
        public UFBrasil COrgaoAutor { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade COrgaoAutor para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("cOrgaoAutor", Order = 1)]
        public int COrgaoAutorField
        {
            get => (int)COrgaoAutor;
            set => COrgaoAutor = (UFBrasil)Enum.Parse(typeof(UFBrasil), value.ToString());
        }

        /// <summary>
        /// Tipo do autor
        /// </summary>
        [XmlElement("tpAutor", Order = 2)]
        public TipoAutor TpAutor { get; set; }

        /// <summary>
        /// Versão do aplicativo do autor do evento
        /// </summary>
        [XmlElement("verAplic", Order = 3)]
        public string VerAplic { get; set; }

        /// <summary>
        /// Data de emissão no formato UTC - AAAA-MM-DDThh:mm:ssTZD
        /// </summary>
        [XmlIgnore]
#if INTEROP
        public DateTime DhEmi { get; set; }
#else
        public DateTimeOffset DhEmi { get; set; }
#endif

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade DhEmi para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("dhEmi", Order = 4)]
        public string DhEmiField
        {
            get => DhEmi.ToString("yyyy-MM-ddTHH:mm:sszzz");
#if INTEROP
            set => DhEmi = DateTime.Parse(value);
#else
            set => DhEmi = DateTimeOffset.Parse(value);
#endif
        }

        /// <summary>
        /// Tipo do operação do documento fiscal
        /// </summary>
        [XmlElement("tpNF", Order = 5)]
        public TipoOperacao TpNF { get; set; }

        /// <summary>
        /// IE do destinatário
        /// </summary>
        [XmlElement("IE", Order = 6)]
        public string IE { get; set; }

        /// <summary>
        /// Destinatário do evento de EPEC
        /// </summary>
        [XmlElement("dest", Order = 7)]
        public DetEventoEPECDest Dest { get; set; }

        public override void WriteXml(XmlWriter writer)
        {
            base.WriteXml(writer);

            var linha = $@"<descEvento>{DescEvento}</descEvento>
                       <cOrgaoAutor>{COrgaoAutorField}</cOrgaoAutor>
                       <tpAutor>{(int)TpAutor}</tpAutor>
                       <verAplic>{VerAplic}</verAplic>
                       <dhEmi>{DhEmiField}</dhEmi>
                       <tpNF>{(int)TpNF}</tpNF>
                       <IE>{IE}</IE>";

            linha += $@"<dest>";

            linha += $@"<UF>{Dest.UF}</UF>";
            if (!string.IsNullOrWhiteSpace(Dest.CNPJ))
            {
                linha += $@"<CNPJ>{Dest.CNPJ}</CNPJ>";
            }
            if (!string.IsNullOrWhiteSpace(Dest.CPF))
            {
                linha += $@"<CPF>{Dest.CPF}</CPF>";
            }
            if (!string.IsNullOrWhiteSpace(Dest.IdEstrangeiro))
            {
                linha += $@"<idEstrangeiro>{Dest.IdEstrangeiro}</idEstrangeiro>";
            }
            if (!string.IsNullOrWhiteSpace(Dest.IE))
            {
                linha += $@"<IE>{Dest.IE}</IE>";
            }
            linha += $@"<vNF>{Dest.VNFField}</vNF>";
            linha += $@"<vICMS>{Dest.VICMSField}</vICMS>";
            linha += $@"<vST>{Dest.VSTField}</vST>";

            linha += $@"</dest>";

            writer.WriteRaw(linha);
        }
    }

    /// <summary>
    /// Classe de detalhamento do destinatário do evento de EPEC
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoEPECDest")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot(ElementName = "dest")]
    public class DetEventoEPECDest
    {
        /// <summary>
        /// Código UF do destinatário
        /// </summary>
        [XmlElement("UF", Order = 0)]
        public UFBrasil UF { get; set; }

        /// <summary>
        /// CNPJ do destinatário
        /// </summary>
        [XmlElement("CNPJ", Order = 1)]
        public string CNPJ { get; set; }

        /// <summary>
        /// CPF do destinatário
        /// </summary>
        [XmlElement("CPF", Order = 1)]
        public string CPF { get; set; }

        /// <summary>
        /// Identificador do destinatário, em caso de comprador estrangeiro
        /// </summary>
        [XmlElement("idEstrangeiro", Order = 2)]
        public string IdEstrangeiro { get; set; }

        /// <summary>
        /// IE do destinatário
        /// </summary>
        [XmlElement("IE", Order = 3)]
        public string IE { get; set; }

        /// <summary>
        /// Valor total da NFe/NFCe
        /// </summary>
        [XmlIgnore]
        public double VNF { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade VNF para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("vNF", Order = 4)]
        public string VNFField
        {
            get => VNF.ToString("F2", CultureInfo.InvariantCulture);
            set => VNF = Converter.ToDouble(value);
        }

        /// <summary>
        /// Valor total do ICMS
        /// </summary>
        [XmlIgnore]
        public double VICMS { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade VICMS para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("vICMS", Order = 5)]
        public string VICMSField
        {
            get => VICMS.ToString("F2", CultureInfo.InvariantCulture);
            set => VICMS = Converter.ToDouble(value);
        }

        /// <summary>
        /// Valor total do ICMS de substituição tributária
        /// </summary>
        [XmlIgnore]
        public double VST { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade VST para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("vST", Order = 6)]
        public string VSTField
        {
            get => VST.ToString("F2", CultureInfo.InvariantCulture);
            set => VST = Converter.ToDouble(value);
        }

        #region ShouldSerialize

        public bool ShouldSerializeCNPJ() => !string.IsNullOrWhiteSpace(CNPJ);

        public bool ShouldSerializeCPF() => !string.IsNullOrWhiteSpace(CPF);

        public bool ShouldSerializeIdEstrangeiro() => !string.IsNullOrWhiteSpace(IdEstrangeiro);

        public bool ShouldSerializeIE() => !string.IsNullOrWhiteSpace(IE);

        #endregion ShouldSerialize
    }

    /// <summary>
    /// Classe de detalhamento do evento de comprovante de entrega da NFe/NFCe
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoCompEntregaNFe")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot(ElementName = "detEvento")]
    public class DetEventoCompEntregaNFe : EventoDetalhe
    {
        #region Public Properties

        /// <summary>
        /// Descrição do evento.
        /// Padrão = Comprovante de Entrega da NF-e
        /// </summary>
        [XmlElement("descEvento", Order = 0)]
        public override string DescEvento { get; set; } = "Comprovante de Entrega da NF-e";

        /// <summary>
        /// Código do órgão autor do evento. Informar o código da UF para este evento.
        /// </summary>
        [XmlIgnore]
        public UFBrasil COrgaoAutor { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade COrgaoAutor para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("cOrgaoAutor", Order = 1)]
        public int COrgaoAutorField
        {
            get => (int)COrgaoAutor;
            set => COrgaoAutor = (UFBrasil)Enum.Parse(typeof(UFBrasil), value.ToString());
        }

        /// <summary>
        /// Tipo do autor
        /// </summary>
        [XmlIgnore]
        public TipoAutor TpAutor { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade TpAutor para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("tpAutor", Order = 2)]
        public int TpAutorField
        {
            get => (int)TpAutor;
            set
            {
                if (value != (int)TipoAutor.EmpresaEmitente)
                {
                    throw new Exception("Conteúdo da TAG <tpAutor> inválido. Valor aceito 1-Empresa emitente.");
                }

                TpAutor = (TipoAutor)Enum.Parse(typeof(TipoAutor), value.ToString());
            }
        }

        /// <summary>
        /// Versão ao aplicativo do autor do evento
        /// </summary>
        [XmlElement("verAplic", Order = 3)]
        public string VerAplic { get; set; }

        /// <summary>
        /// Data e hora do final da entrega. Formato AAAA-MM-DDThh:mm:ss
        /// </summary>
        [XmlIgnore]
#if INTEROP
        public DateTime DhEntrega { get; set; }
#else
        public DateTimeOffset DhEntrega { get; set; }
#endif

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade DhEntrega para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("dhEntrega", Order = 4)]
        public string DhEntregaField
        {
            get => DhEntrega.ToString("yyyy-MM-ddTHH:mm:sszzz");
#if INTEROP
            set => DhEntrega = DateTime.Parse(value);
#else
            set => DhEntrega = DateTimeOffset.Parse(value);
#endif
        }

        /// <summary>
        /// Número do documento de identificação da pessoa que assinou o comprovante de entrega da NFe/NFCe
        /// </summary>
        [XmlElement("nDoc", Order = 5)]
        public string NDoc { get; set; }

        /// <summary>
        /// Nome da pessoa que assinou o comprovante de entrega da NFe/NFCe
        /// </summary>
        [XmlElement("xNome", Order = 6)]
        public string XNome { get; set; }

        /// <summary>
        /// Latitude do ponto de entrega
        /// </summary>
        [XmlElement("latGPS", Order = 7)]
        public string LatGPS { get; set; }

        /// <summary>
        /// Longitude do ponto de entrega
        /// </summary>
        [XmlElement("longGPS", Order = 8)]
        public string LongGPS { get; set; }

        private string HashComprovanteField;

        /// <summary>
        /// Hash (SHA1) no formato Base64 resultante da concatenação:
        /// Chave de acesso da NFe + Base64 da imagem capturada da entrega (Exemplo: imagem capturada da assinatura eletrônica, digital do recebedor, foto, etc)
        /// </summary>
        [XmlElement("hashComprovante", Order = 9)]
        public string HashComprovante
        {
            get => HashComprovanteField;
            set
            {
                if (Converter.IsSHA1Base64(value))
                {
                    HashComprovanteField = value;
                }
                else
                {
                    HashComprovanteField = Converter.CalculateSHA1Hash(value);
                }
            }
        }

        /// <summary>
        /// Data e hora da geração do hash do comprovante de entrega da NFe/NFCe no formato AAAA-MM-DDThh:mm:ssTZD
        /// </summary>
        [XmlIgnore]
#if INTEROP
        public DateTime DhHashComprovante { get; set; }
#else
        public DateTimeOffset DhHashComprovante { get; set; }
#endif

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade DhHashComprovante para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("dhHashComprovante", Order = 10)]
        public string DhHashComprovanteField
        {
            get => DhHashComprovante.ToString("yyyy-MM-ddTHH:mm:sszzz");
#if INTEROP
            set => DhHashComprovante = DateTime.Parse(value);
#else
            set => DhHashComprovante = DateTimeOffset.Parse(value);
#endif
        }

        #endregion Public Properties

        #region Public Methods

        public override void WriteXml(XmlWriter writer)
        {
            base.WriteXml(writer);

            var xml = $@"<descEvento>{DescEvento}</descEvento>
                         <cOrgaoAutor>{COrgaoAutorField}</cOrgaoAutor>
                         <tpAutor>{TpAutorField}</tpAutor>
                         <verAplic>{VerAplic}</verAplic>
                         <dhEntrega>{DhEntregaField}</dhEntrega>
                         <nDoc>{NDoc}</nDoc>
                         <xNome>{XNome}</xNome>";

            if (!string.IsNullOrEmpty(LatGPS) && !string.IsNullOrEmpty(LongGPS))
            {
                xml += $@"<latGPS>{LatGPS}</latGPS>
                          <longGPS>{LongGPS}</longGPS>";
            }

            xml += $@"<hashComprovante>{HashComprovante}</hashComprovante>
                      <dhHashComprovante>{DhHashComprovanteField}</dhHashComprovante>";

            writer.WriteRaw(xml);
        }

        #endregion Public Methods
    }

    /// <summary>
    /// Classe de detalhamento do evento de cancelamento do comprovante de entrega da NFe/NFCe
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoCancCompEntregaNFe")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot(ElementName = "detEvento")]
    public class DetEventoCancCompEntregaNFe : EventoDetalhe
    {
        #region Public Properties

        /// <summary>
        /// Descrição do evento.
        /// Padrão = Cancelamento Comprovante de Entrega da NF-e
        /// </summary>
        [XmlElement("descEvento", Order = 0)]
        public override string DescEvento { get; set; } = "Cancelamento Comprovante de Entrega da NF-e";

        /// <summary>
        /// Código do órgão autor do evento. Informar o código da UF para este evento.
        /// </summary>
        [XmlIgnore]
        public UFBrasil COrgaoAutor { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade COrgaoAutor para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("cOrgaoAutor", Order = 1)]
        public int COrgaoAutorField
        {
            get => (int)COrgaoAutor;
            set => COrgaoAutor = (UFBrasil)Enum.Parse(typeof(UFBrasil), value.ToString());
        }

        /// <summary>
        /// Tipo do autor
        /// </summary>
        [XmlIgnore]
        public TipoAutor TpAutor { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade TpAutor para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("tpAutor", Order = 2)]
        public int TpAutorField
        {
            get => (int)TpAutor;
            set
            {
                if (value != (int)TipoAutor.EmpresaEmitente)
                {
                    throw new Exception("Conteúdo da TAG <tpAutor> inválido. Valor aceito 1-Empresa emitente.");
                }

                TpAutor = (TipoAutor)Enum.Parse(typeof(TipoAutor), value.ToString());
            }
        }

        /// <summary>
        /// Versão do aplicativo do autor do evento
        /// </summary>
        [XmlElement("verAplic", Order = 3)]
        public string VerAplic { get; set; }

        /// <summary>
        /// Número do protocolo de autorização do evento da NFe/NFCe a que se refere este cancelamento
        /// </summary>
        [XmlElement("nProtEvento", Order = 4)]
        public string NProtEvento { get; set; }

        #endregion Public Properties

        #region Public Methods

        public override void WriteXml(XmlWriter writer)
        {
            base.WriteXml(writer);

            writer.WriteRaw($@"
            <descEvento>{DescEvento}</descEvento>
            <cOrgaoAutor>{COrgaoAutorField}</cOrgaoAutor>
            <tpAutor>{TpAutorField}</tpAutor>
            <verAplic>{VerAplic}</verAplic>
            <nProtEvento>{NProtEvento}</nProtEvento>");
        }

        #endregion Public Methods
    }

    /// <summary>
    /// Classe do evento de pedido de prorrogação do prazo de ICMS da NFe/NFCe
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoPedidoProrrogPrazoICMS")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot(ElementName = "detEvento")]
    public class DetEventoPedidoProrrogPrazoICMS : EventoDetalhe
    {
        /// <summary>
        /// Descrição do evento.
        /// Padrão = Pedido de Prorrogacao
        /// </summary>
        [XmlElement("descEvento", Order = 0)]
        public override string DescEvento { get; set; } = "Pedido de Prorrogacao";

        /// <summary>
        /// Número do protocolo de autorização da NFe/NFCe a ser prorrogada
        /// </summary>
        [XmlElement("nProt", Order = 1)]
        public string NProt { get; set; }

        /// <summary>
        /// Itens do pedido de prorrogação. Recomenda-se agrupar a maior quantidade de itens em cada pedido de prorrogação
        /// </summary>
        [XmlElement("itemPedido", Order = 2)]
        public List<ItemPedidoProrrogPrazoICMS> ItemPedido { get; set; }

        public override void WriteXml(XmlWriter writer)
        {
            base.WriteXml(writer);

            var linha = $@"
            <descEvento>{DescEvento}</descEvento>
            <nProt>{NProt}</nProt>";

            foreach (var item in ItemPedido)
            {
                linha += $@"<itemPedido numItem=" + "\"" + item.NumItem + "\">";
                linha += $@"<qtdeItem>{Convert.ToString(item.QtdeItem, CultureInfo.InvariantCulture)}</qtdeItem>";
                linha += $@"</itemPedido>";
            }

            writer.WriteRaw(linha);
        }


#if INTEROP

        /// <summary>
        /// Adicionar novo elemento a lista
        /// </summary>
        /// <param name="itemPedido">Elemento</param>
        public void AddItemPedido(ItemPedidoProrrogPrazoICMS itemPedido)
        {
            if (ItemPedido == null)
            {
                ItemPedido = new List<ItemPedidoProrrogPrazoICMS>();
            }

            ItemPedido.Add(itemPedido);
        }

        /// <summary>
        /// Retorna o elemento da lista ItemPedido (Utilizado para linguagens diferentes do CSharp que não conseguem pegar o conteúdo da lista)
        /// </summary>
        /// <param name="index">Índice da lista a ser retornado (Começa com 0 (zero))</param>
        /// <returns>Conteúdo do index passado por parâmetro da ItemPedido</returns>
        public ItemPedidoProrrogPrazoICMS GetItemPedido(int index)
        {
            if ((ItemPedido?.Count ?? 0) == 0)
            {
                return default;
            }

            return ItemPedido[index];
        }

        /// <summary>
        /// Retorna a quantidade de elementos existentes na lista ItemPedido
        /// </summary>
        public int GetItemPedidoCount => (ItemPedido != null ? ItemPedido.Count : 0);

#endif
    }

    /// <summary>
    /// Classe do item do pedido de prorrogação
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.ItemPedidoProrrogPrazoICMS")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot(ElementName = "detEvento")]
    public class ItemPedidoProrrogPrazoICMS
    {
        /// <summary>
        /// Número do item da NFe/NFCe. O número do item deverá ser o mesmo número do item da NFe/NFCe
        /// </summary>
        [XmlAttribute(AttributeName = "numItem", DataType = "token")]
        public int NumItem { get; set; }

        /// <summary>
        /// Quantidade do item que será solicitado a prorrogação de prazo
        /// </summary>
        [XmlElement("qtdeItem", Order = 0)]
        public double QtdeItem { get; set; }
    }

    /// <summary>
    /// Classe do evento de cancelamento do pedido de prorrogação do prazo de ICMS da NFe/NFCe
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoCancPedidoProrrogPrazoICMS")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot(ElementName = "detEvento")]
    public class DetEventoCancPedidoProrrogPrazoICMS : EventoDetalhe
    {
        /// <summary>
        /// Descrição do evento.
        /// Padrão = Cancelamento de Pedido de Prorrogacao
        /// </summary>
        [XmlElement("descEvento", Order = 0)]
        public override string DescEvento { get; set; } = "Cancelamento de Pedido de Prorrogacao";

        /// <summary>
        /// Identificador do evento a ser cancelado, a regra de formação é:
        /// ID + tpEvento + chave da NFe/NFCe + nSeqEvento
        /// </summary>
        [XmlElement("idPedidoCancelado", Order = 1)]
        public string IdPedidoCancelado { get; set; }

        /// <summary>
        /// Número do protocolo de autorização do pedido de prorrogação a ser cancelado
        /// </summary>
        [XmlElement("nProt", Order = 2)]
        public string NProt { get; set; }

        public override void WriteXml(XmlWriter writer)
        {
            base.WriteXml(writer);

            writer.WriteRaw($@"
            <descEvento>{DescEvento}</descEvento>
            <idPedidoCancelado>{IdPedidoCancelado}</idPedidoCancelado>
            <nProt>{NProt}</nProt>");
        }
    }

    /// <summary>
    /// Classe de detalhamento do evento da SEFAZ
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoSEFAZ")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot(ElementName = "detEvento")]
    public class DetEventoSEFAZ : EventoDetalhe
    {
        /// <summary>
        /// Descrição do evento.
        /// </summary>
        [XmlElement("descEvento", Order = 0)]
        public override string DescEvento { get; set; }
    }

    /// <summary>
    /// Classe de detalhamento do evento de CTe autorizado
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoCTeAutorizado")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot(ElementName = "detEvento", Namespace = "http://www.portalfiscal.inf.br/nfe", IsNullable = false)]
    public class DetEventoCTeAutorizado : EventoDetalhe
    {
        /// <summary>
        /// Descrição do evento.
        /// Padrão = CT-e Autorizado
        /// </summary>
        [XmlElement("descEvento", Order = 0)]
        public override string DescEvento { get; set; } = "CT-e Autorizado";

        private DetEventoCTeAutorizadoCTe CTeField;
        private DetEventoCTeAutorizadoEmit EmitField;

        /// <summary>
        /// Evento do CTe autorizado
        /// </summary>
        [XmlElement("CTe", Order = 1)]
        public DetEventoCTeAutorizadoCTe CTe
        {
            get => CTeField;
            set
            {
                if (CTeField == null)
                {
                    CTeField = new DetEventoCTeAutorizadoCTe();
                }

                CTeField = value;
            }
        }

        /// <summary>
        /// Evento do emitente do CTe autorizado
        /// </summary>
        [XmlElement("emit", Order = 2)]
        public DetEventoCTeAutorizadoEmit Emit
        {
            get => EmitField;
            set
            {
                if (EmitField == null)
                {
                    EmitField = new DetEventoCTeAutorizadoEmit();
                }

                EmitField = value;
            }
        }

        public override void WriteXml(XmlWriter writer)
        {
            base.WriteXml(writer);

            writer.WriteRaw($@"
                <descEvento>{DescEvento}</descEvento>
                <CTe>
                    <chCTe>{CTe.ChCTe}</chCTe>
                    <modal>{(int)CTe.Modal:00}</modal>
                    <dhEmi>{CTe.DhEmiField}</dhEmi>
                    <nProt>{CTe.NProt}</nProt>
                    <dhRecbto>{CTe.DhRecbtoField}</dhRecbto>
                </CTe>
                <emit>
                    <CNPJ>{Emit.CNPJ}</CNPJ>
                    <IE>{Emit.IE}</IE>
                    <xNome>{Emit.XNome}</xNome>
                </emit>");
        }

        internal override void ProcessReader()
        {
            if (XmlReader == null)
            {
                return;
            }

            var xml = new XmlDocument();
            xml.Load(XmlReader);

            if (xml.GetElementsByTagName("detEvento")[0].Attributes.GetNamedItem("versao") != null)
            {
                Versao = xml.GetElementsByTagName("detEvento")[0].Attributes.GetNamedItem("versao").Value;
            }

            CTe = XMLUtility.Deserializar<DetEventoCTeAutorizadoCTe>(xml.GetElementsByTagName("CTe")[0].OuterXml);
            Emit = XMLUtility.Deserializar<DetEventoCTeAutorizadoEmit>(xml.GetElementsByTagName("emit")[0].OuterXml);
        }
    }

    /// <summary>
    /// Classe de detalhamento do evento do CTe autorizado
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoCTeAutorizadoCTe")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot("CTe", Namespace = "http://www.portalfiscal.inf.br/nfe", IsNullable = false)]
    public class DetEventoCTeAutorizadoCTe : XMLBase
    {
        /// <summary>
        /// Chave do CTe autorizado
        /// </summary>
        [XmlElement("chCTe")]
        public string ChCTe { get; set; }

        /// <summary>
        /// Modalidade de transporte do CTe
        /// </summary>
        [XmlElement("modal")]
        public ModalidadeTransporteCTe Modal { get; set; }

        /// <summary>
        /// Data e hora da autorização do CTe no formado AAAA-MM-DDThh:mm:ssTZD
        /// </summary>
        [XmlIgnore]
#if INTEROP
        public DateTime DhEmi { get; set; }
#else
        public DateTimeOffset DhEmi { get; set; }
#endif

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade DhEmi para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("dhEmi")]
        public string DhEmiField
        {
            get => DhEmi.ToString("yyyy-MM-ddTHH:mm:sszzz");
#if INTEROP
            set => DhEmi = DateTime.Parse(value);
#else
            set => DhEmi = DateTimeOffset.Parse(value);
#endif
        }

        /// <summary>
        /// Número do protocolo de autorização do CTe
        /// </summary>
        [XmlElement("nProt")]
        public string NProt { get; set; }

        /// <summary>
        /// Data e hora do recebimento da autorização do CTe
        /// </summary>
        [XmlIgnore]
#if INTEROP
        public DateTime DhRecbto { get; set; }
#else
        public DateTimeOffset DhRecbto { get; set; }
#endif

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade DhRecbto para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("dhRecbto")]
        public string DhRecbtoField
        {
            get => DhRecbto.ToString("yyyy-MM-ddTHH:mm:ss");
#if INTEROP
            set => DhRecbto = DateTime.Parse(value);
#else
            set => DhRecbto = DateTimeOffset.Parse(value);
#endif
        }
    }

    /// <summary>
    /// Classe de detalhamento do evento do emitente do CTe autorizado
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoCTeAutorizadoEmit")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot("emit", Namespace = "http://www.portalfiscal.inf.br/nfe", IsNullable = false)]
    public class DetEventoCTeAutorizadoEmit
    {
        /// <summary>
        /// CNPJ do emitente
        /// </summary>
        [XmlElement("CNPJ")]
        public string CNPJ { get; set; }

        /// <summary>
        /// IE do emitente
        /// </summary>
        [XmlElement("IE")]
        public string IE { get; set; }

        /// <summary>
        /// Nome do emitente
        /// </summary>
        [XmlElement("xNome")]
        public string XNome { get; set; }
    }

    /// <summary>
    /// Classe de detalhamento do evento do MDFe autorizado com CTe
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoMDFeAutorizadoComCTe")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot(ElementName = "detEvento", Namespace = "http://www.portalfiscal.inf.br/nfe", IsNullable = false)]
    public class DetEventoMDFeAutorizadoComCTe : EventoDetalhe
    {
        /// <summary>
        /// Descrição do evento.
        /// Padrão = MDF-e Autorizado com CT-e
        /// </summary>
        [XmlElement("descEvento", Order = 0)]
        public override string DescEvento { get; set; } = "MDF-e Autorizado com CT-e";

        /// <summary>
        /// Código do órgão autor do evento. Informar o código da UF para este evento.
        /// </summary>
        [XmlElement("cOrgaoAutor", Order = 1)]
        public string COrgaoAutor { get; set; }

        /// <summary>
        /// Tipo do autor
        /// </summary>
        [XmlElement("tpAutor", Order = 2)]
        public string TpAutor { get; set; }

        /// <summary>
        /// Versão do aplicativo do autor do evento
        /// </summary>
        [XmlElement("verAplic", Order = 3)]
        public string VerAplic { get; set; }

        private DetEventoMDFeAutorizadoComCTeMDFe MDFeField;
        private DetEventoMDFeAutorizadoComCTeEmit EmitField;

        /// <summary>
        /// Evento do MDFe autorizado com CTe
        /// </summary>
        [XmlElement("MDFe", Order = 4)]
        public DetEventoMDFeAutorizadoComCTeMDFe MDFe
        {
            get => MDFeField;
            set
            {
                if (MDFeField == null)
                {
                    MDFeField = new DetEventoMDFeAutorizadoComCTeMDFe();
                }

                MDFeField = value;
            }
        }

        /// <summary>
        /// Evento com o emitente do MDFe autorizado com CTe
        /// </summary>
        [XmlElement("emit", Order = 5)]
        public DetEventoMDFeAutorizadoComCTeEmit Emit
        {
            get => EmitField;
            set
            {
                if (EmitField == null)
                {
                    EmitField = new DetEventoMDFeAutorizadoComCTeEmit();
                }

                EmitField = value;
            }
        }

        public override void WriteXml(XmlWriter writer)
        {
            base.WriteXml(writer);

            writer.WriteRaw($@"
                <descEvento>{DescEvento}</descEvento>
                <cOrgaoAutor>{COrgaoAutor}</cOrgaoAutor> 
                <tpAutor>{TpAutor}</tpAutor> 
                <verAplic>{VerAplic}</verAplic> 
                <MDFe>
                    <chMDFe>{MDFe.ChMDFe}</chMDFe>  
                    <chCTe>{MDFe.ChCTe}</chCTe>
                    <modal>{(int)MDFe.Modal:00}</modal>
                    <dhEmi>{MDFe.DhEmiField}</dhEmi>
                    <nProt>{MDFe.NProt}</nProt>
                    <dhRecbto>{MDFe.DhRecbtoField}</dhRecbto>
                </MDFe>
                <emit>
                    <CNPJ>{Emit.CNPJ}</CNPJ>
                    <IE>{Emit.IE}</IE>
                    <xNome>{Emit.XNome}</xNome>
                </emit>");
        }

        internal override void ProcessReader()
        {
            if (XmlReader == null)
            {
                return;
            }

            var xml = new XmlDocument();
            xml.Load(XmlReader);

            if (xml.GetElementsByTagName("detEvento")[0].Attributes.GetNamedItem("versao") != null)
            {
                Versao = xml.GetElementsByTagName("detEvento")[0].Attributes.GetNamedItem("versao").Value;
            }
            if (xml.GetElementsByTagName("cOrgaoAutor") != null)
            {
                COrgaoAutor = xml.GetElementsByTagName("cOrgaoAutor")[0].InnerText;
            }
            if (xml.GetElementsByTagName("tpAutor") != null)
            {
                TpAutor = xml.GetElementsByTagName("tpAutor")[0].InnerText;
            }
            if (xml.GetElementsByTagName("verAplic") != null)
            {
                VerAplic = xml.GetElementsByTagName("verAplic")[0].InnerText;
            }

            MDFe = XMLUtility.Deserializar<DetEventoMDFeAutorizadoComCTeMDFe>(xml.GetElementsByTagName("MDFe")[0].OuterXml);
            Emit = XMLUtility.Deserializar<DetEventoMDFeAutorizadoComCTeEmit>(xml.GetElementsByTagName("emit")[0].OuterXml);
        }
    }

    /// <summary>
    /// Classe de detalhamento do evento do MDFe autorizado com CTe
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoMDFeAutorizadoComCTeMDFe")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot("MDFe", Namespace = "http://www.portalfiscal.inf.br/nfe", IsNullable = false)]
    public class DetEventoMDFeAutorizadoComCTeMDFe : XMLBase
    {
        /// <summary>
        /// Chave do MDFe
        /// </summary>
        [XmlElement("chMDFe")]
        public string ChMDFe { get; set; }

        /// <summary>
        /// Chave do CTe
        /// </summary>
        [XmlElement("chCTe")]
        public string ChCTe { get; set; }

        /// <summary>
        /// Modalidade do transporte do CTe
        /// </summary>
        [XmlElement("modal")]
        public ModalidadeTransporteCTe Modal { get; set; }

        /// <summary>
        /// Data e hora de emissão do MDFe autorizado no formato AAAA-MM-DDThh:mm:ssTZD
        /// </summary>
        [XmlIgnore]
#if INTEROP
        public DateTime DhEmi { get; set; }
#else
        public DateTimeOffset DhEmi { get; set; }
#endif

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade DhEmi para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("dhEmi")]
        public string DhEmiField
        {
            get => DhEmi.ToString("yyyy-MM-ddTHH:mm:sszzz");
#if INTEROP
            set => DhEmi = DateTime.Parse(value);
#else
            set => DhEmi = DateTimeOffset.Parse(value);
#endif
        }

        /// <summary>
        /// Número do protocolo de autorização do MDFe
        /// </summary>
        [XmlElement("nProt")]
        public string NProt { get; set; }

        /// <summary>
        /// Data e hora do recebimento do MDFe autorizado no formato AAAA-MM-DDThh:mm:ssTZD
        /// </summary>
        [XmlIgnore]
#if INTEROP
        public DateTime DhRecbto { get; set; }
#else
        public DateTimeOffset DhRecbto { get; set; }
#endif

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade DhRecbto para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("dhRecbto")]
        public string DhRecbtoField
        {
            get => DhRecbto.ToString("yyyy-MM-ddTHH:mm:sszzz");
#if INTEROP
            set => DhRecbto = DateTime.Parse(value);
#else
            set => DhRecbto = DateTimeOffset.Parse(value);
#endif
        }
    }

    /// <summary>
    /// Classe do detalhamento do emitente do MDFe autorizado com CTe
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoMDFeAutorizadoComCTeEmit")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot("emit", Namespace = "http://www.portalfiscal.inf.br/nfe", IsNullable = false)]
    public class DetEventoMDFeAutorizadoComCTeEmit : DetEventoCTeAutorizadoEmit { }

    /// <summary>
    /// Classe de detalhamento do evento de comprovante de entrega do CTe
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoComprovanteEntregaCTe")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot(ElementName = "detEvento", Namespace = "http://www.portalfiscal.inf.br/nfe", IsNullable = false)]
    public class DetEventoComprovanteEntregaCTe : EventoDetalhe
    {
        /// <summary>
        /// Descrição do evento.
        /// Padrão = Comprovante de Entrega do CT-e
        /// </summary>
        [XmlElement("descEvento", Order = 0)]
        public override string DescEvento { get; set; } = "Comprovante de Entrega do CT-e";

        /// <summary>
        /// Código do órgão autor do evento. Informar o código da UF para este evento.
        /// </summary>
        [XmlElement("cOrgaoAutor", Order = 1)]
        public string COrgaoAutor { get; set; }

        /// <summary>
        /// Tipo do autor
        /// </summary>
        [XmlElement("tpAutor", Order = 2)]
        public string TpAutor { get; set; }

        /// <summary>
        /// Versão do aplicativo do autor do evento
        /// </summary>
        [XmlElement("verAplic", Order = 3)]
        public string VerAplic { get; set; }

        private DetEventoComprovanteEntregaCTeCTe CTeField;

        /// <summary>
        /// Evento do comprovante de entrega do CTe
        /// </summary>
        [XmlElement("CTe", Order = 4)]
        public DetEventoComprovanteEntregaCTeCTe CTe
        {
            get => CTeField;
            set
            {
                if (CTeField == null)
                {
                    CTeField = new DetEventoComprovanteEntregaCTeCTe();
                }

                CTeField = value;
            }
        }

        public override void WriteXml(XmlWriter writer)
        {
            base.WriteXml(writer);

            writer.WriteRaw($@"
                <descEvento>{DescEvento}</descEvento>
                <cOrgaoAutor>{COrgaoAutor}</cOrgaoAutor> 
                <tpAutor>{TpAutor}</tpAutor> 
                <verAplic>{VerAplic}</verAplic> 
                <CTe>
                    <chCTe>{CTe.ChCTe}</chCTe>  
                    <nProtCTe>{CTe.NProtCTe}</nProtCTe>
                    <dhEntrega>{CTe.DhEntregaField}</dhEntrega>
                    <nDoc>{CTe.NDoc}</nDoc>
                    <xNome>{CTe.XNome}</xNome>
                    <hashEntregaCTe>{CTe.HashEntregaCTe}</hashEntregaCTe>
                    <dhHashEntregaCTe>{CTe.DhHashEntregaCTeField}</dhHashEntregaCTe>
                </CTe>");
        }

        internal override void ProcessReader()
        {
            if (XmlReader == null)
            {
                return;
            }

            var xml = new XmlDocument();
            xml.Load(XmlReader);

            if (xml.GetElementsByTagName("detEvento")[0].Attributes.GetNamedItem("versao") != null)
            {
                Versao = xml.GetElementsByTagName("detEvento")[0].Attributes.GetNamedItem("versao").Value;
            }
            if (xml.GetElementsByTagName("cOrgaoAutor") != null)
            {
                COrgaoAutor = xml.GetElementsByTagName("cOrgaoAutor")[0].InnerText;
            }
            if (xml.GetElementsByTagName("tpAutor") != null)
            {
                TpAutor = xml.GetElementsByTagName("tpAutor")[0].InnerText;
            }
            if (xml.GetElementsByTagName("verAplic") != null)
            {
                VerAplic = xml.GetElementsByTagName("verAplic")[0].InnerText;
            }

            CTe = XMLUtility.Deserializar<DetEventoComprovanteEntregaCTeCTe>(xml.GetElementsByTagName("CTe")[0].OuterXml);
        }
    }

    /// <summary>
    /// Classe de detalhamento do comprovante de entrega do CTe
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoComprovanteEntregaCTeCTe")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot("CTe", Namespace = "http://www.portalfiscal.inf.br/nfe", IsNullable = false)]
    public class DetEventoComprovanteEntregaCTeCTe
    {
        /// <summary>
        /// Chave do CTe
        /// </summary>
        [XmlElement("chCTe")]
        public string ChCTe { get; set; }

        /// <summary>
        /// Número do protocolo do CTe
        /// </summary>
        [XmlElement("nProtCTe")]
        public string NProtCTe { get; set; }

        /// <summary>
        /// Data e hora da entrega do CTe no formato AAAA-MM-DDThh:mm:ssTZD
        /// </summary>
        [XmlIgnore]
#if INTEROP
        public DateTime DhEntrega { get; set; }
#else
        public DateTimeOffset DhEntrega { get; set; }
#endif

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade DhEntrega para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("dhEntrega")]
        public string DhEntregaField
        {
            get => DhEntrega.ToString("yyyy-MM-ddTHH:mm:sszzz");
#if INTEROP
            set => DhEntrega = DateTime.Parse(value);
#else
            set => DhEntrega = DateTimeOffset.Parse(value);
#endif
        }

        /// <summary>
        /// Número do documento da pessoa que assinou o comprovante de entrega
        /// </summary>
        [XmlElement("nDoc")]
        public string NDoc { get; set; }

        /// <summary>
        /// Nome da pessoa que assinou o comprovante de entrega
        /// </summary>
        [XmlElement("xNome")]
        public string XNome { get; set; }

        /// <summary>
        /// Hash (SHA1) no formato Base64 resultante da concatenação:
        /// Chave de acesso do CTe + Base64 da imagem capturada da entrega (Exemplo: imagem capturada da assinatura eletrônica, digital do recebedor, foto, etc)
        /// </summary>
        [XmlElement("hashEntregaCTe")]
        public string HashEntregaCTe { get; set; }

        /// <summary>
        /// Data e hora da geração do hash do comprovante de entrega do CTe no formato AAAA-MM-DDThh:mm:ssTZD
        /// </summary>
        [XmlIgnore]
#if INTEROP
        public DateTime DhHashEntregaCTe { get; set; }
#else
        public DateTimeOffset DhHashEntregaCTe { get; set; }
#endif

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade DhHashEntregaCTe para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("dhHashEntregaCTe")]
        public string DhHashEntregaCTeField
        {
            get => DhHashEntregaCTe.ToString("yyyy-MM-ddTHH:mm:sszzz");
#if INTEROP
            set => DhHashEntregaCTe = DateTime.Parse(value);
#else
            set => DhHashEntregaCTe = DateTimeOffset.Parse(value);
#endif
        }
    }

    /// <summary>
    /// Classe de detalhamento do evento de cancelamento do comprovante de entrega do CTe
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoCancelamentoComprovanteEntregaCTe")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot(ElementName = "detEvento", Namespace = "http://www.portalfiscal.inf.br/nfe", IsNullable = false)]
    public class DetEventoCancelamentoComprovanteEntregaCTe : EventoDetalhe
    {
        /// <summary>
        /// Descrição do evento.
        /// Padrão = Cancelamento Comprovante de Entrega do CT-e
        /// </summary>
        [XmlElement("descEvento", Order = 0)]
        public override string DescEvento { get; set; } = "Cancelamento Comprovante de Entrega do CT-e";

        /// <summary>
        /// Código do órgão autor do evento. Informar o código da UF para este evento.
        /// </summary>
        [XmlElement("cOrgaoAutor", Order = 1)]
        public string COrgaoAutor { get; set; }

        /// <summary>
        /// Tipo do autor
        /// </summary>
        [XmlElement("tpAutor", Order = 2)]
        public string TpAutor { get; set; }

        /// <summary>
        /// Versão do aplicativo do autor do evento
        /// </summary>
        [XmlElement("verAplic", Order = 3)]
        public string VerAplic { get; set; }

        /// <summary>
        /// Chave do CTe
        /// </summary>
        [XmlElement("chCTe", Order = 4)]
        public string ChCTe { get; set; }

        /// <summary>
        /// Número do protocolo de autorização do evento do CTe a que se refere este cancelamento
        /// </summary>
        [XmlElement("nProtCTeCanc", Order = 4)]
        public string NProtCTeCanc { get; set; }

        public override void WriteXml(XmlWriter writer)
        {
            base.WriteXml(writer);

            writer.WriteRaw($@"
                <descEvento>{DescEvento}</descEvento>
                <cOrgaoAutor>{COrgaoAutor}</cOrgaoAutor> 
                <tpAutor>{TpAutor}</tpAutor> 
                <verAplic>{VerAplic}</verAplic> 
                <chCTe>{ChCTe}</chCTe> 
                <nProtCTeCanc>{NProtCTeCanc}</nProtCTeCanc>");
        }

        internal override void ProcessReader()
        {
            if (XmlReader == null)
            {
                return;
            }

            var xml = new XmlDocument();
            xml.Load(XmlReader);

            if (xml.GetElementsByTagName("detEvento")[0].Attributes.GetNamedItem("versao") != null)
            {
                Versao = xml.GetElementsByTagName("detEvento")[0].Attributes.GetNamedItem("versao").Value;
            }
            if (xml.GetElementsByTagName("cOrgaoAutor") != null)
            {
                COrgaoAutor = xml.GetElementsByTagName("cOrgaoAutor")[0].InnerText;
            }
            if (xml.GetElementsByTagName("tpAutor") != null)
            {
                TpAutor = xml.GetElementsByTagName("tpAutor")[0].InnerText;
            }
            if (xml.GetElementsByTagName("verAplic") != null)
            {
                VerAplic = xml.GetElementsByTagName("verAplic")[0].InnerText;
            }
            if (xml.GetElementsByTagName("chCTe") != null)
            {
                ChCTe = xml.GetElementsByTagName("chCTe")[0].InnerText;
            }
            if (xml.GetElementsByTagName("nProtCTeCanc") != null)
            {
                NProtCTeCanc = xml.GetElementsByTagName("nProtCTeCanc")[0].InnerText;
            }
        }
    }

    /// <summary>
    /// Classe de detalhamento do evento de averbação da exportação
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoAverbacaoExportacao")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot(ElementName = "detEvento", Namespace = "http://www.portalfiscal.inf.br/nfe", IsNullable = false)]
    public class DetEventoAverbacaoExportacao : EventoDetalhe
    {
        /// <summary>
        /// Descrição do evento.
        /// Padrão = Averbação para Exportação
        /// </summary>
        [XmlElement("descEvento", Order = 0)]
        public override string DescEvento { get; set; } = "Averbação para Exportação";

        /// <summary>
        /// Tipo do autor
        /// </summary>
        [XmlElement("tpAutor", Order = 2)]
        public string TpAutor { get; set; }

        /// <summary>
        /// Versão do aplicativo do autor do evento
        /// </summary>
        [XmlElement("verAplic", Order = 3)]
        public string VerAplic { get; set; }

        /// <summary>
        /// Itens da NFe/NFCe do evento
        /// </summary>
        [XmlElement("itensAverbados", Order = 4)]
        public List<DetEventoAverbacaoExportacaoItensAverbados> ItensAverbados { get; set; } = new List<DetEventoAverbacaoExportacaoItensAverbados>();

        public override void WriteXml(XmlWriter writer)
        {
            base.WriteXml(writer);

            var writeRaw = $@"
                <descEvento>{DescEvento}</descEvento>
                <tpAutor>{TpAutor}</tpAutor> 
                <verAplic>{VerAplic}</verAplic>";

            foreach (var item in ItensAverbados)
            {
                writeRaw += $@"<itensAverbados>
                    <dhEmbarque>{item.DhEmbarqueField}</dhEmbarque>
                    <dhAverbacao>{item.DhAverbacaoField}</dhAverbacao>
					<nDue>{item.NDue}</nDue>
					<nItem>{item.NItem}</nItem>
					<nItemDue>{item.NItemDue}</nItemDue>
					<qItem>{item.QItem}</qItem>
                    <motAlteracao>{item.MotAlteracao}</motAlteracao>";

                if (item.Enquad != null)
                {
                    writeRaw += "<enquad>";

                    foreach (var cEnq in item.Enquad.CEnq)
                    {
                        writeRaw += $@"<cEnq>{cEnq}</cEnq>";
                    }

                    writeRaw += "</enquad>";
                }

                writeRaw += $@"</itensAverbados>";
            }

            writer.WriteRaw(writeRaw);
        }

        internal override void ProcessReader()
        {
            if (XmlReader == null)
            {
                return;
            }

            var xml = new XmlDocument();
            xml.Load(XmlReader);

            if (xml.GetElementsByTagName("detEvento")[0].Attributes.GetNamedItem("versao") != null)
            {
                Versao = xml.GetElementsByTagName("detEvento")[0].Attributes.GetNamedItem("versao").Value;
            }
            if (xml.GetElementsByTagName("tpAutor") != null)
            {
                TpAutor = xml.GetElementsByTagName("tpAutor")[0].InnerText;
            }
            if (xml.GetElementsByTagName("verAplic") != null)
            {
                VerAplic = xml.GetElementsByTagName("verAplic")[0].InnerText;
            }

            var detEventoNodeList = xml.GetElementsByTagName("detEvento");
            foreach (var item in detEventoNodeList)
            {
                var detEventoElement = (XmlElement)item;

                var itensAverbadosNodeList = detEventoElement.GetElementsByTagName("itensAverbados");

                foreach (var itemAverbado in itensAverbadosNodeList)
                {
                    var itensAverbadosElement = (XmlElement)itemAverbado;
                    var enquadNodeList = itensAverbadosElement.GetElementsByTagName("enquad");

                    ItensAverbados.Add(new DetEventoAverbacaoExportacaoItensAverbados
                    {
                        DhEmbarqueField = (itensAverbadosElement.GetElementsByTagName("dhEmbarque").Count > 0 ? itensAverbadosElement.GetElementsByTagName("dhEmbarque")[0].InnerText : ""),
                        DhAverbacaoField = (itensAverbadosElement.GetElementsByTagName("dhAverbacao").Count > 0 ? itensAverbadosElement.GetElementsByTagName("dhAverbacao")[0].InnerText : ""),
                        NDue = (itensAverbadosElement.GetElementsByTagName("nDue").Count > 0 ? itensAverbadosElement.GetElementsByTagName("nDue")[0].InnerText : ""),
                        NItem = (itensAverbadosElement.GetElementsByTagName("nItem").Count > 0 ? itensAverbadosElement.GetElementsByTagName("nItem")[0].InnerText : ""),
                        NItemDue = (itensAverbadosElement.GetElementsByTagName("nItemDue").Count > 0 ? itensAverbadosElement.GetElementsByTagName("nItemDue")[0].InnerText : ""),
                        QItem = (itensAverbadosElement.GetElementsByTagName("qItem").Count > 0 ? itensAverbadosElement.GetElementsByTagName("qItem")[0].InnerText : ""),
                        MotAlteracao = (itensAverbadosElement.GetElementsByTagName("motAlteracao").Count > 0 ? itensAverbadosElement.GetElementsByTagName("motAlteracao")[0].InnerText : ""),
                    });

                    if (enquadNodeList.Count > 0)
                    {
                        ItensAverbados[ItensAverbados.Count - 1].Enquad = new DetEventoAverbacaoExportacaoEnquad();
                        var enquadElement = (XmlElement)enquadNodeList[0];

                        if (enquadElement.GetElementsByTagName("cEnq").Count >= 0)
                        {
                            for (int i = 0; i < 4; i++)
                            {
                                if (enquadElement.GetElementsByTagName("cEnq").Count >= (i + 1))
                                {
                                    ItensAverbados[ItensAverbados.Count - 1].Enquad.CEnq.Add(enquadElement.GetElementsByTagName("cEnq")[i].InnerText);
                                }
                            }
                        }
                    }
                }
            }
        }
    }

    /// <summary>
    /// Classe de detalhamento dos itens averbados do evento de averbação e exportação
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoAverbacaoExportacaoItensAverbados")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot("itensAverbados", Namespace = "http://www.portalfiscal.inf.br/nfe", IsNullable = false)]
    public class DetEventoAverbacaoExportacaoItensAverbados
    {
        /// <summary>
        /// Data e hora do embarque no formado AAAA-MM-DDThh:mm:ssTZD
        /// </summary>
        [XmlIgnore]
#if INTEROP
        public DateTime DhEmbarque { get; set; }
#else
        public DateTimeOffset DhEmbarque { get; set; }
#endif

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade DhEmbarque para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("dhEmbarque")]
        public string DhEmbarqueField
        {
            get => DhEmbarque.ToString("yyyy-MM-ddTHH:mm:sszzz");
#if INTEROP
            set => DhEmbarque = DateTime.Parse(value);
#else
            set => DhEmbarque = DateTimeOffset.Parse(value);
#endif
        }

        /// <summary>
        /// Data e hora da averbação no formato AAAA-MM-DDThh:mm:ssTZD
        /// </summary>
        [XmlIgnore]
#if INTEROP
        public DateTime DhAverbacao { get; set; }
#else
        public DateTimeOffset DhAverbacao { get; set; }
#endif

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade DhAverbacao para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("dhAverbacao")]
        public string DhAverbacaoField
        {
            get => DhAverbacao.ToString("yyyy-MM-ddTHH:mm:sszzz");
#if INTEROP
            set => DhAverbacao = DateTime.Parse(value);
#else
            set => DhAverbacao = DateTimeOffset.Parse(value);
#endif
        }

        /// <summary>
        /// Número identificar da declaração única do comércio exterior associada
        /// </summary>
        [XmlElement("nDue")]
        public string NDue { get; set; }

        /// <summary>
        /// Número do item da NFe/NFCe averbada
        /// </summary>
        [XmlElement("nItem")]
        public string NItem { get; set; }

        /// <summary>
        /// Número do item na declaração de exportação associada a averbação
        /// </summary>
        [XmlElement("nItemDue")]
        public string NItemDue { get; set; }

        /// <summary>
        /// Quantidade averbada do item na unidade tributária
        /// </summary>
        [XmlElement("qItem")]
        public string QItem { get; set; }

        /// <summary>
        /// Motivo da alteração
        /// </summary>
        [XmlElement("motAlteracao")]
        public string MotAlteracao { get; set; }

        /// <summary>
        /// Grupo de informações do enquadramento do item
        /// </summary>
        [XmlElement("enquad")]
        public DetEventoAverbacaoExportacaoEnquad Enquad { get; set; }
    }

    /// <summary>
    /// Classe de detalhamento das informações do enquadramento do item
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoAverbacaoExportacaoEnquad")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot("enquad", Namespace = "http://www.portalfiscal.inf.br/nfe", IsNullable = false)]

    public class DetEventoAverbacaoExportacaoEnquad
    {
        /// <summary>
        /// Código do enquadramento
        /// </summary>
        [XmlElement("cEnq")]
        public List<string> CEnq { get; set; } = new List<string>();
    }

    /// <summary>
    /// Classe de detalhamento do evento de vistoria SUFRAMA - SEFAZ
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoVistoriaSuframaSEFAZ")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot(ElementName = "detEvento", Namespace = "http://www.portalfiscal.inf.br/nfe", IsNullable = false)]
    public class DetEventoVistoriaSuframaSEFAZ : EventoDetalhe
    {
        /// <summary>
        /// Descrição do evento.
        /// Padrão = Vistoria SUFRAMA - SEFAZ
        /// </summary>
        [XmlElement("descEvento")]
        public override string DescEvento { get; set; } = "Vistoria SUFRAMA - SEFAZ";

        /// <summary>
        /// Número do PIN-e - protocolo de internalização de mercadoria nacional eletrônio
        /// </summary>
        [XmlElement("PINe")]
        public string PINe { get; set; }

        /// <summary>
        /// Data de ocorrência da vistoria no formato AAAA-MM-DDThh:mm:ssTZD
        /// </summary>
        [XmlIgnore]
#if INTEROP
        public DateTime DVistoria { get; set; }
#else
        public DateTimeOffset DVistoria { get; set; }
#endif

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade DVistoria para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("dVistoria")]
        public string DVistoriaField
        {
            get => DVistoria.ToString("yyyy-MM-ddTHH:mm:sszzz");
#if INTEROP
            set => DVistoria = DateTime.Parse(value);
#else
            set => DVistoria = DateTimeOffset.Parse(value);
#endif
        }

        /// <summary>
        /// Localidade onde ocorreu a vistoria
        /// </summary>
        [XmlElement("locVistoria")]
        public string LocVistoria { get; set; }

        /// <summary>
        /// Nome do posto do ponto onde ocorre a vistoria
        /// </summary>
        [XmlElement("postoVistoria")]
        public string PostoVistoria { get; set; }

        /// <summary>
        /// Histórico da ocorrência, se existir
        /// </summary>
        [XmlElement("xHistorico")]
        public string XHistorico { get; set; }

        public override void WriteXml(XmlWriter writer)
        {
            base.WriteXml(writer);

            var writeRaw = $@"
                <descEvento>{DescEvento}</descEvento>
                <PINe>{PINe}</PINe> 
                <dVistoria>{DVistoriaField}</dVistoria> 
                <locVistoria>{LocVistoria}</locVistoria> 
                <postoVistoria>{PostoVistoria}</postoVistoria> 
                <xHistorico>{XHistorico}</xHistorico>";

            writer.WriteRaw(writeRaw);
        }

        internal override void ProcessReader()
        {
            if (XmlReader == null)
            {
                return;
            }

            var xml = new XmlDocument();
            xml.Load(XmlReader);

            if (xml.GetElementsByTagName("detEvento")[0].Attributes.GetNamedItem("versao") != null)
            {
                Versao = xml.GetElementsByTagName("detEvento")[0].Attributes.GetNamedItem("versao").Value;
            }
            if (xml.GetElementsByTagName("PINe") != null)
            {
                PINe = xml.GetElementsByTagName("PINe")[0].InnerText;
            }
            if (xml.GetElementsByTagName("dVistoria") != null)
            {
                DVistoriaField = xml.GetElementsByTagName("dVistoria")[0].InnerText;
            }
            if (xml.GetElementsByTagName("locVistoria") != null)
            {
                LocVistoria = xml.GetElementsByTagName("locVistoria")[0].InnerText;
            }
            if (xml.GetElementsByTagName("postoVistoria") != null)
            {
                PostoVistoria = xml.GetElementsByTagName("postoVistoria")[0].InnerText;
            }
            if (xml.GetElementsByTagName("xHistorico") != null)
            {
                XHistorico = xml.GetElementsByTagName("xHistorico")[0].InnerText;
            }
        }
    }

    /// <summary>
    /// Classe de detalhamento do evento de vistoria SUFRAMA
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoVistoriaSuframa")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot(ElementName = "detEvento", Namespace = "http://www.portalfiscal.inf.br/nfe", IsNullable = false)]
    public class DetEventoVistoriaSuframa : DetEventoVistoriaSuframaSEFAZ
    {
        /// <summary>
        /// Descrição do evento.
        /// Padrão = Vistoria SUFRAMA
        /// </summary>
        [XmlElement("descEvento")]
        public override string DescEvento { get; set; } = "Vistoria SUFRAMA";
    }

    /// <summary>
    /// Classe de detalhamento do evento de confirmação de internalização SUFRAMA
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoInternalizacaoSUFRAMA")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot(ElementName = "detEvento", Namespace = "http://www.portalfiscal.inf.br/nfe", IsNullable = false)]
    public class DetEventoInternalizacaoSUFRAMA : DetEventoVistoriaSuframaSEFAZ
    {
        /// <summary>
        /// Descrição do evento.
        /// Padrão = Confirmacao de Internalizacao da Mercadoria na SUFRAMA
        /// </summary>
        [XmlElement("descEvento")]
        public override string DescEvento { get; set; } = "Confirmacao de Internalizacao da Mercadoria na SUFRAMA";
    }

    /// <summary>
    /// Classe de detalhamento do evento de insucesso na entrega da NFe/NFCe
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoInsucessoEntregaNFe")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot(ElementName = "detEvento")]
    public class DetEventoInsucessoEntregaNFe : EventoDetalhe
    {
        /// <summary>
        /// Descrição do evento.
        /// Padrão = Insucesso na Entrega da NF-e
        /// </summary>
        [XmlElement("descEvento")]
        public override string DescEvento { get; set; } = "Insucesso na Entrega da NF-e";

        /// <summary>
        /// Código do órgão autor do evento. Informar o código da UF da chave de acesso para este evento.
        /// </summary>
        [XmlIgnore]
        public UFBrasil COrgaoAutor { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade COrgaoAutor para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("cOrgaoAutor")]
        public int COrgaoAutorField
        {
            get => (int)COrgaoAutor;
            set => COrgaoAutor = (UFBrasil)Enum.Parse(typeof(UFBrasil), value.ToString());
        }

        /// <summary>
        /// Versão do aplicativo do Autor do Evento. 
        /// </summary>
        [XmlElement("verAplic")]
        public string VerAplic { get; set; }

        /// <summary>
        /// Data e hora da tentativa de entrega.
        /// Formato = AAAA-MM-DDTHH:MM:SS TZD
        /// </summary>
        [XmlIgnore]
#if INTEROP
        public DateTime DhTentativaEntrega { get; set; }
#else
        public DateTimeOffset DhTentativaEntrega { get; set; }
#endif

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade DhTentativaEntrega para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("dhTentativaEntrega")]
        public string DhTentativaEntregaField
        {
            get => DhTentativaEntrega.ToString("yyyy-MM-ddTHH:mm:sszzz");
#if INTEROP
            set => DhTentativaEntrega = DateTime.Parse(value);
#else
            set => DhTentativaEntrega = DateTimeOffset.Parse(value);
#endif
        }

        /// <summary>
        /// Número da tentativa de entrega que não teve sucesso
        /// </summary>
        [XmlElement("nTentativa")]
        public int NTentativa { get; set; }

        /// <summary>
        /// Motivo do insucesso da entrega
        /// </summary>
        [XmlElement("tpMotivo")]
        public TipoMotivoInsucessoEntrega TpMotivo { get; set; }

        /// <summary>
        /// Justificativa do motivo do insucesso. Informar apenas para TpMotivo = 4-Outros
        /// </summary>
        [XmlElement("xJustMotivo")]
        public string XJustMotivo { get; set; }

        /// <summary>
        /// Latitude do ponto de entrega (Coordenada GPS)
        /// </summary>
        [XmlElement("latGPS")]
        public string LatGPS { get; set; }

        /// <summary>
        /// Longitude do ponto de entrega (Coordenada GPS)+
        /// </summary>
        [XmlElement("longGPS")]
        public string LongGPS { get; set; }

        private string HashTentativaEntregaField;

        /// <summary>
        /// Hash SHA-1, no formato Base64, resultante da concatenação de: Chave de Acesso da NF-e + Base64 da imagem capturada na tentativa da entrega (ex: imagem capturada da assinatura eletrônica, digital do recebedor, foto, etc). 
        /// 
        /// Nota 1: A critério do autor do evento, este campo pode ser utilizado como índice para acesso as informações do Insucesso na Entrega da NF-e.
        /// Nota 2: A SEFAZ não tem nenhum controle sobre a informação deste campo.
        /// 
        /// Propriedade, se não for informado em Base64, automaticamente converte o conteúdo para Base64, facilitando para o desenvolvedor.
        /// </summary>
        [XmlElement("hashTentativaEntrega")]
        public string HashTentativaEntrega
        {
            get => HashTentativaEntregaField;
            set
            {
                if (Converter.IsSHA1Base64(value))
                {
                    HashTentativaEntregaField = value;
                }
                else
                {
                    HashTentativaEntregaField = Converter.CalculateSHA1Hash(value);
                }
            }
        }

        /// <summary>
        /// Data e hora da geração do hash da tentativa de entrega. 
        /// Formato AAAA-MMDDThh:mm:ssTZD.
        /// </summary>
        [XmlIgnore]
#if INTEROP
        public DateTime DhHashTentativaEntrega { get; set; }
#else
        public DateTimeOffset DhHashTentativaEntrega { get; set; }
#endif

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade DhHashTentativaEntrega para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("dhHashTentativaEntrega")]
        public string DhHashTentativaEntregaField
        {
            get => DhHashTentativaEntrega.ToString("yyyy-MM-ddTHH:mm:sszzz");
#if INTEROP
            set => DhHashTentativaEntrega = DateTime.Parse(value);
#else
            set => DhHashTentativaEntrega = DateTimeOffset.Parse(value);
#endif
        }

        public override void WriteXml(XmlWriter writer)
        {
            base.WriteXml(writer);

            var xml = $@"<descEvento>{DescEvento}</descEvento>
                         <cOrgaoAutor>{COrgaoAutorField}</cOrgaoAutor>
                         <verAplic>{VerAplic}</verAplic>
                         <dhTentativaEntrega>{DhTentativaEntregaField}</dhTentativaEntrega>";

            if (NTentativa > 0)
            {
                xml += $@"<nTentativa>{NTentativa}</nTentativa>";
            }

            xml += $@"<tpMotivo>{(int)TpMotivo}</tpMotivo>";

            if (TpMotivo == TipoMotivoInsucessoEntrega.Outros)
            {
                xml += $@"<xJustMotivo>{XJustMotivo}</xJustMotivo>";
            }

            if (!string.IsNullOrEmpty(LatGPS) && !string.IsNullOrEmpty(LongGPS))
            {
                xml += $@"<latGPS>{LatGPS}</latGPS>
                          <longGPS>{LongGPS}</longGPS>";
            }


            xml += $@"<hashTentativaEntrega>{HashTentativaEntrega}</hashTentativaEntrega>
                         <dhHashTentativaEntrega>{DhHashTentativaEntregaField}</dhHashTentativaEntrega>";

            writer.WriteRaw(xml);
        }
    }

    /// <summary>
    /// Classe de detalhamento do evento de cancelamento do insucesso na entrega da NFe/NFCe
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoCancelamentoInsucessoEntregaNFe")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot(ElementName = "detEvento")]
    public class DetEventoCancelamentoInsucessoEntregaNFe : EventoDetalhe
    {
        /// <summary>
        /// Descrição do evento.
        /// Padrão = Cancelamento Insucesso na Entrega da NF-e
        /// </summary>
        [XmlElement("descEvento")]
        public override string DescEvento { get; set; } = "Cancelamento Insucesso na Entrega da NF-e";

        /// <summary>
        /// Código do órgão autor do evento. Informar o código da UF da chave de acesso para este evento.
        /// </summary>
        [XmlIgnore]
        public UFBrasil COrgaoAutor { get; set; }

        [XmlElement("cOrgaoAutor")]
        public int COrgaoAutorField
        {
            get => (int)COrgaoAutor;
            set => COrgaoAutor = (UFBrasil)Enum.Parse(typeof(UFBrasil), value.ToString());
        }

        /// <summary>
        /// Versão do aplicativo do Autor do Evento. 
        /// </summary>
        [XmlElement("verAplic")]
        public string VerAplic { get; set; }

        /// <summary>
        /// Informar o número do Protocolo de Autorização do Evento da NFe/NFCe a que se refere este cancelamento.
        /// </summary>
        [XmlElement("nProtEvento")]
        public string NProtEvento { get; set; }

        public override void WriteXml(XmlWriter writer)
        {
            base.WriteXml(writer);

            var xml = $@"<descEvento>{DescEvento}</descEvento>
                         <cOrgaoAutor>{COrgaoAutorField}</cOrgaoAutor>
                         <verAplic>{VerAplic}</verAplic>
                         <nProtEvento>{NProtEvento}</nProtEvento>";

            writer.WriteRaw(xml);
        }
    }

    /// <summary>
    /// Classe de detalhamento do evento de ator interessado da NFe/NFCe
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoAtorInteressadoNFe")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot(ElementName = "detEvento")]
    public class DetEventoAtorInteressadoNFe : EventoDetalhe
    {
        /// <summary>
        /// Descrição do evento.
        /// Padrão = Ator interessado na NF-e
        /// </summary>
        [XmlElement("descEvento")]
        public override string DescEvento { get; set; } = "Ator interessado na NF-e";

        /// <summary>
        /// Código da UF do emitente do evento
        /// </summary>
        [XmlIgnore]
        public UFBrasil COrgaoAutor { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade COrgaoAutor para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("cOrgaoAutor")]
        public int COrgaoAutorField
        {
            get => (int)COrgaoAutor;
            set => COrgaoAutor = (UFBrasil)Enum.Parse(typeof(UFBrasil), value.ToString());
        }

        /// <summary>
        /// Tipo do autor gerador do evento
        /// </summary>
        [XmlElement("tpAutor")]
        public TipoAutorGeradorEvento TpAutor { get; set; }

        /// <summary>
        /// Versão do aplicativo do autor do evento. 
        /// </summary>
        [XmlElement("verAplic")]
        public string VerAplic { get; set; }

        /// <summary>
        /// CNPJs ou CPFs autorizados a fazer download do XML da NFe
        /// </summary>
        [XmlElement("autXML")]
        public AutXML AutXML { get; set; } = new AutXML();

        /// <summary>
        /// Tipo de autorização do evento do ator interessado na NFe
        /// </summary>
        [XmlElement("tpAutorizacao")]
#if INTEROP
        public TipoAutorizacao TpAutorizacao { get; set; } = (TipoAutorizacao)(-1);

#else
        public TipoAutorizacao? TpAutorizacao { get; set; }
#endif

        /// <summary>
        /// Texto Fixo com as Condição de uso do tipo de autorização para o transportador
        /// </summary>
        public string XCondUso { get; set; } = "O emitente ou destinatário da NF-e, declara que permite o transportador declarado no campo CNPJ/CPF deste evento a autorizar os transportadores subcontratados ou redespachados a terem acesso ao download da NF-e";

        public override void WriteXml(XmlWriter writer)
        {
            base.WriteXml(writer);

            var xml = $@"<descEvento>{DescEvento}</descEvento>
                         <cOrgaoAutor>{COrgaoAutorField}</cOrgaoAutor>
                         <tpAutor>{(int)TpAutor}</tpAutor>
                         <verAplic>{VerAplic}</verAplic>
                         <autXML>";

            if (!string.IsNullOrEmpty(AutXML.CPF))
            {
                xml += $"<CPF>{AutXML.CPF}</CPF>";
            }
            else
            {
                xml += $"<CNPJ>{AutXML.CNPJ}</CNPJ>";
            }

            xml += $@"</autXML>";

#if INTEROP
            if (TpAutorizacao != (TipoAutorizacao)(-1))
#else
            if (TpAutorizacao != null)
#endif
            {
                xml += $@"<tpAutorizacao>{(int)TpAutorizacao}</tpAutorizacao>";
            }

            if (TpAutorizacao == TipoAutorizacao.Permite && !string.IsNullOrWhiteSpace(XCondUso))
            {
                xml += $@"<xCondUso>{XCondUso}</xCondUso>";
            }

            writer.WriteRaw(xml);
        }

        internal override void ProcessReader()
        {
            if (XmlReader == null)
            {
                return;
            }

            var xml = new XmlDocument();
            xml.Load(XmlReader);

            if (xml.GetElementsByTagName("detEvento")[0].Attributes.GetNamedItem("versao") != null)
            {
                Versao = xml.GetElementsByTagName("detEvento")[0].Attributes.GetNamedItem("versao").Value;
            }
            if (xml.GetElementsByTagName("cOrgaoAutor").Count > 0)
            {
                COrgaoAutor = (UFBrasil)Convert.ToInt32(xml.GetElementsByTagName("cOrgaoAutor")[0].InnerText);
            }
            if (xml.GetElementsByTagName("tpAutor").Count > 0)
            {
                TpAutor = (TipoAutorGeradorEvento)Convert.ToInt32(xml.GetElementsByTagName("tpAutor")[0].InnerText);
            }
            if (xml.GetElementsByTagName("verAplic").Count > 0)
            {
                VerAplic = xml.GetElementsByTagName("verAplic")[0].InnerText;
            }
            if (xml.GetElementsByTagName("tpAutorizacao").Count > 0)
            {
                TpAutorizacao = (TipoAutorizacao)Convert.ToInt32(xml.GetElementsByTagName("tpAutorizacao")[0].InnerText);
            }

            var detEventoNodeList = xml.GetElementsByTagName("detEvento");
            foreach (var item in detEventoNodeList)
            {
                var detEventoElement = (XmlElement)item;

                var autXMLNodeList = detEventoElement.GetElementsByTagName("autXML");

                foreach (var itemAutXML in autXMLNodeList)
                {
                    var autXMLElement = (XmlElement)itemAutXML;

                    if (autXMLElement.GetElementsByTagName("CPF").Count > 0)
                    {
                        AutXML.CPF = autXMLElement.GetElementsByTagName("CPF")[0].InnerText;
                    }
                    else
                    {
                        AutXML.CNPJ = autXMLElement.GetElementsByTagName("CNPJ")[0].InnerText;
                    }
                }
            }
        }
    }

    /// <summary>
    /// Classe de detalhamento do evento de conciliação financeira
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoConciliacaoFinanceira")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot(ElementName = "detEvento")]
    public class DetEventoConciliacaoFinanceira : EventoDetalhe
    {
        /// <summary>
        /// Descrição do evento.
        /// Padrão = ECONF
        /// </summary>
        [XmlElement("descEvento")]
        public override string DescEvento { get; set; } = "ECONF";

        /// <summary>
        /// Versão do aplicativo do autor do evento. 
        /// </summary>
        [XmlElement("verAplic")]
        public string VerAplic { get; set; }

        /// <summary>
        /// Grupo de detalhamento do pagamento
        /// </summary>
        [XmlElement("detPag")]
        public List<DetPagECONF> DetPag { get; set; }

        public override void WriteXml(XmlWriter writer)
        {
            base.WriteXml(writer);

            var xml = $@"<descEvento>{DescEvento}</descEvento>
                         <verAplic>{VerAplic}</verAplic>";

            foreach (var detpag in DetPag)
            {
                xml += "<detPag>";

#if INTEROP
                if (detpag.IndPag != (IndicadorPagamento)(-1))
#else
                if (detpag.IndPag != null)
#endif
                {
                    xml += $"<indPag>{(int)detpag.IndPag}</indPag>";
                }

                xml += $"<tPag>{((int)detpag.TPag).ToString("00")}</tPag>";

                if (detpag.TPag == MeioPagamento.Outros)
                {
                    xml += $"<xPag>{System.Security.SecurityElement.Escape(detpag.XPag)}</xPag>";
                }

                xml += $"<vPag>{detpag.VPagField}</vPag>";
                xml += $"<dPag>{detpag.DPagField}</dPag>";

                if (!string.IsNullOrWhiteSpace(detpag.CNPJPag))
                {
                    xml += $"<CNPJPag>{detpag.CNPJPag}</CNPJPag>";
                    xml += $"<UFPag>{detpag.UFPag}</UFPag>";

                    if (!string.IsNullOrWhiteSpace(detpag.CNPJIF))
                    {
                        xml += $"<CNPJIF>{detpag.CNPJIF}</CNPJIF>";
                    }

#if INTEROP
                    if (detpag.TBand != (BandeiraOperadoraCartao)(-1))
#else
                    if (detpag.TBand != null)
#endif
                    {
                        xml += $"<tBand>{((int)detpag.TBand).ToString("00")}</tBand>";
                    }

                    if (!string.IsNullOrWhiteSpace(detpag.CAut))
                    {
                        xml += $"<cAut>{detpag.CAut}</cAut>";
                    }
                }

                if (!string.IsNullOrWhiteSpace(detpag.CNPJReceb))
                {
                    xml += $"<CNPJReceb>{detpag.CNPJReceb}</CNPJReceb>";
                    xml += $"<UFReceb>{detpag.UFReceb}</UFReceb>";
                }

                xml += "</detPag>";
            }

            writer.WriteRaw(xml);
        }
    }

    /// <summary>
    /// Classe de detalhamento do grupo de pagamento
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetPagECONF")]
    [ComVisible(true)]
#endif
    [Serializable()]
    [XmlType(AnonymousType = true, Namespace = "http://www.portalfiscal.inf.br/nfe")]
    public class DetPagECONF
    {
        private string XPagField { get; set; }

        /// <summary>
        /// Indicador da forma de pagamento
        /// </summary>
        [XmlElement("indPag")]
#if INTEROP
        public IndicadorPagamento IndPag { get; set; } = (IndicadorPagamento)(-1);
#else
        public IndicadorPagamento? IndPag { get; set; }
#endif

        /// <summary>
        /// Forma de pagamento
        /// </summary>
        [XmlElement("tPag")]
        public MeioPagamento TPag { get; set; }

        /// <summary>
        /// Descrição do meio de pagamento
        /// </summary>
        [XmlElement("xPag")]
        public string XPag
        {
            get => XPagField;
            set => XPagField = (value == null ? value : XMLUtility.UnescapeReservedCharacters(value).Truncate(60).Trim());
        }

        /// <summary>
        /// Valor do pagamento. Esta tag poderá ser omitida quando a tag tPag=90 (Sem Pagamento), caso contrário deverá ser preenchida.
        /// </summary>
        [XmlIgnore]
        public double VPag { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade VPag para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("vPag")]
        public string VPagField
        {
            get => VPag.ToString("F2", CultureInfo.InvariantCulture);
            set => VPag = Converter.ToDouble(value);
        }

        /// <summary>
        /// Data do pagamento no formato AAAA-MM-DD
        /// </summary>
        [XmlIgnore]
        public DateTime DPag { get; set; }

        [XmlElement("dPag")]
        public string DPagField
        {
            get => DPag.ToString("yyyy-MM-dd");
            set => DPag = DateTime.Parse(value);
        }

        /// <summary>
        /// CNPJ transacional do pagamento. Preencher informando o CNPJ do estabelecimento onde o pagamento foi processado/transacionado/recebido quando a emissão do documento fiscal ocorrer em estabelecimento distinto
        /// </summary>
        [XmlElement("CNPJPag")]
        public string CNPJPag { get; set; }

        /// <summary>
        /// UF do CNPJ do estabelecimento onde o pagamento foi processado/transacionado/recebido.
        /// </summary>
        [XmlElement("UFPag")]
        public UFBrasil UFPag { get; set; }

        /// <summary>
        /// Preencher informando o CNPJ do estabelecimento onde o pagamento foi processado/transacionado/recebido quando a emissão do documento fiscal ocorrer em estabelecimento distinto.
        /// </summary>
        [XmlElement("CNPJIF")]
        public string CNPJIF { get; set; }

        /// <summary>
        /// Utilizar a Tabela de Códigos das Operadoras de cartão de crédito e/ou débito publicada no Portal Nacional da Nota Fiscal Eletrônica.        
        /// </summary>
        [XmlElement("tBand")]
#if INTEROP
        public BandeiraOperadoraCartao TBand { get; set; } = (BandeiraOperadoraCartao)(-1);
#else
        public BandeiraOperadoraCartao? TBand { get; set; }
#endif

        /// <summary>
        /// Identifica o número da autorização da transação da operação
        /// </summary>
        [XmlElement("cAut")]
        public string CAut { get; set; }

        /// <summary>
        /// Informar o CNPJ do estabelecimento beneficiário do pagamento
        /// </summary>
        [XmlElement("CNPJReceb")]
        public string CNPJReceb { get; set; }

        /// <summary>
        /// UF do CNPJ do estabelecimento beneficiário do pagamento.
        /// </summary>
        [XmlElement("UFReceb")]
        public UFBrasil UFReceb { get; set; }
    }

    /// <summary>
    /// Classe de detalhamento do evento de cancelamento da conciliação financeira
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoCancelamentoConciliacaoFinanceira")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot(ElementName = "detEvento")]
    public class DetEventoCancelamentoConciliacaoFinanceira : EventoDetalhe
    {
        /// <summary>
        /// Descrição do evento.
        /// Padrão = Cancelamento Conciliação Financeira
        /// </summary>
        [XmlElement("descEvento")]
        public override string DescEvento { get; set; } = "Cancelamento Conciliação Financeira";

        /// <summary>
        /// Versão do aplicativo do autor do evento. 
        /// </summary>
        [XmlElement("verAplic")]
        public string VerAplic { get; set; }

        /// <summary>
        /// Informar o número do protocolo de autorização do evento de conciliação financeira da NFe/NFCe que se refere a este cancelamento
        /// </summary>
        [XmlElement("nProtEvento")]
        public string NProtEvento { get; set; }

        public override void WriteXml(XmlWriter writer)
        {
            base.WriteXml(writer);

            var xml = $@"<descEvento>{DescEvento}</descEvento>
                         <verAplic>{VerAplic}</verAplic>
                         <nProtEvento>{NProtEvento}</nProtEvento>";

            writer.WriteRaw(xml);
        }
    }

    /// <summary>
    /// Classe de detalhamento do evento de cancelamento de eventos
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoCancelamentoDeEvento")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot(ElementName = "detEvento")]
    public class DetEventoCancelamentoDeEvento : EventoDetalhe
    {
        /// <summary>Versão do leiaute do evento.</summary>
        [XmlAttribute("versao", DataType = "token")]
        public override string Versao { get; set; } = "1.00";

        /// <summary>
        /// Descrição do evento
        /// </summary>
        [XmlElement("descEvento", Order = 0)]
        public override string DescEvento { get; set; } = "Cancelamento de Evento";

        /// <summary>
        /// Código do órgão autor do evento. Informar o código da UF para este evento.
        /// </summary>
        [XmlIgnore]
        public UFBrasil COrgaoAutor { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade COrgaoAutor para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("cOrgaoAutor", Order = 1)]
        public string COrgaoAutorField
        {
            get => ((int)COrgaoAutor).ToString();
            set => COrgaoAutor = Converter.ToAny<UFBrasil>(value);
        }

        /// <summary>
        /// Versão do aplicativo do autor do evento. 
        /// </summary>
        [XmlElement("verAplic", Order = 2)]
        public string VerAplic { get; set; }

        /// <summary>
        /// Tipo do evento da NFe/NFCe
        /// </summary>
        [XmlElement("tpEventoAut", Order = 3)]
        public TipoEventoNFe TpEventoAut { get; set; }

        /// <summary>
        /// Informar o número do protocolo de autorização do evento que se refere a este cancelamento
        /// </summary>
        [XmlElement("nProtEvento", Order = 4)]
        public string NProtEvento { get; set; }

        public override void WriteXml(XmlWriter writer)
        {
            base.WriteXml(writer);

            var xml = $@"<descEvento>{DescEvento}</descEvento>
                         <cOrgaoAutor>{COrgaoAutorField}</cOrgaoAutor>
                         <verAplic>{VerAplic}</verAplic>
                         <tpEventoAut>{(int)TpEventoAut}</tpEventoAut>
                         <nProtEvento>{NProtEvento}</nProtEvento>";

            writer.WriteRaw(xml);
        }
    }

    /// <summary>
    /// Classe de detalhamento do evento de Informação de efetivo pagamento integral
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoInformacaoEfetivoPagamentoIntegral")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot(ElementName = "detEvento")]
    public class DetEventoInformacaoEfetivoPagamentoIntegral : EventoDetalhe
    {
        /// <summary>Versão do leiaute do evento.</summary>
        [XmlAttribute("versao", DataType = "token")]
        public override string Versao { get; set; } = "1.00";

        /// <summary>
        /// Descrição do evento
        /// </summary>
        [XmlElement("descEvento", Order = 0)]
        public override string DescEvento { get; set; } = "Informação de efetivo pagamento integral para liberar crédito presumido do adquirente";

        /// <summary>
        /// Código do órgão autor do evento. Informar o código da UF para este evento.
        /// </summary>
        [XmlIgnore]
        public UFBrasil COrgaoAutor { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade COrgaoAutor para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("cOrgaoAutor", Order = 1)]
        public string COrgaoAutorField
        {
            get => ((int)COrgaoAutor).ToString();
            set => COrgaoAutor = Converter.ToAny<UFBrasil>(value);
        }

        /// <summary>
        /// Tipo do autor
        /// </summary>
        [XmlElement("tpAutor", Order = 2)]
        public TipoAutor TpAutor { get; set; }

        /// <summary>
        /// Versão do aplicativo do autor do evento. 
        /// </summary>
        [XmlElement("verAplic", Order = 3)]
        public string VerAplic { get; set; }

        /// <summary>
        /// Indicador de efetiva quitação do pagamento integral referente a NFe referenciada. 
        /// </summary>
        [XmlElement("indQuitacao", Order = 4)]
        public int IndQuitacao { get; set; } = 1;

        public override void WriteXml(XmlWriter writer)
        {
            base.WriteXml(writer);

            var xml = $@"<descEvento>{DescEvento}</descEvento>
                         <cOrgaoAutor>{COrgaoAutorField}</cOrgaoAutor>
                         <tpAutor>{(int)TpAutor}</tpAutor>
                         <verAplic>{VerAplic}</verAplic>
                         <indQuitacao>{IndQuitacao}</indQuitacao>";

            writer.WriteRaw(xml);
        }
    }

    /// <summary>
    /// Classe de detalhamento do evento de Importação em ALC/ZFM não convertida em isenção
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoImportacaoALCZFMNaoConvertidaIsencao")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot(ElementName = "detEvento")]
    public class DetEventoImportacaoALCZFMNaoConvertidaIsencao : EventoDetalhe
    {
        /// <summary>Versão do leiaute do evento.</summary>
        [XmlAttribute("versao", DataType = "token")]
        public override string Versao { get; set; } = "1.00";

        /// <summary>
        /// Descrição do evento
        /// </summary>
        [XmlElement("descEvento", Order = 0)]
        public override string DescEvento { get; set; } = "Importação em ALC/ZFM não convertida em isenção";

        /// <summary>
        /// Código do órgão autor do evento. Informar o código da UF para este evento.
        /// </summary>
        [XmlIgnore]
        public UFBrasil COrgaoAutor { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade COrgaoAutor para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("cOrgaoAutor", Order = 1)]
        public string COrgaoAutorField
        {
            get => ((int)COrgaoAutor).ToString();
            set => COrgaoAutor = Converter.ToAny<UFBrasil>(value);
        }

        /// <summary>
        /// Tipo do autor
        /// </summary>
        [XmlElement("tpAutor", Order = 2)]
        public TipoAutor TpAutor { get; set; }

        /// <summary>
        /// Versão do aplicativo do autor do evento. 
        /// </summary>
        [XmlElement("verAplic", Order = 3)]
        public string VerAplic { get; set; }

        /// <summary>
        /// Informações de itens integrados ao ativo imobilizado
        /// </summary>        
        [XmlElement("gConsumo", Order = 4)]
        public List<GConsumo> GConsumo { get; set; } = new List<GConsumo>();

        public override void WriteXml(XmlWriter writer)
        {
            base.WriteXml(writer);

            var xml = $@"<descEvento>{DescEvento}</descEvento>
                         <cOrgaoAutor>{COrgaoAutorField}</cOrgaoAutor>
                         <tpAutor>{(int)TpAutor}</tpAutor>
                         <verAplic>{VerAplic}</verAplic>";

            if (GConsumo != null)
            {
                if (GConsumo.Count > 0)
                {
                    for (int i = 0; i < GConsumo.Count; i++)
                    {
                        xml += $@"<gConsumo nItem={"\"" + GConsumo[i].NItem.ToString() + "\""}>
                              <vIBS>{GConsumo[i].VIBSField}</vIBS>
                              <vCBS>{GConsumo[i].VCBSField}</vCBS>";

                        if (GConsumo[i].GControleEstoque != null)
                        {
                            xml += $@"<gControleEstoque>
                                  <qtde>{GConsumo[i].GControleEstoque.QtdeField}</qtde>
                                  <unidade>{GConsumo[i].GControleEstoque.Unidade}</unidade>
                                  </gControleEstoque>";
                        }

                        xml += $@"</gConsumo>";
                    }
                }
            }

            writer.WriteRaw(xml);
        }

#if INTEROP

        /// <summary>
        /// Adicionar novo elemento a lista
        /// </summary>
        /// <param name="item">Elemento</param>
        public void AddGConsumo(GConsumo item)
        {
            if (GConsumo == null)
            {
                GConsumo = new List<GConsumo>();
            }

            GConsumo.Add(item);
        }

        /// <summary>
        /// Retorna o elemento da lista GConsumo (Utilizado para linguagens diferentes do CSharp que não conseguem pegar o conteúdo da lista)
        /// </summary>
        /// <param name="index">Índice da lista a ser retornado (Começa com 0 (zero))</param>
        /// <returns>Conteúdo do index passado por parâmetro da GConsumo</returns>
        public GConsumo GetGConsumo(int index)
        {
            if ((GConsumo?.Count ?? 0) == 0)
            {
                return default;
            }

            return GConsumo[index];
        }

        /// <summary>
        /// Retorna a quantidade de elementos existentes na lista GConsumo
        /// </summary>
        public int GetGConsumoCount => (GConsumo != null ? GConsumo.Count : 0);

#endif
    }

    /// <summary>
    /// Informações de itens integrados ao ativo imobilizado
    /// </summary>
    public class GConsumo
    {
        /// <summary>
        /// Número do item
        /// </summary>
        [XmlAttribute(AttributeName = "nItem")]
        public int NItem { get; set; }

        /// <summary>
        /// Valor do IBS correspondente à quantidade que não atendeu aos requisitos para a conversão em isenção
        /// </summary>
        [XmlIgnore]
        public double VIBS { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade vIBS para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("vIBS")]
        public string VIBSField
        {
            get => VIBS.ToString("F2", CultureInfo.InvariantCulture);
            set => VIBS = Converter.ToDouble(value);
        }

        /// <summary>
        /// Valor do CBS correspondente à quantidade que não atendeu aos requisitos para a conversão em isenção
        /// </summary>
        [XmlIgnore]
        public double VCBS { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade vCBS para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("vCBS")]
        public string VCBSField
        {
            get => VCBS.ToString("F2", CultureInfo.InvariantCulture);
            set => VCBS = Converter.ToDouble(value);
        }

        /// <summary>
        /// 
        /// </summary>
        [XmlElement("gControleEstoque")]
        public GControleEstoque GControleEstoque { get; set; }
    }

    public class GControleEstoque
    {
        /// <summary>
        /// Informar a quantidade que não atendeu os requisitos para a conversão em isenção
        /// </summary>
        [XmlIgnore]
        public double Qtde { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade Qtde para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("qtde")]
        public string QtdeField
        {
            get => Qtde.ToString("F4", CultureInfo.InvariantCulture);
            set => Qtde = Converter.ToDouble(value);
        }

        /// <summary>
        /// Informar a unidade relativa ao campo gConsumo
        /// </summary>
        [XmlElement("unidade")]
        public string Unidade { get; set; }
    }

    /// <summary>
    /// Classe de detalhamento do evento de atualização da data de previsão de entrega
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoAtualizacaoDataPrevisaoEntrega")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot(ElementName = "detEvento")]
    public class DetEventoAtualizacaoDataPrevisaoEntrega : EventoDetalhe
    {
        /// <summary>Versão do leiaute do evento.</summary>
        [XmlAttribute("versao", DataType = "token")]
        public override string Versao { get; set; } = "1.00";

        /// <summary>
        /// Descrição do evento
        /// </summary>
        [XmlElement("descEvento", Order = 0)]
        public override string DescEvento { get; set; } = "Atualização da Data de Previsão de Entrega";

        /// <summary>
        /// Código do órgão autor do evento. Informar o código da UF para este evento.
        /// </summary>
        [XmlIgnore]
        public UFBrasil COrgaoAutor { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade COrgaoAutor para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("cOrgaoAutor", Order = 1)]
        public string COrgaoAutorField
        {
            get => ((int)COrgaoAutor).ToString();
            set => COrgaoAutor = Converter.ToAny<UFBrasil>(value);
        }

        /// <summary>
        /// Tipo do autor
        /// </summary>
        [XmlElement("tpAutor", Order = 2)]
        public TipoAutor TpAutor { get; set; }

        /// <summary>
        /// Versão do aplicativo do autor do evento. 
        /// </summary>
        [XmlElement("verAplic", Order = 3)]
        public string VerAplic { get; set; }

        /// <summary>
        /// Data da previsão da entrega AAAA-MM-DD
        /// </summary>
        [XmlIgnore]
#if INTEROP
        public DateTime DPrevEntrega { get; set; }
#else
        public DateTimeOffset DPrevEntrega { get; set; }
#endif

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade DPrevEntrega para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("dPrevEntrega", Order = 4)]
        public string DPrevEntregaField
        {
            get => DPrevEntrega.ToString("yyyy-MM-dd");
#if INTEROP
            set => DPrevEntrega = DateTime.Parse(value);
#else
            set => DPrevEntrega = DateTimeOffset.Parse(value);
#endif
        }

        public override void WriteXml(XmlWriter writer)
        {
            base.WriteXml(writer);

            var xml = $@"<descEvento>{DescEvento}</descEvento>
                         <cOrgaoAutor>{COrgaoAutorField}</cOrgaoAutor>
                         <tpAutor>{(int)TpAutor}</tpAutor>
                         <verAplic>{VerAplic}</verAplic>
                         <dPrevEntrega>{DPrevEntregaField}</dPrevEntrega>";

            writer.WriteRaw(xml);
        }
    }

    /// <summary>
    /// Classe de detalhamento do Evento de Aceite de débito na apuração por emissão de nota de crédito
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoAceiteDebitoApuracaoEmissaoNotaCredito")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot(ElementName = "detEvento")]
    public class DetEventoAceiteDebitoApuracaoEmissaoNotaCredito : EventoDetalhe
    {
        /// <summary>Versão do leiaute do evento.</summary>
        [XmlAttribute("versao", DataType = "token")]
        public override string Versao { get; set; } = "1.00";

        /// <summary>
        /// Descrição do evento
        /// </summary>
        [XmlElement("descEvento", Order = 0)]
        public override string DescEvento { get; set; } = "Aceite de débito na apuração por emissão de nota de crédito";

        /// <summary>
        /// Código do órgão autor do evento. Informar o código da UF para este evento.
        /// </summary>
        [XmlIgnore]
        public UFBrasil COrgaoAutor { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade COrgaoAutor para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("cOrgaoAutor", Order = 1)]
        public string COrgaoAutorField
        {
            get => ((int)COrgaoAutor).ToString();
            set => COrgaoAutor = Converter.ToAny<UFBrasil>(value);
        }

        /// <summary>
        /// Tipo do autor
        /// </summary>
        [XmlElement("tpAutor", Order = 2)]
        public TipoAutor TpAutor { get; set; }

        /// <summary>
        /// Versão do aplicativo do autor do evento. 
        /// </summary>
        [XmlElement("verAplic", Order = 3)]
        public string VerAplic { get; set; }

        /// <summary>
        /// Indicador de concordância com o valor da nota de crédito que lançaram IBS e CBS na apuração assistida.
        /// </summary>
        [XmlElement("indAceitacao", Order = 4)]
        public SimNao IndAceitacao { get; set; }

        public override void WriteXml(XmlWriter writer)
        {
            base.WriteXml(writer);

            var xml = $@"<descEvento>{DescEvento}</descEvento>
                         <cOrgaoAutor>{COrgaoAutorField}</cOrgaoAutor>
                         <tpAutor>{(int)TpAutor}</tpAutor>
                         <verAplic>{VerAplic}</verAplic>
                         <indAceitacao>{(int)IndAceitacao}</indAceitacao>";

            writer.WriteRaw(xml);
        }
    }

    /// <summary>
    /// Classe de detalhamento do Evento de Manifestação sobre Pedido de Transferência de Crédito de IBS em Operações de Sucessão
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoManifestacaoPedidoTransferenciaCreditoIBSOperacaoSucessao")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot(ElementName = "detEvento")]
    public class DetEventoManifestacaoPedidoTransferenciaCreditoIBSOperacaoSucessao : EventoDetalhe
    {
        /// <summary>Versão do leiaute do evento.</summary>
        [XmlAttribute("versao", DataType = "token")]
        public override string Versao { get; set; } = "1.00";

        /// <summary>
        /// Descrição do evento
        /// </summary>
        [XmlElement("descEvento", Order = 0)]
        public override string DescEvento { get; set; } = "Manifestação sobre Pedido de Transferência de Crédito de IBS em Operações de Sucessão";

        /// <summary>
        /// Código do órgão autor do evento. Informar o código da UF para este evento.
        /// </summary>
        [XmlIgnore]
        public UFBrasil COrgaoAutor { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade COrgaoAutor para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("cOrgaoAutor", Order = 1)]
        public string COrgaoAutorField
        {
            get => ((int)COrgaoAutor).ToString();
            set => COrgaoAutor = Converter.ToAny<UFBrasil>(value);
        }

        /// <summary>
        /// Tipo do autor
        /// </summary>
        [XmlElement("tpAutor", Order = 2)]
        public TipoAutor TpAutor { get; set; }

        /// <summary>
        /// Versão do aplicativo do autor do evento. 
        /// </summary>
        [XmlElement("verAplic", Order = 3)]
        public string VerAplic { get; set; }

        /// <summary>
        /// Indicador de concordância com o valor da nota de crédito que lançaram IBS e CBS na apuração assistida.
        /// </summary>
        [XmlElement("indAceitacao", Order = 4)]
        public SimNao IndAceitacao { get; set; }

        public override void WriteXml(XmlWriter writer)
        {
            base.WriteXml(writer);

            var xml = $@"<descEvento>{DescEvento}</descEvento>
                         <cOrgaoAutor>{COrgaoAutorField}</cOrgaoAutor>
                         <tpAutor>{(int)TpAutor}</tpAutor>
                         <verAplic>{VerAplic}</verAplic>
                         <indAceitacao>{(int)IndAceitacao}</indAceitacao>";

            writer.WriteRaw(xml);
        }
    }

    /// <summary>
    /// Classe de detalhamento do Evento de Manifestação sobre Pedido de Transferência de Crédito de CBS em Operações de Sucessão
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoManifestacaoPedidoTransferenciaCreditoCBSOperacaoSucessao")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot(ElementName = "detEvento")]
    public class DetEventoManifestacaoPedidoTransferenciaCreditoCBSOperacaoSucessao : EventoDetalhe
    {
        /// <summary>Versão do leiaute do evento.</summary>
        [XmlAttribute("versao", DataType = "token")]
        public override string Versao { get; set; } = "1.00";

        /// <summary>
        /// Descrição do evento
        /// </summary>
        [XmlElement("descEvento", Order = 0)]
        public override string DescEvento { get; set; } = "Manifestação sobre Pedido de Transferência de Crédito de CBS em Operações de Sucessão";

        /// <summary>
        /// Código do órgão autor do evento. Informar o código da UF para este evento.
        /// </summary>
        [XmlIgnore]
        public UFBrasil COrgaoAutor { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade COrgaoAutor para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("cOrgaoAutor", Order = 1)]
        public string COrgaoAutorField
        {
            get => ((int)COrgaoAutor).ToString();
            set => COrgaoAutor = Converter.ToAny<UFBrasil>(value);
        }

        /// <summary>
        /// Tipo do autor
        /// </summary>
        [XmlElement("tpAutor", Order = 2)]
        public TipoAutor TpAutor { get; set; }

        /// <summary>
        /// Versão do aplicativo do autor do evento. 
        /// </summary>
        [XmlElement("verAplic", Order = 3)]
        public string VerAplic { get; set; }

        /// <summary>
        /// Indicador de concordância com o valor da nota de crédito que lançaram IBS e CBS na apuração assistida.
        /// </summary>
        [XmlElement("indAceitacao", Order = 4)]
        public SimNao IndAceitacao { get; set; }

        public override void WriteXml(XmlWriter writer)
        {
            base.WriteXml(writer);

            var xml = $@"<descEvento>{DescEvento}</descEvento>
                         <cOrgaoAutor>{COrgaoAutorField}</cOrgaoAutor>
                         <tpAutor>{(int)TpAutor}</tpAutor>
                         <verAplic>{VerAplic}</verAplic>
                         <indAceitacao>{(int)IndAceitacao}</indAceitacao>";

            writer.WriteRaw(xml);
        }
    }

    /// <summary>
    /// Classe de detalhamento do Evento de Manifestação sobre Pedido de Transferência de Crédito de CBS em Operações de Sucessão
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoManifestacaoFiscoPedidoTransferenciaCreditoIBSOperacaoSucessao")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot(ElementName = "detEvento")]
    public class DetEventoManifestacaoFiscoPedidoTransferenciaCreditoIBSOperacaoSucessao : EventoDetalhe
    {
        /// <summary>Versão do leiaute do evento.</summary>
        [XmlAttribute("versao", DataType = "token")]
        public override string Versao { get; set; } = "1.00";

        /// <summary>
        /// Descrição do evento
        /// </summary>
        [XmlElement("descEvento", Order = 0)]
        public override string DescEvento { get; set; } = "Manifestação do Fisco sobre Pedido de Transferência de Crédito de IBS em Operações de Sucessão";

        /// <summary>
        /// Código do órgão autor do evento. Informar o código da UF para este evento.
        /// </summary>
        [XmlIgnore]
        public UFBrasil COrgaoAutor { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade COrgaoAutor para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("cOrgaoAutor", Order = 1)]
        public string COrgaoAutorField
        {
            get => ((int)COrgaoAutor).ToString();
            set => COrgaoAutor = Converter.ToAny<UFBrasil>(value);
        }

        /// <summary>
        /// Tipo do autor
        /// </summary>
        [XmlElement("tpAutor", Order = 2)]
        public TipoAutor TpAutor { get; set; }

        /// <summary>
        /// Versão do aplicativo do autor do evento. 
        /// </summary>
        [XmlElement("verAplic", Order = 3)]
        public string VerAplic { get; set; }

        /// <summary>
        /// Indicador de aceitação do valor de transferência para a empresa que emitiu a nota referenciada.
        /// </summary>
        [XmlElement("indDeferimento", Order = 4)]
        public SimNao IndDeferimento { get; set; }

        /// <summary>
        /// Motivo da manifestação do fisco sobre o pedido de transferência de crédito de IBS.
        /// </summary>
        [XmlElement("cMotivo", Order = 5)]
        public MotivoManifestacaoFisco CMotivo { get; set; }

        /// <summary>
        /// Motivo da manifestação do fisco sobre o pedido de transferência de crédito de IBS.
        /// </summary>
        [XmlElement("xMotivo", Order = 6)]
        public string XMotivo { get; set; }

        public override void WriteXml(XmlWriter writer)
        {
            base.WriteXml(writer);

            var xml = $@"<descEvento>{DescEvento}</descEvento>
                         <cOrgaoAutor>{COrgaoAutorField}</cOrgaoAutor>
                         <tpAutor>{(int)TpAutor}</tpAutor>
                         <verAplic>{VerAplic}</verAplic>
                         <indDeferimento>{(int)IndDeferimento}</indDeferimento>
                         <cMotivo>{(int)CMotivo}</cMotivo>
                         <xMotivo>{System.Security.SecurityElement.Escape(XMotivo)}</xMotivo>";

            writer.WriteRaw(xml);
        }
    }

    /// <summary>
    /// Classe de detalhamento do Evento de Manifestação sobre Pedido de Transferência de Crédito de CBS em Operações de Sucessão
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoManifestacaoFiscoPedidoTransferenciaCreditoCBSOperacaoSucessao")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot(ElementName = "detEvento")]
    public class DetEventoManifestacaoFiscoPedidoTransferenciaCreditoCBSOperacaoSucessao : DetEventoManifestacaoFiscoPedidoTransferenciaCreditoIBSOperacaoSucessao
    {
        /// <summary>
        /// Descrição do evento
        /// </summary>
        [XmlElement("descEvento", Order = 0)]
        public override string DescEvento { get; set; } = "Manifestação do Fisco sobre Pedido de Transferência de Crédito de CBS em Operações de Sucessão";
    }

    /// <summary>
    /// Classe de detalhamento do Evento de Perecimento, perda, roubo ou furto durante o transporte contratado pelo fornecedor
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoPerecimentoDuranteTransporteContratadoFornecedor")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot(ElementName = "detEvento")]
    public class DetEventoPerecimentoDuranteTransporteContratadoFornecedor : EventoDetalhe
    {
        /// <summary>Versão do leiaute do evento.</summary>
        [XmlAttribute("versao", DataType = "token")]
        public override string Versao { get; set; } = "1.00";

        /// <summary>
        /// Descrição do evento
        /// </summary>
        [XmlElement("descEvento", Order = 0)]
        public override string DescEvento { get; set; } = "Perecimento, perda, roubo ou furto durante o transporte contratado pelo fornecedor";

        /// <summary>
        /// Código do órgão autor do evento. Informar o código da UF para este evento.
        /// </summary>
        [XmlIgnore]
        public UFBrasil COrgaoAutor { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade COrgaoAutor para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("cOrgaoAutor", Order = 1)]
        public string COrgaoAutorField
        {
            get => ((int)COrgaoAutor).ToString();
            set => COrgaoAutor = Converter.ToAny<UFBrasil>(value);
        }

        /// <summary>
        /// Tipo do autor
        /// </summary>
        [XmlElement("tpAutor", Order = 2)]
        public TipoAutor TpAutor { get; set; }

        /// <summary>
        /// Versão do aplicativo do autor do evento. 
        /// </summary>
        [XmlElement("verAplic", Order = 3)]
        public string VerAplic { get; set; }

        /// <summary>
        /// Informações por item da Nota de Fornecimento
        /// </summary>        
        [XmlElement("gPerecimento", Order = 4)]
        public List<GPerecimento> GPerecimento { get; set; } = new List<GPerecimento>();

        public override void WriteXml(XmlWriter writer)
        {
            base.WriteXml(writer);

            var xml = $@"<descEvento>{DescEvento}</descEvento>
                         <cOrgaoAutor>{COrgaoAutorField}</cOrgaoAutor>
                         <tpAutor>{(int)TpAutor}</tpAutor>
                         <verAplic>{VerAplic}</verAplic>";

            if (GPerecimento != null)
            {
                if (GPerecimento.Count > 0)
                {
                    for (int i = 0; i < GPerecimento.Count; i++)
                    {
                        xml += $@"<gPerecimento nItem={"\"" + GPerecimento[i].NItem.ToString() + "\""}>
                              <vIBS>{GPerecimento[i].VIBSField}</vIBS>
                              <vCBS>{GPerecimento[i].VCBSField}</vCBS>";

                        if (GPerecimento[i].GControleEstoque != null)
                        {
                            xml += $@"<gControleEstoque>
                                  <qPerecimento>{GPerecimento[i].GControleEstoque.QPerecimentoField}</qPerecimento>
                                  <uPerecimento>{GPerecimento[i].GControleEstoque.UPerecimento}</uPerecimento>
                                  <vIBS>{GPerecimento[i].GControleEstoque.VIBSField}</vIBS>
                                  <vCBS>{GPerecimento[i].GControleEstoque.VCBSField}</vCBS>
                                  </gControleEstoque>";
                        }

                        xml += $@"</gPerecimento>";
                    }
                }
            }

            writer.WriteRaw(xml);
        }

#if INTEROP

        /// <summary>
        /// Adicionar novo elemento a lista
        /// </summary>
        /// <param name="item">Elemento</param>
        public void AddGPerecimento(GPerecimento item)
        {
            if (GPerecimento == null)
            {
                GPerecimento = new List<GPerecimento>();
            }

            GPerecimento.Add(item);
        }

        /// <summary>
        /// Retorna o elemento da lista GPerecimento (Utilizado para linguagens diferentes do CSharp que não conseguem pegar o conteúdo da lista)
        /// </summary>
        /// <param name="index">Índice da lista a ser retornado (Começa com 0 (zero))</param>
        /// <returns>Conteúdo do index passado por parâmetro da GPerecimento</returns>
        public GPerecimento GetGPerecimento(int index)
        {
            if ((GPerecimento?.Count ?? 0) == 0)
            {
                return default;
            }

            return GPerecimento[index];
        }

        /// <summary>
        /// Retorna a quantidade de elementos existentes na lista GPerecimento
        /// </summary>
        public int GetGPerecimentoCount => (GPerecimento != null ? GPerecimento.Count : 0);

#endif
    }

    public class GPerecimento
    {
        /// <summary>
        /// Número do item
        /// </summary>
        [XmlAttribute(AttributeName = "nItem")]
        public int NItem { get; set; }

        /// <summary>
        /// Valor do IBS na Nota de Fornecimento correspondente à quantidade que foi objeto de roubo, perda, furto ou perecimento.
        /// </summary>
        [XmlIgnore]
        public double VIBS { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade vIBS para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("vIBS")]
        public string VIBSField
        {
            get => VIBS.ToString("F2", CultureInfo.InvariantCulture);
            set => VIBS = Converter.ToDouble(value);
        }

        /// <summary>
        /// Valor da CBS na Nota de Fornecimento correspondente à quantidade que foi objeto de roubo, perda, furto ou perecimento.
        /// </summary>
        [XmlIgnore]
        public double VCBS { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade vCBS para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("vCBS")]
        public string VCBSField
        {
            get => VCBS.ToString("F2", CultureInfo.InvariantCulture);
            set => VCBS = Converter.ToDouble(value);
        }

        /// <summary>
        /// 
        /// </summary>
        [XmlElement("gControleEstoque")]
        public GControleEstoquePerecimento GControleEstoque { get; set; }

    }

    public class GControleEstoquePerecimento
    {
        /// <summary>
        /// Informar a quantidade que foi objeto de roubo, perda, furto ou perecimento
        /// </summary>
        [XmlIgnore]
        public double QPerecimento { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade QPerecimento para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("qPerecimento")]
        public string QPerecimentoField
        {
            get => QPerecimento.ToString("F4", CultureInfo.InvariantCulture);
            set => QPerecimento = Converter.ToDouble(value);
        }

        /// <summary>
        /// Informar a unidade relativa ao campo qPerecimento
        /// </summary>
        [XmlElement("uPerecimento")]
        public string UPerecimento { get; set; }


        /// <summary>
        /// Valor do IBS na Nota de Fornecimento correspondente à quantidade que foi objeto de roubo, perda, furto ou perecimento.
        /// </summary>
        [XmlIgnore]
        public double VIBS { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade vIBS para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("vIBS")]
        public string VIBSField
        {
            get => VIBS.ToString("F2", CultureInfo.InvariantCulture);
            set => VIBS = Converter.ToDouble(value);
        }

        /// <summary>
        /// Valor da CBS na Nota de Fornecimento correspondente à quantidade que foi objeto de roubo, perda, furto ou perecimento.
        /// </summary>
        [XmlIgnore]
        public double VCBS { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade vCBS para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("vCBS")]
        public string VCBSField
        {
            get => VCBS.ToString("F2", CultureInfo.InvariantCulture);
            set => VCBS = Converter.ToDouble(value);
        }
    }

    /// <summary>
    /// Classe de detalhamento do Evento de Fornecimento não realizado com pagamento antecipado
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoFornecimentoNaoRealizadoComPagamentoAntecipado")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot(ElementName = "detEvento")]
    public class DetEventoFornecimentoNaoRealizadoComPagamentoAntecipado : EventoDetalhe
    {
        /// <summary>Versão do leiaute do evento.</summary>
        [XmlAttribute("versao", DataType = "token")]
        public override string Versao { get; set; } = "1.00";

        /// <summary>
        /// Descrição do evento
        /// </summary>
        [XmlElement("descEvento", Order = 0)]
        public override string DescEvento { get; set; } = "Fornecimento não realizado com pagamento antecipado";

        /// <summary>
        /// Código do órgão autor do evento. Informar o código da UF para este evento.
        /// </summary>
        [XmlIgnore]
        public UFBrasil COrgaoAutor { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade COrgaoAutor para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("cOrgaoAutor", Order = 1)]
        public string COrgaoAutorField
        {
            get => ((int)COrgaoAutor).ToString();
            set => COrgaoAutor = Converter.ToAny<UFBrasil>(value);
        }

        /// <summary>
        /// Tipo do autor
        /// </summary>
        [XmlElement("tpAutor", Order = 2)]
        public TipoAutor TpAutor { get; set; }

        /// <summary>
        /// Versão do aplicativo do autor do evento. 
        /// </summary>
        [XmlElement("verAplic", Order = 3)]
        public string VerAplic { get; set; }

        /// <summary>
        /// Informações por item da Nota de Fornecimento
        /// </summary>        
        [XmlElement("gItemNaoFornecido", Order = 4)]
        public List<GItemNaoFornecido> GItemNaoFornecido { get; set; } = new List<GItemNaoFornecido>();

        public override void WriteXml(XmlWriter writer)
        {
            base.WriteXml(writer);

            var xml = $@"<descEvento>{DescEvento}</descEvento>
                         <cOrgaoAutor>{COrgaoAutorField}</cOrgaoAutor>
                         <tpAutor>{(int)TpAutor}</tpAutor>
                         <verAplic>{VerAplic}</verAplic>";

            if (GItemNaoFornecido != null)
            {
                if (GItemNaoFornecido.Count > 0)
                {
                    for (int i = 0; i < GItemNaoFornecido.Count; i++)
                    {
                        xml += $@"<gItemNaoFornecido nItem={"\"" + GItemNaoFornecido[i].NItem.ToString() + "\""}>
                              <vIBS>{GItemNaoFornecido[i].VIBSField}</vIBS>
                              <vCBS>{GItemNaoFornecido[i].VCBSField}</vCBS>";

                        if (GItemNaoFornecido[i].GControleEstoque != null)
                        {
                            xml += $@"<gControleEstoque>
                                  <qNaoFornecida>{GItemNaoFornecido[i].GControleEstoque.QNaoFornecidaField}</qNaoFornecida>
                                  <uNaoFornecida>{GItemNaoFornecido[i].GControleEstoque.UNaoFornecida}</uNaoFornecida>
                                  </gControleEstoque>";
                        }

                        xml += $@"</gItemNaoFornecido>";
                    }
                }
            }

            writer.WriteRaw(xml);
        }

#if INTEROP

        /// <summary>
        /// Adicionar novo elemento a lista
        /// </summary>
        /// <param name="item">Elemento</param>
        public void AddGItemNaoFornecido(GItemNaoFornecido item)
        {
            if (GItemNaoFornecido == null)
            {
                GItemNaoFornecido = new List<GItemNaoFornecido>();
            }

            GItemNaoFornecido.Add(item);
        }

        /// <summary>
        /// Retorna o elemento da lista GItemNaoFornecido (Utilizado para linguagens diferentes do CSharp que não conseguem pegar o conteúdo da lista)
        /// </summary>
        /// <param name="index">Índice da lista a ser retornado (Começa com 0 (zero))</param>
        /// <returns>Conteúdo do index passado por parâmetro da GItemNaoFornecido</returns>
        public GItemNaoFornecido GetGItemNaoFornecido(int index)
        {
            if ((GItemNaoFornecido?.Count ?? 0) == 0)
            {
                return default;
            }

            return GItemNaoFornecido[index];
        }

        /// <summary>
        /// Retorna a quantidade de elementos existentes na lista GItemNaoFornecido
        /// </summary>
        public int GetGItemNaoFornecidoCount => (GItemNaoFornecido != null ? GItemNaoFornecido.Count : 0);

#endif
    }

    public class GItemNaoFornecido
    {
        /// <summary>
        /// Número do item
        /// </summary>
        [XmlAttribute(AttributeName = "nItem")]
        public int NItem { get; set; }

        /// <summary>
        /// Valor do IBS na Nota de Fornecimento correspondente à quantidade que foi objeto de roubo, perda, furto ou perecimento.
        /// </summary>
        [XmlIgnore]
        public double VIBS { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade vIBS para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("vIBS")]
        public string VIBSField
        {
            get => VIBS.ToString("F2", CultureInfo.InvariantCulture);
            set => VIBS = Converter.ToDouble(value);
        }

        /// <summary>
        /// Valor da CBS na Nota de Fornecimento correspondente à quantidade que foi objeto de roubo, perda, furto ou perecimento.
        /// </summary>
        [XmlIgnore]
        public double VCBS { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade vCBS para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("vCBS")]
        public string VCBSField
        {
            get => VCBS.ToString("F2", CultureInfo.InvariantCulture);
            set => VCBS = Converter.ToDouble(value);
        }

        /// <summary>
        /// Controle de estoque
        /// </summary>
        [XmlElement("gControleEstoque")]
        public GControleEstoqueFornecimento GControleEstoque { get; set; }
    }

    public class GControleEstoqueFornecimento
    {
        /// <summary>
        /// Informar a quantidade que não foi fornecida e teve o imposto antecipado
        /// </summary>
        [XmlIgnore]
        public double QNaoFornecida { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade QNaoFornecida para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("qNaoFornecida")]
        public string QNaoFornecidaField
        {
            get => QNaoFornecida.ToString("F4", CultureInfo.InvariantCulture);
            set => QNaoFornecida = Converter.ToDouble(value);
        }

        /// <summary>
        /// Informar a unidade relativa ao campo qNaoFornecida
        /// </summary>
        [XmlElement("uNaoFornecida")]
        public string UNaoFornecida { get; set; }
    }


    /// <summary>
    /// Classe de detalhamento do Evento de Solicitação de Apropriação de crédito presumido
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoSolicitacaoApropriacaoCreditoPresumido")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot(ElementName = "detEvento")]
    public class DetEventoSolicitacaoApropriacaoCreditoPresumido : EventoDetalhe
    {
        /// <summary>Versão do leiaute do evento.</summary>
        [XmlAttribute("versao", DataType = "token")]
        public override string Versao { get; set; } = "1.00";

        /// <summary>
        /// Descrição do evento
        /// </summary>
        [XmlElement("descEvento", Order = 0)]
        public override string DescEvento { get; set; } = "Solicitação de Apropriação de crédito presumido";

        /// <summary>
        /// Código do órgão autor do evento. Informar o código da UF para este evento.
        /// </summary>
        [XmlIgnore]
        public UFBrasil COrgaoAutor { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade COrgaoAutor para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("cOrgaoAutor", Order = 1)]
        public string COrgaoAutorField
        {
            get => ((int)COrgaoAutor).ToString();
            set => COrgaoAutor = Converter.ToAny<UFBrasil>(value);
        }

        /// <summary>
        /// Tipo do autor
        /// </summary>
        [XmlElement("tpAutor", Order = 2)]
        public TipoAutor TpAutor { get; set; }

        /// <summary>
        /// Versão do aplicativo do autor do evento. 
        /// </summary>
        [XmlElement("verAplic", Order = 3)]
        public string VerAplic { get; set; }

        /// <summary>
        /// Informações do crédito presumido
        /// </summary>        
        [XmlElement("gCredPresOper", Order = 4)]
        public List<GCredPresOperEvento> GCredPresOper { get; set; } = new List<GCredPresOperEvento>();

        public override void WriteXml(XmlWriter writer)
        {
            base.WriteXml(writer);

            var xml = $@"<descEvento>{DescEvento}</descEvento>
                         <cOrgaoAutor>{COrgaoAutorField}</cOrgaoAutor>
                         <tpAutor>{(int)TpAutor}</tpAutor>
                         <verAplic>{VerAplic}</verAplic>";

            if (GCredPresOper != null)
            {
                if (GCredPresOper.Count > 0)
                {
                    for (int i = 0; i < GCredPresOper.Count; i++)
                    {
                        xml += $@"<gCredPresOper nItem={"\"" + GCredPresOper[i].NItem.ToString() + "\""}>
                              <vBCCredPres>{GCredPresOper[i].VBCCredPresField}</vBCCredPres>
                              <cCredPres>{GCredPresOper[i].CCredPres}</cCredPres>";

                        if (GCredPresOper[i].GIBSCredPres != null)
                        {
                            xml += $@"<gIBSCredPres>
                                  <pCredPres>{GCredPresOper[i].GIBSCredPres.PCredPresField}</pCredPres>
                                  <vCredPres>{GCredPresOper[i].GIBSCredPres.VCredPresField}</vCredPres>
                                  </gIBSCredPres>";
                        }

                        if (GCredPresOper[i].GCBSCredPres != null)
                        {
                            xml += $@"<gCBSCredPres>
                                  <pCredPres>{GCredPresOper[i].GCBSCredPres.PCredPresField}</pCredPres>
                                  <vCredPres>{GCredPresOper[i].GCBSCredPres.VCredPresField}</vCredPres>
                                  </gCBSCredPres>";
                        }

                        xml += $@"</gCredPresOper>";
                    }
                }
            }

            writer.WriteRaw(xml);
        }

#if INTEROP

        /// <summary>
        /// Adicionar novo elemento a lista
        /// </summary>
        /// <param name="item">Elemento</param>
        public void AddGCredPresOper(GCredPresOperEvento item)
        {
            if (GCredPresOper == null)
            {
                GCredPresOper = new List<GCredPresOperEvento>();
            }

            GCredPresOper.Add(item);
        }

        /// <summary>
        /// Retorna o elemento da lista GCredPresOper (Utilizado para linguagens diferentes do CSharp que não conseguem pegar o conteúdo da lista)
        /// </summary>
        /// <param name="index">Índice da lista a ser retornado (Começa com 0 (zero))</param>
        /// <returns>Conteúdo do index passado por parâmetro da GCredPresOper</returns>
        public GCredPresOperEvento GetGCredPresOper(int index)
        {
            if ((GCredPresOper?.Count ?? 0) == 0)
            {
                return default;
            }

            return GCredPresOper[index];
        }

        /// <summary>
        /// Retorna a quantidade de elementos existentes na lista GCredPresOper
        /// </summary>
        public int GetGCredPresOperCount => (GCredPresOper != null ? GCredPresOper.Count : 0);

#endif
    }

    /// <summary>
    /// Informações de crédito presumido por item
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.GCredPresOperEvento")]
    [ComVisible(true)]
#endif
    [Serializable()]
    public class GCredPresOperEvento
    {
        /// <summary>
        /// Número do item
        /// </summary>
        [XmlAttribute(AttributeName = "nItem")]
        public int NItem { get; set; }

        /// <summary>
        /// Valor do base de cálculo do item
        /// </summary>
        [XmlIgnore]
        public double VBCCredPres { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade VBCCredPres para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("vBCCredPres")]
        public string VBCCredPresField
        {
            get => VBCCredPres.ToString("F2", CultureInfo.InvariantCulture);
            set => VBCCredPres = Converter.ToDouble(value);
        }

        /// <summary>
        /// Código de Classificação do Crédito presumido, conforme tabela cCredPres (Anexo IV)
        /// </summary>
        [XmlElement("cCredPres")]
        public string CCredPres { get; set; }

        /// <summary>
        /// Grupo de IBS
        /// </summary>
        [XmlElement("gIBSCredPres")]
        public GIBSCredPresEvento GIBSCredPres { get; set; }

        /// <summary>
        /// Grupo de CBS
        /// </summary>
        [XmlElement("gCBSCredPres")]
        public GCBSCredPresEvento GCBSCredPres { get; set; }
    }

    /// <summary>
    /// Grupo de informações do crédito presumido referente ao IBS
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.GIBSCredPresEvento")]
    [ComVisible(true)]
#endif
    [Serializable()]
    public class GIBSCredPresEvento
    {
        /// <summary>
        /// Percentual do Crédito Presumido
        /// </summary>
        [XmlIgnore]
        public double PCredPres { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade PCredPres para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("pCredPres")]
        public string PCredPresField
        {
            get => PCredPres.ToString("0.00##", CultureInfo.InvariantCulture);
            set => PCredPres = double.Parse(value, CultureInfo.InvariantCulture);
        }

        /// <summary>
        /// Valor do Crédito Presumido
        /// </summary>
        [XmlIgnore]
        public double VCredPres { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade VCredPres para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("vCredPres")]
        public string VCredPresField
        {
            get => VCredPres.ToString("F2", CultureInfo.InvariantCulture);
            set => VCredPres = Converter.ToDouble(value);
        }
    }

    /// <summary>
    /// Grupo de informações do crédito presumido referente à CBS
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.GCBSCredPresEvento")]
    [ComVisible(true)]
#endif
    [Serializable()]
    public class GCBSCredPresEvento
    {
        /// <summary>
        /// Percentual do Crédito Presumido
        /// </summary>
        [XmlIgnore]
        public double PCredPres { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade PCredPres para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("pCredPres")]
        public string PCredPresField
        {
            get => PCredPres.ToString("0.00##", CultureInfo.InvariantCulture);
            set => PCredPres = double.Parse(value, CultureInfo.InvariantCulture);
        }

        /// <summary>
        /// Valor do Crédito Presumido
        /// </summary>
        [XmlIgnore]
        public double VCredPres { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade VCredPres para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("vCredPres")]
        public string VCredPresField
        {
            get => VCredPres.ToString("F2", CultureInfo.InvariantCulture);
            set => VCredPres = Converter.ToDouble(value);
        }
    }

    /// <summary>
    /// Classe de detalhamento do Evento de Perecimento, perda, roubo ou furto durante o transporte contratado pelo adquirente
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoPerecimentoDuranteTransporteContratadoAdquirente")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot(ElementName = "detEvento")]
    public class DetEventoPerecimentoDuranteTransporteContratadoAdquirente : EventoDetalhe
    {
        /// <summary>Versão do leiaute do evento.</summary>
        [XmlAttribute("versao", DataType = "token")]
        public override string Versao { get; set; } = "1.00";

        /// <summary>
        /// Descrição do evento
        /// </summary>
        [XmlElement("descEvento", Order = 0)]
        public override string DescEvento { get; set; } = "Perecimento, perda, roubo ou furto durante o transporte contratado pelo adquirente";

        /// <summary>
        /// Código do órgão autor do evento. Informar o código da UF para este evento.
        /// </summary>
        [XmlIgnore]
        public UFBrasil COrgaoAutor { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade COrgaoAutor para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("cOrgaoAutor", Order = 1)]
        public string COrgaoAutorField
        {
            get => ((int)COrgaoAutor).ToString();
            set => COrgaoAutor = Converter.ToAny<UFBrasil>(value);
        }

        /// <summary>
        /// Tipo do autor
        /// </summary>
        [XmlElement("tpAutor", Order = 2)]
        public TipoAutor TpAutor { get; set; }

        /// <summary>
        /// Versão do aplicativo do autor do evento. 
        /// </summary>
        [XmlElement("verAplic", Order = 3)]
        public string VerAplic { get; set; }

        /// <summary>
        /// Informações por item da Nota de Fornecimento
        /// </summary>        
        [XmlElement("gPerecimento", Order = 4)]
        public List<GPerecimentoAdquirente> GPerecimento { get; set; } = new List<GPerecimentoAdquirente>();

        public override void WriteXml(XmlWriter writer)
        {
            base.WriteXml(writer);

            var xml = $@"<descEvento>{DescEvento}</descEvento>
                         <cOrgaoAutor>{COrgaoAutorField}</cOrgaoAutor>
                         <tpAutor>{(int)TpAutor}</tpAutor>
                         <verAplic>{VerAplic}</verAplic>";

            if (GPerecimento != null)
            {
                if (GPerecimento.Count > 0)
                {
                    for (int i = 0; i < GPerecimento.Count; i++)
                    {
                        xml += $@"<gPerecimento nItem={"\"" + GPerecimento[i].NItem.ToString() + "\""}>
                              <vIBS>{GPerecimento[i].VIBSField}</vIBS>
                              <vCBS>{GPerecimento[i].VCBSField}</vCBS>";

                        if (GPerecimento[i].GControleEstoque != null)
                        {
                            xml += $@"<gControleEstoque>
                                  <qPerecimento>{GPerecimento[i].GControleEstoque.QPerecimentoField}</qPerecimento>
                                  <uPerecimento>{GPerecimento[i].GControleEstoque.UPerecimento}</uPerecimento>
                                  </gControleEstoque>";
                        }

                        xml += $@"</gPerecimento>";
                    }
                }
            }

            writer.WriteRaw(xml);
        }

#if INTEROP

        /// <summary>
        /// Adicionar novo elemento a lista
        /// </summary>
        /// <param name="item">Elemento</param>
        public void AddGPerecimento(GPerecimentoAdquirente item)
        {
            if (GPerecimento == null)
            {
                GPerecimento = new List<GPerecimentoAdquirente>();
            }

            GPerecimento.Add(item);
        }

        /// <summary>
        /// Retorna o elemento da lista GPerecimento (Utilizado para linguagens diferentes do CSharp que não conseguem pegar o conteúdo da lista)
        /// </summary>
        /// <param name="index">Índice da lista a ser retornado (Começa com 0 (zero))</param>
        /// <returns>Conteúdo do index passado por parâmetro da GPerecimento</returns>
        public GPerecimentoAdquirente GetGPerecimento(int index)
        {
            if ((GPerecimento?.Count ?? 0) == 0)
            {
                return default;
            }

            return GPerecimento[index];
        }

        /// <summary>
        /// Retorna a quantidade de elementos existentes na lista GPerecimento
        /// </summary>
        public int GetGPerecimentoCount => (GPerecimento != null ? GPerecimento.Count : 0);

#endif
    }

    public class GPerecimentoAdquirente
    {
        /// <summary>
        /// Número do item
        /// </summary>
        [XmlAttribute(AttributeName = "nItem")]
        public int NItem { get; set; }

        /// <summary>
        /// Valor do IBS na Nota de Fornecimento correspondente à quantidade que foi objeto de roubo, perda, furto ou perecimento.
        /// </summary>
        [XmlIgnore]
        public double VIBS { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade vIBS para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("vIBS")]
        public string VIBSField
        {
            get => VIBS.ToString("F2", CultureInfo.InvariantCulture);
            set => VIBS = Converter.ToDouble(value);
        }

        /// <summary>
        /// Valor da CBS na Nota de Fornecimento correspondente à quantidade que foi objeto de roubo, perda, furto ou perecimento.
        /// </summary>
        [XmlIgnore]
        public double VCBS { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade vCBS para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("vCBS")]
        public string VCBSField
        {
            get => VCBS.ToString("F2", CultureInfo.InvariantCulture);
            set => VCBS = Converter.ToDouble(value);
        }

        /// <summary>
        /// 
        /// </summary>
        [XmlElement("gControleEstoque")]
        public GControleEstoquePerecimentoAdquirente GControleEstoque { get; set; }

    }

    public class GControleEstoquePerecimentoAdquirente
    {
        /// <summary>
        /// Informar a quantidade que foi objeto de roubo, perda, furto ou perecimento
        /// </summary>
        [XmlIgnore]
        public double QPerecimento { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade QPerecimento para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("qPerecimento")]
        public string QPerecimentoField
        {
            get => QPerecimento.ToString("F4", CultureInfo.InvariantCulture);
            set => QPerecimento = Converter.ToDouble(value);
        }

        /// <summary>
        /// Informar a unidade relativa ao campo qPerecimento
        /// </summary>
        [XmlElement("uPerecimento")]
        public string UPerecimento { get; set; }
    }

    /// <summary>
    /// Classe de detalhamento do Evento de Imobilização de Item
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoImobilizacaoItem")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot(ElementName = "detEvento")]
    public class DetEventoImobilizacaoItem : EventoDetalhe
    {
        /// <summary>Versão do leiaute do evento.</summary>
        [XmlAttribute("versao", DataType = "token")]
        public override string Versao { get; set; } = "1.00";

        /// <summary>
        /// Descrição do evento
        /// </summary>
        [XmlElement("descEvento", Order = 0)]
        public override string DescEvento { get; set; } = "Imobilização de Item";

        /// <summary>
        /// Código do órgão autor do evento. Informar o código da UF para este evento.
        /// </summary>
        [XmlIgnore]
        public UFBrasil COrgaoAutor { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade COrgaoAutor para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("cOrgaoAutor", Order = 1)]
        public string COrgaoAutorField
        {
            get => ((int)COrgaoAutor).ToString();
            set => COrgaoAutor = Converter.ToAny<UFBrasil>(value);
        }

        /// <summary>
        /// Tipo do autor
        /// </summary>
        [XmlElement("tpAutor", Order = 2)]
        public TipoAutor TpAutor { get; set; }

        /// <summary>
        /// Versão do aplicativo do autor do evento. 
        /// </summary>
        [XmlElement("verAplic", Order = 3)]
        public string VerAplic { get; set; }

        /// <summary>
        /// Informações por item da Nota de Fornecimento
        /// </summary>        
        [XmlElement("gImobilizacao", Order = 4)]
        public List<GImobilizacao> GImobilizacao { get; set; } = new List<GImobilizacao>();

        public override void WriteXml(XmlWriter writer)
        {
            base.WriteXml(writer);

            var xml = $@"<descEvento>{DescEvento}</descEvento>
                         <cOrgaoAutor>{COrgaoAutorField}</cOrgaoAutor>
                         <tpAutor>{(int)TpAutor}</tpAutor>
                         <verAplic>{VerAplic}</verAplic>";

            if (GImobilizacao != null)
            {
                if (GImobilizacao.Count > 0)
                {
                    for (int i = 0; i < GImobilizacao.Count; i++)
                    {
                        xml += $@"<gImobilizacao nItem={"\"" + GImobilizacao[i].NItem.ToString() + "\""}>
                              <vIBS>{GImobilizacao[i].VIBSField}</vIBS>
                              <vCBS>{GImobilizacao[i].VCBSField}</vCBS>";

                        if (GImobilizacao[i].GControleEstoque != null)
                        {
                            xml += $@"<gControleEstoque>
                                  <qImobilizado>{GImobilizacao[i].GControleEstoque.QImobilizadoField}</qImobilizado>
                                  <uImobilizado>{GImobilizacao[i].GControleEstoque.UImobilizado}</uImobilizado>
                                  </gControleEstoque>";
                        }

                        xml += $@"</gImobilizacao>";
                    }
                }
            }

            writer.WriteRaw(xml);
        }

#if INTEROP

        /// <summary>
        /// Adicionar novo elemento a lista
        /// </summary>
        /// <param name="item">Elemento</param>
        public void AddGImobilizacao(GImobilizacao item)
        {
            if (GImobilizacao == null)
            {
                GImobilizacao = new List<GImobilizacao>();
            }

            GImobilizacao.Add(item);
        }

        /// <summary>
        /// Retorna o elemento da lista GImobilizacao (Utilizado para linguagens diferentes do CSharp que não conseguem pegar o conteúdo da lista)
        /// </summary>
        /// <param name="index">Índice da lista a ser retornado (Começa com 0 (zero))</param>
        /// <returns>Conteúdo do index passado por parâmetro da GImobilizacao</returns>
        public GImobilizacao GetGImobilizacao(int index)
        {
            if ((GImobilizacao?.Count ?? 0) == 0)
            {
                return default;
            }

            return GImobilizacao[index];
        }

        /// <summary>
        /// Retorna a quantidade de elementos existentes na lista GImobilizacao
        /// </summary>
        public int GetGImobilizacaoCount => (GImobilizacao != null ? GImobilizacao.Count : 0);

#endif
    }

    public class GImobilizacao
    {
        /// <summary>
        /// Número do item
        /// </summary>
        [XmlAttribute(AttributeName = "nItem")]
        public int NItem { get; set; }

        /// <summary>
        /// Valor do IBS relativo à imobilização
        /// </summary>
        [XmlIgnore]
        public double VIBS { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade vIBS para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("vIBS")]
        public string VIBSField
        {
            get => VIBS.ToString("F2", CultureInfo.InvariantCulture);
            set => VIBS = Converter.ToDouble(value);
        }

        /// <summary>
        /// Valor da CBS relativo à imobilização
        /// </summary>
        [XmlIgnore]
        public double VCBS { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade vCBS para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("vCBS")]
        public string VCBSField
        {
            get => VCBS.ToString("F2", CultureInfo.InvariantCulture);
            set => VCBS = Converter.ToDouble(value);
        }

        /// <summary>
        /// Informações de itens integrados ao ativo imobilizado
        /// </summary>
        [XmlElement("gControleEstoque")]
        public GControleEstoqueImobilizacao GControleEstoque { get; set; }
    }

    public class GControleEstoqueImobilizacao
    {
        /// <summary>
        /// Informar a quantidade do item a ser imobilizado
        /// </summary>
        [XmlIgnore]
        public double QImobilizado { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade QImobilizado para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("qImobilizado")]
        public string QImobilizadoField
        {
            get => QImobilizado.ToString("F4", CultureInfo.InvariantCulture);
            set => QImobilizado = Converter.ToDouble(value);
        }

        /// <summary>
        /// Informar a unidade relativa ao campo qImobilizado
        /// </summary>
        [XmlElement("uImobilizado")]
        public string UImobilizado { get; set; }
    }

    /// <summary>
    /// Classe de detalhamento do Evento de Imobilização de Item
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoSolicitacaoApropriacaoCreditoCombustivel")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot(ElementName = "detEvento")]
    public class DetEventoSolicitacaoApropriacaoCreditoCombustivel : EventoDetalhe
    {
        /// <summary>Versão do leiaute do evento.</summary>
        [XmlAttribute("versao", DataType = "token")]
        public override string Versao { get; set; } = "1.00";

        /// <summary>
        /// Descrição do evento
        /// </summary>
        [XmlElement("descEvento", Order = 0)]
        public override string DescEvento { get; set; } = "Solicitação de Apropriação de Crédito de Combustível";

        /// <summary>
        /// Código do órgão autor do evento. Informar o código da UF para este evento.
        /// </summary>
        [XmlIgnore]
        public UFBrasil COrgaoAutor { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade COrgaoAutor para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("cOrgaoAutor", Order = 1)]
        public string COrgaoAutorField
        {
            get => ((int)COrgaoAutor).ToString();
            set => COrgaoAutor = Converter.ToAny<UFBrasil>(value);
        }

        /// <summary>
        /// Tipo do autor
        /// </summary>
        [XmlElement("tpAutor", Order = 2)]
        public TipoAutor TpAutor { get; set; }

        /// <summary>
        /// Versão do aplicativo do autor do evento. 
        /// </summary>
        [XmlElement("verAplic", Order = 3)]
        public string VerAplic { get; set; }

        /// <summary>
        /// Informações de consumo de combustíveis
        /// </summary>        
        [XmlElement("gConsumoComb", Order = 4)]
        public List<GConsumoComb> GConsumoComb { get; set; } = new List<GConsumoComb>();

        public override void WriteXml(XmlWriter writer)
        {
            base.WriteXml(writer);

            var xml = $@"<descEvento>{DescEvento}</descEvento>
                         <cOrgaoAutor>{COrgaoAutorField}</cOrgaoAutor>
                         <tpAutor>{(int)TpAutor}</tpAutor>
                         <verAplic>{VerAplic}</verAplic>";

            if (GConsumoComb != null)
            {
                if (GConsumoComb.Count > 0)
                {
                    for (int i = 0; i < GConsumoComb.Count; i++)
                    {
                        xml += $@"<gConsumoComb nItem={"\"" + GConsumoComb[i].NItem.ToString() + "\""}>
                              <vIBS>{GConsumoComb[i].VIBSField}</vIBS>
                              <vCBS>{GConsumoComb[i].VCBSField}</vCBS>";

                        if (GConsumoComb[i].GControleEstoque != null)
                        {
                            xml += $@"<gControleEstoque>
                                  <qComb>{GConsumoComb[i].GControleEstoque.QCombField}</qComb>
                                  <uComb>{GConsumoComb[i].GControleEstoque.UComb}</uComb>
                                  </gControleEstoque>";
                        }

                        xml += $@"</gConsumoComb>";
                    }
                }
            }

            writer.WriteRaw(xml);
        }

#if INTEROP

        /// <summary>
        /// Adicionar novo elemento a lista
        /// </summary>
        /// <param name="item">Elemento</param>
        public void AddGConsumoComb(GConsumoComb item)
        {
            if (GConsumoComb == null)
            {
                GConsumoComb = new List<GConsumoComb>();
            }

            GConsumoComb.Add(item);
        }

        /// <summary>
        /// Retorna o elemento da lista GConsumoComb (Utilizado para linguagens diferentes do CSharp que não conseguem pegar o conteúdo da lista)
        /// </summary>
        /// <param name="index">Índice da lista a ser retornado (Começa com 0 (zero))</param>
        /// <returns>Conteúdo do index passado por parâmetro da GConsumoComb</returns>
        public GConsumoComb GetGConsumoComb(int index)
        {
            if ((GConsumoComb?.Count ?? 0) == 0)
            {
                return default;
            }

            return GConsumoComb[index];
        }

        /// <summary>
        /// Retorna a quantidade de elementos existentes na lista GConsumoComb
        /// </summary>
        public int GetGConsumoCombCount => (GConsumoComb != null ? GConsumoComb.Count : 0);

#endif
    }

    public class GConsumoComb
    {
        /// <summary>
        /// Número do item
        /// </summary>
        [XmlAttribute(AttributeName = "nItem")]
        public int NItem { get; set; }

        /// <summary>
        /// Valor do IBS relativo ao consumo de combustível na nota de aquisição
        /// </summary>
        [XmlIgnore]
        public double VIBS { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade vIBS para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("vIBS")]
        public string VIBSField
        {
            get => VIBS.ToString("F2", CultureInfo.InvariantCulture);
            set => VIBS = Converter.ToDouble(value);
        }

        /// <summary>
        /// Valor da CBS relativo ao consumo de combustível na nota de aquisição
        /// </summary>
        [XmlIgnore]
        public double VCBS { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade vCBS para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("vCBS")]
        public string VCBSField
        {
            get => VCBS.ToString("F2", CultureInfo.InvariantCulture);
            set => VCBS = Converter.ToDouble(value);
        }

        /// <summary>
        /// Informações de consumo de combustíveis
        /// </summary>
        [XmlElement("gControleEstoque")]
        public GControleEstoqueConsumoComb GControleEstoque { get; set; }
    }

    public class GControleEstoqueConsumoComb
    {
        /// <summary>
        /// Informar a quantidade de consumo do item
        /// </summary>
        [XmlIgnore]
        public double QComb { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade QComb para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("qComb")]
        public string QCombField
        {
            get => QComb.ToString("F4", CultureInfo.InvariantCulture);
            set => QComb = Converter.ToDouble(value);
        }

        /// <summary>
        /// Informar a unidade relativa ao campo qComb
        /// </summary>
        [XmlElement("uComb")]
        public string UComb { get; set; }
    }

    /// <summary>
    /// Classe de detalhamento do Evento de Solicitação de Apropriação de Crédito para bens e serviços que dependem de atividade do adquirente
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoSolicitacaoApropriacaoCreditoBensServicosAdquirente")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot(ElementName = "detEvento")]
    public class DetEventoSolicitacaoApropriacaoCreditoBensServicosAdquirente : EventoDetalhe
    {
        /// <summary>Versão do leiaute do evento.</summary>
        [XmlAttribute("versao", DataType = "token")]
        public override string Versao { get; set; } = "1.00";

        /// <summary>
        /// Descrição do evento
        /// </summary>
        [XmlElement("descEvento", Order = 0)]
        public override string DescEvento { get; set; } = "Solicitação de Apropriação de Crédito para bens e serviços que dependem de atividade do adquirente";

        /// <summary>
        /// Código do órgão autor do evento. Informar o código da UF para este evento.
        /// </summary>
        [XmlIgnore]
        public UFBrasil COrgaoAutor { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade COrgaoAutor para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("cOrgaoAutor", Order = 1)]
        public string COrgaoAutorField
        {
            get => ((int)COrgaoAutor).ToString();
            set => COrgaoAutor = Converter.ToAny<UFBrasil>(value);
        }

        /// <summary>
        /// Tipo do autor
        /// </summary>
        [XmlElement("tpAutor", Order = 2)]
        public TipoAutor TpAutor { get; set; }

        /// <summary>
        /// Versão do aplicativo do autor do evento. 
        /// </summary>
        [XmlElement("verAplic", Order = 3)]
        public string VerAplic { get; set; }

        /// <summary>
        /// Informações de crédito
        /// </summary>        
        [XmlElement("gCredito", Order = 4)]
        public List<GCredito> GCredito { get; set; } = new List<GCredito>();

        public override void WriteXml(XmlWriter writer)
        {
            base.WriteXml(writer);

            var xml = $@"<descEvento>{DescEvento}</descEvento>
                         <cOrgaoAutor>{COrgaoAutorField}</cOrgaoAutor>
                         <tpAutor>{(int)TpAutor}</tpAutor>
                         <verAplic>{VerAplic}</verAplic>";

            if (GCredito != null)
            {
                if (GCredito.Count > 0)
                {
                    for (int i = 0; i < GCredito.Count; i++)
                    {
                        xml += $@"<gCredito nItem={"\"" + GCredito[i].NItem.ToString() + "\""}>
                              <vCredIBS>{GCredito[i].VCredIBSField}</vCredIBS>
                              <vCredCBS>{GCredito[i].VCredCBSField}</vCredCBS>";

                        xml += $@"</gCredito>";
                    }
                }
            }

            writer.WriteRaw(xml);
        }

#if INTEROP

        /// <summary>
        /// Adicionar novo elemento a lista
        /// </summary>
        /// <param name="item">Elemento</param>
        public void AddGCredito(GCredito item)
        {
            if (GCredito == null)
            {
                GCredito = new List<GCredito>();
            }

            GCredito.Add(item);
        }

        /// <summary>
        /// Retorna o elemento da lista GCredito (Utilizado para linguagens diferentes do CSharp que não conseguem pegar o conteúdo da lista)
        /// </summary>
        /// <param name="index">Índice da lista a ser retornado (Começa com 0 (zero))</param>
        /// <returns>Conteúdo do index passado por parâmetro da GCredito</returns>
        public GCredito GetGCredito(int index)
        {
            if ((GCredito?.Count ?? 0) == 0)
            {
                return default;
            }

            return GCredito[index];
        }

        /// <summary>
        /// Retorna a quantidade de elementos existentes na lista GCredito
        /// </summary>
        public int GetGCreditoCount => (GCredito != null ? GCredito.Count : 0);

#endif
    }

    public class GCredito
    {
        /// <summary>
        /// Número do item
        /// </summary>
        [XmlAttribute(AttributeName = "nItem")]
        public int NItem { get; set; }

        /// <summary>
        /// Valor da solicitação de crédito a ser apropriado de IBS
        /// </summary>
        [XmlIgnore]
        public double VCredIBS { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade VCredIBS para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("vCredIBS")]
        public string VCredIBSField
        {
            get => VCredIBS.ToString("F2", CultureInfo.InvariantCulture);
            set => VCredIBS = Converter.ToDouble(value);
        }

        /// <summary>
        /// Valor da solicitação de crédito a ser apropriado de CBS
        /// </summary>
        [XmlIgnore]
        public double VCredCBS { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade VCredCBS para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("vCredCBS")]
        public string VCredCBSField
        {
            get => VCredCBS.ToString("F2", CultureInfo.InvariantCulture);
            set => VCredCBS = Converter.ToDouble(value);
        }
    }

    /// <summary>Detalhamento do evento 412140 de tributação do Simples Nacional.</summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoTributacaoSN")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot("detEvento", Namespace = "http://www.portalfiscal.inf.br/nfe")]
    public class DetEventoTributacaoSN : EventoDetalhe
    {
        private const string NamespaceEvento = "http://www.portalfiscal.inf.br/nfe";
        private static readonly XmlSerializer SerializadorItem = new XmlSerializer(typeof(GTribItemSN),
            new XmlRootAttribute("gTribItemSN") { Namespace = NamespaceEvento });
        private static readonly XmlSerializer SerializadorTotal = new XmlSerializer(typeof(GTotalSN),
            new XmlRootAttribute("gTotalSN") { Namespace = NamespaceEvento });

        /// <summary>Descrição do evento.</summary>
        public override string DescEvento { get; set; } = "Tributação do Simples Nacional";

        /// <summary>Versão do schema do evento.</summary>
        public override string Versao { get; set; } = "1.00";

        /// <summary>Código da UF do órgão autor do evento.</summary>
        [XmlIgnore]
        public UFBrasil COrgaoAutor { get; set; }

        /// <summary>Propriedade auxiliar para serialização/desserialização de COrgaoAutor.</summary>
        [XmlElement("cOrgaoAutor")]
        public int COrgaoAutorField
        {
            get => (int)COrgaoAutor;
            set => COrgaoAutor = (UFBrasil)value;
        }

        /// <summary>Autor do evento, que deve ser o Fisco (5).</summary>
        [XmlElement("tpAutor")]
        public TipoAutor TpAutor { get; set; } = TipoAutor.Fisco;

        /// <summary>Versão do aplicativo que recebeu o evento.</summary>
        [XmlElement("verAplic")]
        public string VerAplic { get; set; }

        /// <summary>Detalhamento dos tributos por item, de 1 a 990 ocorrências.</summary>
        [XmlElement("gTribItemSN")]
        public List<GTribItemSN> GTribItemSN { get; set; }

        /// <summary>Totais da NF-e/NFC-e referentes ao Simples Nacional.</summary>
        [XmlElement("gTotalSN")]
        public GTotalSN GTotalSN { get; set; }

        internal override void ProcessReader()
        {
            if (XmlReader == null)
            {
                return;
            }

            var documento = new XmlDocument();
            using (var reader = XmlReader.ReadSubtree())
            {
                documento.Load(reader);
            }
            XmlReader.Read();

            var detalhe = documento.DocumentElement;
            Versao = detalhe.GetAttribute("versao");
            DescEvento = detalhe["descEvento", NamespaceEvento]?.InnerText;
            COrgaoAutorField = Convert.ToInt32(detalhe["cOrgaoAutor", NamespaceEvento]?.InnerText, CultureInfo.InvariantCulture);
            TpAutor = (TipoAutor)Convert.ToInt32(detalhe["tpAutor", NamespaceEvento]?.InnerText, CultureInfo.InvariantCulture);
            VerAplic = detalhe["verAplic", NamespaceEvento]?.InnerText;
            GTribItemSN = new List<GTribItemSN>();
            foreach (XmlNode node in detalhe.ChildNodes)
            {
                if (node.NamespaceURI != NamespaceEvento)
                {
                    continue;
                }
                using (var reader = new XmlNodeReader(node))
                {
                    if (node.LocalName == "gTribItemSN")
                    {
                        GTribItemSN.Add((GTribItemSN)SerializadorItem.Deserialize(reader));
                    }
                    else if (node.LocalName == "gTotalSN")
                    {
                        GTotalSN = (GTotalSN)SerializadorTotal.Deserialize(reader);
                    }
                }
            }
        }

        /// <summary>Escreve o detalhamento no nome, namespace e ordem definidos pelo schema.</summary>
        public override void WriteXml(XmlWriter writer)
        {
            base.WriteXml(writer);
            writer.WriteElementString("descEvento", NamespaceEvento, DescEvento);
            writer.WriteElementString("cOrgaoAutor", NamespaceEvento, COrgaoAutorField.ToString(CultureInfo.InvariantCulture));
            writer.WriteElementString("tpAutor", NamespaceEvento, ((int)TpAutor).ToString(CultureInfo.InvariantCulture));
            writer.WriteElementString("verAplic", NamespaceEvento, VerAplic);
            var namespaces = new XmlSerializerNamespaces();
            namespaces.Add(string.Empty, NamespaceEvento);
            if (GTribItemSN != null)
            {
                foreach (var item in GTribItemSN)
                {
                    SerializadorItem.Serialize(writer, item, namespaces);
                }
            }
            if (GTotalSN != null)
            {
                SerializadorTotal.Serialize(writer, GTotalSN, namespaces);
            }
        }

#if INTEROP
        /// <summary>Adiciona a tributação de um item.</summary>
        public void AddGTribItemSN(GTribItemSN item)
        {
            if (GTribItemSN == null)
            {
                GTribItemSN = new List<GTribItemSN>();
            }
            GTribItemSN.Add(item);
        }

        /// <summary>Retorna a tributação do item pelo índice, começando em zero.</summary>
        public GTribItemSN GetGTribItemSN(int index) => GTribItemSN == null || GTribItemSN.Count == 0 ? null : GTribItemSN[index];

        /// <summary>Quantidade de itens com tributação do Simples Nacional.</summary>
        public int GetGTribItemSNCount => GTribItemSN?.Count ?? 0;
#endif
    }

    /// <summary>Tributação do Simples Nacional por item.</summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.GTribItemSN")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlType(Namespace = "http://www.portalfiscal.inf.br/nfe")]
    public class GTribItemSN
    {
        /// <summary>Número do item.</summary>
        [XmlAttribute("nItem")]
        public int NItem { get; set; }

        /// <summary>Valor de vRBSNItem.</summary>
        [XmlIgnore]
        public double VRBSNItem { get; set; }

        /// <summary>Propriedade auxiliar para serialização de VRBSNItem.</summary>
        [XmlElement("vRBSNitem", Order = 0)]
        public string VRBSNItemField
        {
            get => VRBSNItem.ToString("F2", CultureInfo.InvariantCulture);
            set => VRBSNItem = Converter.ToDouble(value);
        }

        /// <summary>Tipo de receita bruta do Simples Nacional.</summary>
        [XmlElement("tpRBSN", Order = 1)]
        public TipoReceitaBrutaSimplesNacional TpRBSN { get; set; }
        /// <summary>Alíquota de pIBSSN.</summary>
        [XmlIgnore]
#if INTEROP
        public double PIBSSN { get; set; } = -1;
#else
        public double? PIBSSN { get; set; }
#endif

        /// <summary>Propriedade auxiliar para serialização de PIBSSN.</summary>
        [XmlElement("pIBSSN", Order = 2)]
        public string PIBSSNField
        {
            get => ((double?)PIBSSN)?.ToString("0.00##", CultureInfo.InvariantCulture);
            set => PIBSSN = Converter.ToDouble(value);
        }

        /// <summary>Indica se PIBSSN foi informado.</summary>
#if INTEROP
        public bool ShouldSerializePIBSSNField() => PIBSSN >= 0;
#else
        public bool ShouldSerializePIBSSNField() => PIBSSN.HasValue;
#endif

        /// <summary>Valor de vIBSSN.</summary>
        [XmlIgnore]
#if INTEROP
        public double VIBSSN { get; set; } = -1;
#else
        public double? VIBSSN { get; set; }
#endif

        /// <summary>Propriedade auxiliar para serialização de VIBSSN.</summary>
        [XmlElement("vIBSSN", Order = 3)]
        public string VIBSSNField
        {
            get => ((double?)VIBSSN)?.ToString("F2", CultureInfo.InvariantCulture);
            set => VIBSSN = Converter.ToDouble(value);
        }

        /// <summary>Indica se VIBSSN foi informado.</summary>
#if INTEROP
        public bool ShouldSerializeVIBSSNField() => VIBSSN >= 0;
#else
        public bool ShouldSerializeVIBSSNField() => VIBSSN.HasValue;
#endif

        /// <summary>Alíquota de pCBSSN.</summary>
        [XmlIgnore]
#if INTEROP
        public double PCBSSN { get; set; } = -1;
#else
        public double? PCBSSN { get; set; }
#endif

        /// <summary>Propriedade auxiliar para serialização de PCBSSN.</summary>
        [XmlElement("pCBSSN", Order = 4)]
        public string PCBSSNField
        {
            get => ((double?)PCBSSN)?.ToString("0.00##", CultureInfo.InvariantCulture);
            set => PCBSSN = Converter.ToDouble(value);
        }

        /// <summary>Indica se PCBSSN foi informado.</summary>
#if INTEROP
        public bool ShouldSerializePCBSSNField() => PCBSSN >= 0;
#else
        public bool ShouldSerializePCBSSNField() => PCBSSN.HasValue;
#endif

        /// <summary>Valor de vCBSSN.</summary>
        [XmlIgnore]
#if INTEROP
        public double VCBSSN { get; set; } = -1;
#else
        public double? VCBSSN { get; set; }
#endif

        /// <summary>Propriedade auxiliar para serialização de VCBSSN.</summary>
        [XmlElement("vCBSSN", Order = 5)]
        public string VCBSSNField
        {
            get => ((double?)VCBSSN)?.ToString("F2", CultureInfo.InvariantCulture);
            set => VCBSSN = Converter.ToDouble(value);
        }

        /// <summary>Indica se VCBSSN foi informado.</summary>
#if INTEROP
        public bool ShouldSerializeVCBSSNField() => VCBSSN >= 0;
#else
        public bool ShouldSerializeVCBSSNField() => VCBSSN.HasValue;
#endif

        /// <summary>Valor de vIBSPendSusp.</summary>
        [XmlIgnore]
#if INTEROP
        public double VIBSPendSusp { get; set; } = -1;
#else
        public double? VIBSPendSusp { get; set; }
#endif

        /// <summary>Propriedade auxiliar para serialização de VIBSPendSusp.</summary>
        [XmlElement("vIBSPendSusp", Order = 6)]
        public string VIBSPendSuspField
        {
            get => ((double?)VIBSPendSusp)?.ToString("F2", CultureInfo.InvariantCulture);
            set => VIBSPendSusp = Converter.ToDouble(value);
        }

        /// <summary>Indica se VIBSPendSusp foi informado.</summary>
#if INTEROP
        public bool ShouldSerializeVIBSPendSuspField() => VIBSPendSusp >= 0;
#else
        public bool ShouldSerializeVIBSPendSuspField() => VIBSPendSusp.HasValue;
#endif

        /// <summary>Valor de vCBSPendSusp.</summary>
        [XmlIgnore]
#if INTEROP
        public double VCBSPendSusp { get; set; } = -1;
#else
        public double? VCBSPendSusp { get; set; }
#endif

        /// <summary>Propriedade auxiliar para serialização de VCBSPendSusp.</summary>
        [XmlElement("vCBSPendSusp", Order = 7)]
        public string VCBSPendSuspField
        {
            get => ((double?)VCBSPendSusp)?.ToString("F2", CultureInfo.InvariantCulture);
            set => VCBSPendSusp = Converter.ToDouble(value);
        }

        /// <summary>Indica se VCBSPendSusp foi informado.</summary>
#if INTEROP
        public bool ShouldSerializeVCBSPendSuspField() => VCBSPendSusp >= 0;
#else
        public bool ShouldSerializeVCBSPendSuspField() => VCBSPendSusp.HasValue;
#endif


    }

    /// <summary>Totais da tributação do Simples Nacional.</summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.GTotalSN")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlType(Namespace = "http://www.portalfiscal.inf.br/nfe")]
    public class GTotalSN
    {
        /// <summary>Valor de vRBSNTot.</summary>
        [XmlIgnore]
        public double VRBSNTot { get; set; }

        /// <summary>Propriedade auxiliar para serialização de VRBSNTot.</summary>
        [XmlElement("vRBSNtot", Order = 0)]
        public string VRBSNTotField
        {
            get => VRBSNTot.ToString("F2", CultureInfo.InvariantCulture);
            set => VRBSNTot = Converter.ToDouble(value);
        }

        /// <summary>Valor de vIBSSNTot.</summary>
        [XmlIgnore]
#if INTEROP
        public double VIBSSNTot { get; set; } = -1;
#else
        public double? VIBSSNTot { get; set; }
#endif

        /// <summary>Propriedade auxiliar para serialização de VIBSSNTot.</summary>
        [XmlElement("vIBSSNtot", Order = 1)]
        public string VIBSSNTotField
        {
            get => ((double?)VIBSSNTot)?.ToString("F2", CultureInfo.InvariantCulture);
            set => VIBSSNTot = Converter.ToDouble(value);
        }

        /// <summary>Indica se VIBSSNTot foi informado.</summary>
#if INTEROP
        public bool ShouldSerializeVIBSSNTotField() => VIBSSNTot >= 0;
#else
        public bool ShouldSerializeVIBSSNTotField() => VIBSSNTot.HasValue;
#endif

        /// <summary>Valor de vIBSSNtotPendSusp.</summary>
        [XmlIgnore]
#if INTEROP
        public double VIBSSNTotPendSusp { get; set; } = -1;
#else
        public double? VIBSSNTotPendSusp { get; set; }
#endif

        /// <summary>Propriedade auxiliar para serialização de VIBSSNTotPendSusp.</summary>
        [XmlElement("vIBSSNtotPendSusp", Order = 2)]
        public string VIBSSNTotPendSuspField
        {
            get => ((double?)VIBSSNTotPendSusp)?.ToString("F2", CultureInfo.InvariantCulture);
            set => VIBSSNTotPendSusp = Converter.ToDouble(value);
        }

        /// <summary>Indica se VIBSSNTotPendSusp foi informado.</summary>
#if INTEROP
        public bool ShouldSerializeVIBSSNTotPendSuspField() => VIBSSNTotPendSusp >= 0;
#else
        public bool ShouldSerializeVIBSSNTotPendSuspField() => VIBSSNTotPendSusp.HasValue;
#endif

        /// <summary>Valor de vCBSSNTot.</summary>
        [XmlIgnore]
#if INTEROP
        public double VCBSSNTot { get; set; } = -1;
#else
        public double? VCBSSNTot { get; set; }
#endif

        /// <summary>Propriedade auxiliar para serialização de VCBSSNTot.</summary>
        [XmlElement("vCBSSNtot", Order = 3)]
        public string VCBSSNTotField
        {
            get => ((double?)VCBSSNTot)?.ToString("F2", CultureInfo.InvariantCulture);
            set => VCBSSNTot = Converter.ToDouble(value);
        }

        /// <summary>Indica se VCBSSNTot foi informado.</summary>
#if INTEROP
        public bool ShouldSerializeVCBSSNTotField() => VCBSSNTot >= 0;
#else
        public bool ShouldSerializeVCBSSNTotField() => VCBSSNTot.HasValue;
#endif

        /// <summary>Valor de vCBSSNtotPendSusp.</summary>
        [XmlIgnore]
#if INTEROP
        public double VCBSSNTotPendSusp { get; set; } = -1;
#else
        public double? VCBSSNTotPendSusp { get; set; }
#endif

        /// <summary>Propriedade auxiliar para serialização de VCBSSNTotPendSusp.</summary>
        [XmlElement("vCBSSNtotPendSusp", Order = 4)]
        public string VCBSSNTotPendSuspField
        {
            get => ((double?)VCBSSNTotPendSusp)?.ToString("F2", CultureInfo.InvariantCulture);
            set => VCBSSNTotPendSusp = Converter.ToDouble(value);
        }

        /// <summary>Indica se VCBSSNTotPendSusp foi informado.</summary>
#if INTEROP
        public bool ShouldSerializeVCBSSNTotPendSuspField() => VCBSSNTotPendSusp >= 0;
#else
        public bool ShouldSerializeVCBSSNTotPendSuspField() => VCBSSNTotPendSusp.HasValue;
#endif


    }

/// <summary>Cabeçalho comum aos novos detalhamentos da reforma tributária.</summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoReformaTributariaNFe")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot(ElementName = "detEvento")]
    public abstract class DetEventoReformaTributariaNFe : EventoDetalhe
    {
        /// <summary>Namespace fiscal dos eventos da NF-e.</summary>
        protected const string NamespaceEvento = "http://www.portalfiscal.inf.br/nfe";

        /// <summary>Versão do leiaute do evento.</summary>
        [XmlAttribute("versao", DataType = "token")]
        public override string Versao { get; set; } = "1.00";

        /// <summary>Código da UF do autor do evento.</summary>
        [XmlIgnore]
        public UFBrasil COrgaoAutor { get; set; }

        /// <summary>Representação XML do código da UF do autor.</summary>
        [XmlElement("cOrgaoAutor", Order = 1)]
        public string COrgaoAutorField
        {
            get => ((int)COrgaoAutor).ToString(CultureInfo.InvariantCulture);
            set => COrgaoAutor = Converter.ToAny<UFBrasil>(value);
        }

        /// <summary>Tipo do autor do evento.</summary>
        [XmlElement("tpAutor", Order = 2)]
        public TipoAutor TpAutor { get; set; }

        /// <summary>Versão do aplicativo do autor do evento.</summary>
        [XmlElement("verAplic", Order = 3)]
        public string VerAplic { get; set; }

        internal override void ProcessReader()
        {
            if (XmlReader == null)
            {
                return;
            }

            var documento = new XmlDocument { XmlResolver = null };
            var detalhe = (XmlElement)documento.ReadNode(XmlReader);
            if (detalhe.HasAttribute("versao"))
            {
                Versao = detalhe.GetAttribute("versao");
            }

            DescEvento = detalhe["descEvento", NamespaceEvento]?.InnerText ?? DescEvento;
            var orgao = detalhe["cOrgaoAutor", NamespaceEvento];
            if (orgao != null)
            {
                COrgaoAutorField = orgao.InnerText;
            }

            var tipoAutor = detalhe["tpAutor", NamespaceEvento];
            if (tipoAutor != null)
            {
                TpAutor = Converter.ToAny<TipoAutor>(tipoAutor.InnerText);
            }

            VerAplic = detalhe["verAplic", NamespaceEvento]?.InnerText;
            LerDetalhe(detalhe);
        }

        /// <summary>Lê os elementos específicos do evento.</summary>
        protected abstract void LerDetalhe(XmlElement detalhe);

        /// <summary>Escreve os elementos comuns do evento.</summary>
        public override void WriteXml(XmlWriter writer)
        {
            base.WriteXml(writer);
            writer.WriteElementString("descEvento", NamespaceEvento, DescEvento);
            writer.WriteElementString("cOrgaoAutor", NamespaceEvento, COrgaoAutorField);
            writer.WriteElementString("tpAutor", NamespaceEvento, ((int)TpAutor).ToString(CultureInfo.InvariantCulture));
            writer.WriteElementString("verAplic", NamespaceEvento, VerAplic);
        }
    }

    /// <summary>Evento 211122 de apropriação de crédito de CBS por devolução de vendas anteriores a janeiro de 2027.</summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoSolicitacaoApropriacaoCreditoCBSDevolucao")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot(ElementName = "detEvento")]
    public class DetEventoSolicitacaoApropriacaoCreditoCBSDevolucao : DetEventoReformaTributariaNFe
    {
        /// <summary>Descrição do evento.</summary>
        [XmlElement("descEvento", Order = 0)]
        public override string DescEvento { get; set; } = "Solicitação de Apropriação de Crédito de CBS relativo a bens recebidos em devolução de vendas anteriores a janeiro/2027";

        /// <summary>Crédito de CBS solicitado por item.</summary>
        [XmlElement("gCreditoCBS", Order = 4)]
        public List<GCreditoCBS> GCreditoCBS { get; set; } = new List<GCreditoCBS>();

        /// <summary>Lê o crédito de CBS dos itens deste evento.</summary>
        protected override void LerDetalhe(XmlElement detalhe)
        {
            GCreditoCBS = new List<GCreditoCBS>();
            foreach (XmlNode filho in detalhe.ChildNodes)
            {
                if (filho is XmlElement grupo && grupo.LocalName == "gCreditoCBS" && grupo.NamespaceURI == NamespaceEvento)
                {
                    GCreditoCBS.Add(new GCreditoCBS
                    {
                        NItem = XmlConvert.ToInt32(grupo.GetAttribute("nItem")),
                        VCredCBSField = grupo["vCredCBS", NamespaceEvento]?.InnerText
                    });
                }
            }
        }

        /// <summary>Escreve o crédito de CBS solicitado por item.</summary>
        public override void WriteXml(XmlWriter writer)
        {
            base.WriteXml(writer);
            if (GCreditoCBS == null)
            {
                return;
            }

            foreach (var item in GCreditoCBS)
            {
                writer.WriteStartElement("gCreditoCBS", NamespaceEvento);
                writer.WriteAttributeString("nItem", XmlConvert.ToString(item.NItem));
                writer.WriteElementString("vCredCBS", NamespaceEvento, item.VCredCBSField);
                writer.WriteEndElement();
            }
        }

#if INTEROP
        /// <summary>Adiciona um item de crédito de CBS.</summary>
        public void AddGCreditoCBS(GCreditoCBS item)
        {
            if (GCreditoCBS == null)
            {
                GCreditoCBS = new List<GCreditoCBS>();
            }

            GCreditoCBS.Add(item);
        }

        /// <summary>Retorna o item pelo índice, começando em zero.</summary>
        public GCreditoCBS GetGCreditoCBS(int index) => GCreditoCBS?.Count > 0 ? GCreditoCBS[index] : null;

        /// <summary>Quantidade de itens de crédito de CBS.</summary>
        public int GetGCreditoCBSCount => GCreditoCBS?.Count ?? 0;
#endif
    }

    /// <summary>Crédito de CBS de um item no evento de apropriação por devolução.</summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.GCreditoCBS")]
    [ComVisible(true)]
#endif
    [Serializable]
    public class GCreditoCBS
    {
        /// <summary>Número do item referenciado.</summary>
        [XmlAttribute("nItem")]
        public int NItem { get; set; }

        /// <summary>Valor do crédito de CBS solicitado.</summary>
        [XmlIgnore]
        public double VCredCBS { get; set; }

        /// <summary>Representação XML do crédito de CBS com duas casas decimais.</summary>
        [XmlElement("vCredCBS")]
        public string VCredCBSField
        {
            get => VCredCBS.ToString("F2", CultureInfo.InvariantCulture);
            set => VCredCBS = Converter.ToDouble(value);
        }
    }

    /// <summary>Evento 211134 de aceite de crédito na apuração por emissão de nota de débito.</summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoAceiteCreditoApuracaoEmissaoNotaDebito")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot(ElementName = "detEvento")]
    public class DetEventoAceiteCreditoApuracaoEmissaoNotaDebito : DetEventoReformaTributariaNFe
    {
        /// <summary>Descrição do evento.</summary>
        [XmlElement("descEvento", Order = 0)]
        public override string DescEvento { get; set; } = "Aceite de crédito na apuração por emissão de nota de débito";

        /// <summary>Indica se o destinatário concorda com os valores da nota de débito.</summary>
        [XmlElement("indAceitacao", Order = 4)]
        public SimNao IndAceitacao { get; set; }

        /// <summary>Inicializa o evento com o destinatário como autor.</summary>
        public DetEventoAceiteCreditoApuracaoEmissaoNotaDebito() => TpAutor = TipoAutor.EmpresaDestinataria;

        /// <summary>Lê a decisão do destinatário.</summary>
        protected override void LerDetalhe(XmlElement detalhe)
        {
            var aceitacao = detalhe["indAceitacao", NamespaceEvento];
            if (aceitacao != null)
            {
                IndAceitacao = Converter.ToAny<SimNao>(aceitacao.InnerText);
            }
        }

        /// <summary>Escreve a decisão do destinatário.</summary>
        public override void WriteXml(XmlWriter writer)
        {
            base.WriteXml(writer);
            writer.WriteElementString("indAceitacao", NamespaceEvento, ((int)IndAceitacao).ToString(CultureInfo.InvariantCulture));
        }
    }

    /// <summary>Detalhamento comum aos eventos de desembaraço fiscal em área incentivada.</summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoDesembaracoFiscal")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot(ElementName = "detEvento")]
    public abstract class DetEventoDesembaracoFiscal : DetEventoReformaTributariaNFe
    {
        /// <summary>Observação do Fisco no desembaraço.</summary>
        [XmlElement("xObs", Order = 4)]
        public string XObs { get; set; }

        /// <summary>Inicializa o evento com o Fisco como autor.</summary>
        protected DetEventoDesembaracoFiscal() => TpAutor = TipoAutor.Fisco;

        /// <summary>Lê a observação do Fisco.</summary>
        protected override void LerDetalhe(XmlElement detalhe) => XObs = detalhe["xObs", NamespaceEvento]?.InnerText;

        /// <summary>Escreve a observação do Fisco quando informada.</summary>
        public override void WriteXml(XmlWriter writer)
        {
            base.WriteXml(writer);
            if (!string.IsNullOrEmpty(XObs))
            {
                writer.WriteElementString("xObs", NamespaceEvento, XObs);
            }
        }
    }

    /// <summary>Evento 412150 de apresentação para desembaraço fiscal em área incentivada.</summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoApresentacaoDesembaracoFiscal")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot(ElementName = "detEvento")]
    public class DetEventoApresentacaoDesembaracoFiscal : DetEventoDesembaracoFiscal
    {
        /// <summary>Descrição do evento.</summary>
        [XmlElement("descEvento", Order = 0)]
        public override string DescEvento { get; set; } = "Apresentação para Desembaraço Fiscal em área incentivada";
    }

    /// <summary>Evento 412154 de conclusão do desembaraço fiscal em área incentivada.</summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFe.DetEventoConclusaoDesembaracoFiscal")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlRoot(ElementName = "detEvento")]
    public class DetEventoConclusaoDesembaracoFiscal : DetEventoDesembaracoFiscal
    {
        /// <summary>Descrição do evento.</summary>
        [XmlElement("descEvento", Order = 0)]
        public override string DescEvento { get; set; } = "Conclusão do Desembaraço Fiscal em área incentivada";
    }

}
