#pragma warning disable CS1591

#if INTEROP
using System.Runtime.InteropServices;
#endif
using System;
using System.Collections.Generic;
using System.Globalization;
using System.Text;
using System.Xml;
using System.Xml.Serialization;
using Unimake.Business.DFe.Servicos;
using Unimake.Business.DFe.Utility;

namespace Unimake.Business.DFe.Xml.CTeSimp
{
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.CTeSimp.CTeSimp")]
    [ComVisible(true)]
#endif
    [Serializable()]
    [XmlType(Namespace = "http://www.portalfiscal.inf.br/cte")]
    [XmlRoot("CTeSimp", Namespace = "http://www.portalfiscal.inf.br/cte", IsNullable = false)]
    public class CTeSimp : XMLBase
    {
        [XmlElement("infCte")]
        public InfCTe InfCTe { get; set; }

        [XmlElement("infCTeSupl")]
        public CTe.InfCTeSupl InfCTeSupl { get; set; }

        [XmlElement(ElementName = "Signature", Namespace = "http://www.w3.org/2000/09/xmldsig#")]
        public Signature Signature { get; set; }

        /// <summary>
        /// Desserializar o XML no objeto CTeSimp
        /// </summary>
        /// <param name="filename">Localização do arquivo XML</param>
        /// <returns>Objeto do CTeSimp</returns>
        public CTeSimp LoadFromFile(string filename)
        {
            var doc = new XmlDocument();
            doc.LoadXml(System.IO.File.ReadAllText(filename, Encoding.UTF8));
            return XMLUtility.Deserializar<CTeSimp>(doc);
        }

        /// <summary>
        /// Deserializar o XML CTeSimp no objeto CTeSimp
        /// </summary>
        /// <param name="xml">string do XML CTeSimp</param>
        /// <returns>Objeto da CTeSimp</returns>
        public CTeSimp LoadFromXML(string xml) => XMLUtility.Deserializar<CTeSimp>(xml);
    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.CTeSimp.InfCTe")]
    [ComVisible(true)]
#endif
    [Serializable()]
    [XmlType(Namespace = "http://www.portalfiscal.inf.br/cte")]
    public class InfCTe
    {
        private string IdField;

        [XmlAttribute(AttributeName = "versao", DataType = "token")]
        public string Versao { get; set; }

        [XmlElement("ide")]
        public Ide Ide { get; set; }

        [XmlElement("compl")]
        public Compl Compl { get; set; }

        [XmlElement("emit")]
        public CTe.Emit Emit { get; set; }

        [XmlElement("toma")]
        public Toma Toma { get; set; }

        [XmlElement("infCarga")]
        public InfCarga InfCarga { get; set; }

        [XmlElement("det")]
        public List<Det> Det { get; set; }

        [XmlElement("infModal")]
        public CTe.InfModal InfModal { get; set; }

        [XmlElement("cobr")]
        public CTe.Cobr Cobr { get; set; }

        [XmlElement("infCteSub")]
        public InfCteSub InfCteSub { get; set; }

        [XmlElement("imp")]
        public Imp Imp { get; set; }

        /// <summary>
        /// Grupo de informações da vinculação com a transação de pagamento
        /// </summary>
        [XmlElement("pgtoVinc")]
        public CTe.PgtoVinc PgtoVinc { get; set; }

        [XmlElement("total")]
        public Total Total { get; set; }

        [XmlElement("autXML")]
        public List<CTe.AutXML> AutXML { get; set; }

        [XmlElement("infRespTec")]
        public CTe.InfRespTec InfRespTec { get; set; }

        [XmlElement("infSolicNFF")]
        public CTe.InfSolicNFF InfSolicNFF { get; set; }

        /// <summary>
        /// Grupo de informação do Provedor de Assinatura e Autorização
        /// </summary>
        [XmlElement("infPAA")]
        public InfPAA InfPAA { get; set; }

        [XmlAttribute(AttributeName = "Id", DataType = "ID")]
        public string Id
        {
            get
            {
                IdField = "CTe" + Chave;
                return IdField;
            }
            set => IdField = value;
        }

        private string ChaveField;

        [XmlIgnore]
        public string Chave
        {
            get
            {
                var conteudoChaveDFe = new XMLUtility.ConteudoChaveDFe
                {
                    UFEmissor = (UFBrasil)(int)Ide.CUF,
                    AnoEmissao = Ide.DhEmi.ToString("yy"),
                    MesEmissao = Ide.DhEmi.ToString("MM"),
                    CNPJCPFEmissor = (string.IsNullOrWhiteSpace(Emit.CNPJ) ? Emit.CPF?.PadLeft(14, '0') : Emit.CNPJ.PadLeft(14, '0')),
                    Modelo = (ModeloDFe)(int)Ide.Mod,
                    Serie = Ide.Serie,
                    NumeroDoctoFiscal = Ide.NCT,
                    TipoEmissao = (TipoEmissao)(int)Ide.TpEmis,
                    CodigoNumerico = Ide.CCT
                };
                ChaveField = XMLUtility.MontarChaveCTe(ref conteudoChaveDFe);
                Ide.CDV = conteudoChaveDFe.DigitoVerificador;

                return ChaveField;
            }
            set => throw new Exception("Não é permitido atribuir valor para a propriedade Chave. Ela é calculada automaticamente.");
        }

        #region Add (List - Interop)

#if INTEROP

        /// <summary>
        /// Adicionar novo elemento a lista
        /// </summary>
        /// <param name="autxml">Elemento</param>
        public void AddAutXML(CTe.AutXML autxml)
        {
            if (AutXML == null)
            {
                AutXML = new List<CTe.AutXML>();
            }

            AutXML.Add(autxml);
        }

        /// <summary>
        /// Retorna o elemento da lista AutXML (Utilizado para linguagens diferentes do CSharp que não conseguem pegar o conteúdo da lista)
        /// </summary>
        /// <param name="index">Índice da lista a ser retornado (Começa com 0 (zero))</param>
        /// <returns>Conteúdo do index passado por parâmetro da AutXML</returns>
        public CTe.AutXML GetAutXML(int index)
        {
            if ((AutXML?.Count ?? 0) == 0)
            {
                return default;
            }

            return AutXML[index];
        }

        /// <summary>
        /// Retorna a quantidade de elementos existentes na lista AutXML
        /// </summary>
        public int GetAutXMLCount => (AutXML != null ? AutXML.Count : 0);

#endif

        #endregion

        #region ShouldSerialize

        public bool ShouldSerializeInfCteAnu() => Convert.ToDecimal(Versao) <= 300;

        #endregion
    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.CTeSimp.Ide")]
    [ComVisible(true)]
#endif
    [Serializable()]
    [XmlType(Namespace = "http://www.portalfiscal.inf.br/cte")]
    public class Ide
    {
        private string CCTField;
        private TipoEmissao TpEmisField;
        private ProcessoEmissao ProcEmiField;

        [XmlIgnore]
        public UFBrasil CUF { get; set; }

        [XmlElement("cUF")]
        public int CUFField
        {
            get => (int)CUF;
            set => CUF = (UFBrasil)Enum.Parse(typeof(UFBrasil), value.ToString());
        }

        [XmlElement("cCT")]
        public string CCT
        {
            get
            {
                string retorno;
                if (string.IsNullOrWhiteSpace(CCTField))
                {
                    if (NCT == 0)
                    {
                        throw new Exception("Defina o conteúdo da TAG <nCT>, pois a mesma é utilizada como base para calcular o código numérico.");
                    }

                    retorno = Utility.XMLUtility.GerarCodigoNumerico(NCT).ToString("00000000");
                }
                else
                {
                    retorno = CCTField;
                }

                return retorno;
            }
            set => CCTField = value;
        }

        [XmlElement("CFOP")]
        public string CFOP { get; set; }

        [XmlElement("natOp")]
        public string NatOp { get; set; }

        [XmlElement("mod")]
        public ModeloDFe Mod { get; set; }

        [XmlElement("serie")]
        public int Serie { get; set; }

        [XmlElement("nCT")]
        public int NCT { get; set; }

        [XmlIgnore]
#if INTEROP
        public DateTime DhEmi { get; set; }
#else
        public DateTimeOffset DhEmi { get; set; }
#endif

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

        [XmlElement("tpImp")]
        public FormatoImpressaoDACTE TpImp { get; set; }

        [XmlElement("tpEmis")]
        public TipoEmissao TpEmis
        {
            get => TpEmisField;
            set
            {
                if (value == TipoEmissao.ContingenciaOffLine ||
                   value == TipoEmissao.ContingenciaSVCAN ||
                   value == TipoEmissao.ContingenciaFSDA)
                {
                    throw new Exception("Conteúdo da TAG <tpEmis> inválido! Valores aceitos no leiaute atual: 1, 2, 3, 4, 7 ou 8. O valor 4 (EPEC) está em desativação.");
                }

                TpEmisField = value;
            }
        }

        [XmlElement("cDV")]
        public int CDV { get; set; }

        [XmlElement("tpAmb")]
        public TipoAmbiente TpAmb { get; set; }

        [XmlElement("tpCTe")]
        public TipoCTeSimp TpCTe { get; set; }

        [XmlElement("procEmi")]
        public ProcessoEmissao ProcEmi
        {
            get => ProcEmiField;
            set
            {
                if (value == ProcessoEmissao.AvulsaPeloContribuinteSiteFisco ||
                    value == ProcessoEmissao.AvulsaPeloFisco)
                {
                    throw new Exception("Conteúdo da TAG <procEmi> inválido! Valores aceitos: 0, 3 e 4.");
                }

                ProcEmiField = value;
            }
        }

        [XmlElement("verProc")]
        public string VerProc { get; set; }

        [XmlElement("cMunEnv")]
        public string CMunEnv { get; set; }

        [XmlElement("xMunEnv")]
        public string XMunEnv { get; set; }

        [XmlElement("UFEnv")]
        public UFBrasil UFEnv { get; set; }

        [XmlElement("modal")]
        public ModalidadeTransporteCTe Modal { get; set; }

        [XmlElement("tpServ")]
        public TipoServicoCTe TpServ { get; set; }

        [XmlElement("UFIni")]
        public UFBrasil UFIni { get; set; }

        [XmlElement("UFFim")]
        public UFBrasil UFFim { get; set; }

        [XmlElement("retira")]
        public string RetiraField { get; set; }

        [XmlIgnore]
        public SimNao01 Retira
        {
            get => (RetiraField.Equals("0") ? SimNao01.Sim : SimNao01.Nao);
            set => RetiraField = (value == SimNao01.Sim ? "0" : "1");
        }

        [XmlElement("xDetRetira")]
        public string XDetRetira { get; set; }

        [XmlIgnore]
#if INTEROP
        public DateTime DhCont { get; set; }
#else
        public DateTimeOffset DhCont { get; set; }
#endif

        [XmlElement("dhCont")]
        public string DhContField
        {
            get => DhCont.ToString("yyyy-MM-ddTHH:mm:sszzz");
#if INTEROP
            set => DhCont = DateTime.Parse(value);
#else
            set => DhCont = DateTimeOffset.Parse(value);
#endif
        }

        [XmlElement("xJust")]
        public string XJust { get; set; }

        /// <summary>
        /// Grupo de compra governamental
        /// </summary>
        [XmlElement("gCompraGov")]
        public GCompraGov GCompraGov { get; set; }

        /// <summary>
        /// Tipo de pagamento ou pagamento antecipado.
        /// </summary>
        [XmlElement("tpPagAnt")]
#if INTEROP
        public TipoPagamentoAntecipadoCTe TpPagAnt { get; set; } = (TipoPagamentoAntecipadoCTe)(-1);
#else
        public TipoPagamentoAntecipadoCTe? TpPagAnt { get; set; }
#endif

        /// <summary>
        /// Grupo de antecipação de pagamento.
        /// </summary>
        [XmlElement("gPagAntecipado")]
        public CTe.GPagAntecipado GPagAntecipado { get; set; }

        /// <summary>Referência do CT-e para cobrança de multa e juros.</summary>
        [XmlElement("gMultaJuros")]
        public CTe.GMultaJuros GMultaJuros { get; set; }

        #region ShouldSerialize

        public bool ShouldSerializeDhContField() => DhCont > DateTime.MinValue;

        public bool ShouldSerializeXJust() => !string.IsNullOrWhiteSpace(XJust);

        public bool ShouldSerializeXDetRetira() => !string.IsNullOrEmpty(XDetRetira);

#if INTEROP
        public bool ShouldSerializeTpPagAnt() => TpPagAnt != (TipoPagamentoAntecipadoCTe)(-1);
#else
        public bool ShouldSerializeTpPagAnt() => TpPagAnt != null;
#endif

        #endregion
    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.CTeSimp.GCompraGov")]
    [ComVisible(true)]
#endif
    [Serializable()]
    [XmlType(AnonymousType = true, Namespace = "http://www.portalfiscal.inf.br/cte")]
    public class GCompraGov : CTe.GCompraGov { }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.CTeSimp.Compl")]
    [ComVisible(true)]
#endif
    [Serializable()]
    [XmlType(Namespace = "http://www.portalfiscal.inf.br/cte")]
    public class Compl
    {
        [XmlElement("xCaracAd")]
        public string XCaracAd { get; set; }

        [XmlElement("xCaracSer")]
        public string XCaracSer { get; set; }

        [XmlElement("fluxo")]
        public CTe.Fluxo Fluxo { get; set; }

        [XmlElement("xObs")]
        public string XObs { get; set; }

        [XmlElement("ObsCont")]
        public List<CTe.ObsCont> ObsCont { get; set; }

        [XmlElement("ObsFisco")]
        public List<CTe.ObsFisco> ObsFisco { get; set; }

        #region Add (List - Interop)

#if INTEROP

        /// <summary>
        /// Adicionar novo elemento a lista
        /// </summary>
        /// <param name="obsCont">Elemento</param>
        public void AddObsCont(CTe.ObsCont obsCont)
        {
            if (ObsCont == null)
            {
                ObsCont = new List<CTe.ObsCont>();
            }

            ObsCont.Add(obsCont);
        }

        /// <summary>
        /// Retorna o elemento da lista ObsCont (Utilizado para linguagens diferentes do CSharp que não conseguem pegar o conteúdo da lista)
        /// </summary>
        /// <param name="index">Índice da lista a ser retornado (Começa com 0 (zero))</param>
        /// <returns>Conteúdo do index passado por parâmetro da ObsCont</returns>
        public CTe.ObsCont GetObsCont(int index)
        {
            if ((ObsCont?.Count ?? 0) == 0)
            {
                return default;
            }

            return ObsCont[index];
        }

        /// <summary>
        /// Retorna a quantidade de elementos existentes na lista ObsCont
        /// </summary>
        public int GetObsContCount => (ObsCont != null ? ObsCont.Count : 0);

        /// <summary>
        /// Adicionar novo elemento a lista
        /// </summary>
        /// <param name="obsFisco">Elemento</param>
        public void AddObsFisco(CTe.ObsFisco obsFisco)
        {
            if (ObsFisco == null)
            {
                ObsFisco = new List<CTe.ObsFisco>();
            }

            ObsFisco.Add(obsFisco);
        }

        /// <summary>
        /// Retorna o elemento da lista ObsFisco (Utilizado para linguagens diferentes do CSharp que não conseguem pegar o conteúdo da lista)
        /// </summary>
        /// <param name="index">Índice da lista a ser retornado (Começa com 0 (zero))</param>
        /// <returns>Conteúdo do index passado por parâmetro da ObsFisco</returns>
        public CTe.ObsFisco GetObsFisco(int index)
        {
            if ((ObsFisco?.Count ?? 0) == 0)
            {
                return default;
            }

            return ObsFisco[index];
        }

        /// <summary>
        /// Retorna a quantidade de elementos existentes na lista ObsFisco
        /// </summary>
        public int GetObsFiscoCount => (ObsFisco != null ? ObsFisco.Count : 0);

#endif

        #endregion

        #region ShouldSerialize

        public bool ShouldSerializeXCaracAd() => !string.IsNullOrWhiteSpace(XCaracAd);

        public bool ShouldSerializeXCaracSer() => !string.IsNullOrWhiteSpace(XCaracSer);

        public bool ShouldSerializeXObs() => !string.IsNullOrWhiteSpace(XObs);

        #endregion
    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.CTeSimp.Toma")]
    [ComVisible(true)]
#endif
    [Serializable()]
    [XmlType(Namespace = "http://www.portalfiscal.inf.br/cte")]
    public class Toma
    {
        [XmlElement("toma")]
        public TomadorServicoCTe TomaServico { get; set; }

        [XmlElement("indIEToma")]
        public IndicadorIEDestinatario IndIEToma { get; set; }

        [XmlElement("CNPJ")]
        public string CNPJ { get; set; }

        [XmlElement("CPF")]
        public string CPF { get; set; }

        [XmlElement("IE")]
        public string IE { get; set; }

        [XmlElement("xNome")]
        public string XNome { get; set; }

        [XmlElement("ISUF")]
        public string ISUF { get; set; }

        [XmlElement("fone")]
        public string Fone { get; set; }

        [XmlElement("enderToma")]
        public CTe.EnderToma EnderToma { get; set; }

        [XmlElement("email")]
        public string Email { get; set; }

        #region ShouldSerialize

        public bool ShouldSerializeCNPJ() => !string.IsNullOrWhiteSpace(CNPJ);

        public bool ShouldSerializeCPF() => !string.IsNullOrWhiteSpace(CPF);

        public bool ShouldSerializeFone() => !string.IsNullOrWhiteSpace(Fone);

        public bool ShouldSerializeIE() => !string.IsNullOrWhiteSpace(IE);

        public bool ShouldSerializeISUF() => !string.IsNullOrWhiteSpace(ISUF);

        public bool ShouldSerializeEmail() => !string.IsNullOrWhiteSpace(Email);

        #endregion
    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.CTeSimp.Det")]
    [ComVisible(true)]
#endif
    [Serializable()]
    [XmlType(Namespace = "http://www.portalfiscal.inf.br/cte")]
    public class Det
    {
        [XmlAttribute(AttributeName = "nItem")]
        public string NItem { get; set; }

        [XmlElement("cMunIni", Order = 0)]
        public string CMunIni { get; set; }

        [XmlElement("xMunIni", Order = 1)]
        public string XMunIni { get; set; }

        [XmlElement("cMunFim", Order = 2)]
        public string CMunFim { get; set; }

        [XmlElement("xMunFim", Order = 3)]
        public string XMunFim { get; set; }

        [XmlIgnore]
        public double VPrest { get; set; }

        [XmlElement("vPrest", Order = 4)]
        public string VPrestField
        {
            get => VPrest.ToString("F2", CultureInfo.InvariantCulture);
            set => VPrest = Utility.Converter.ToDouble(value);
        }

        /// <summary>
        /// Valor líquido da prestação do item, sem tributos.
        /// </summary>
        [XmlIgnore]
#if INTEROP
        public double VPrestLiq { get; set; } = -1;
#else
        public double? VPrestLiq { get; set; }
#endif

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização de VPrestLiq.
        /// </summary>
        [XmlElement("vPrestLiq", Order = 5)]
        public string VPrestLiqField
        {
#if INTEROP
            get => VPrestLiq.ToString("F2", CultureInfo.InvariantCulture);
#else
            get => VPrestLiq?.ToString("F2", CultureInfo.InvariantCulture);
#endif
            set => VPrestLiq = Converter.ToDouble(value);
        }

        /// <summary>
        /// Verifica se o valor líquido foi informado, inclusive quando zero.
        /// </summary>
#if INTEROP
        public bool ShouldSerializeVPrestLiqField() => VPrestLiq >= 0;
#else
        public bool ShouldSerializeVPrestLiqField() => VPrestLiq != null;
#endif

        [XmlIgnore]
        public double VRec { get; set; }

        [XmlElement("vRec", Order = 7)]
        public string VRecField
        {
            get => VRec.ToString("F2", CultureInfo.InvariantCulture);
            set => VRec = Utility.Converter.ToDouble(value);
        }

        [XmlElement("Comp", Order = 10)]
        public List<CTe.Comp> Comp { get; set; }

        /// <summary>
        /// Tributação de IBS e CBS desta prestação do CT-e Simplificado.
        /// </summary>
        [XmlElement("IBSCBS", Order = 11)]
        public CTe.IBSCBS IBSCBS { get; set; }

        [XmlElement("infNFe", Order = 12)]
        public List<InfNFe> InfNFe { get; set; }

        /// <summary>
        /// Documentos anteriores
        /// </summary>
        [XmlElement("infDocAnt", Order = 13)]
        public List<InfDocAnt> InfDocAnt { get; set; }

#if INTEROP

        /// <summary>
        /// Adicionar novo elemento a lista
        /// </summary>
        /// <param name="comp">Elemento</param>
        public void AddComp(CTe.Comp comp)
        {
            if (Comp == null)
            {
                Comp = new List<CTe.Comp>();
            }

            Comp.Add(comp);
        }

        /// <summary>
        /// Retorna o elemento da lista Comp (Utilizado para linguagens diferentes do CSharp que não conseguem pegar o conteúdo da lista)
        /// </summary>
        /// <param name="index">Índice da lista a ser retornado (Começa com 0 (zero))</param>
        /// <returns>Conteúdo do index passado por parâmetro da Comp</returns>
        public CTe.Comp GetComp(int index)
        {
            if ((Comp?.Count ?? 0) == 0)
            {
                return default;
            }

            return Comp[index];
        }

        /// <summary>
        /// Retorna a quantidade de elementos existentes na lista Comp
        /// </summary>
        public int GetCompCount => (Comp != null ? Comp.Count : 0);

        /// <summary>
        /// Adicionar novo elemento a lista
        /// </summary>
        /// <param name="infnfe">Elemento</param>
        public void AddInfNFe(InfNFe infnfe)
        {
            if (InfNFe == null)
            {
                InfNFe = new List<InfNFe>();
            }

            InfNFe.Add(infnfe);
        }

        /// <summary>
        /// Retorna o elemento da lista InfNFe (Utilizado para linguagens diferentes do CSharp que não conseguem pegar o conteúdo da lista)
        /// </summary>
        /// <param name="index">Índice da lista a ser retornado (Começa com 0 (zero))</param>
        /// <returns>Conteúdo do index passado por parâmetro da InfNFe</returns>
        public InfNFe GetInfNFe(int index)
        {
            if ((InfNFe?.Count ?? 0) == 0)
            {
                return default;
            }

            return InfNFe[index];
        }

        /// <summary>
        /// Retorna a quantidade de elementos existentes na lista InfNFe
        /// </summary>
        public int GetInfNFeCount => (InfNFe != null ? InfNFe.Count : 0);

        /// <summary>
        /// Adicionar novo elemento a lista
        /// </summary>
        /// <param name="infDocAnt">Elemento</param>
        public void AddInfDocAnt(InfDocAnt infDocAnt)
        {
            if (InfDocAnt == null)
            {
                InfDocAnt = new List<InfDocAnt>();
            }

            InfDocAnt.Add(infDocAnt);
        }

        /// <summary>
        /// Retorna o elemento da lista InfDocAnt (Utilizado para linguagens diferentes do CSharp que não conseguem pegar o conteúdo da lista)
        /// </summary>
        /// <param name="index">Índice da lista a ser retornado (Começa com 0 (zero))</param>
        /// <returns>Conteúdo do index passado por parâmetro da InfDocAnt</returns>
        public InfDocAnt GetInfDocAnt(int index)
        {
            if ((InfDocAnt?.Count ?? 0) == 0)
            {
                return default;
            }

            return InfDocAnt[index];
        }

        /// <summary>
        /// Retorna a quantidade de elementos existentes na lista InfDocAnt
        /// </summary>
        public int GetInfDocAntCount => (InfDocAnt != null ? InfDocAnt.Count : 0);

#endif

        // Acrescente novos membros após os existentes para preservar a ordem da interface COM.
        /// <summary>
        /// Valor da prestação acrescido de IBS e CBS.
        /// </summary>
        [XmlIgnore]
#if INTEROP
        public double VTPrestFinal { get; set; } = -1;
#else
        public double? VTPrestFinal { get; set; }
#endif

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização de VTPrestFinal.
        /// </summary>
        [XmlElement("vTPrestFinal", Order = 6)]
        public string VTPrestFinalField
        {
#if INTEROP
            get => VTPrestFinal.ToString("F2", CultureInfo.InvariantCulture);
#else
            get => VTPrestFinal?.ToString("F2", CultureInfo.InvariantCulture);
#endif
            set => VTPrestFinal = Converter.ToDouble(value);
        }

        /// <summary>
        /// Verifica se o valor foi informado, inclusive quando zero.
        /// </summary>
#if INTEROP
        public bool ShouldSerializeVTPrestFinalField() => VTPrestFinal >= 0;
#else
        public bool ShouldSerializeVTPrestFinalField() => VTPrestFinal != null;
#endif

        /// <summary>
        /// Valor líquido a receber, sem tributos.
        /// </summary>
        [XmlIgnore]
#if INTEROP
        public double VRecLiq { get; set; } = -1;
#else
        public double? VRecLiq { get; set; }
#endif

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização de VRecLiq.
        /// </summary>
        [XmlElement("vRecLiq", Order = 8)]
        public string VRecLiqField
        {
#if INTEROP
            get => VRecLiq.ToString("F2", CultureInfo.InvariantCulture);
#else
            get => VRecLiq?.ToString("F2", CultureInfo.InvariantCulture);
#endif
            set => VRecLiq = Converter.ToDouble(value);
        }

        /// <summary>
        /// Verifica se o valor foi informado, inclusive quando zero.
        /// </summary>
#if INTEROP
        public bool ShouldSerializeVRecLiqField() => VRecLiq >= 0;
#else
        public bool ShouldSerializeVRecLiqField() => VRecLiq != null;
#endif

        /// <summary>
        /// Valor a receber acrescido de IBS e CBS.
        /// </summary>
        [XmlIgnore]
#if INTEROP
        public double VRecFinal { get; set; } = -1;
#else
        public double? VRecFinal { get; set; }
#endif

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização de VRecFinal.
        /// </summary>
        [XmlElement("vRecFinal", Order = 9)]
        public string VRecFinalField
        {
#if INTEROP
            get => VRecFinal.ToString("F2", CultureInfo.InvariantCulture);
#else
            get => VRecFinal?.ToString("F2", CultureInfo.InvariantCulture);
#endif
            set => VRecFinal = Converter.ToDouble(value);
        }

        /// <summary>
        /// Verifica se o valor foi informado, inclusive quando zero.
        /// </summary>
#if INTEROP
        public bool ShouldSerializeVRecFinalField() => VRecFinal >= 0;
#else
        public bool ShouldSerializeVRecFinalField() => VRecFinal != null;
#endif
    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.CTeSimp.InfNFe")]
    [ComVisible(true)]
#endif
    [Serializable()]
    [XmlType(Namespace = "http://www.portalfiscal.inf.br/cte")]
    public class InfNFe
    {
        [XmlElement("chNFe")]
        public string ChNFe { get; set; }

        [XmlElement("PIN")]
        public string PIN { get; set; }

        [XmlIgnore]
        public DateTime DPrev { get; set; }

        [XmlElement("dPrev")]
        public string DPrevField
        {
            get => DPrev.ToString("yyyy-MM-dd");
            set => DPrev = DateTime.Parse(value);
        }

        [XmlElement("infUnidCarga")]
        public List<CTe.InfUnidCarga> InfUnidCarga { get; set; }

        [XmlElement("infUnidTransp")]
        public List<CTe.InfUnidTransp> InfUnidTransp { get; set; }


#if INTEROP

        /// <summary>
        /// Adicionar novo elemento a lista
        /// </summary>
        /// <param name="infUnidCarga">Elemento</param>
        public void AddInfUnidCarga(CTe.InfUnidCarga infUnidCarga)
        {
            if (InfUnidCarga == null)
            {
                InfUnidCarga = new List<CTe.InfUnidCarga>();
            }

            InfUnidCarga.Add(infUnidCarga);
        }

        /// <summary>
        /// Retorna o elemento da lista InfUnidCarga (Utilizado para linguagens diferentes do CSharp que não conseguem pegar o conteúdo da lista)
        /// </summary>
        /// <param name="index">Índice da lista a ser retornado (Começa com 0 (zero))</param>
        /// <returns>Conteúdo do index passado por parâmetro da InfUnidCarga</returns>
        public CTe.InfUnidCarga GetInfUnidCarga(int index)
        {
            if ((InfUnidCarga?.Count ?? 0) == 0)
            {
                return default;
            }

            return InfUnidCarga[index];
        }

        /// <summary>
        /// Retorna a quantidade de elementos existentes na lista InfUnidCarga
        /// </summary>
        public int GetInfUnidCargaCount => (InfUnidCarga != null ? InfUnidCarga.Count : 0);

        /// <summary>
        /// Adicionar novo elemento a lista
        /// </summary>
        /// <param name="infUnidTransp">Elemento</param>
        public void AddInfUnidTransp(CTe.InfUnidTransp infUnidTransp)
        {
            if (InfUnidTransp == null)
            {
                InfUnidTransp = new List<CTe.InfUnidTransp>();
            }

            InfUnidTransp.Add(infUnidTransp);
        }

        /// <summary>
        /// Retorna o elemento da lista InfUnidTransp (Utilizado para linguagens diferentes do CSharp que não conseguem pegar o conteúdo da lista)
        /// </summary>
        /// <param name="index">Índice da lista a ser retornado (Começa com 0 (zero))</param>
        /// <returns>Conteúdo do index passado por parâmetro da InfUnidTransp</returns>
        public CTe.InfUnidTransp GetInfUnidTransp(int index)
        {
            if ((InfUnidTransp?.Count ?? 0) == 0)
            {
                return default;
            }

            return InfUnidTransp[index];
        }

        /// <summary>
        /// Retorna a quantidade de elementos existentes na lista InfUnidTransp
        /// </summary>
        public int GetInfUnidTranspCount => (InfUnidTransp != null ? InfUnidTransp.Count : 0);

#endif

        #region ShouldSerialize

        public bool ShouldSerializePIN() => !string.IsNullOrWhiteSpace(PIN);
        public bool ShouldSerializeDPrevField() => DPrev > DateTime.MinValue;

        #endregion
    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.CTeSimp.InfCteSub")]
    [ComVisible(true)]
#endif
    [Serializable()]
    [XmlType(Namespace = "http://www.portalfiscal.inf.br/cte")]
    public class InfCteSub
    {
        [XmlElement("chCte")]
        public string ChCte { get; set; }

        [XmlIgnore]
        public SimNao IndAlteraToma { get; set; }

        [XmlElement("indAlteraToma")]
        public string IndAlteraTomaField
        {
            get => (IndAlteraToma == SimNao.Sim ? "1" : "");
            set => IndAlteraToma = (SimNao)Enum.Parse(typeof(SimNao), value.ToString());
        }

        #region ShouldSerialize

        public bool ShouldSerializeIndAlteraTomaField() => IndAlteraToma == SimNao.Sim;

        #endregion
    }

    /// <summary>
    /// Documentos anteriores
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.CTeSimp.InfDocAnt")]
    [ComVisible(true)]
#endif
    [Serializable()]
    [XmlType(Namespace = "http://www.portalfiscal.inf.br/cte")]
    public class InfDocAnt
    {
        /// <summary>
        /// Chave de acesso do CT-e
        /// </summary>
        [XmlElement("chCTe")]
        public string ChCTe { get; set; }

        /// <summary>
        /// Indica se a prestação é total ou parcial em relação as notas do documento anterior
        /// </summary>
        [XmlElement("tpPrest")]
        public TipoPrestacaoCTe TpPrest { get; set; }

        /// <summary>
        /// Informando o tpPrest com “2 – Parcial” deve-se informar as chaves de acesso das NF-e que acobertam a carga transportada.
        /// </summary>
        [XmlElement("infNFeTranspParcial")]
        public List<InfNFeTranspParcial> InfNFeTranspParcial { get; set; }

#if INTEROP

        /// <summary>
        /// Adicionar novo elemento a lista
        /// </summary>
        /// <param name="infNFeTranspParcial">Elemento</param>
        public void AddInfNFeTranspParcial(InfNFeTranspParcial infNFeTranspParcial)
        {
            if (InfNFeTranspParcial == null)
            {
                InfNFeTranspParcial = new List<InfNFeTranspParcial>();
            }

            InfNFeTranspParcial.Add(infNFeTranspParcial);
        }

        /// <summary>
        /// Retorna o elemento da lista InfNFeTranspParcial (Utilizado para linguagens diferentes do CSharp que não conseguem pegar o conteúdo da lista)
        /// </summary>
        /// <param name="index">Índice da lista a ser retornado (Começa com 0 (zero))</param>
        /// <returns>Conteúdo do index passado por parâmetro da InfNFeTranspParcial</returns>
        public InfNFeTranspParcial GetInfNFeTranspParcial(int index)
        {
            if ((InfNFeTranspParcial?.Count ?? 0) == 0)
            {
                return default;
            }

            return InfNFeTranspParcial[index];
        }

        /// <summary>
        /// Retorna a quantidade de elementos existentes na lista InfNFeTranspParcial
        /// </summary>
        public int GetInfNFeTranspParcialCount => (InfNFeTranspParcial != null ? InfNFeTranspParcial.Count : 0);

#endif
    }

    /// <summary>
    /// Informando o tpPrest com “2 – Parcial” deve-se informar as chaves de acesso das NF-e que acobertam a carga transportada.
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.CTeSimp.InfNFeTranspParcial")]
    [ComVisible(true)]
#endif
    [Serializable()]
    [XmlType(Namespace = "http://www.portalfiscal.inf.br/cte")]
    public class InfNFeTranspParcial
    {
        /// <summary>
        /// Informando o tpPrest com “2 – Parcial” deve-se informar as chaves de acesso das NF-e que acobertam a carga transportada.
        /// </summary>
        [XmlElement("chNFe")]
        public string ChNFe { get; set; }
    }

    /// <summary>
    /// Valores Totais do CTe 
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.CTeSimp.Total")]
    [ComVisible(true)]
#endif
    [Serializable()]
    [XmlType(Namespace = "http://www.portalfiscal.inf.br/cte")]
    public class Total
    {
        /// <summary>
        /// Valor Total da Prestação do Serviço
        /// </summary>
        [XmlIgnore]
        public double VTPrest { get; set; }

        /// <summary>
        /// Propriedade auxiliar da VTPrest (Utilize sempre a VTPrest)
        /// </summary>
        [XmlElement("vTPrest", Order = 0)]
        public string VTPrestField
        {
            get => VTPrest.ToString("F2", CultureInfo.InvariantCulture);
            set => VTPrest = Utility.Converter.ToDouble(value);
        }

        /// <summary>
        /// Valor total líquido das prestações, sem tributos.
        /// </summary>
        [XmlIgnore]
#if INTEROP
        public double VTPrestLiq { get; set; } = -1;
#else
        public double? VTPrestLiq { get; set; }
#endif

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização de VTPrestLiq.
        /// </summary>
        [XmlElement("vTPrestLiq", Order = 1)]
        public string VTPrestLiqField
        {
#if INTEROP
            get => VTPrestLiq.ToString("F2", CultureInfo.InvariantCulture);
#else
            get => VTPrestLiq?.ToString("F2", CultureInfo.InvariantCulture);
#endif
            set => VTPrestLiq = Converter.ToDouble(value);
        }

        /// <summary>
        /// Verifica se o valor líquido foi informado, inclusive quando zero.
        /// </summary>
#if INTEROP
        public bool ShouldSerializeVTPrestLiqField() => VTPrestLiq >= 0;
#else
        public bool ShouldSerializeVTPrestLiqField() => VTPrestLiq != null;
#endif

        /// <summary>
        /// Valor total a Receber
        /// </summary>
        [XmlIgnore]
        public double VTRec { get; set; }

        /// <summary>
        /// Propriedade auxiliar da VRec (Utilize sempre a VRec)
        /// </summary>
        [XmlElement("vTRec", Order = 3)]
        public string VtRecField
        {
            get => VTRec.ToString("F2", CultureInfo.InvariantCulture);
            set => VTRec = Utility.Converter.ToDouble(value);
        }

        /// <summary>
        /// Totalização de IBS e CBS das prestações.
        /// </summary>
        [XmlElement("IBSCBSTot", Order = 6)]
        public IBSCBSTot IBSCBSTot { get; set; }

        /// <summary>
        /// Valor total do documento fiscal
        /// </summary>
        [XmlIgnore]
        public double VTotDFe { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade "VTotDFe" para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("vTotDFe", Order = 7)]
        public string VTotDFeField
        {
            get => VTotDFe.ToString("F2", CultureInfo.InvariantCulture);
            set => VTotDFe = Utility.Converter.ToDouble(value);
        }

        #region ShouldSerialize

        public bool ShouldSerializeVTotDFeField() => VTotDFe > 0;

        #endregion

        // Acrescente novos membros após os existentes para preservar a ordem da interface COM.
        /// <summary>
        /// Valor total da prestação acrescido de IBS e CBS.
        /// </summary>
        [XmlIgnore]
#if INTEROP
        public double VTPrestFinal { get; set; } = -1;
#else
        public double? VTPrestFinal { get; set; }
#endif

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização de VTPrestFinal.
        /// </summary>
        [XmlElement("vTPrestFinal", Order = 2)]
        public string VTPrestFinalField
        {
#if INTEROP
            get => VTPrestFinal.ToString("F2", CultureInfo.InvariantCulture);
#else
            get => VTPrestFinal?.ToString("F2", CultureInfo.InvariantCulture);
#endif
            set => VTPrestFinal = Converter.ToDouble(value);
        }

        /// <summary>
        /// Verifica se o valor foi informado, inclusive quando zero.
        /// </summary>
#if INTEROP
        public bool ShouldSerializeVTPrestFinalField() => VTPrestFinal >= 0;
#else
        public bool ShouldSerializeVTPrestFinalField() => VTPrestFinal != null;
#endif

        /// <summary>
        /// Valor total líquido a receber, sem tributos.
        /// </summary>
        [XmlIgnore]
#if INTEROP
        public double VRecLiq { get; set; } = -1;
#else
        public double? VRecLiq { get; set; }
#endif

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização de VRecLiq.
        /// </summary>
        [XmlElement("vRecLiq", Order = 4)]
        public string VRecLiqField
        {
#if INTEROP
            get => VRecLiq.ToString("F2", CultureInfo.InvariantCulture);
#else
            get => VRecLiq?.ToString("F2", CultureInfo.InvariantCulture);
#endif
            set => VRecLiq = Converter.ToDouble(value);
        }

        /// <summary>
        /// Verifica se o valor foi informado, inclusive quando zero.
        /// </summary>
#if INTEROP
        public bool ShouldSerializeVRecLiqField() => VRecLiq >= 0;
#else
        public bool ShouldSerializeVRecLiqField() => VRecLiq != null;
#endif

        /// <summary>
        /// Valor total a receber acrescido de IBS e CBS.
        /// </summary>
        [XmlIgnore]
#if INTEROP
        public double VRecFinal { get; set; } = -1;
#else
        public double? VRecFinal { get; set; }
#endif

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização de VRecFinal.
        /// </summary>
        [XmlElement("vRecFinal", Order = 5)]
        public string VRecFinalField
        {
#if INTEROP
            get => VRecFinal.ToString("F2", CultureInfo.InvariantCulture);
#else
            get => VRecFinal?.ToString("F2", CultureInfo.InvariantCulture);
#endif
            set => VRecFinal = Converter.ToDouble(value);
        }

        /// <summary>
        /// Verifica se o valor foi informado, inclusive quando zero.
        /// </summary>
#if INTEROP
        public bool ShouldSerializeVRecFinalField() => VRecFinal >= 0;
#else
        public bool ShouldSerializeVRecFinalField() => VRecFinal != null;
#endif
    }

    /// <summary>
    /// Informações dos impostos do CTe.
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.CTeSimp.Imp")]
    [ComVisible(true)]
#endif
    [Serializable()]
    [XmlType(Namespace = "http://www.portalfiscal.inf.br/cte")]
    public class Imp
    {
        /// <summary>
        /// Informações do ICMS.
        /// </summary>
        [XmlElement("ICMS")]
        public CTe.ICMS ICMS { get; set; }

        /// <summary>
        /// Valor total dos tributos.
        /// </summary>
        [XmlIgnore]
        public double VTotTrib { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade "VTotTrib" para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("vTotTrib")]
        public string VTotTribField
        {
            get => VTotTrib.ToString("F2", CultureInfo.InvariantCulture);
            set => VTotTrib = Utility.Converter.ToDouble(value);
        }

        /// <summary>
        /// Informações adicionais do fisco.
        /// </summary>
        [XmlElement("infAdFisco")]
        public string InfAdFisco { get; set; }

        /// <summary>
        /// Informações do ICMS para a UF de destino.
        /// </summary>
        [XmlElement("ICMSUFFim")]
        public CTe.ICMSUFFim ICMSUFFim { get; set; }

        /// <summary>
        /// Grupo de informações do IBS/CBS no cabeçalho do leiaute anterior do CT-e Simplificado.
        /// No leiaute atual, informe o grupo em cada prestação (InfCTe.Det).
        /// </summary>
        [XmlElement("IBSCBS")]
        public CTe.IBSCBS IBSCBS { get; set; }

        #region ShouldSerialize

        public bool ShouldSerializeVTotTribField() => VTotTrib > 0;
        public bool ShouldSerializeInfAdFisco() => !string.IsNullOrWhiteSpace(InfAdFisco);

        #endregion
    }

    /// <summary>
    /// Informações da carga do CT-e Simplificado.
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.CTeSimp.InfCarga")]
    [ComVisible(true)]
#endif
    [Serializable()]
    [XmlType(Namespace = "http://www.portalfiscal.inf.br/cte")]
    public class InfCarga
    {
        /// <summary>
        /// Valor total da carga.
        /// </summary>
        [XmlIgnore]
        public double VCarga { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade "VCarga" para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("vCarga")]
        public string VCargaField
        {
            get => VCarga.ToString("F2", CultureInfo.InvariantCulture);
            set => VCarga = Utility.Converter.ToDouble(value);
        }

        /// <summary>
        /// Produto predominante.
        /// </summary>
        [XmlElement("proPred")]
        public string ProPred { get; set; }

        /// <summary>
        /// Outras características da carga.
        /// </summary>
        [XmlElement("xOutCat")]
        public string XOutCat { get; set; }

        /// <summary>
        /// Informações de quantidades da carga.
        /// </summary>
        [XmlElement("infQ")]
        public List<InfQ> InfQ { get; set; }

        /// <summary>
        /// Valor da carga para efeito de averbação.
        /// </summary>
        [XmlIgnore]
        public double VCargaAverb { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade "VCargaAverb" para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("vCargaAverb")]
        public string VCargaAverbField
        {
            get => VCargaAverb.ToString("F2", CultureInfo.InvariantCulture);
            set => VCargaAverb = Utility.Converter.ToDouble(value);
        }

#if INTEROP

        /// <summary>
        /// Adicionar novo elemento à lista de informações de quantidades da carga.
        /// </summary>
        /// <param name="infq">Elemento InfQ a ser adicionado.</param>
        public void AddInfQ(InfQ infq)
        {
            if (InfQ == null)
            {
                InfQ = new List<InfQ>();
            }

            InfQ.Add(infq);
        }

        /// <summary>
        /// Retorna o elemento da lista InfQ (Utilizado para linguagens diferentes do CSharp que não conseguem pegar o conteúdo da lista).
        /// </summary>
        /// <param name="index">Índice da lista a ser retornado (Começa com 0 (zero)).</param>
        /// <returns>Conteúdo do índice passado por parâmetro da InfQ.</returns>
        public InfQ GetInfQ(int index)
        {
            if ((InfQ?.Count ?? 0) == 0)
            {
                return default;
            }

            return InfQ[index];
        }

        /// <summary>
        /// Retorna a quantidade de elementos existentes na lista InfQ.
        /// </summary>
        public int GetInfQCount => (InfQ != null ? InfQ.Count : 0);

#endif

        #region ShouldSerialize

        /// <summary>
        /// Verifica se a propriedade XOutCat deve ser serializada.
        /// </summary>
        public bool ShouldSerializeXOutCat() => !string.IsNullOrWhiteSpace(XOutCat);

        /// <summary>
        /// Verifica se a propriedade VCargaAverbField deve ser serializada.
        /// </summary>
        public bool ShouldSerializeVCargaAverbField() => VCargaAverb > 0;

        #endregion
    }

    /// <summary>
    /// Informações de quantidades da carga do CT-e Simplificado.
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.CTeSimp.InfQ")]
    [ComVisible(true)]
#endif
    [Serializable()]
    [XmlType(Namespace = "http://www.portalfiscal.inf.br/cte")]
    public class InfQ
    {
        /// <summary>
        /// Código da unidade de medida.
        /// </summary>
        [XmlElement("cUnid")]
        public CodigoUnidadeMedidaCTe CUnid { get; set; }

        /// <summary>
        /// Tipo da medida.
        /// </summary>
        [XmlElement("tpMed")]
        public TipoMedidaCTeSimplificado TpMed { get; set; }

        /// <summary>
        /// Quantidade da carga.
        /// </summary>
        [XmlIgnore]
        public double QCarga { get; set; }

        /// <summary>
        /// Propriedade auxiliar para serialização/desserialização do XML (Utilize sempre a propriedade "QCarga" para atribuir ou resgatar o valor)
        /// </summary>
        [XmlElement("qCarga")]
        public string QCargaField
        {
            get => QCarga.ToString("F4", CultureInfo.InvariantCulture);
            set => QCarga = Utility.Converter.ToDouble(value);
        }
    }
}
