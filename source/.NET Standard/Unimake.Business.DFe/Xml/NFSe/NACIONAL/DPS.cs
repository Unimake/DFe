#pragma warning disable CS1591

#if INTEROP
using System.Runtime.InteropServices;
#endif
using System;
using System.Collections.Generic;
using System.Globalization;
using System.Xml;
using System.Xml.Schema;
using System.Xml.Serialization;
using Unimake.Business.DFe.Servicos;
using Unimake.Business.DFe.Utility;

namespace Unimake.Business.DFe.Xml.NFSe.NACIONAL
{
    internal static class Nfse
    {
        public const string Ns = "http://www.sped.fazenda.gov.br/nfse";
    }

    [Serializable]
    internal sealed class DestinatarioDps
    {
        internal IndicadorDestinatarioNFSeRTC? Indicador { get; set; }
        internal Dest Dados { get; set; }
    }

    /// <summary>
    /// Emissão (Gerar) de NFS-e – Padrão Nacional (esqueleto).
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.DPS")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlType(Namespace = Nfse.Ns)]
    [XmlRoot("DPS", Namespace = Nfse.Ns, IsNullable = false)]
    public class DPS : XMLBase
    {
        /// <summary>
        /// Versão do schema do XML de geração da NFS-e.
        /// </summary>
        [XmlAttribute("versao", DataType = "token")]
        public string Versao { get; set; }

        /// <summary>
        /// Informações da NFS-e a ser gerada.
        /// </summary>
        [XmlElement("infDPS", Namespace = Nfse.Ns)]
        public InfDPS InfDPS { get; set; } = new InfDPS();

        /// <summary>
        /// Assinatura digital.
        /// </summary>
        [XmlElement("Signature", Namespace = "http://www.w3.org/2000/09/xmldsig#")]
        public Signature Signature { get; set; }

        /// <summary>
        /// Gera o XML da DPS preservando automaticamente o leiaute identificado na leitura.
        /// </summary>
        /// <returns>Conteúdo do XML gerado.</returns>
        public override XmlDocument GerarXML()
        {
            DefinirLeiauteCServ();
            var xml = base.GerarXML();
            AjustarLeiaute102(xml.DocumentElement);
            return xml;
        }

        internal static void AjustarLeiaute102(XmlElement dps)
        {
            if (dps?.GetAttribute("versao") != "1.02")
            {
                return;
            }

            var infDps = dps["infDPS", Nfse.Ns];
            var ibscbs = infDps?["IBSCBS", Nfse.Ns];
            if (ibscbs == null)
            {
                return;
            }

            var depoisDoDestinatario = infDps["interm", Nfse.Ns] ?? infDps["serv", Nfse.Ns] ??
                infDps["valores", Nfse.Ns] ?? ibscbs;
            foreach (var nome in new[] { "indDest", "dest" })
            {
                var legado = ibscbs[nome, Nfse.Ns];
                if (legado == null)
                {
                    continue;
                }

                if (infDps[nome, Nfse.Ns] == null)
                {
                    var proximo = nome == "indDest" ? infDps["dest", Nfse.Ns] ?? depoisDoDestinatario : depoisDoDestinatario;
                    infDps.InsertBefore(legado, proximo);
                }
                else
                {
                    ibscbs.RemoveChild(legado);
                }
            }

            var condominios = ibscbs["condominios", Nfse.Ns];
            if (condominios != null)
            {
                foreach (XmlElement desconto in condominios.GetElementsByTagName("gDesconto", Nfse.Ns))
                {
                    var descricao = desconto["xTpDesconto", Nfse.Ns];
                    var valor = desconto["vDesconto", Nfse.Ns];
                    if (descricao != null && valor != null)
                    {
                        desconto.InsertBefore(descricao, valor);
                    }
                }
            }
        }

        internal void DefinirLeiauteCServ()
        {
            var cServ = InfDPS?.Serv?.CServ;
            if (cServ != null)
            {
                cServ.DefinirLeiauteLegado(!UsaLeiauteAtual());
            }
        }

        private bool UsaLeiauteAtual()
        {
            var trib = InfDPS?.IBSCBS?.Valores?.Trib;
            return InfDPS != null &&
                (Versao == "1.02" ||
                 InfDPS.FinNFSeInformada ||
                 !string.IsNullOrWhiteSpace(trib?.CST) ||
                 !string.IsNullOrWhiteSpace(trib?.CClassTrib));
        }
    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.InfDPS")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlType("infDPS", Namespace = Nfse.Ns)]
    public class InfDPS
    {
        private string IdField;
        private readonly DestinatarioDps destinatario = new DestinatarioDps();
        private IBSCBS ibscbs;
        private FinalidadeNFSeRTC finNFSe;
        private bool finNFSeInformada;

        /// <summary>
        /// Id da NFS-e a ser gerada.
        /// Gerado automaticamente se não for informado.
        /// Composição: "DPS" + Código IBGE do Município Emissor (7) + Tipo de Inscrição (1) + 
        /// Inscrição Federal (14 - CPF completar com 000 à esquerda; CNPJ pode ser alfanumérico) + Série DPS (5) + Núm. DPS (15)
        /// </summary>
        [XmlAttribute("Id", DataType = "token")]
        public string Id
        {
            get
            {
                if (string.IsNullOrWhiteSpace(IdField) && CLocEmi > 0)
                {
                    try
                    {
                        ValidarDadosParaGerarId();
                        IdField = MontarIdDPS();
                    }
                    catch
                    {
                        return IdField;
                    }
                }
                return IdField;
            }
            set => IdField = value;
        }

        /// <summary>
        /// Valida se todos os dados necessários para gerar o ID foram informados
        /// </summary>
        private void ValidarDadosParaGerarId()
        {
            if (CLocEmi == 0)
            {
                throw new Exception("Informe o código IBGE do município de emissão (CLocEmi) antes de gerar o ID.");
            }

            if (Prest == null)
            {
                throw new Exception("Informe os dados do Prestador (Prest) antes de gerar o ID.");
            }

            if (string.IsNullOrWhiteSpace(Prest.CNPJ) && string.IsNullOrWhiteSpace(Prest.CPF))
            {
                throw new Exception("Informe o CNPJ ou CPF do Prestador antes de gerar o ID.");
            }

            if (string.IsNullOrWhiteSpace(Serie))
            {
                throw new Exception("Informe a Série (Serie) antes de gerar o ID.");
            }

            if (string.IsNullOrWhiteSpace(NDPS))
            {
                throw new Exception("Informe o número do DPS (NDPS) antes de gerar o ID.");
            }
        }

        /// <summary>
        /// Monta o ID do DPS seguindo o padrão NFSe Nacional conforme manual técnico.
        /// Composição: DPS + cLocEmi(7) + TipoInscricao(1) + InscricaoFederal(14) + SerieDPS(5) + NumDPS(15)
        /// 
        /// Exemplo real:
        /// DPS123456721234567890123412345123456789012345
        /// 
        /// Onde:
        /// - DPS: Prefixo fixo (3 caracteres)
        /// - 1234567: Código IBGE do Município (7 dígitos)
        /// - 2: Tipo de Inscrição (1=CPF, 2=CNPJ)
        /// - 12345678901234: Inscrição Federal (14 caracteres - se CPF completa com 000 à esquerda)
        /// - 12345: Série do DPS (5 dígitos)
        /// - 123456789012345: Número do DPS (15 dígitos)
        /// </summary>
        /// <returns>ID formatado com 45 caracteres (DPS + 42 dígitos)</returns>
        private string MontarIdDPS()
        {
            // 1. Prefixo fixo "DPS"
            var id = "DPS";

            // 2. Código IBGE do Município de Emissão (7 dígitos)
            id += CLocEmi.ToString("0000000");

            // 3. Tipo de Inscrição Federal (1 dígito: 1=CPF, 2=CNPJ)
            var tipoInscricao = !string.IsNullOrWhiteSpace(Prest.CPF) ? "1" : "2";
            id += tipoInscricao;

            // 4. Inscrição Federal (14 caracteres)
            // Se for CPF, completa com 000 à esquerda até 14 dígitos
            // Se for CNPJ, completa com zeros à esquerda se necessário
            var inscricaoFederal = !string.IsNullOrWhiteSpace(Prest.CPF)
                ? Prest.CPF.PadLeft(14, '0')
                : Prest.CNPJ.PadLeft(14, '0');
            id += inscricaoFederal;

            // 5. Série do DPS (5 dígitos)
            id += Serie.PadLeft(5, '0');

            // 6. Número do DPS (15 dígitos)
            id += NDPS.PadLeft(15, '0');

            return id;
        }

        /// <summary>
        /// Tipo de ambiente: Produção ou Homologação
        /// </summary>
        [XmlElement("tpAmb", Namespace = Nfse.Ns)]
        public TipoAmbiente TpAmb { get; set; }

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

        /// <summary>
        /// Versão do aplicativo que está emitindo a NFS-e (informado pelo contribuinte).
        /// </summary>
        [XmlElement("verAplic", Namespace = Nfse.Ns)]
        public string VerAplic { get; set; }

        /// <summary>
        /// Número do equipamento emissor do DPS ou série do DPS
        /// </summary>
        [XmlElement("serie")]
        public string Serie { get; set; }

        /// <summary>
        /// Número do DPS
        /// </summary>
        [XmlElement("nDPS")]
        public string NDPS { get; set; }

        [XmlIgnore]
#if INTEROP
        public DateTime DCompet { get; set; }
#else
        public DateTimeOffset DCompet { get; set; }
#endif
        /// <summary>
        /// Data em que se iniciou a prestação do serviço
        /// </summary>
        [XmlElement("dCompet")]
        public string DCompetField
        {
#if INTEROP
            get => DCompet.ToString("yyyy-MM-dd");
            set => DCompet = DateTime.ParseExact(value, "yyyy-MM-dd", System.Globalization.CultureInfo.InvariantCulture);
#else
            get => DCompet.ToString("yyyy-MM-dd");
            set => DCompet = DateTimeOffset.ParseExact(value, "yyyy-MM-dd", System.Globalization.CultureInfo.InvariantCulture);
#endif
        }

        /// <summary>
        /// Emitente da DPS
        /// </summary>
        [XmlElement("tpEmit")]
        public TipoEmitenteNFSe TpEmit { get; set; }

        /// <summary>
        /// Motivo da Emissão da DPS pelo Tomador/Intermediário
        /// </summary>
        [XmlElement("cMotivoEmisTI")]
        public string CMotivoEmisTI { get; set; }

        /// <summary>
        /// Finalidade da emissão da NFS-e, informada diretamente em infDPS no leiaute atualizado.
        /// </summary>
        [XmlElement("finNFSe")]
        public FinalidadeNFSeRTC FinNFSe
        {
            get => finNFSe;
            set
            {
                finNFSe = value;
                finNFSeInformada = true;
            }
        }

        [XmlIgnore]
        internal bool FinNFSeInformada => finNFSeInformada;

        /// <summary>
        /// Chave de acesso rejeitada pelo Tomador/Intermediário
        /// </summary>
        [XmlElement("chNFSeRej")]
        public string ChNFSeRej { get; set; }

        /// <summary>
        /// Código de município de emissão da NFS-e
        /// </summary>
        [XmlElement("cLocEmi")]
        public int CLocEmi { get; set; }

        /// <summary>
        /// Grupo para NFSe Substituida
        /// </summary>
        [XmlElement("subst")]
        public Subst Subst { get; set; }

        /// <summary>
        /// Dados do Prestador de Serviço
        /// </summary>
        [XmlElement("prest")]
        public Prest Prest { get; set; }

        /// <summary>
        /// Dados do Tomador de Serviço
        /// </summary>
        [XmlElement("toma")]
        public Toma Toma { get; set; }

        /// <summary>Indicador de destinatário do serviço.</summary>
        [XmlElement("indDest")]
        public IndicadorDestinatarioNFSeRTC IndDest
        {
            get => destinatario.Indicador ?? ibscbs?.IndDestLegado ?? IndicadorDestinatarioNFSeRTC.ProprioTomadorAdquirente;
            set => destinatario.Indicador = value;
        }

        /// <summary>Informações do destinatário do serviço.</summary>
        [XmlElement("dest")]
        public Dest Dest
        {
            get => destinatario.Dados ?? ibscbs?.DestField;
            set => destinatario.Dados = value;
        }

        /// <summary>
        /// Dados do Intermediário de Serviço
        /// </summary>
        [XmlElement("interm")]
        public Interm Interm { get; set; }

        /// <summary>
        /// Grupo de informações relativos ao serviço prestado
        /// </summary>
        [XmlElement("serv")]
        public Serv Serv { get; set; }

        /// <summary>
        /// Grupo de informações relativos aos valores do serviço prestado
        /// </summary>
        [XmlElement("valores")]
        public Valores Valores { get; set; }

        /// <summary>Informações declaradas do IBS e da CBS. Grupos vinculados a outra DPS são copiados para isolar o destinatário.</summary>
        [XmlElement("IBSCBS")]
        public IBSCBS IBSCBS
        {
            get => ibscbs;
            set
            {
                if (ReferenceEquals(ibscbs, value))
                {
                    return;
                }

                var grupoVinculado = value?.Vincular(destinatario);
                ibscbs?.Desvincular();
                ibscbs = grupoVinculado;
            }
        }

        /// <summary>Controla a presença do indicador em infDPS. Use false para omiti-lo.</summary>
        [XmlIgnore]
        public bool IndDestSpecified
        {
            get => destinatario.Indicador.HasValue;
            set => destinatario.Indicador = value ? IndDest : (IndicadorDestinatarioNFSeRTC?)null;
        }

        #region Should Serialize
        /// <summary>Emite o destinatário nesta posição quando informado diretamente em infDPS.</summary>
#if INTEROP
        [ComVisible(false)]
#endif
        public bool ShouldSerializeDest() => destinatario.Dados != null;

        public bool ShouldSerializeCMotivoEmisTI() => !string.IsNullOrWhiteSpace(CMotivoEmisTI);

        /// <summary>Omite a finalidade quando ela não foi informada.</summary>
        public bool ShouldSerializeFinNFSe() => finNFSeInformada;

        public bool ShouldSerializeChNFSeRej() => !string.IsNullOrWhiteSpace(ChNFSeRej);
        #endregion Should Serialize

    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.Subst")]
    [ComVisible(true)]
#endif
    public class Subst
    {
        /// <summary>
        /// Chave de Acesso da NFS-e substituída
        /// </summary>
        [XmlElement("chSubstda")]
        public string chSubstda { get; set; }

        /// <summary>
        /// Código do motivo da substituição
        /// </summary>
        [XmlElement("cMotivo")]
        public CMotivoSubs CMotivo { get; set; }

        [XmlElement("xMotivo")]
        public string XMotivo { get; set; }
    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.Prest")]
    [ComVisible(true)]
#endif
    public class Prest
    {

        [XmlElement("CNPJ")]
        public string CNPJ { get; set; }

        [XmlElement("CPF")]
        public string CPF { get; set; }

        [XmlElement("NIF")]
        public string NIF { get; set; }

        [XmlElement("cNaoNIF")]
        public string CNaoNIF { get; set; }

        [XmlElement("CAEPF")]
        public string CAEPF { get; set; }

        [XmlElement("IM")]
        public string IM { get; set; }

        [XmlElement("xNome")]
        public string XNome { get; set; }

        [XmlElement("end")]
        public End End { get; set; }

        [XmlElement("fone")]
        public string Fone { get; set; }

        [XmlElement("email")]
        public string Email { get; set; }

        [XmlElement("regTrib")]
        public RegTrib RegTrib { get; set; }

        #region Should Serialize
        public bool ShouldSerializeCNPJ() => !string.IsNullOrWhiteSpace(CNPJ);
        public bool ShouldSerializeCPF() => !string.IsNullOrWhiteSpace(CPF);
        public bool ShouldSerializeNIF() => !string.IsNullOrWhiteSpace(NIF);
        public bool ShouldSerializeCNaoNIF() => !string.IsNullOrWhiteSpace(CNaoNIF);
        public bool ShouldSerializeCAEPF() => !string.IsNullOrWhiteSpace(CAEPF);
        public bool ShouldSerializexNome() => !string.IsNullOrWhiteSpace(XNome);
        public bool ShouldSerializeFone() => !string.IsNullOrWhiteSpace(Fone);
        public bool ShouldSerializeEmail() => !string.IsNullOrWhiteSpace(Email);

        public void ValidarDocUnico()
        {
            var count = 0;
            if (!string.IsNullOrWhiteSpace(CNPJ))
            {
                count++;
            }
            if (!string.IsNullOrWhiteSpace(CPF))
            {
                count++;
            }
            if (!string.IsNullOrWhiteSpace(NIF))
            {
                count++;
            }
            if (count != 1)
            {
                throw new Exception("Informe exatamente um: CNPJ, CPF, NIF ou cNaoNIF");
            }
        }

        #endregion Should Serialize

    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.End")]
    [ComVisible(true)]
#endif
    public class End
    {
        internal End Copiar()
        {
            var copia = (End)MemberwiseClone();
            copia.EndNac = EndNac?.Copiar();
            copia.EndExt = EndExt?.Copiar();
            return copia;
        }

        [XmlElement("endNac")]
        public EndNac EndNac { get; set; }

        [XmlElement("endExt")]
        public EndExt EndExt { get; set; }

        [XmlElement("xLgr")]
        public string XLgr { get; set; }

        [XmlElement("nro")]
        public string Nro { get; set; }

        [XmlElement("xCpl")]
        public string XCpl { get; set; }

        [XmlElement("xBairro")]
        public string XBairro { get; set; }

        #region Should Serialize
        public bool ShouldSerializeXCpl() => !string.IsNullOrWhiteSpace(XCpl);

        public void ValidarEndereco()
        {
            if ((EndNac == null && EndExt == null) || (EndNac != null && EndExt != null))
            {
                throw new Exception("Informe exatamente um endereço: endNac OU endExt");
            }
        }
        #endregion Should Serialize
    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.EndNac")]
    [ComVisible(true)]
#endif
    public class EndNac
    {
        internal EndNac Copiar() => (EndNac)MemberwiseClone();

        [XmlElement("cMun")]
        public int CMun { get; set; }

        [XmlElement("CEP")]
        public string CEP { get; set; }
    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.EndExt")]
    [ComVisible(true)]
#endif
    public class EndExt
    {
        internal EndExt Copiar() => (EndExt)MemberwiseClone();

        [XmlElement("cPais")]
        public string CPais { get; set; }

        [XmlElement("cEndPost")]
        public string CEndPost { get; set; }

        [XmlElement("xCidade")]
        public string XCidade { get; set; }

        [XmlElement("xEstProvReg")]
        public string XEstProvReg { get; set; }
    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.EndExtSimples")]
    [ComVisible(true)]
#endif
    public class EndExtSimples
    {
        [XmlElement("cEndPost")]
        public string CEndPost { get; set; }

        [XmlElement("xCidade")]
        public string XCidade { get; set; }

        [XmlElement("xEstProvReg")]
        public string XEstProvReg { get; set; }
    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.RegTrib")]
    [ComVisible(true)]
#endif
    public class RegTrib
    {
        [XmlElement("opSimpNac")]
        public OptSimplesNacional OpSimpNac { get; set; }

        [XmlElement("regApTribSN")]
#if INTEROP        
        public RegApTribSN RegApTribSN { get; set; } = (RegApTribSN)(-1);
#else
        public RegApTribSN? RegApTribSN { get; set; }
#endif

        [XmlElement("regEspTrib")]
        public RegEspTrib RegEspTrib { get; set; }

        #region Should Serialize
#if INTEROP        
        public bool ShouldSerializeRegApTribSN() => RegApTribSN != (RegApTribSN)(-1);
#else
        public bool ShouldSerializeRegApTribSN() => RegApTribSN.HasValue;
#endif

        #endregion Should Serialize
    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.Toma")]
    [ComVisible(true)]
#endif
    public class Toma
    {
        [XmlElement("CNPJ")]
        public string CNPJ { get; set; }

        [XmlElement("CPF")]
        public string CPF { get; set; }

        [XmlElement("NIF")]
        public string NIF { get; set; }

        [XmlElement("cNaoNIF")]
        public string CNaoNIF { get; set; }

        [XmlElement("CAEPF")]
        public string CAEPF { get; set; }

        [XmlElement("IM")]
        public string IM { get; set; }

        [XmlElement("xNome")]
        public string XNome { get; set; }

        [XmlElement("end")]
        public End End { get; set; }

        [XmlElement("fone")]
        public string Fone { get; set; }

        [XmlElement("email")]
        public string Email { get; set; }

        #region Should Serialize
        public bool ShouldSerializeCNPJ() => !string.IsNullOrWhiteSpace(CNPJ);
        public bool ShouldSerializeCPF() => !string.IsNullOrWhiteSpace(CPF);
        public bool ShouldSerializeNIF() => !string.IsNullOrWhiteSpace(NIF);
        public bool ShouldSerializeCNaoNIF() => !string.IsNullOrWhiteSpace(CNaoNIF);
        public bool ShouldSerializeCAEPF() => !string.IsNullOrWhiteSpace(CAEPF);
        public bool ShouldSerializexNome() => !string.IsNullOrWhiteSpace(XNome);
        public bool ShouldSerializeFone() => !string.IsNullOrWhiteSpace(Fone);
        public bool ShouldSerializeEmail() => !string.IsNullOrWhiteSpace(Email);
        public bool ShouldSerializeIM() => !string.IsNullOrWhiteSpace(IM);

        public void ValidarDocUnico()
        {
            var count = 0;
            if (!string.IsNullOrWhiteSpace(CNPJ))
            {
                count++;
            }
            if (!string.IsNullOrWhiteSpace(CPF))
            {
                count++;
            }
            if (!string.IsNullOrWhiteSpace(NIF))
            {
                count++;
            }
            if (count != 1)
            {
                throw new Exception("Informe exatamente um: CNPJ, CPF, NIF ou cNaoNIF");
            }
        }

        #endregion Should Serialize
    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.Interm")]
    [ComVisible(true)]
#endif
    public class Interm : Toma { }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.Serv")]
    [ComVisible(true)]
#endif
    public class Serv
    {
        [XmlElement("locPrest")]
        public LocPrest LocPrest { get; set; }

        [XmlElement("cServ")]
        public CServ CServ { get; set; }

        [XmlElement("comExt")]
        public ComExt ComExt { get; set; }

        [XmlElement("obra")]
        public Obra Obra { get; set; }

        [XmlElement("atvEvento")]
        public AtvEvento AtvEvento { get; set; }

        [XmlElement("infoCompl")]
        public InfoCompl InfoCompl { get; set; }

    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.LocPrest")]
    [ComVisible(true)]
#endif
    public class LocPrest
    {
        [XmlElement("cLocPrestacao")]
        public int CLocPrestacao { get; set; }

        [XmlElement("cPaisPrestacao")]
        public string CPaisPrestacao { get; set; }

        #region ShouldSerialize
        public bool ShouldSerializeCLocPrestacao() => CLocPrestacao > 0;
        public bool ShouldSerializeCPaisPrestacao() => !string.IsNullOrWhiteSpace(CPaisPrestacao);
        public void ValidarLocalPrestacao()
        {
            if ((CLocPrestacao == 0 && string.IsNullOrWhiteSpace(CPaisPrestacao)) || (CLocPrestacao > 0 && !string.IsNullOrWhiteSpace(CPaisPrestacao)))
            {
                throw new Exception("Informe exatamente um local de prestação: cLocPrestacao OU cPaisPrestacao");
            }
        }
        #endregion ShouldSerialize

    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.CServ")]
    [ComVisible(true)]
#endif
    public class CServ : IXmlSerializable
    {
        private const string CTribNacTag = "cTribNac";
        private const string CTribMunTag = "cTribMun";
        private const string CNBSTag = "cNBS";
        private const string CIntContribTag = "cIntContrib";
        private const string XDescServTag = "xDescServ";

        private static readonly string[] OrdemLegada = { CTribNacTag, CTribMunTag, XDescServTag, CNBSTag, CIntContribTag };
        private static readonly string[] OrdemAtual = { CTribNacTag, CTribMunTag, CNBSTag, CIntContribTag, XDescServTag };

        private bool? leiauteLegado;
        private string cTribNac;
        private string cTribMun;
        private string cNBS;
        private string cIntContrib;
        private string xDescServ;

        [XmlElement("cTribNac")]
        public string CTribNac
        {
            get => cTribNac;
            set => cTribNac = value;
        }

        [XmlElement("cTribMun")]
        public string CTribMun
        {
            get => cTribMun;
            set => cTribMun = value;
        }

        [XmlElement("cNBS")]
        public string CNBS
        {
            get => cNBS;
            set => cNBS = value;
        }

        [XmlElement("cIntContrib")]
        public string CIntContrib
        {
            get => cIntContrib;
            set => cIntContrib = value;
        }

        [XmlElement("xDescServ")]
        public string XDescServ
        {
            get => xDescServ;
            set => xDescServ = value;
        }

        #if INTEROP
        [ComVisible(false)]
        #endif
        public XmlSchema GetSchema() => null;

        #if INTEROP
        [ComVisible(false)]
        #endif
        public void ReadXml(XmlReader reader)
        {
            leiauteLegado = null;
            var elementosLidos = new List<string>();
            var elementoVazio = reader.IsEmptyElement;
            reader.ReadStartElement();

            if (elementoVazio)
            {
                return;
            }

            while (reader.MoveToContent() == XmlNodeType.Element)
            {
                switch (reader.LocalName)
                {
                    case CTribNacTag:
                        elementosLidos.Add(CTribNacTag);
                        CTribNac = reader.ReadElementContentAsString();
                        break;
                    case CTribMunTag:
                        elementosLidos.Add(CTribMunTag);
                        CTribMun = reader.ReadElementContentAsString();
                        break;
                    case CNBSTag:
                        elementosLidos.Add(CNBSTag);
                        CNBS = reader.ReadElementContentAsString();
                        break;
                    case CIntContribTag:
                        elementosLidos.Add(CIntContribTag);
                        CIntContrib = reader.ReadElementContentAsString();
                        break;
                    case XDescServTag:
                        elementosLidos.Add(XDescServTag);
                        XDescServ = reader.ReadElementContentAsString();
                        break;
                    default:
                        reader.Skip();
                        break;
                }
            }

            reader.ReadEndElement();

            var indiceXDescServ = elementosLidos.IndexOf(XDescServTag);
            var indiceCNBS = elementosLidos.IndexOf(CNBSTag);
            if (indiceXDescServ >= 0 && indiceCNBS >= 0)
            {
                leiauteLegado = indiceXDescServ < indiceCNBS;
            }
        }

        #if INTEROP
        [ComVisible(false)]
        #endif
        public void WriteXml(XmlWriter writer)
        {
            var ordem = leiauteLegado.GetValueOrDefault(true) ? OrdemLegada : OrdemAtual;
            foreach (var nome in ordem)
            {
                if (DeveSerializar(nome))
                {
                    writer.WriteElementString(nome, ObterValor(nome));
                }
            }
        }

        internal void DefinirLeiauteLegado(bool valor)
        {
            if (!leiauteLegado.HasValue)
            {
                leiauteLegado = valor;
            }
        }

        private bool DeveSerializar(string nome)
        {
            switch (nome)
            {
                case CTribNacTag:
                    return CTribNac != null;
                case CTribMunTag:
                    return ShouldSerializeCTribMun();
                case CNBSTag:
                    return ShouldSerializeCNBS();
                case CIntContribTag:
                    return ShouldSerializeCIntContrib();
                case XDescServTag:
                    return XDescServ != null;
                default:
                    return false;
            }
        }

        private string ObterValor(string nome)
        {
            switch (nome)
            {
                case CTribNacTag:
                    return CTribNac;
                case CTribMunTag:
                    return CTribMun;
                case CNBSTag:
                    return CNBS;
                case CIntContribTag:
                    return CIntContrib;
                case XDescServTag:
                    return XDescServ;
                default:
                    return null;
            }
        }

        #region Should Serialize
        public bool ShouldSerializeCTribMun() => !string.IsNullOrWhiteSpace(CTribMun);
        public bool ShouldSerializeCIntContrib() => !string.IsNullOrWhiteSpace(CIntContrib);
        public bool ShouldSerializeCNBS() => !string.IsNullOrWhiteSpace(CNBS);
        #endregion Should Serialize
    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.ComExt")]
    [ComVisible(true)]
#endif
    public class ComExt
    {
        private bool? usarLeiauteLegado;
        private bool? usarLeiauteLegadoNaLeitura;
        private bool valorServicoMoedaLido;
        private double? valorServicoMoedaNumerico;
        private decimal? valorServicoMoedaXml;
        private int? codigoMdPrestacao;
        private ModoPrestacaoNFSe modoPrestacao;

        /// <summary>Modo de prestação com o significado correspondente ao leiaute selecionado.</summary>
        [XmlIgnore]
        public ModoPrestacaoNFSe MdPrestacao
        {
            get
            {
                switch (codigoMdPrestacao)
                {
                    case null:
                        return modoPrestacao;
                    case 0:
                    case 1:
                    case 2:
                        return (ModoPrestacaoNFSe)codigoMdPrestacao.Value;
                    case 3:
                        return UsarLeiauteLegadoNaLeitura
                            ? ModoPrestacaoNFSe.PresencaComercialExteriorLegada
                            : ModoPrestacaoNFSe.MovimentoTemporarioPessoasFisicas;
                    case 4:
                        return UsarLeiauteLegadoNaLeitura
                            ? ModoPrestacaoNFSe.MovimentoTemporarioPessoasFisicas
                            : ModoPrestacaoNFSe.ConsumoExterior;
                    case 5 when !UsarLeiauteLegadoNaLeitura:
                        return ModoPrestacaoNFSe.ConsumoConcomitante;
                    default:
                        throw new InvalidOperationException("Código de mdPrestacao inválido para o leiaute de comércio exterior selecionado.");
                }
            }
            set
            {
                modoPrestacao = value;
                codigoMdPrestacao = null;
            }
        }

        /// <summary>Código de mdPrestacao no XML para o leiaute selecionado.</summary>
        [XmlElement("mdPrestacao")]
#if INTEROP
        [ComVisible(false)]
#endif
        public string MdPrestacaoField
        {
            get
            {
                var modo = MdPrestacao;
                switch (modo)
                {
                    case ModoPrestacaoNFSe.Desconhecido:
                    case ModoPrestacaoNFSe.Transfronteirico:
                    case ModoPrestacaoNFSe.ConsumoBrasil:
                        return ((int)modo).ToString(CultureInfo.InvariantCulture);
                    case ModoPrestacaoNFSe.PresencaComercialExteriorLegada when UsarLeiauteLegado:
                        return "3";
                    case ModoPrestacaoNFSe.MovimentoTemporarioPessoasFisicas:
                        return UsarLeiauteLegado ? "4" : "3";
                    case ModoPrestacaoNFSe.ConsumoExterior when !UsarLeiauteLegado:
                        return "4";
                    case ModoPrestacaoNFSe.ConsumoConcomitante when !UsarLeiauteLegado:
                        return "5";
                    default:
                        throw new InvalidOperationException("O modo de prestação informado não possui código no leiaute de comércio exterior selecionado.");
                }
            }
            set
            {
                if (value == null || value.Length != 1 || value[0] < '0' || value[0] > '5')
                {
                    throw new FormatException($"Código '{value}' inválido para a tag <mdPrestacao> do grupo <comExt>. Informe um código de 0 a 5.");
                }

                codigoMdPrestacao = value[0] - '0';
            }
        }

        [XmlElement("vincPrest")]
        public VinculoEntrePartes VincPrest { get; set; }

        [XmlElement("tpMoeda")]
        public string TpMoeda { get; set; }

        /// <summary>Número da fatura ou do documento que comprova a transação.</summary>
        [XmlElement("nFatura")]
        public string NFatura { get; set; }

        /// <summary>Valor da fatura na moeda informada em TpMoeda. No COM, decimal.MinValue representa ausência.</summary>
        [XmlIgnore]
#if INTEROP
        public decimal VFatura { get; set; } = decimal.MinValue;
#else
        public decimal? VFatura { get; set; }
#endif

        /// <summary>Representação XML do valor da fatura.</summary>
        [XmlElement("vFatura")]
        public string VFaturaField
        {
            get =>
#if INTEROP
                VFatura.ToString("F2", CultureInfo.InvariantCulture);
#else
                VFatura?.ToString("F2", CultureInfo.InvariantCulture);
#endif
            set => VFatura = XmlConvert.ToDecimal(value);
        }

        /// <summary>Valor do serviço em moeda estrangeira no leiaute anterior.</summary>
        [XmlIgnore]
        public double vServMoeda
        {
            get => valorServicoMoedaNumerico ?? (double)valorServicoMoedaXml.GetValueOrDefault();
            set
            {
                valorServicoMoedaNumerico = value;
                valorServicoMoedaXml = null;
            }
        }

        /// <summary>Representação histórica do valor do serviço em moeda estrangeira.</summary>
        [XmlElement("vServMoeda")]
        public string vServMoedaField
        {
            get => valorServicoMoedaNumerico.HasValue
                ? FormatarValorServico(valorServicoMoedaNumerico.Value)
                : valorServicoMoedaXml?.ToString("F2", CultureInfo.InvariantCulture);
            set
            {
                valorServicoMoedaXml = value == null ? (decimal?)null : XmlConvert.ToDecimal(value);
                valorServicoMoedaNumerico = null;
            }
        }

        private static string FormatarValorServico(double valor)
        {
            var cultura = CultureInfo.InvariantCulture;

            // No .NET Framework, a formatação direta de double com F2 pode perder
            // centavos em valores grandes. G17 mantém a precisão do valor recebido.
            return decimal.TryParse(valor.ToString("G17", cultura), NumberStyles.Float, cultura, out var valorDecimal)
                ? valorDecimal.ToString("F2", cultura)
                : valor.ToString("F2", cultura);
        }

        /// <summary>Controla a presença de vServMoeda em XML e registra sua ocorrência durante a leitura.</summary>
        [XmlIgnore]
#if INTEROP
        [ComVisible(false)]
#endif
        public bool vServMoedaFieldSpecified
        {
            get => UsarLeiauteLegado;
            set => valorServicoMoedaLido = value;
        }

        [XmlElement("mecAFComexP")]
        public MecAFComexP MecAFComexP { get; set; }

        [XmlElement("mecAFComexT")]
        public MecAFComexT MecAFComexT { get; set; }

        [XmlElement("movTempBens")]
        public MovTempBens MovTempBens { get; set; }

        /// <summary>Número da declaração de importação no leiaute anterior, para identificadores numéricos.</summary>
        [XmlIgnore]
        public int NDI
        {
            get => int.TryParse(NDIField, NumberStyles.Integer, CultureInfo.InvariantCulture, out var numero) ? numero : 0;
            set => NDIField = value > 0 ? value.ToString(CultureInfo.InvariantCulture) : null;
        }

        /// <summary>Número do registro de exportação no leiaute anterior, para identificadores numéricos.</summary>
        [XmlIgnore]
        public int NRE
        {
            get => int.TryParse(NREField, NumberStyles.Integer, CultureInfo.InvariantCulture, out var numero) ? numero : 0;
            set => NREField = value > 0 ? value.ToString(CultureInfo.InvariantCulture) : null;
        }

        /// <summary>Identificador da declaração de importação no leiaute anterior, preservado como texto.</summary>
        [XmlElement("nDI")]
        public string NDIField { get; set; }

        /// <summary>Identificador do registro de exportação no leiaute anterior, preservado como texto.</summary>
        [XmlElement("nRE")]
        public string NREField { get; set; }

        /// <summary>Número da Declaração Única de Importação.</summary>
        [XmlElement("nDUIMP")]
        public string NDUIMP { get; set; }

        /// <summary>Número da Declaração Única de Exportação.</summary>
        [XmlElement("nDUE")]
        public string NDUE { get; set; }

        [XmlElement("mdic")]
        public int MDic { get; set; }

        /// <summary>Número do contrato de câmbio ou do documento que comprova o pagamento.</summary>
        [XmlElement("nContCambio")]
        public string NContCambio { get; set; }

        /// <summary>
        /// Seleciona o leiaute anterior para gerar o grupo. Por padrão, segue o leiaute
        /// identificado ou selecionado na leitura.
        /// </summary>
        [XmlIgnore]
        public bool UsarLeiauteLegado
        {
            get => usarLeiauteLegado ?? UsarLeiauteLegadoNaLeitura;
            set => usarLeiauteLegado = value;
        }

        /// <summary>
        /// Interpreta o código lido segundo o leiaute anterior. Por padrão, vServMoeda
        /// presente no XML de origem identifica esse leiaute. Defina antes de consultar MdPrestacao
        /// caso conheça o leiaute da origem.
        /// </summary>
        [XmlIgnore]
        public bool UsarLeiauteLegadoNaLeitura
        {
            get => usarLeiauteLegadoNaLeitura ?? valorServicoMoedaLido;
            set => usarLeiauteLegadoNaLeitura = value;
        }

        #region Should Serialize
        /// <summary>Emite o número da fatura somente no leiaute atual.</summary>
        public bool ShouldSerializeNFatura() => !UsarLeiauteLegado;

        /// <summary>Emite o valor da fatura quando informado no leiaute atual.</summary>
        public bool ShouldSerializeVFaturaField() => !UsarLeiauteLegado &&
#if INTEROP
            VFatura != decimal.MinValue;
#else
            VFatura.HasValue;
#endif
        /// <summary>Emite e exige o valor do serviço no leiaute anterior.</summary>
        public bool ShouldSerializevServMoedaField()
        {
            if (UsarLeiauteLegado && !valorServicoMoedaNumerico.HasValue && !valorServicoMoedaXml.HasValue)
            {
                throw new InvalidOperationException("Informe a tag <vServMoeda> do grupo <comExt> para gerar no leiaute legado.");
            }

            return UsarLeiauteLegado;
        }
        public bool ShouldSerializeNDI() => UsarLeiauteLegado && !string.IsNullOrEmpty(NDIField);
        public bool ShouldSerializeNRE() => UsarLeiauteLegado && !string.IsNullOrEmpty(NREField);
        public bool ShouldSerializeNDIField() => ShouldSerializeNDI();
        public bool ShouldSerializeNREField() => ShouldSerializeNRE();
        public bool ShouldSerializeNDUIMP() => !UsarLeiauteLegado;
        public bool ShouldSerializeNDUE() => !UsarLeiauteLegado;
        public bool ShouldSerializeNContCambio() => !UsarLeiauteLegado;
        public bool ShouldSerializeMDic() => true;
        #endregion Should Serialize

    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.LSAPPU")]
    [ComVisible(true)]
#endif
    public class LSADPPU
    {
        [XmlElement("categ")]
        public int Categ { get; set; }

        [XmlElement("objeto")]
        public int Objeto { get; set; }

        [XmlElement("extensao")]
        public int Extensao { get; set; }

        [XmlElement("nPostes")]
        public int NPostes { get; set; }

        #region Should Serialize
        public bool ShouldSerializeExtensao() => Extensao > 0;
        public bool ShouldSerializeNPostes() => NPostes > 0;
        #endregion Should Serialize
    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.Obra")]
    [ComVisible(true)]
#endif
    public class Obra
    {
        [XmlElement("inscImobFisc")]
        public int InscImobFisc { get; set; }

        [XmlElement("cObra")]
        public string CObra { get; set; }

        [XmlElement("cCIB")]
        public string CCIB { get; set; }

        [XmlElement("end")]
        public ServEnd End { get; set; }

        #region Should Serialize
        public bool ShouldSerializeInscImobFisc() => InscImobFisc > 0;
        public bool ShouldSerializeCObra() => !string.IsNullOrWhiteSpace(CObra);
        public bool ShouldSerializeCCIB() => !string.IsNullOrWhiteSpace(CCIB);

        public void ValidarEscolhaCObraCCIBEnd()
        {
            int count = 0;
            if (!string.IsNullOrWhiteSpace(CObra)) count++;
            if (!string.IsNullOrWhiteSpace(CCIB)) count++;
            if (End != null) count++;
            if (count != 1)
                throw new Exception("Obra: informe exatamente um dos campos: cObra, cCIB ou end.");
        }
        #endregion Should Serialize
    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.AtvEvento")]
    [ComVisible(true)]
#endif
    public class AtvEvento
    {
        [XmlElement("xNome")]
        public string XNome { get; set; }

        [XmlIgnore]
#if INTEROP
        public DateTime DtIni { get; set; }
#else
        public DateTimeOffset DtIni { get; set; }
#endif
        /// <summary>
        /// Data em que se iniciou a prestação do serviço
        /// </summary>
        [XmlElement("dtIni")]
        public string DtIniField
        {
#if INTEROP
            get => DtIni.ToString("yyyy-MM-dd");
            set => DtIni = DateTime.ParseExact(value, "yyyy-MM-dd", System.Globalization.CultureInfo.InvariantCulture);
#else
            get => DtIni.ToString("yyyy-MM-dd");
            set => DtIni = DateTimeOffset.ParseExact(value, "yyyy-MM-dd", System.Globalization.CultureInfo.InvariantCulture);
#endif
        }

        [XmlIgnore]
#if INTEROP
        public DateTime DtFim { get; set; }
#else
        public DateTimeOffset DtFim { get; set; }
#endif
        /// <summary>
        /// Data em que se iniciou a prestação do serviço
        /// </summary>
        [XmlElement("dtFim")]
        public string DtFimField
        {
#if INTEROP
            get => DtFim.ToString("yyyy-MM-dd");
            set => DtFim = DateTime.ParseExact(value, "yyyy-MM-dd", System.Globalization.CultureInfo.InvariantCulture);
#else
            get => DtFim.ToString("yyyy-MM-dd");
            set => DtFim = DateTimeOffset.ParseExact(value, "yyyy-MM-dd", System.Globalization.CultureInfo.InvariantCulture);
#endif
        }

        /// <summary>Código IBGE do município de realização do evento.</summary>
        [XmlElement("cMun")]
        public int CMun { get; set; }

        /// <summary>Emite o código do município quando informado.</summary>
        public bool ShouldSerializeCMun() => CMun > 0;

        [XmlElement("idAtvEvt")]
        public string IdAtvEvt { get; set; }

        [XmlElement("end")]
        public ServEnd End { get; set; }

    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.ServEnd")]
    [ComVisible(true)]
#endif
    public class ServEnd
    {
        [XmlElement("CEP")]
        public string CEP { get; set; }

        [XmlElement("endExt")]
        public EndExtSimples EndExt { get; set; }

        [XmlElement("xLgr")]
        public string XLgr { get; set; }

        [XmlElement("nro")]
        public string Nro { get; set; }

        [XmlElement("xCpl")]
        public string XCpl { get; set; }

        [XmlElement("xBairro")]
        public string XBairro { get; set; }

        #region Should Serialize
        public bool ShouldSerializeCEP() => !string.IsNullOrWhiteSpace(CEP);
        public bool ShouldSerializeXCpl() => !string.IsNullOrWhiteSpace(XCpl);

        public void ValidarCEPEndExt()
        {
            if ((CEP == null && EndExt == null) || (CEP != null && EndExt != null))
            {
                throw new Exception("Informe exatamente um endereço: CEP OU endExt");
            }
        }
        #endregion Should Serialize
    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.ExplRod")]
    [ComVisible(true)]
#endif
    public class ExplRod
    {
        [XmlElement("categVeic")]
        public CategVeic CategVeic { get; set; }

        [XmlElement("nEixos")]
        public int NEixos { get; set; }

        [XmlElement("rodagem")]
        public string Rodagem { get; set; }

        [XmlElement("sentido")]
        public string Sentido { get; set; }

        [XmlElement("placa")]
        public string Placa { get; set; }

        [XmlElement("codAcessoPed")]
        public string CodAcessoPed { get; set; }

        [XmlElement("codContrato")]
        public string CodContrato { get; set; }
    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.InfoCompl")]
    [ComVisible(true)]
#endif
    public class InfoCompl
    {
        [XmlElement("idDocTec")]
        public string IdDocTec { get; set; }

        [XmlElement("docRef")]
        public string DocRef { get; set; }

        [XmlElement("xPed")]  // Campo novo
        public string XPed { get; set; }

        [XmlElement("gItemPed")]  // Campo novo
        public GItemPed GItemPed { get; set; }

        [XmlElement("xInfComp")]  // Renomear de xInfoComp para xInfComp
        public string XInfComp { get; set; }

        #region Should Serialize
        public bool ShouldSerializeIdDocTec() => !string.IsNullOrWhiteSpace(IdDocTec);
        public bool ShouldSerializeDocRef() => !string.IsNullOrWhiteSpace(DocRef);
        public bool ShouldSerializeXInfComp() => !string.IsNullOrWhiteSpace(XInfComp);
        public bool ShouldSerializeXPed() => !string.IsNullOrWhiteSpace(XPed);
        #endregion Should Serialize
    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.GItemPed")]
    [ComVisible(true)]
#endif
    public class GItemPed
    {
        [XmlElement("xItemPed")]
        public List<string> XItemPed { get; set; }

#if INTEROP
        /// <summary>
        /// Adiciona um novo item do pedido à lista
        /// </summary>
        /// <param name="item">Item do pedido</param>
        public void AddXItemPed(string item)
        {
            if (XItemPed == null)
            {
                XItemPed = new List<string>();
            }
            XItemPed.Add(item);
        }

        /// <summary>
        /// Retorna um item do pedido da lista pelo index informado
        /// </summary>
        /// <param name="index">Index da lista a ser retornado</param>
        /// <returns>Item do pedido no index passado por parâmetro</returns>
        public string GetXItemPed(int index)
        {
            if ((XItemPed?.Count ?? 0) == 0)
            {
                return default;
            }
            return XItemPed[index];
        }

        /// <summary>
        /// Retorna a quantidade de elementos na lista
        /// </summary>
        public int GetXItemPedCount => (XItemPed != null ? XItemPed.Count : 0);
#endif
    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.Valores")]
    [ComVisible(true)]
#endif
    public class Valores
    {
        [XmlElement("vServPrest")]
        public VServPrest VServPrest { get; set; }

        [XmlElement("vDescCondIncond")]
        public VDescCondIncond vDescCondIncond { get; set; }

        /// <summary>
        /// Dedução/redução do leiaute histórico. Para o schema atualizado, preencha VAjusteBC.
        /// Não há conversão automática entre os domínios de documentos antigos e novos.
        /// </summary>
        [XmlElement("vDedRed")]
        public VDedRed VDedRed { get; set; }

        /// <summary>
        /// Ajustes da base de cálculo. Substitui vDedRed no leiaute atualizado.
        /// </summary>
        [XmlElement("vAjusteBC")]
        public VAjusteBC VAjusteBC { get; set; }

        [XmlElement("trib")]
        public Trib Trib { get; set; }

        #region Should Serialize

        public bool ShouldSerializeVDedRed() => VDedRed?.TemOpcaoInformada() == true;

        #endregion Should Serialize
    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.VServPrest")]
    [ComVisible(true)]
#endif
    public class VServPrest
    {
        [XmlIgnore]
        public double VReceb { get; set; }

        [XmlElement("vReceb")]
        public string VRecebField
        {
            get => VReceb.ToString("F2", CultureInfo.InvariantCulture);
            set => VReceb = Converter.ToDouble(value);
        }

        [XmlIgnore]
        public double VServ { get; set; }

        [XmlElement("vServ")]
        public string VServField
        {
            get => VServ.ToString("F2", CultureInfo.InvariantCulture);
            set => VServ = Converter.ToDouble(value);
        }

        #region Should Serialize
        public bool ShouldSerializeVRecebField() => VReceb > 0;
        #endregion Should Serialize
    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.VDescCondIncond")]
    [ComVisible(true)]
#endif
    public class VDescCondIncond
    {
        [XmlIgnore]
        public double VDescIncond { get; set; }

        [XmlElement("vDescIncond")]
        public string VDescIncondField
        {
            get => VDescIncond.ToString("F2", CultureInfo.InvariantCulture);
            set => VDescIncond = Converter.ToDouble(value);
        }

        [XmlIgnore]
        public double VDescCond { get; set; }

        [XmlElement("vDescCond")]
        public string VDescCondField
        {
            get => VDescCond.ToString("F2", CultureInfo.InvariantCulture);
            set => VDescCond = Converter.ToDouble(value);
        }

        #region Should Serialize
        public bool ShouldSerializeVDescIncondField() => VDescIncond > 0;
        public bool ShouldSerializeVDescCondField() => VDescCond > 0;
        #endregion Should Serialize
    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.VDedRed")]
    [ComVisible(true)]
#endif
    public class VDedRed
    {
        [XmlIgnore]
        public double PDR { get; set; }

        [XmlElement("pDR")]
        public string PDRField
        {
            get => PDR.ToString("F2", CultureInfo.InvariantCulture);
            set => PDR = Converter.ToDouble(value);
        }

        [XmlIgnore]
        public double VDR { get; set; }

        [XmlElement("vDR")]
        public string VDRField
        {
            get => VDR.ToString("F2", CultureInfo.InvariantCulture);
            set => VDR = Converter.ToDouble(value);
        }

        [XmlElement("documentos")]
        public Documentos Documentos { get; set; }

        #region Should Serialize

        private bool HasDocumentos() => Documentos?.DocDedRed?.Count > 0;

        internal bool TemOpcaoInformada() => PDR > 0 || VDR > 0 || HasDocumentos();

        private void ValidarPreenchimento()
        {
            if (PDR > 0 && VDR > 0 && !HasDocumentos())
            {
                throw new InvalidOperationException("O grupo <vDedRed> da NFS-e Nacional aceita somente uma opção entre <pDR>, <vDR> ou <documentos>. Não informe <pDR> e <vDR> simultaneamente.");
            }
        }

        public bool ShouldSerializePDRField()
        {
            ValidarPreenchimento();
            return PDR > 0 && VDR <= 0 && !HasDocumentos();
        }

        public bool ShouldSerializeVDRField()
        {
            ValidarPreenchimento();
            return VDR > 0 && PDR <= 0 && !HasDocumentos();
        }

        public bool ShouldSerializeDocumentos() => HasDocumentos();

        #endregion Should Serialize
    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.Documentos")]
    [ComVisible(true)]
#endif
    public class Documentos
    {
        [XmlElement("docDedRed")]
        public List<DocDedRed> DocDedRed { get; set; }

#if INTEROP
        /// <summary>
        /// Adiciona um novo documento de dedução/redução à lista
        /// </summary>
        /// <param name="item">Documento de dedução/redução</param>
        public void AddDocDedRed(DocDedRed item)
        {
            if (DocDedRed == null)
            {
                DocDedRed = new List<DocDedRed>();
            }
            DocDedRed.Add(item);
        }

        /// <summary>
        /// Retorna um documento de dedução/redução da lista pelo index informado
        /// </summary>
        /// <param name="index">Index da lista a ser retornado</param>
        /// <returns>Documento de dedução/redução no index passado por parâmetro</returns>
        public DocDedRed GetDocDedRed(int index)
        {
            if ((DocDedRed?.Count ?? 0) == 0)
            {
                return default;
            }
            return DocDedRed[index];
        }

        /// <summary>
        /// Retorna a quantidade de elementos na lista
        /// </summary>
        public int GetDocDedRedCount => (DocDedRed != null ? DocDedRed.Count : 0);
#endif
    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.DocDedRed")]
    [ComVisible(true)]
#endif
    public class DocDedRed
    {
        [XmlElement("chNFSe")]
        public string ChNFSe { get; set; }

        [XmlElement("chNFe")]
        public string ChNFe { get; set; }

        [XmlElement("NFSeMun")]
        public NFSeMun NFSeMun { get; set; }

        [XmlElement("NFNFS")]
        public NFNFS NFNFS { get; set; }

        [XmlElement("nDocFisc")]
        public string NDocFisc { get; set; }

        [XmlElement("nDoc")]
        public string NDoc { get; set; }

        [XmlElement("tpDedRed")]
        public TipoDeducaoReducao TpDedRed { get; set; }

        [XmlElement("xDescOutDed")]
        public string XDescOutDed { get; set; }

        [XmlIgnore]
#if INTEROP
        public DateTime DtEmiDoc { get; set; }
#else
        public DateTimeOffset DtEmiDoc { get; set; }
#endif
        [XmlElement("dtEmiDoc")]
        public string DtEmiDocField
        {
#if INTEROP
            get => DtEmiDoc.ToString("yyyy-MM-dd");
            set => DtEmiDoc = DateTime.ParseExact(value, "yyyy-MM-dd", System.Globalization.CultureInfo.InvariantCulture);
#else
            get => DtEmiDoc.ToString("yyyy-MM-dd");
            set => DtEmiDoc = DateTimeOffset.ParseExact(value, "yyyy-MM-dd", System.Globalization.CultureInfo.InvariantCulture);
#endif
        }

        [XmlIgnore]
        public double VDedutivelRedutivel { get; set; }

        [XmlElement("vDedutivelRedutivel")]
        public string VDedutivelRedutivelField
        {
            get => VDedutivelRedutivel.ToString("F2", CultureInfo.InvariantCulture);
            set => VDedutivelRedutivel = Converter.ToDouble(value);
        }

        [XmlIgnore]
        public double VDeducaoReducao { get; set; }

        [XmlElement("vDeducaoReducao")]
        public string VDeducaoReducaoField
        {
            get => VDeducaoReducao.ToString("F2", CultureInfo.InvariantCulture);
            set => VDeducaoReducao = Converter.ToDouble(value);
        }

        [XmlElement("fornec")]
        public Fornec Fornec { get; set; }

        #region Should Serialize
        public bool ShouldSerializeChNFSe() => !string.IsNullOrWhiteSpace(ChNFSe);
        public bool ShouldSerializeChNFe() => !string.IsNullOrWhiteSpace(ChNFe);
        public bool ShouldSerializeXDescOutDed() => !string.IsNullOrWhiteSpace(XDescOutDed);

        public void ValidarChaves()
        {
            if ((string.IsNullOrWhiteSpace(ChNFSe) && string.IsNullOrWhiteSpace(ChNFe)) || (!string.IsNullOrWhiteSpace(ChNFSe) && !string.IsNullOrWhiteSpace(ChNFe)))
            {
                throw new Exception("Informe exatamente uma chave: chNFSe OU chNFe");
            }
        }
        public void ValidarEscolhaNota()
        {
            int count = 0;
            if (NFSeMun != null) count++;
            if (NFNFS != null) count++;
            if (count != 1)
                throw new Exception("DocDedRed: informe exatamente um dos grupos: NFSeMun ou NFNFS");
        }
        #endregion Should Serialize
    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.NFSeMun")]
    [ComVisible(true)]
#endif
    public class NFSeMun
    {
        [XmlElement("cMunNFSeMun")]
        public int CMunNFSeMun { get; set; }

        [XmlElement("nNFSeMun")]
        public string NNFSeMun { get; set; }

        [XmlElement("cVerifNFSeMun")]
        public string CVerifNFSeMun { get; set; }
    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.NFNFS")]
    [ComVisible(true)]
#endif
    public class NFNFS
    {
        [XmlElement("nNFS")]
        public string NNFS { get; set; }

        [XmlElement("modNFS")]
        public string ModNFS { get; set; }

        [XmlElement("serieNFS")]
        public string SerieNFS { get; set; }
    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.Fornec")]
    [ComVisible(true)]
#endif
    public class Fornec : Toma { }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.Trib")]
    [ComVisible(true)]
#endif
    public class Trib
    {
        [XmlElement("tribMun")]
        public TribMun TribMun { get; set; }

        [XmlElement("tribFed")]
        public TribFed TribFed { get; set; }

        [XmlElement("totTrib")]
        public TotTrib TotTrib { get; set; }

    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.TribMun")]
    [ComVisible(true)]
#endif
    public class TribMun
    {
        [XmlElement("tribISSQN")]
        public TribISSQN TribISSQN { get; set; }

        [XmlElement("cPaisResult")]
        public string CPaisResult { get; set; }

        [XmlElement("tpImunidade")]
        public TipoImunidadeISSQN? TpImunidade { get; set; }

        [XmlElement("exigSusp")]
        public ExigSusp ExigSusp { get; set; }

        [XmlElement("BM")]
        public BM BM { get; set; }

        [XmlElement("tpRetISSQN")]
        public TipoRetencaoISSQN TpRetISSQN { get; set; }

        [XmlIgnore]
        public double PAliq { get; set; }

        [XmlElement("pAliq")]
        public string PAliqField
        {
            get => PAliq.ToString("F2", CultureInfo.InvariantCulture);
            set => PAliq = Converter.ToDouble(value);
        }


        #region Should Serialize
        public bool ShouldSerializeCPaisResult() => !string.IsNullOrWhiteSpace(CPaisResult);
        public bool ShouldSerializeTpImunidade() => TpImunidade.HasValue;
        public bool ShouldSerializePAliqField() => PAliq > 0;

        #endregion Should Serialize


    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.BM")]
    [ComVisible(true)]
#endif
    public class BM
    {
        [XmlElement("nBM")]
        public string NBM { get; set; }

        [XmlIgnore]
        public double VRedBCBM { get; set; }

        [XmlElement("vRedBCBM")]
        public string VRedBCBMField
        {
            get => VRedBCBM.ToString("F2", CultureInfo.InvariantCulture);
            set => VRedBCBM = Converter.ToDouble(value);
        }

        [XmlIgnore]
        public double PRedBCBM { get; set; }

        [XmlElement("pRedBCBM")]
        public string PRedBCBMField
        {
            get => PRedBCBM.ToString("F2", CultureInfo.InvariantCulture);
            set => PRedBCBM = Converter.ToDouble(value);
        }
    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.ExigSusp")]
    [ComVisible(true)]
#endif
    public class ExigSusp
    {
        [XmlElement("tpSusp")]
        public TipoExigibilidadeSuspensa TpSusp { get; set; }

        [XmlElement("nProcesso")]
        public string NProcesso { get; set; }
    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.TribFed")]
    [ComVisible(true)]
#endif
    public class TribFed
    {
        [XmlElement("piscofins")]
        public PISCOFINS PISCOFINS { get; set; }

        [XmlIgnore]
        public double VRetCP { get; set; }

        [XmlElement("vRetCP")]
        public string VRetCPField
        {
            get => VRetCP.ToString("F2", CultureInfo.InvariantCulture);
            set => VRetCP = Converter.ToDouble(value);
        }

        [XmlIgnore]
        public double VRetIRRF { get; set; }

        [XmlElement("vRetIRRF")]
        public string VRetIRRFField
        {
            get => VRetIRRF.ToString("F2", CultureInfo.InvariantCulture);
            set => VRetIRRF = Converter.ToDouble(value);
        }

        [XmlIgnore]
        public double VRetCSLL { get; set; }

        [XmlElement("vRetCSLL")]
        public string VRetCSLLField
        {
            get => VRetCSLL.ToString("F2", CultureInfo.InvariantCulture);
            set => VRetCSLL = Converter.ToDouble(value);
        }

        #region Should Serialize
        public bool ShouldSerializeVRetCPField() => VRetCP > 0;
        public bool ShouldSerializeVRetIRRFField() => VRetIRRF > 0;
        public bool ShouldSerializeVRetCSLLField() => VRetCSLL > 0;
        #endregion Should Serialize
    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.PISCOFINS")]
    [ComVisible(true)]
#endif
    public class PISCOFINS
    {
        [XmlElement("CST")]
        public string CST { get; set; }

        [XmlIgnore]
        public double VBCPisCofins { get; set; }

        [XmlElement("vBCPisCofins")]
        public string VBCPisCofinsField
        {
            get => VBCPisCofins.ToString("F2", CultureInfo.InvariantCulture);
            set => VBCPisCofins = Converter.ToDouble(value);
        }

        [XmlIgnore]
        public double PAliqPis { get; set; }

        [XmlElement("pAliqPis")]
        public string PAliqPisField
        {
            get => PAliqPis.ToString("F2", CultureInfo.InvariantCulture);
            set => PAliqPis = Converter.ToDouble(value);
        }

        [XmlIgnore]
        public double PAliqCofins { get; set; }

        [XmlElement("pAliqCofins")]
        public string PAliqCofinsField
        {
            get => PAliqCofins.ToString("F2", CultureInfo.InvariantCulture);
            set => PAliqCofins = Converter.ToDouble(value);
        }

        [XmlIgnore]
        public double VPis { get; set; }

        [XmlElement("vPis")]
        public string VPisField
        {
            get => VPis.ToString("F2", CultureInfo.InvariantCulture);
            set => VPis = Converter.ToDouble(value);
        }

        [XmlIgnore]
        public double VCofins { get; set; }

        [XmlElement("vCofins")]
        public string VCofinsField
        {
            get => VCofins.ToString("F2", CultureInfo.InvariantCulture);
            set => VCofins = Converter.ToDouble(value);
        }

        [XmlElement("tpRetPisCofins")]
#if INTEROP
        public TipoRetPisCofins TpRetPisCofins { get; set; } = (TipoRetPisCofins)(-1);
#else
        public TipoRetPisCofins? TpRetPisCofins { get; set; }
#endif

        #region Should Serialize
        public bool ShouldSerializeVBCPisCofinsField() => VBCPisCofins > 0;
        public bool ShouldSerializePAliqPisField() => PAliqPis > 0;
        public bool ShouldSerializePAliqCofinsField() => PAliqCofins > 0;
        public bool ShouldSerializeVPisField() => VPis > 0;
        public bool ShouldSerializeVCofinsField() => VCofins > 0;

#if INTEROP
        public bool ShouldSerializeTpRetPisCofins() => TpRetPisCofins != (TipoRetPisCofins)(-1);
#else
        public bool ShouldSerializeTpRetPisCofins() => TpRetPisCofins != null;
#endif

        #endregion Should Serialize
    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.TotTrib")]
    [ComVisible(true)]
#endif
    public class TotTrib
    {
        private int? indTotTrib;

        [XmlElement("vTotTrib")]
        public VTotTrib VTotTrib { get; set; }

        [XmlElement("pTotTrib")]
        public PTotTrib PTotTrib { get; set; }

        /// <summary>
        /// Indicador de informação do total de tributos. Informe zero para declarar a ausência de valores estimados.
        /// </summary>
        [XmlElement("indTotTrib")]
        public int IndTotTrib
        {
            get => indTotTrib.GetValueOrDefault();
            set => indTotTrib = value;
        }

        [XmlIgnore]
        public double PTotTribSN { get; set; }

        [XmlElement("pTotTribSN")]
        public string PTotTribSNField
        {
            get => PTotTribSN.ToString("F2", CultureInfo.InvariantCulture);
            set => PTotTribSN = Converter.ToDouble(value);
        }


        #region Should Serialize

        /// <summary>
        /// Determina se o indicador indTotTrib deve ser serializado. Um valor não negativo
        /// atribuído à propriedade é serializado, inclusive zero. Sem atribuição, a tag é omitida.
        /// </summary>
        /// <remarks>
        /// Nos XSDs 1.01 e 1.02 da DPS, indTotTrib aceita somente zero e é uma das alternativas
        /// do grupo totTrib. Para o MEI que opta por não informar estimativas de tributos, o zero
        /// explícito preenche essa alternativa e evita que totTrib fique vazio e inválido no XSD.
        /// A regra E0713 veda o indicador para emitentes não optantes do Simples Nacional.
        /// A escolha da alternativa de totTrib cabe ao preenchimento da DPS conforme o regime tributário.
        /// </remarks>
        public bool ShouldSerializeIndTotTrib() => indTotTrib >= 0;
        public bool ShouldSerializePTotTribSNField() => PTotTribSN > 0;
        public void ValidarTotaisTributacao()
        {
            if (VTotTrib == null && PTotTrib == null)
            {
                throw new Exception("Informe ao menos um dos grupos: vTotTrib ou pTotTrib");
            }
        }

        public void ValidarPTotTribSN()
        {
            if (IndTotTrib == 1 && PTotTribSN == 0)
            {
                throw new Exception("Quando indTotTrib for igual a 1, o campo pTotTribSN deve ser informado.");
            }
            if (IndTotTrib != 1 && PTotTribSN > 0)
            {
                throw new Exception("O campo pTotTribSN só deve ser informado quando indTotTrib for igual a 1.");
            }
        }
        #endregion Should Serialize

    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.VTotTrib")]
    [ComVisible(true)]
#endif
    public class VTotTrib
    {
        [XmlIgnore]
        public double VTotTribFed { get; set; }

        [XmlElement("vTotTribFed")]
        public string VTotTribFedField
        {
            get => VTotTribFed.ToString("F2", CultureInfo.InvariantCulture);
            set => VTotTribFed = Converter.ToDouble(value);
        }

        [XmlIgnore]
        public double VTotTribEst { get; set; }

        [XmlElement("vTotTribEst")]
        public string VTotTribEstField
        {
            get => VTotTribEst.ToString("F2", CultureInfo.InvariantCulture);
            set => VTotTribEst = Converter.ToDouble(value);
        }

        [XmlIgnore]
        public double VTotTribMun { get; set; }

        [XmlElement("vTotTribMun")]
        public string VTotTribMunField
        {
            get => VTotTribMun.ToString("F2", CultureInfo.InvariantCulture);
            set => VTotTribMun = Converter.ToDouble(value);
        }
    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.PTotTrib")]
    [ComVisible(true)]
#endif
    public class PTotTrib
    {
        [XmlIgnore]
        public double PTotTribFed { get; set; }

        [XmlElement("pTotTribFed")]
        public string PTotTribFedField
        {
            get => PTotTribFed.ToString("F2", CultureInfo.InvariantCulture);
            set => PTotTribFed = Converter.ToDouble(value);
        }

        [XmlIgnore]
        public double PTotTribEst { get; set; }

        [XmlElement("pTotTribEst")]
        public string PTotTribEstField
        {
            get => PTotTribEst.ToString("F2", CultureInfo.InvariantCulture);
            set => PTotTribEst = Converter.ToDouble(value);
        }

        [XmlIgnore]
        public double PTotTribMun { get; set; }

        [XmlElement("pTotTribMun")]
        public string PTotTribMunField
        {
            get => PTotTribMun.ToString("F2", CultureInfo.InvariantCulture);
            set => PTotTribMun = Converter.ToDouble(value);
        }
    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.IBSCBS")]
    [ComVisible(true)]
#endif
    public class IBSCBS
    {
        private FinalidadeNFSeRTC finNFSe;
        private DestinatarioDps destinatarioDps;

        internal IndicadorDestinatarioNFSeRTC? IndDestLegado { get; private set; }

        internal IBSCBS Vincular(DestinatarioDps destinatario)
        {
            if (destinatarioDps == null)
            {
                destinatarioDps = destinatario;
                return this;
            }

            var copia = (IBSCBS)MemberwiseClone();
            copia.destinatarioDps = destinatario;
            copia.DestField = DestField?.Copiar();
            return copia;
        }

        internal void Desvincular() => destinatarioDps = null;

        /// <summary>
        /// Finalidade no leiaute anterior. Para emissão atual, use InfDPS.FinNFSe.
        /// Mantida para leitura de XMLs históricos e compatibilidade da API.
        /// </summary>
        [XmlElement("finNFSe")]
        public FinalidadeNFSeRTC FinNFSe
        {
            get => finNFSe;
            set
            {
                finNFSe = value;
                FinNFSeInformada = true;
            }
        }

        /// <summary>Indica que a finalidade foi informada no leiaute histórico.</summary>
        [XmlIgnore]
        internal bool FinNFSeInformada { get; private set; }

        /// <summary>Omite a finalidade quando ela não foi informada.</summary>
        public bool ShouldSerializeFinNFSe() => FinNFSeInformada;

        [XmlElement("indFinal")]
#if INTEROP
        public IndicadorFinalNFSeRTC IndFinal { get; set; } = (IndicadorFinalNFSeRTC)(-1);
#else
        public IndicadorFinalNFSeRTC? IndFinal { get; set; }
#endif

        [XmlElement("cIndOp")]
        public string CIndOp { get; set; }

        [XmlElement("tpOper")]
#if INTEROP
        public TpOperacaoGov TpOper { get; set; } = (TpOperacaoGov)(-1);
#else
        public TpOperacaoGov? TpOper { get; set; }
#endif

        [XmlElement("gRefNFSe")]
        public GRefNFSe GRefNFSe { get; set; }

        [XmlElement("tpEnteGov")]
#if INTEROP
        public TipoEnteGovernamentalNFSeRTC TpEnteGov { get; set; } = (TipoEnteGovernamentalNFSeRTC)(-1);
#else
        public TipoEnteGovernamentalNFSeRTC? TpEnteGov { get; set; }
#endif

        /// <summary>Indicador na posição legada, disponível durante a transição.</summary>
        [Obsolete("Use InfDPS.IndDest para o novo leiaute. Mantenha IBSCBS.IndDest enquanto o ambiente exigir a posição legada.", false)]
        [XmlIgnore]
        public IndicadorDestinatarioNFSeRTC IndDest
        {
            get => IndDestLegado ?? destinatarioDps?.Indicador ?? IndicadorDestinatarioNFSeRTC.ProprioTomadorAdquirente;
            set => IndDestLegado = value;
        }

        /// <summary>Destinatário na posição legada, disponível durante a transição.</summary>
        [Obsolete("Use InfDPS.Dest para o novo leiaute. Mantenha IBSCBS.Dest enquanto o ambiente exigir a posição legada.", false)]
        [XmlIgnore]
        public Dest Dest
        {
            get => DestField ?? destinatarioDps?.Dados;
            set => DestField = value;
        }

        /// <summary>Representação XML do indicador na posição legada.</summary>
        [XmlElement("indDest")]
#if INTEROP
        [ComVisible(false)]
#endif
        public IndicadorDestinatarioNFSeRTC IndDestField
        {
            get => IndDestLegado.GetValueOrDefault();
            set => IndDestLegado = value;
        }

        /// <summary>Representação XML do destinatário na posição legada.</summary>
        [XmlElement("dest")]
#if INTEROP
        [ComVisible(false)]
#endif
        public Dest DestField { get; set; }

        /// <summary>Indica se o indicador foi informado na posição legada.</summary>
        public bool ShouldSerializeIndDest() => IndDestSpecified;

        /// <summary>Indica se o destinatário foi informado na posição legada.</summary>
        public bool ShouldSerializeDest() => DestField != null;

        /// <summary>Emite o indicador na posição legada quando informado.</summary>
#if INTEROP
        [ComVisible(false)]
#endif
        public bool ShouldSerializeIndDestField() => ShouldSerializeIndDest();

        [XmlElement("imovel")]
        public Imovel Imovel { get; set; }

        /// <summary>
        /// Bens móveis relacionados à operação (até 1000 ocorrências).
        /// </summary>
        [XmlElement("bensMoveis")]
        public List<BensMoveis> BensMoveis { get; set; }

#if INTEROP
        /// <summary>Adiciona um bem móvel.</summary>
        public void AddBensMoveis(BensMoveis item)
        {
            if (BensMoveis == null)
            {
                BensMoveis = new List<BensMoveis>();
            }
            BensMoveis.Add(item);
        }

        /// <summary>Obtém um bem móvel pelo índice.</summary>
        public BensMoveis GetBensMoveis(int index) => BensMoveis == null || BensMoveis.Count == 0 ? default : BensMoveis[index];

        /// <summary>Quantidade de bens móveis.</summary>
        public int GetBensMoveisCount => BensMoveis?.Count ?? 0;
#endif

        /// <summary>Informações das operações de condomínio.</summary>
        [XmlElement("condominios")]
        public Condominios Condominios { get; set; }

        [XmlElement("valores")]
        public IBSCBSValores Valores { get; set; }

        /// <summary>Controla a presença do indicador na posição legada. Use false para omiti-lo.</summary>
        [XmlIgnore]
        public bool IndDestSpecified
        {
            get => IndDestLegado.HasValue;
            set => IndDestLegado = value
                ? IndDestLegado ?? destinatarioDps?.Indicador ?? IndicadorDestinatarioNFSeRTC.ProprioTomadorAdquirente
                : (IndicadorDestinatarioNFSeRTC?)null;
        }

        #region Should Serialize

#if INTEROP
        public bool ShouldSerializeIndFinal() => IndFinal != (IndicadorFinalNFSeRTC)(-1);
        public bool ShouldSerializeTpOper() => TpOper != (TpOperacaoGov)(-1);
        public bool ShouldSerializeTpEnteGov() => TpEnteGov != (TipoEnteGovernamentalNFSeRTC)(-1);
#else
        public bool ShouldSerializeIndFinal() => IndFinal.HasValue;
        public bool ShouldSerializeTpOper() => TpOper.HasValue;
        public bool ShouldSerializeTpEnteGov() => TpEnteGov.HasValue;
#endif

        #endregion Should Serialize
    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.GRefNFSe")]
    [ComVisible(true)]
#endif
    public class GRefNFSe
    {
        [XmlElement("refNFSe")]
        public List<string> RefNFSe { get; set; }

#if INTEROP
        /// <summary>
        /// Adiciona uma nova referência de NFSe à lista
        /// </summary>
        /// <param name="chaveNFSe">Chave da NFS-e referenciada</param>
        public void AddRefNFSe(string chaveNFSe)
        {
            if (RefNFSe == null)
            {
                RefNFSe = new List<string>();
            }
            RefNFSe.Add(chaveNFSe);
        }

        /// <summary>
        /// Retorna uma referência de NFSe da lista pelo index informado
        /// </summary>
        /// <param name="index">Index da lista a ser retornado</param>
        /// <returns>Chave da NFSe no index passado por parâmetro</returns>
        public string GetRefNFSe(int index)
        {
            if ((RefNFSe?.Count ?? 0) == 0)
            {
                return default;
            }
            return RefNFSe[index];
        }

        /// <summary>
        /// Retorna a quantidade de elementos na lista
        /// </summary>
        public int GetRefNFSeCount => (RefNFSe != null ? RefNFSe.Count : 0);
#endif
    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.Dest")]
    [ComVisible(true)]
#endif
    public class Dest : Toma
    {
        internal Dest Copiar()
        {
            var copia = (Dest)MemberwiseClone();
            copia.End = End?.Copiar();
            return copia;
        }
    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.Imovel")]
    [ComVisible(true)]
#endif
    public class Imovel
    {
        /// <summary>Código IBGE do município do imóvel.</summary>
        [XmlElement("cMun")]
        public int CMun { get; set; }

        /// <summary>Informações da locação.</summary>
        [XmlElement("gLocacao")]
        public GLocacao GLocacao { get; set; }

        /// <summary>Unidades imobiliárias (até 99 ocorrências).</summary>
        [XmlElement("gUnidImob")]
        public List<GUnidImob> GUnidImob { get; set; }

#if INTEROP
        /// <summary>Adiciona uma unidade imobiliária.</summary>
        public void AddGUnidImob(GUnidImob item)
        {
            if (GUnidImob == null)
            {
                GUnidImob = new List<GUnidImob>();
            }
            GUnidImob.Add(item);
        }

        /// <summary>Obtém uma unidade imobiliária pelo índice.</summary>
        public GUnidImob GetGUnidImob(int index) => GUnidImob == null || GUnidImob.Count == 0 ? default : GUnidImob[index];

        /// <summary>Quantidade de unidades imobiliárias.</summary>
        public int GetGUnidImobCount => GUnidImob?.Count ?? 0;
#endif

        [XmlElement("inscImobFisc")]
        public int InscImobFisc { get; set; }

        [XmlElement("cCIB")]
        public string CCIB { get; set; }

        [XmlElement("end")]
        public ImovelEnd End { get; set; }

        #region Should Serialize
        /// <summary>Omite o município do imóvel quando ele não foi informado.</summary>
        public bool ShouldSerializeCMun() => CMun > 0;

        public bool ShouldSerializeInscImobFisc() => InscImobFisc > 0;
        public bool ShouldSerializeCCIB() => !string.IsNullOrWhiteSpace(CCIB);
        #endregion Should Serialize
    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.ImovelEnd")]
    [ComVisible(true)]
#endif
    public class ImovelEnd
    {
        [XmlElement("CEP")]
        public string CEP { get; set; }

        [XmlElement("endExt")]
        public EndExtSimples EndExt { get; set; }

        [XmlElement("xLgr")]
        public string XLgr { get; set; }

        [XmlElement("nro")]
        public string Nro { get; set; }

        [XmlElement("xCpl")]
        public string XCpl { get; set; }

        [XmlElement("xBairro")]
        public string XBairro { get; set; }

        #region Should Serialize
        public bool ShouldSerializeCEP() => !string.IsNullOrWhiteSpace(CEP);
        public bool ShouldSerializeXCpl() => !string.IsNullOrWhiteSpace(XCpl);

        public void ValidarEndereco()
        {
            if ((CEP == null && EndExt == null) || (CEP != null && EndExt != null))
            {
                throw new Exception("Informe exatamente um endereço: CEP OU endExt");
            }
        }
        #endregion Should Serialize
    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.IBSCBSValores")]
    [ComVisible(true)]
#endif
    public class IBSCBSValores
    {
        /// <summary>
        /// Reembolso/repasse/ressarcimento do leiaute histórico.
        /// No schema atualizado, informe os documentos em InfDPS.Valores.VAjusteBC.Documentos.
        /// </summary>
        [XmlElement("gReeRepRes")]
        public GReeRepRes GReeRepRes { get; set; }

        [XmlElement("trib")]
        public IBSCBSValoresTrib Trib { get; set; }
    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.GReeRepRes")]
    [ComVisible(true)]
#endif
    public class GReeRepRes
    {
        [XmlElement("documentos")]
        public List<GReeRepResDocumentos> GReeRepResDocumentos { get; set; }

#if INTEROP

        /// <summary>
        /// Adicona novo Documento a lista
        /// </summary>
        /// <param name="item">Documentos</param>
        public void AddGReeRepResDocumentos(GReeRepResDocumentos item)
        {
            if (GReeRepResDocumentos == null)
            {
                GReeRepResDocumentos = new List<GReeRepResDocumentos>();
            }
            GReeRepResDocumentos.Add(item);
        }

        /// <summary>
        /// Retorna um Documento da lista pelo index informado
        /// </summary>
        /// <param name="index">Index da lista a ser retornado</param>
        /// <returns>Conteúdo do index passado por parâmetro</returns>
        public GReeRepResDocumentos GetGReeRepResDocumentos(int index)
        {
            if ((GReeRepResDocumentos?.Count ?? 0) == 0)
            {
                return default;
            }
            return GReeRepResDocumentos[index];
        }

        /// <summary>
        /// Retorna a quantidade de elementos na lista
        /// </summary>
        public int GetGReeRepResDocumentosCount => (GReeRepResDocumentos != null ? GReeRepResDocumentos.Count : 0);
#endif
    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.GReeRepResDocumentos")]
    [ComVisible(true)]
#endif
    public class GReeRepResDocumentos
    {
        [XmlElement("dFeNacional")]
        public DfeNacional DfeNacional { get; set; }

        [XmlElement("docFiscalOutro")]
        public DocFiscalOutro DocFiscalOutro { get; set; }

        [XmlElement("docOutro")]
        public DocOutro DocOutro { get; set; }

        [XmlElement("fornec")]
        public GReeRepResFornec GReeRepResFornec { get; set; }

        [XmlIgnore]
#if INTEROP
        public DateTime DtEmiDoc { get; set; }
#else
        public DateTimeOffset DtEmiDoc { get; set; }
#endif
        /// <summary>
        /// Data em que se iniciou a prestação do serviço
        /// </summary>
        [XmlElement("dtEmiDoc")]
        public string DtEmiDocField
        {
#if INTEROP
            get => DtEmiDoc.ToString("yyyy-MM-dd");
            set => DtEmiDoc = DateTime.ParseExact(value, "yyyy-MM-dd", System.Globalization.CultureInfo.InvariantCulture);
#else
            get => DtEmiDoc.ToString("yyyy-MM-dd");
            set => DtEmiDoc = DateTimeOffset.ParseExact(value, "yyyy-MM-dd", System.Globalization.CultureInfo.InvariantCulture);
#endif
        }

        [XmlIgnore]
#if INTEROP
        public DateTime DtCompDoc { get; set; }
#else
        public DateTimeOffset DtCompDoc { get; set; }
#endif
        /// <summary>
        /// Data em que se iniciou a prestação do serviço
        /// </summary>
        [XmlElement("dtCompDoc")]
        public string DtCompDocField
        {
#if INTEROP
            get => DtCompDoc.ToString("yyyy-MM-dd");
            set => DtCompDoc = DateTime.ParseExact(value, "yyyy-MM-dd", System.Globalization.CultureInfo.InvariantCulture);
#else
            get => DtCompDoc.ToString("yyyy-MM-dd");
            set => DtCompDoc = DateTimeOffset.ParseExact(value, "yyyy-MM-dd", System.Globalization.CultureInfo.InvariantCulture);
#endif
        }

        [XmlElement("tpReeRepRes")]
        public TipoReembolsoRepasseRessarcimentoNFSe TpReeRepRes { get; set; }

        [XmlElement("xTpReeRepRes")]
        public string XTpReeRepRes { get; set; }

        [XmlIgnore]
        public double VlrReeRepRes { get; set; }

        [XmlElement("vlrReeRepRes")]
        public string VlrReeRepResField
        {
            get => VlrReeRepRes.ToString("F2", CultureInfo.InvariantCulture);
            set => VlrReeRepRes = Converter.ToDouble(value);
        }

        #region Should Serialize
        public bool ShouldSerializeXTpReeRepRes() => !string.IsNullOrWhiteSpace(XTpReeRepRes);
        #endregion Should Serialize
    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.DfeNacional")]
    [ComVisible(true)]
#endif
    public class DfeNacional
    {
        [XmlElement("tipoChaveDFe")]
        public TipoChaveDFe TipoChaveDFe { get; set; }

        [XmlElement("xTipoChaveDFe")]
        public string XTipoChaveDFe { get; set; }

        [XmlElement("chaveDFe")]
        public string Chave { get; set; }

        #region Should Serialize
        public bool ShouldSerializeXTipoChaveDFe() => !string.IsNullOrWhiteSpace(XTipoChaveDFe);
        #endregion
    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.DocFiscalOutro")]
    [ComVisible(true)]
#endif
    public class DocFiscalOutro
    {
        [XmlElement("cMunDocFiscal")]
        public int CMunDocFiscal { get; set; }

        [XmlElement("nDocFiscal")]
        public string NDocFiscal { get; set; }

        [XmlElement("xDocFiscal")]
        public string XDocFiscal { get; set; }
    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.DocOutro")]
    [ComVisible(true)]
#endif
    public class DocOutro
    {
        [XmlElement("nDoc")]
        public string NDoc { get; set; }

        [XmlElement("xDoc")]
        public string XDoc { get; set; }
    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.GReeRepResFornec")]
    [ComVisible(true)]
#endif
    public class GReeRepResFornec
    {
        [XmlElement("CNPJ")]
        public string CNPJ { get; set; }

        [XmlElement("CPF")]
        public string CPF { get; set; }

        [XmlElement("NIF")]
        public string NIF { get; set; }

        [XmlElement("cNaoNIF")]
        public string CNaoNIF { get; set; }

        [XmlElement("xNome")]
        public string XNome { get; set; }

        [XmlIgnore]
#if INTEROP
        public DateTime DtEmiDoc { get; set; }
#else
        public DateTimeOffset DtEmiDoc { get; set; }
#endif
        /// <summary>
        /// Data em que se iniciou a prestação do serviço
        /// </summary>
        [XmlIgnore]
        public string DtEmiDocField
        {
#if INTEROP
            get => DtEmiDoc.ToString("yyyy-MM-dd");
            set => DtEmiDoc = DateTime.ParseExact(value, "yyyy-MM-dd", System.Globalization.CultureInfo.InvariantCulture);
#else
            get => DtEmiDoc.ToString("yyyy-MM-dd");
            set => DtEmiDoc = DateTimeOffset.ParseExact(value, "yyyy-MM-dd", System.Globalization.CultureInfo.InvariantCulture);
#endif
        }

        [XmlIgnore]
#if INTEROP
        public DateTime DtCompDoc { get; set; }
#else
        public DateTimeOffset DtCompDoc { get; set; }
#endif
        /// <summary>
        /// Data em que se iniciou a prestação do serviço
        /// </summary>
        [XmlIgnore]
        public string DtCompDocField
        {
#if INTEROP
            get => DtCompDoc.ToString("yyyy-MM-dd");
            set => DtCompDoc = DateTime.ParseExact(value, "yyyy-MM-dd", System.Globalization.CultureInfo.InvariantCulture);
#else
            get => DtCompDoc.ToString("yyyy-MM-dd");
            set => DtCompDoc = DateTimeOffset.ParseExact(value, "yyyy-MM-dd", System.Globalization.CultureInfo.InvariantCulture);
#endif
        }

        [XmlIgnore]
        public string XTpReeRepRes { get; set; }

        [XmlIgnore]
        public double VlrReeRepRes { get; set; }

        [XmlIgnore]
        public string VlrReeRepResField
        {
            get => VlrReeRepRes.ToString("F2", CultureInfo.InvariantCulture);
            set => VlrReeRepRes = Converter.ToDouble(value);
        }

        #region Should Serialize
        public bool ShouldSerializeCNPJ() => !string.IsNullOrWhiteSpace(CNPJ);
        public bool ShouldSerializeCPF() => !string.IsNullOrWhiteSpace(CPF);
        public bool ShouldSerializeNIF() => !string.IsNullOrWhiteSpace(NIF);
        public bool ShouldSerializeCNaoNIF() => !string.IsNullOrWhiteSpace(CNaoNIF);
        public bool ShouldSerializeXTpReeRepRes() => !string.IsNullOrWhiteSpace(XTpReeRepRes);
        public void ValidarDocUnico()
        {
            var count = 0;
            if (!string.IsNullOrWhiteSpace(CNPJ))
            {
                count++;
            }
            if (!string.IsNullOrWhiteSpace(CPF))
            {
                count++;
            }
            if (!string.IsNullOrWhiteSpace(NIF))
            {
                count++;
            }
            if (count != 1)
            {
                throw new Exception("Informe exatamente um: CNPJ, CPF, NIF ou cNaoNIF");
            }
        }

        #endregion Should Serialize
    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.IBSCBSValoresTrib")]
    [ComVisible(true)]
#endif
    public class IBSCBSValoresTrib
    {
        private string cst;
        private string cClassTrib;

        /// <summary>Código de situação tributária do IBS/CBS.</summary>
        [XmlElement("CST")]
        public string CST
        {
            get => cst;
            set => cst = value;
        }

        /// <summary>Código de classificação tributária do IBS/CBS.</summary>
        [XmlElement("cClassTrib")]
        public string CClassTrib
        {
            get => cClassTrib;
            set => cClassTrib = value;
        }

        [XmlElement("gIBSCBS")]
        public GIBSCBS GIBSCBS { get; set; }

        /// <summary>Omite o grupo opcional quando contém somente os códigos migrados para trib.</summary>
        public bool ShouldSerializeGIBSCBS() => GIBSCBS != null &&
            (!string.IsNullOrWhiteSpace(GIBSCBS.CST) || !string.IsNullOrWhiteSpace(GIBSCBS.CClassTrib) ||
             !string.IsNullOrWhiteSpace(GIBSCBS.CCredPres) || GIBSCBS.GTribRegular != null || GIBSCBS.GDif != null);
    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.GIBSCBS")]
    [ComVisible(true)]
#endif
    public class GIBSCBS
    {
        [XmlElement("CST")]
        public string CST { get; set; }

        [XmlElement("cClassTrib")]
        public string CClassTrib { get; set; }

        [XmlElement("cCredPres")]
        public string CCredPres { get; set; }

        [XmlElement("gTribRegular")]
        public GTribRegular GTribRegular { get; set; }

        [XmlElement("gDif")]
        public GDif GDif { get; set; }

        #region Should Serialize
        /// <summary>Omite CST quando não informado.</summary>
        public bool ShouldSerializeCST() => !string.IsNullOrWhiteSpace(CST);

        /// <summary>Omite cClassTrib quando não informado.</summary>
        public bool ShouldSerializeCClassTrib() => !string.IsNullOrWhiteSpace(CClassTrib);

        public bool ShouldSerializeCCredPres() => !string.IsNullOrWhiteSpace(CCredPres);

        #endregion Should Serialize
    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.GTribRegular")]
    [ComVisible(true)]
#endif
    public class GTribRegular
    {
        [XmlElement("CSTReg")]
        public string CSTReg { get; set; }

        [XmlElement("cClassTribReg")]
        public string CClassTribReg { get; set; }
    }

#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.GDif")]
    [ComVisible(true)]
#endif
    public class GDif
    {
        [XmlIgnore]
        public double PDifUF { get; set; }

        [XmlElement("pDifUF")]
        public string PDifUFField
        {
            get => PDifUF.ToString("F2", CultureInfo.InvariantCulture);
            set => PDifUF = Converter.ToDouble(value);
        }

        [XmlIgnore]
        public double PDifMun { get; set; }

        [XmlElement("pDifMun")]
        public string PDifMunField
        {
            get => PDifMun.ToString("F2", CultureInfo.InvariantCulture);
            set => PDifMun = Converter.ToDouble(value);
        }

        [XmlIgnore]
        public double PDifCBS { get; set; }

        [XmlElement("pDifCBS")]
        public string PDifCBSField
        {
            get => PDifCBS.ToString("F2", CultureInfo.InvariantCulture);
            set => PDifCBS = Converter.ToDouble(value);
        }
    }
}
