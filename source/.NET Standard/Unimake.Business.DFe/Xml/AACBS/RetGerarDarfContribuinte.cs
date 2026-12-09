using System;
using System.Collections.Generic;
#if INTEROP
using System.Runtime.InteropServices;
#endif
using System.Xml;
using System.Xml.Serialization;

namespace Unimake.Business.DFe.Xml.AACBS
{
    /// <summary>
    /// Recibo da abertura da solicitação de DARF pelo contribuinte.
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.AACBS.RetGerarDarfContribuinte")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlType(TypeName = "RetGerarDarfContribuinteTipo", Namespace = AACBSFormat.Namespace)]
    [XmlRoot("retGerarDarfContribuinte", Namespace = AACBSFormat.Namespace, IsNullable = false)]
    public class RetGerarDarfContribuinte : RetornoAACBSBase
    {
        /// <summary>
        /// Preserva a ausência da coleção opcional na leitura do XML.
        /// </summary>
        /// <param name="document">XML original.</param>
        public override void ReadXml(XmlDocument document)
        {
            base.ReadXml(document);
            if (document.DocumentElement["dadosInvalidos", AACBSFormat.Namespace] == null)
            {
                DadosInvalidos = null;
            }
        }

        /// <summary>
        /// Tíquete que identifica a solicitação.
        /// </summary>
        [XmlElement("tiqueteSolicitacao")]
        public string TiqueteSolicitacao { get; set; }

        /// <summary>
        /// Estimativa de atendimento em segundos. O valor -1 indica estimativa indisponível.
        /// </summary>
#if INTEROP
        [ComVisible(false)]
#endif
        [XmlIgnore]
        public int? TEASegundos { get; set; }

        /// <summary>
        /// Representação inteira em XML. Ausência é representada por null, inclusive no INTEROP.
        /// </summary>
        [XmlElement("tEASegundos")]
        public string TEASegundosField
        {
            get => TEASegundos.HasValue ? XmlConvert.ToString(TEASegundos.Value) : null;
            set => TEASegundos = value == null ? (int?)null : XmlConvert.ToInt32(value);
        }

        /// <summary>
        /// Código de erro informado na abertura pela Receita Federal.
        /// </summary>
        [XmlElement("codigoErro")]
        public string CodigoErro { get; set; }

        /// <summary>
        /// Mensagem de erro informada na abertura pela Receita Federal.
        /// </summary>
        [XmlElement("mensagemErro")]
        public string MensagemErro { get; set; }

        /// <summary>
        /// Dados inválidos identificados na abertura da solicitação.
        /// </summary>
#if INTEROP
        [ComVisible(false)]
#endif
        [XmlArray("dadosInvalidos")]
        [XmlArrayItem("item", IsNullable = true)]
        public List<DadoInvalidoAACBS> DadosInvalidos { get; set; }

#if INTEROP
        /// <summary>
        /// Adiciona um item à coleção DadosInvalidos.
        /// </summary>
        /// <param name="item">Item a adicionar.</param>
        public void AddDadosInvalidos(DadoInvalidoAACBS item)
        {
            if (item == null)
            {
                throw new ArgumentNullException(nameof(item));
            }

            if (DadosInvalidos == null)
            {
                DadosInvalidos = new List<DadoInvalidoAACBS>();
            }

            DadosInvalidos.Add(item);
        }

        /// <summary>
        /// Obtém um item da coleção DadosInvalidos.
        /// </summary>
        /// <param name="index">Índice do item, começando em zero.</param>
        public DadoInvalidoAACBS GetDadosInvalidos(int index) => DadosInvalidos?[index];

        /// <summary>
        /// Obtém a quantidade de itens da coleção DadosInvalidos.
        /// </summary>
        public int GetDadosInvalidosCount() => DadosInvalidos?.Count ?? 0;
#endif
    }
}
