using System;
#if INTEROP
using System.Runtime.InteropServices;
#endif
using System.Xml.Serialization;
using Unimake.Business.DFe.Servicos;

namespace Unimake.Business.DFe.Xml.AACBS
{
    /// <summary>
    /// Um dado inválido identificado pela Receita Federal em uma solicitação da AACBS.
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.AACBS.DadoInvalidoAACBS")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlType(TypeName = "DadoInvalidoAACBSTipo", Namespace = AACBSFormat.Namespace)]
    public class DadoInvalidoAACBS
    {
        /// <summary>
        /// Tipo JSON do valor recebido.
        /// </summary>
        [XmlAttribute("tipo")]
        public TipoValorDadoInvalidoAACBS Tipo { get; set; }

        /// <summary>
        /// Nome do campo informado pela Receita Federal, incluindo eventuais índices.
        /// </summary>
        [XmlElement("campo")]
        public string Campo { get; set; }

        /// <summary>
        /// Valor recebido. Para números, preserva a representação textual original do JSON.
        /// </summary>
        [XmlElement("valor")]
        public string Valor { get; set; }
    }
}
