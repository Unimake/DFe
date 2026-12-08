using System;
#if INTEROP
using System.Runtime.InteropServices;
#endif
using System.Xml.Serialization;
using Unimake.Business.DFe.Servicos;

namespace Unimake.Business.DFe.Xml.NFSe.NACIONAL
{
    /// <summary>Representante do emitente da NFS-e ou do evento nacional.</summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.NFSe.NACIONAL.EmitRepres")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlType(Namespace = Nfse.Ns)]
    public class EmitRepres
    {
        /// <summary>Forma de representação do emitente.</summary>
        [XmlElement("indRepresentacao")]
        public IndicadorRepresentacaoNFSe IndRepresentacao { get; set; }

        /// <summary>CNPJ do representante, quando pessoa jurídica.</summary>
        [XmlElement("CNPJ")]
        public string CNPJ { get; set; }

        /// <summary>CPF do representante, quando pessoa física.</summary>
        [XmlElement("CPF")]
        public string CPF { get; set; }
    }

}
