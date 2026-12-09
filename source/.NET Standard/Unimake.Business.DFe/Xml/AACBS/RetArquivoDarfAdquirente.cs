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
    /// Arquivo final da solicitação de DARF do adquirente.
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.AACBS.RetArquivoDarfAdquirente")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlType(TypeName = "RetArquivoDarfAdquirenteTipo", Namespace = AACBSFormat.Namespace)]
    [XmlRoot("retArquivoDarfAdquirente", Namespace = AACBSFormat.Namespace, IsNullable = false)]
    public class RetArquivoDarfAdquirente : AACBSBase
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
        /// Código de retorno da geração de DARF.
        /// </summary>
        [XmlElement("cdRetorno")]
        public string CdRetorno { get; set; }

        /// <summary>
        /// Dados do DARF gerado, quando presentes no arquivo.
        /// </summary>
        [XmlElement("darf")]
        public GerarDarfAdquirenteDadosDarf Darf { get; set; }

        /// <summary>
        /// Informações de pagamento fornecidas pela Receita Federal, quando presentes no arquivo.
        /// </summary>
        [XmlElement("informacoesPagamento")]
        public GerarDarfAdquirenteInformacoesPagamento InformacoesPagamento { get; set; }

        /// <summary>
        /// Mensagem de erro da geração de DARF.
        /// </summary>
        [XmlElement("mensagem")]
        public string Mensagem { get; set; }

        /// <summary>
        /// Dados inválidos listados no arquivo de resultado.
        /// </summary>
#if INTEROP
        [ComVisible(false)]
#endif
        [XmlArray("dadosInvalidos")]
        [XmlArrayItem("item", IsNullable = true)]
        public List<string> DadosInvalidos { get; set; }

#if INTEROP
        /// <summary>
        /// Adiciona um item à coleção DadosInvalidos.
        /// </summary>
        /// <param name="item">Item a adicionar.</param>
        public void AddDadosInvalidos(string item)
        {
            if (item == null)
            {
                throw new ArgumentNullException(nameof(item));
            }

            if (DadosInvalidos == null)
            {
                DadosInvalidos = new List<string>();
            }

            DadosInvalidos.Add(item);
        }

        /// <summary>
        /// Obtém um item da coleção DadosInvalidos.
        /// </summary>
        /// <param name="index">Índice do item, começando em zero.</param>
        public string GetDadosInvalidos(int index) => DadosInvalidos?[index];

        /// <summary>
        /// Obtém a quantidade de itens da coleção DadosInvalidos.
        /// </summary>
        public int GetDadosInvalidosCount() => DadosInvalidos?.Count ?? 0;
#endif
    }
}
