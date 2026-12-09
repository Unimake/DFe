using System;
using System.Collections.Generic;
#if INTEROP
using System.Runtime.InteropServices;
#endif
using System.Xml.Serialization;

namespace Unimake.Business.DFe.Xml.AACBS
{
    /// <summary>
    /// Abertura da solicitação de geração de DARF pelo adquirente.
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.AACBS.GerarDarfAdquirente")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlType(TypeName = "GerarDarfAdquirenteTipo", Namespace = AACBSFormat.Namespace)]
    [XmlRoot("gerarDarfAdquirente", Namespace = AACBSFormat.Namespace, IsNullable = false)]
    public class GerarDarfAdquirente : AACBSBase
    {
        /// <summary>
        /// CNPJ base, com oito dígitos.
        /// </summary>
        [XmlElement("cnpj")]
        public string Cnpj { get; set; }

        /// <summary>
        /// URL HTTPS opcional para receber a notificação de conclusão.
        /// </summary>
        [XmlElement("urlRetorno")]
        public string UrlRetorno { get; set; }

        /// <summary>
        /// Chaves dos documentos fiscais eletrônicos incluídos na solicitação.
        /// </summary>
#if INTEROP
        [ComVisible(false)]
#endif
        [XmlArray("chaveDFE")]
        // Emitir xsi:nil para que o XSD rejeite itens nulos, em vez de suprimi-los.
        [XmlArrayItem("item", IsNullable = true)]
        public List<string> ChaveDFE { get; set; }

        /// <summary>
        /// Opção de pagamento parcial ou total aplicada à solicitação inteira.
        /// </summary>
        [XmlElement("opcaoPagamento")]
        public string OpcaoPagamento { get; set; }

        /// <summary>
        /// Valores de pagamento parcial, na mesma ordem das chaves.
        /// </summary>
#if INTEROP
        [ComVisible(false)]
#endif
        [XmlArray("valorDarfParcial")]
        [XmlArrayItem("item")]
        public List<decimal> ValorDarfParcial { get; set; }

        /// <summary>
        /// Preserva a ausência da lista opcional na leitura do XML.
        /// </summary>
        /// <param name="document">XML original.</param>
        public override void ReadXml(System.Xml.XmlDocument document)
        {
            base.ReadXml(document);
            if (document.DocumentElement["valorDarfParcial", AACBSFormat.Namespace] == null)
            {
                ValorDarfParcial = null;
            }
        }

#if INTEROP
        /// <summary>
        /// Adiciona uma chave à coleção ChaveDFE.
        /// </summary>
        /// <param name="item">Chave a adicionar.</param>
        public void AddChaveDFE(string item)
        {
            if (item == null)
            {
                throw new ArgumentNullException(nameof(item));
            }

            if (ChaveDFE == null)
            {
                ChaveDFE = new List<string>();
            }

            ChaveDFE.Add(item);
        }

        /// <summary>
        /// Obtém uma chave da coleção ChaveDFE.
        /// </summary>
        /// <param name="index">Índice do item, começando em zero.</param>
        public string GetChaveDFE(int index) => ChaveDFE?[index];

        /// <summary>
        /// Obtém a quantidade de chaves da coleção ChaveDFE.
        /// </summary>
        public int GetChaveDFECount() => ChaveDFE?.Count ?? 0;

        /// <summary>
        /// Adiciona um valor à coleção ValorDarfParcial.
        /// </summary>
        /// <param name="item">Valor monetário em formato XML, com ponto decimal.</param>
        public void AddValorDarfParcial(string item)
        {
            var valor = AACBSFormat.ParseDecimal(item);
            if (ValorDarfParcial == null)
            {
                ValorDarfParcial = new List<decimal>();
            }

            ValorDarfParcial.Add(valor);
        }

        /// <summary>
        /// Obtém um valor da coleção ValorDarfParcial em formato XML.
        /// </summary>
        /// <param name="index">Índice do item, começando em zero.</param>
        public string GetValorDarfParcial(int index) =>
            ValorDarfParcial == null ? null : AACBSFormat.FormatDecimal(ValorDarfParcial[index]);

        /// <summary>
        /// Obtém a quantidade de valores na coleção ValorDarfParcial.
        /// </summary>
        public int GetValorDarfParcialCount() => ValorDarfParcial?.Count ?? 0;
#endif
    }
}
