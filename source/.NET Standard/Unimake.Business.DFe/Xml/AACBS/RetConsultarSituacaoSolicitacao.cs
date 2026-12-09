using System;
using System.Collections.Generic;
#if INTEROP
using System.Runtime.InteropServices;
#endif
using System.Xml;
using System.Xml.Serialization;
using Unimake.Business.DFe.Servicos;

namespace Unimake.Business.DFe.Xml.AACBS
{
    /// <summary>
    /// Resultado da consulta da situação de uma solicitação da AACBS.
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Xml.AACBS.RetConsultarSituacaoSolicitacao")]
    [ComVisible(true)]
#endif
    [Serializable]
    [XmlType(TypeName = "RetConsultarSituacaoSolicitacaoTipo", Namespace = AACBSFormat.Namespace)]
    [XmlRoot("retConsultarSituacaoSolicitacao", Namespace = AACBSFormat.Namespace, IsNullable = false)]
    public class RetConsultarSituacaoSolicitacao : RetornoAACBSBase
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
        /// Situação da solicitação.
        /// </summary>
        [XmlElement("situacao")]
        public SituacaoSolicitacaoAACBS Situacao { get; set; }

        /// <summary>
        /// Indica se a propriedade Situacao foi informada.
        /// </summary>
#if INTEROP
        [ComVisible(false)]
#endif
        public bool ShouldSerializeSituacao() => Situacao != 0;

        /// <summary>
        /// Código de erro informado pela Receita Federal.
        /// </summary>
        [XmlElement("codigoErro")]
        public string CodigoErro { get; set; }

        /// <summary>
        /// Mensagem de erro informada pela Receita Federal.
        /// </summary>
        [XmlElement("mensagemErro")]
        public string MensagemErro { get; set; }

        /// <summary>
        /// Dados inválidos identificados no processamento da solicitação.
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
