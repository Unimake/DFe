using System;
using System.Collections.Generic;
using System.Linq;
using System.Text.RegularExpressions;
using Unimake.Business.DFe.Lookup;
using Unimake.Business.DFe.Xml.NFe;

namespace Unimake.Business.DFe.Servicos.NFe
{
    internal static class ConsultaCadastroCnpjWs
    {
        internal static RetConsCad Consultar(InfCons consulta, Configuracao configuracao)
        {
            var resultado = new ConsultaCnpjWs(configuracao).Consultar(consulta.CNPJ);
            var cadastro = resultado.Cadastro;
            var endereco = cadastro.Endereco;
            var ufLocalizacao = Enum.TryParse(endereco.Uf, true, out UFBrasil uf) && Enum.IsDefined(typeof(UFBrasil), uf)
                ? uf
                : consulta.UF;
            var inscricoes = resultado.InscricoesEstaduais
                .Where(ie => string.Equals(ie.Uf, consulta.UF.ToString(), StringComparison.OrdinalIgnoreCase))
                .GroupBy(ie => ie.InscricaoEstadual)
                .Where(grupo => grupo.Select(ie => ie.Ativo).Distinct().Count() == 1)
                .Select(grupo => grupo.First()).ToList();
            var confirmada = inscricoes.Count > 0;
            if (!confirmada)
            {
                inscricoes.Add(new InscricaoEstadualInfo { InscricaoEstadual = string.Empty });
            }

            var itens = new List<InfCad>();
            foreach (var inscricao in inscricoes)
            {
                itens.Add(new InfCad
                {
                    IE = inscricao.InscricaoEstadual,
                    CNPJ = cadastro.Documento,
                    UF = ufLocalizacao,
                    CSit = confirmada ? (inscricao.Ativo ? 1 : 0) : -1,
                    IndCredNFe = 4,
                    IndCredCTe = 4,
                    XNome = Limitar(cadastro.Nome, 60),
                    XFant = Limitar(cadastro.NomeFantasia, 60),
                    CNAE = ValidarDigitos(resultado.CnaePrincipal, 6, 7),
                    Ender = MapearEndereco(endereco)
                });
            }

            return CriarRetorno(consulta, cadastro.Documento, itens, confirmada ? (itens.Count == 1 ? 111 : 112) : 0,
                confirmada
                    ? "Consulta alternativa ao CNPJ.ws: inscrição estadual e situação encontradas na UF consultada."
                    : "Consulta parcial no CNPJ.ws: inscrição estadual e situação não confirmadas na UF consultada.");
        }

        internal static RetConsCad SemDados(InfCons consulta) => CriarRetorno(consulta, consulta.CNPJ, null, 0,
            "Consulta inconclusiva: o CNPJ.ws não disponibilizou os dados cadastrais.");

        private static RetConsCad CriarRetorno(InfCons consulta, string cnpj, List<InfCad> itens, int status, string motivo) =>
            new RetConsCad
            {
                Versao = "2.00",
                InfCons = new InfConsRetorno
                {
                    VerAplic = "CNPJ.ws",
                    CStat = status,
                    XMotivo = motivo,
                    UF = consulta.UF,
                    CUF = consulta.UF,
                    CNPJ = cnpj,
#if INTEROP
                    DhCons = DateTime.Now,
#else
                    DhCons = DateTimeOffset.Now,
#endif
                    InfCad = itens
                }
            };

        private static Ender MapearEndereco(EnderecoPessoa endereco)
        {
            var retorno = new Ender
            {
                XLgr = Limitar(endereco.Logradouro, 255),
                Nro = Limitar(endereco.Numero, 60),
                XCpl = Limitar(endereco.Complemento, 60),
                XBairro = Limitar(endereco.Bairro, 60),
                CMun = endereco.CodigoMunicipioIbge,
                XMun = Limitar(endereco.Municipio, 60),
                CEP = ValidarDigitos(endereco.Cep, 7, 8)
            };
            return retorno.XLgr == null && retorno.Nro == null && retorno.XCpl == null && retorno.XBairro == null &&
                   retorno.CMun == 0 && retorno.XMun == null && retorno.CEP == null ? null : retorno;
        }

        private static string Limitar(string texto, int tamanho) =>
            string.IsNullOrWhiteSpace(texto) ? null : texto.Length <= tamanho ? texto : texto.Substring(0, tamanho).TrimEnd();

        private static string ValidarDigitos(string valor, int minimo, int maximo) =>
            valor != null && valor.Length >= minimo && valor.Length <= maximo && Regex.IsMatch(valor, @"\A[0-9]+\z") ? valor : null;
    }
}
