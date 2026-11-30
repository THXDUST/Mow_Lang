# MowLang — Site estático

Site estático para publicar junto com a linguagem. Renderiza os arquivos Markdown da pasta `Docs/` diretamente no navegador.

## Estrutura
- `index.html`: página inicial com navegação
- `pages/template.html`: template que carrega um arquivo Markdown via query `?doc=...`
- `pages/*.html`: atalhos para cada documento (redirecionam para o template)
- `css/styles.css`: estilos responsivos com tema claro/escuro
- `js/theme.js`: alternância de tema com `localStorage`

## Como usar localmente
Basta abrir o `index.html` em um servidor estático (para que o `fetch` dos arquivos `.md` funcione sem bloqueios do navegador).

### Opção 1: Python (simples)
```bash
cd Docs/Site
python -m http.server 8080
```
Acesse: http://localhost:8080

### Opção 2: Node (http-server)
```bash
npm i -g http-server
cd Docs/Site
http-server -p 8080
```

## Publicação (GitHub Pages)
- Faça commit desta pasta `Docs/Site` no repositório.
- Configure GitHub Pages para servir a pasta `Docs/Site` (via `Settings > Pages > Source: Deploy from a folder` e `Folder: /Docs/Site`).

## Adicionar novos documentos
- Crie o arquivo `.md` em `Docs/` (ex.: `NEW_DOC.md`).
- Para criar um atalho, adicione uma página em `Docs/Site/pages/` com conteúdo:
```html
<script>location.href = 'template.html?doc=NEW_DOC.md';</script>
```
- Ou acesse diretamente: `pages/template.html?doc=NEW_DOC.md`.

## Observações
- O realce de código usa `highlight.js`.
- O carregamento de Markdown usa `marked`.
- O site funciona completamente offline depois de carregado, exceto por fontes e CDNs (pode trocar por assets locais se desejar).
