---
layout: page
title: "Aplicativos"
permalink: /aplicativos/
show_sidebar: false
author: "Thiago Meireles"
---

<style>
  .app-lista-temas .card { display: block; height: 100%; border: 2px solid transparent; transition: border-color 0.15s; }
  .app-lista-temas .card:hover { border-color: #b5c3f5; }
  .app-lista-temas .card .tag { margin-left: 0.4rem; vertical-align: middle; }
  .app-lista-temas .topicos { color: #6c757d; font-size: 0.9rem; }
</style>

## Estatística e ciência de dados interativas

Os aplicativos são demonstrações de conceitos de estatística, probabilidade e ciência de dados, em que você muda os parâmetros e acompanha o resultado na tela. Estão organizados em temas, na ordem em que costumam ser estudados, e cada tema reúne alguns tópicos. Nem todo tópico tem aplicativo ainda, e os que faltam entram aos poucos. Se não encontrar um tema que lhe interesse, <a href="mailto:thiago.omeireles@gmail.com">entre em contato por e-mail</a>. Escolha um tema abaixo para começar ou use a busca para ir direto a um conceito.

{% include busca-apps.html idioma="pt" %}

<div class="columns is-multiline app-lista-temas">
{%- assign apps_pub = site.data.apps | where_exp: "a", "a.revisao != true" | map: "slug" -%}
{%- for tema in site.data.temas -%}
  {%- assign com_app = 0 -%}
  {%- for t in tema.topicos -%}{%- if t.app and apps_pub contains t.app -%}{%- assign com_app = com_app | plus: 1 -%}{%- endif -%}{%- endfor -%}
  <div class="column is-one-third">
    <a class="card" href="{{ '/aplicativos/' | relative_url }}{{ tema.slug }}/">
      <div class="card-content">
        <p class="title is-5">{{ tema.titulo }}{% include etiqueta-app.html tema=tema idioma="pt" %}</p>
        <p class="content">{{ tema.descricao }}</p>
        <p class="topicos">{{ tema.topicos.size }} {% if tema.topicos.size == 1 %}tópico{% else %}tópicos{% endif %} ({% if tema.topicos.size == 1 %}{% if com_app == 0 %}sem aplicativo ainda{% else %}com aplicativo{% endif %}{% elsif com_app == 0 %}nenhum com aplicativo ainda{% elsif com_app == tema.topicos.size %}todos com aplicativo{% else %}{{ com_app }} com aplicativo{% endif %}): {{ tema.topicos | map: "titulo" | join: "; " }}</p>
      </div>
    </a>
  </div>
{%- endfor -%}
</div>
{% include etiqueta-app-script.html %}

<script>
  // Endereços antigos (/aplicativos/#<app>) vão direto para a tela cheia do app
  (function () {
    var slug = location.hash.slice(1);
    var apps = [{% for app in site.data.apps %}{% if app.revisao %}{% continue %}{% endif %}{{ app.slug | jsonify }}{% unless forloop.last %}, {% endunless %}{% endfor %}];
    if (apps.indexOf(slug) >= 0) location.replace("{{ '/apps/' | relative_url }}" + slug + "/");
  })();
</script>

{% include pix-contribua.html %}
