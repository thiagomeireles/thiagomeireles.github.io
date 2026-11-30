---
layout: page
title: "Apps"
permalink: /en/apps/
show_sidebar: false
author: "Thiago Meireles"
---

<style>
  .app-lista-temas .card { display: block; height: 100%; border: 2px solid transparent; transition: border-color 0.15s; }
  .app-lista-temas .card:hover { border-color: #b5c3f5; }
  .app-lista-temas .card .tag { margin-left: 0.4rem; vertical-align: middle; }
  .app-lista-temas .topicos { color: #6c757d; font-size: 0.9rem; }
</style>

## Interactive statistics and data science

The apps are demonstrations of statistics, probability and data science concepts in which you change the parameters and follow the result on screen. They are organized into themes, in the order they are usually studied, and each theme brings together a few topics. Not every topic has an app yet, and the missing ones are being added a few at a time. If you don't find a theme that interests you, <a href="mailto:thiago.omeireles@gmail.com">get in touch by email</a>. Pick a theme below to start, or use the search to go straight to a concept.

{% include busca-apps.html idioma="en" %}

{% comment %} English URLs use slug_en when there is one (themes: /en/apps/<slug_en>/; apps: /apps/en/<slug_en>/) {% endcomment %}
<div class="columns is-multiline app-lista-temas">
{%- assign apps_pub = site.data.apps | where_exp: "a", "a.revisao != true" | map: "slug" -%}
{%- for tema in site.data.temas -%}
  {%- assign com_app = 0 -%}
  {%- for t in tema.topicos -%}{%- if t.app and apps_pub contains t.app -%}{%- assign com_app = com_app | plus: 1 -%}{%- endif -%}{%- endfor -%}
  {%- assign slug = tema.slug_en | default: tema.slug -%}
  <div class="column is-one-third">
    <a class="card" href="{{ '/en/apps/' | relative_url }}{{ slug }}/">
      <div class="card-content">
        <p class="title is-5">{{ tema.title }}{% include etiqueta-app.html tema=tema idioma="en" %}</p>
        <p class="content">{{ tema.description }}</p>
        <p class="topicos">{{ tema.topicos.size }} {% if tema.topicos.size == 1 %}topic{% else %}topics{% endif %} ({% if tema.topicos.size == 1 %}{% if com_app == 0 %}no app yet{% else %}with an app{% endif %}{% elsif com_app == 0 %}none with an app yet{% elsif com_app == tema.topicos.size %}all with an app{% else %}{{ com_app }} with an app{% endif %}): {{ tema.topicos | map: "title" | join: "; " }}</p>
      </div>
    </a>
  </div>
{%- endfor -%}
</div>
{% include etiqueta-app-script.html %}

<script>
  // Old addresses (/en/apps/#<app>) go straight to the app's full-screen page
  (function () {
    var slug = location.hash.slice(1);
    var apps = [{% for app in site.data.apps %}{% if app.revisao %}{% continue %}{% endif %}{{ app.slug_en | default: app.slug | jsonify }}{% unless forloop.last %}, {% endunless %}{% endfor %}];
    if (apps.indexOf(slug) >= 0) location.replace("{{ '/apps/en/' | relative_url }}" + slug + "/");
  })();
</script>
