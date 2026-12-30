#set page(
  paper: "a4",
  margin: (x: 1.8cm, y: 1.5cm),
)

#set text(
  font: "Helvetica Neue"
)


#show title: set text(size: 12pt)
#show title: set align(center)

#title[
  UHPPOTE UT0311 L0X Access Controller
]

#title[
Protocol Description
]

Overview

The UHPPOTE-UT0311-L0x protocol is an  unsecured packet level request-response protocol that operates over
both UDP and TCP/IP.

Request packets are 64 bytes:

Response packets are 64 bytes:

== Functions

{{- range .model.functions }}
{{ template "function" . -}}
{{end}}

{{define "function"}}
{{kebabCase .request.name}}
{{end}}