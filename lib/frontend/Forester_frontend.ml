(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

(** Bits and pieces*)

module Config_parser = Config_parser
module Forester = Forester
module DSL = DSL
module Loop_detection = Loop_detection
module Html_client = Html_client
module Htmx_client = Htmx_client
module Plain_text_client = Plain_text_client
module Legacy_xml_client = Legacy_xml_client
module Json_manifest_client = Json_manifest_client

module Theme_site : sig
  module Sites : sig
    val themes : string list
    val docs : string list
  end
end =
  Theme_site
