type arch = Arch.t
type call_conv = Arch.call_conv

let arch_names = Arch.names
let arch_of_string = Arch.of_string
let call_conv_of_string = Arch.call_conv_of_string
let jasmin_version = Version.jasmin
let max_bytes = Scan.max_bytes

type parse_result = Parse.t

let parse = Parse.parse

type required = Check.required = {
  file : string;
  text : string;
  diagnostics : Jide_lang.Diagnostic.t list;
  site : int option;
}

type check_result = Check.result = {
  diagnostics : Jide_lang.Diagnostic.t list;
  warnings : Warnings.t list;
  facts : Facts.t;
  required : required list;
}

let jasmin_path = Check.jasmin_path
let with_jasmin_path = Check.with_jasmin_path

let check ?resolve ?raw_locations ?(context = []) =
  Arch.check ?resolve ?raw_locations ~context
