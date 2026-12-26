(* Copyright (C) 2026  Petter A. Urkedal <paurkedal@gmail.com>
 *
 * This library is free software; you can redistribute it and/or modify it
 * under the terms of the GNU Lesser General Public License as published by
 * the Free Software Foundation, either version 3 of the License, or (at your
 * option) any later version, with the LGPL-3.0 Linking Exception.
 *
 * This library is distributed in the hope that it will be useful, but WITHOUT
 * ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
 * FITNESS FOR A PARTICULAR PURPOSE.  See the GNU Lesser General Public
 * License for more details.
 *
 * You should have received a copy of the GNU Lesser General Public License
 * and the LGPL-3.0 Linking Exception along with this library.  If not, see
 * <http://www.gnu.org/licenses/> and <https://spdx.org>, respectively.
 *)

open Caqti.Template
open Caqti_platform

let uri = Uri.of_string "dummy://"

(* An encoder which only counts the fields it is asked to write. *)
let counting_encoder = {
  Request_utils.write_value = (fun ~uri:_ _ _ n -> n + 1);
  write_null = (fun ~uri:_ _ n -> n + 1);
}

let encode t x = Request_utils.encode_param ~uri counting_encoder t x 0

(* [custom] raises [Row_type.Reject] from its projection when [encode] fails. *)
let positive =
  Row_type.custom
    ~encode:(fun x -> if x < 0 then Error "negative" else Ok x)
    ~decode:(fun x -> Ok x)
    Row_type.int

let check_rejected name f =
  (match f () with
   | (_ : int) -> Alcotest.failf "%s: expected `Encode_rejected" name
   | exception Caqti.Error.Exn (`Encode_rejected {msg; _}) ->
      (match msg with
       | Caqti.Error.Msg m -> Alcotest.(check string) name "negative" m
       | _ -> Alcotest.failf "%s: unexpected message" name))

let test_custom_ok () =
  Alcotest.(check int) "fields" 1 (encode positive 3)

let test_custom_rejected () =
  check_rejected "custom" (fun () -> encode positive (-1))

let test_option_rejected () =
  let t = Row_type.option positive in
  Alcotest.(check int) "None" 1 (encode t None);
  Alcotest.(check int) "Some ok" 1 (encode t (Some 3));
  check_rejected "option" (fun () -> encode t (Some (-1)))

let test_product_rejected () =
  let t = Row_type.t2 Row_type.string positive in
  Alcotest.(check int) "ok" 2 (encode t ("a", 3));
  check_rejected "t2" (fun () -> encode t ("a", -1));
  let t = Row_type.t3 positive Row_type.bool (Row_type.option positive) in
  Alcotest.(check int) "ok" 3 (encode t (1, true, Some 2));
  check_rejected "t3 first" (fun () -> encode t (-1, true, None));
  check_rejected "t3 last" (fun () -> encode t (1, true, Some (-1)))

let test_field_rejected () =
  let encoder = {
    Request_utils.write_value =
      (fun ~uri:_ _ _ _ -> raise (Row_type.Reject "negative"));
    write_null = (fun ~uri:_ _ n -> n + 1);
  } in
  check_rejected "field" (fun () ->
    Request_utils.encode_param ~uri encoder Row_type.int 3 0)

let test_cases = [
  "custom ok", `Quick, test_custom_ok;
  "custom rejected", `Quick, test_custom_rejected;
  "option rejected", `Quick, test_option_rejected;
  "product rejected", `Quick, test_product_rejected;
  "field rejected", `Quick, test_field_rejected;
]
