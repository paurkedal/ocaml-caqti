(* Copyright (C) 2026--2027  Petter A. Urkedal <paurkedal@gmail.com>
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

module Make (Ground : Testlib.Sig.Ground) = struct
  open Ground
  open Ground.Fiber.Infix

  module Test_rollback_requests = struct
    open Caqti.Templater

    let drop_table =
      direct T.(unit -->. unit)
      "DROP TABLE IF EXISTS caqti_test_rollback"

    let create_table =
      direct T.(unit -->. unit)
      "CREATE TABLE caqti_test_rollback (i INTEGER PRIMARY KEY)"

    let insert_one =
      static T.(int -->. unit)
      "INSERT INTO caqti_test_rollback VALUES (?)"

    let select_all =
      static T.(unit -->* int)
      "SELECT i FROM caqti_test_rollback"
  end

  let test_rollback connect =
    let open Test_rollback_requests in

    connect () >>= or_fail >>= fun c1 -> connect () >>= or_fail >>= fun c2 ->
    let module C1 = (val c1 : CONNECTION) in
    let module C2 = (val c2 : CONNECTION) in

    Fun.flip Fiber.finally (fun () -> C1.exec drop_table () >>= or_fail)
      @@ fun () ->

    C1.exec drop_table () >>= or_fail >>= fun () ->
    C1.exec create_table () >>= or_fail >>= fun () ->

    C1.start () >>= or_fail >>= fun () ->
    C1.exec insert_one 2 >>= or_fail >>= fun () ->
    C2.collect_list select_all () >>= or_fail >>= fun xs1 ->
    C1.rollback () >>= or_fail >>= fun () ->

    C1.exec insert_one 3 >>= or_fail >>= fun () ->
    C2.collect_list select_all () >>= or_fail >|= fun xs2 ->

    Alcotest.(check @@ list int) "table empty after rollback" [] xs1;
    Alcotest.(check @@ list int) "table nonempty after commit" [3] xs2

  let test_populate connect =
    let open Test_rollback_requests in

    connect () >>= or_fail >>= fun c ->
    let module C = (val c : CONNECTION) in

    C.exec create_table () >>= or_fail >>= fun () ->
    C.populate ~table:"caqti_test_rollback" ~columns:["i"] Row_type.int
      (Stream.of_list [1; 2; 3; 1; 0]) >>= fun r1 ->
    C.exec insert_one 11 >>= or_fail >>= fun () ->
    C.collect_list select_all () >|= fun xs ->

    (match r1 with
     | Ok _ -> Alcotest.fail "undetected conflict"
     | Error (`Request_failed _) -> ()
     | Error _ -> Alcotest.fail "wrong error for conflict");
    Alcotest.(check @@ result (list int) reject) "populate auto-rollback"
      (Ok [11]) xs

  let test_cases = [
    "rollback", `Quick, test_rollback;
    "populate", `Quick, test_populate;
  ]
end
