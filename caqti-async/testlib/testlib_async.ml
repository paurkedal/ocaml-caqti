(* Copyright (C) 2021--2026  Petter A. Urkedal <paurkedal@gmail.com>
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

open Async_kernel
open Core

module Fiber = struct
  type 'a t = 'a Deferred.t

  let return = return

  let catch f g =
    try_with ~extract_exn:true f >>= function
     | Ok y -> return y
     | Error exn -> g exn

  let fail exn = Error.raise (Error.of_exn exn)

  let finally f g = Monitor.protect f ~finally:g

  module Infix = struct
    let (>>=) = (>>=)
    let (>|=) = (>>|)
    let (>>=?) m f = m >>= (function Ok x -> f x | Error _ as r -> return r)
    let (>|=?) m f = m >|= (function Ok x -> Ok (f x) | Error _ as r -> r)
  end
end

let or_fail = function
 | Ok x -> return x
 | Error (#Caqti.Error.t as err) ->
    Error.raise (Error.of_exn (Caqti.Error.Exn err))

include Caqti_async

module Alcotest_cli =
  Testlib.Make_alcotest_cli
    (Alcotest.Unix_platform)
    (struct
      include Deferred
      let bind m f = bind m ~f
      let catch f g =
        try_with ~extract_exn:true f >>= function
         | Ok y -> return y
         | Error exn -> g exn
    end)

module List_result_fiber = struct
  let rec iter_s f = function
   | [] -> return (Ok ())
   | x :: xs -> f x >>=? fun () -> iter_s f xs
end
