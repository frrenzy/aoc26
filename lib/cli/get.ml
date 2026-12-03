open Cmdliner
open Cmdliner.Term.Syntax
open Common

let get_task year day =
  let base_url =
    "https://adventofcode.com/" ^ string_of_int year ^ "/day/"
    ^ string_of_int day
  in
  let url = base_url ^ "/input" in
  let headers =
    [
      ( "accept",
        "text/html,application/xhtml+xml,application/xml;q=0.9,image/avif,image/webp,image/apng,*/*;q=0.8,application/signed-exchange;v=b3;q=0.7"
      );
      ("accept-language", "en-US,en;q=0.9,ru;q=0.8");
      ("cache-control", "no-cache");
      ("Cookie", Auth.cookie ());
      ("pragma", "no-cache");
      ("priority", "u=0, i");
      ("referer", base_url);
      ("sec-ch-ua", "\"Not?A_Brand\";v=\"24\", \"Chromium\";v=\"152\"");
      ("sec-ch-ua-mobile", "?0");
      ("sec-ch-ua-platform", "\"macOS\"");
      ("sec-fetch-dest", "document");
      ("sec-fetch-mode", "navigate");
      ("sec-fetch-site", "same-origin");
      ("sec-fetch-user", "?1");
      ("upgrade-insecure-requests", "1");
      ( "user-agent",
        "Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36 \
         (KHTML, like Gecko) Chrome/152.0.0.0 Safari/537.36" );
    ]
  in
  let res = Ezcurl.get ~url ~headers () in
  let content =
    match res with Ok c -> String.trim c.body | Error (_, s) -> failwith s
  in
  Out_channel.with_open_text (Utils.file_name day false) (fun chan ->
      Printf.fprintf chan "%s" content);
  Cmd.Exit.ok

let cmd =
  let doc = "Get task file" in
  let description =
    "Downloads test input. Needs AOC_COOKIE_2026 env var with Advent of Code \
     auth cookie. Input will be stored in ./inputs/$(i,DAY).txt"
  in
  let man = [ `S Manpage.s_description; `P description ] in
  Subcmd.make "get" ~doc ~man Subterm.(const get_task $ year $ day)
