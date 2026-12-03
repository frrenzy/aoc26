let send_task year day task answer =
  let ultra_base_url = "https://adventofcode.com/" in
  let base_url =
    ultra_base_url ^ string_of_int year ^ "/day/" ^ string_of_int day
  in
  let url = base_url ^ "/answer" in
  let headers =
    [
      ( "accept",
        "text/html,application/xhtml+xml,application/xml;q=0.9,image/avif,image/webp,image/apng,*/*;q=0.8,application/signed-exchange;v=b3;q=0.7"
      );
      ("accept-language", "en-US,en;q=0.9,ru;q=0.8");
      ("content-type", "application/x-www-form-urlencoded");
      ("cache-control", "no-cache");
      ("Cookie", Auth.cookie ());
      ("origin", ultra_base_url);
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
  let data =
    "level=" ^ string_of_int task ^ "&answer=" ^ string_of_int answer
  in

  let res = Ezcurl.post ~url ~headers ~content:(`String data) ~params:[] () in
  let content =
    match res with
    | Ok c -> Soup.(parse c.body $ "p" |> texts) |> List.hd
    | Error (_, s) -> failwith s
  in
  print_endline content;
  Cmdliner.Cmd.Exit.ok

open Cmdliner
open Cmdliner.Term.Syntax
open Common

let task =
  let name = "TASK" in
  let doc = "The $(docv) number which you are answering (1 or 2)" in
  let arg_info = Arg.info ~doc ~docv:name [] in
  let task_conv : int Arg.conv = Arg.enum [ ("1", 1); ("2", 2) ] in
  Subterm.pos name Arg.(required & pos 1 (some task_conv) None & arg_info)

let answer =
  let name = "ANSWER" in
  let doc = "Your $(docv)" in
  let arg_info = Arg.info ~doc ~docv:name [] in
  Subterm.pos name Arg.(required & pos 2 (some int) None & arg_info)

let cmd =
  let doc = "Send answer" in
  let description =
    "Sends answer and displays result. Needs AOC_COOKIE_2026 env var with \
     Advent of Code auth cookie."
  in
  let man = [ `S Manpage.s_description; `P description ] in
  Subcmd.make "send" ~doc ~man
    Subterm.(const send_task $ year $ day $ task $ answer)
