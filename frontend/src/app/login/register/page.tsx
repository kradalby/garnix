"use client";

import { use } from "react";
import { Register, ToLogin } from "./register";

type PageProps = {
  searchParams: Promise<Record<string, string>>;
};

// Only the login or account page's answer opens this page, with the URL it was given.
const Page = (props: PageProps) => {
  const searchParams = use(props.searchParams);
  const url = searchParams.url ?? "";
  const from = searchParams.from === "account" ? "account" : "login";
  return url === "" ? (
    <ToLogin from={from} />
  ) : (
    <Register url={url} from={from} />
  );
};

export default Page;
