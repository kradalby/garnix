"use client";

import { Suspense, use } from "react";
import { LoginCallback } from "@/components/loginCallback";

// Every forge but github.com calls back here, under its slug.
const Page = (props: { params: Promise<{ forge: string }> }) => {
  const params = use(props.params);
  return (
    <Suspense fallback={null}>
      <LoginCallback forge={decodeURIComponent(params.forge)} />
    </Suspense>
  );
};

export default Page;
