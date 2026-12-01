module Level3 where

import Level2 (Term (..), example)
import MetaUtils


-- 3.1. Печать функций
-- Выберите представление для печати и напишите инстанс Term.
-- render печатает целые литералы, имена, (l + r), (f x) и (\x -> body).
-- Имя начинается с латинской буквы, далее допустимы буквы и цифры.
-- При вложении функций сохраняйте принадлежность вхождений их лямбдам.
-- Например, внешнюю переменную в \x -> \y -> x нельзя захватить внутренней.

data Render a = Render (Int -> (String, Int))
    deriving Functor

instance Term Render where
  type C Render ty = (Show ty)
  val v = Render $ \n -> (show v, n)
  plus (Render l) (Render r) = Render $ \n ->
    let (ls, n') = l n
        (rs, n'') = r n'
     in ("(" <> ls <> " + " <> rs <> ")", n'')
  app (Render f) (Render a) = Render $ \n ->
    let (fs, n') = f n
        (as, n'') = a n'
     in ("(" <> fs <> " " <> as <> ")", n'')
  lam f = Render $ \n ->
    let (Render b) = f (Render $ \n' -> ("x" <> show n, n'))
        (bs, n') = b (n + 1)
     in ("(\\x" <> show n <> " -> " <> bs <> ")", n')

render :: (forall d. (Term d, C d Int) => d a) -> String
render (Render f) = fst $ f 0

exampleShow :: String
exampleShow = render example
