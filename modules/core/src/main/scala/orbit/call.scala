package orbit

import cats.data.State
import cats.data.StateT
import cats.syntax.all.*
import cats.*
import io.circe.Json
import io.circe.Decoder
import io.circe.Encoder

sealed trait Call[O]:
  def encodeBatch: Call.EncodeT[Vector[Request]]
  def decodeBatch(response: Map[Int, Response]): Call.DecodeT[O]

object Call {

  type EncodeT[A] = State[Int, A]
  type DecodeT[A] = StateT[[a] =>> Either[Throwable, a], Int, A]

  final case class Failure[A](code: Int, message: String, data: Option[A])
      extends Exception(s"JRPC failure [$code] $message (${data.mkString})"):
    def toFailureData(using Encoder[A]): FailureData =
      FailureData(code, message, data.map(Encoder[A].apply))

  final case class Pure[A](value: A) extends Call[A] {
    def encodeBatch: EncodeT[Vector[Request]] = Vector.empty.pure

    def decodeBatch(response: Map[Int, Response]): DecodeT[A] = value.pure
  }

  final case class FMap[A, B](fa: Call[A], f: A => B) extends Call[B] {
    def encodeBatch: EncodeT[Vector[Request]]                 = fa.encodeBatch
    def decodeBatch(response: Map[Int, Response]): DecodeT[B] =
      fa.decodeBatch(response).map(f)
  }

  final case class FMap2[A, B, C](fa: Call[A], fb: Call[B], f: (A, B) => C) extends Call[C] {
    def encodeBatch: EncodeT[Vector[Request]] =
      (fa.encodeBatch, fb.encodeBatch).mapN(_ ++ _)

    def decodeBatch(response: Map[Int, Response]): DecodeT[C] =
      (fa.decodeBatch(response), fb.decodeBatch(response)).mapN(f)
  }

  final case class Ap[A, B](ff: Call[A => B], fa: Call[A]) extends Call[B] {
    def encodeBatch: EncodeT[Vector[orbit.Request]] =
      (ff.encodeBatch, fa.encodeBatch).mapN(_ ++ _)

    def decodeBatch(response: Map[Int, Response]): DecodeT[B] =
      (ff.decodeBatch(response), fa.decodeBatch(response)).mapN((f, a) => f(a))
  }

  final case class Single[E: Decoder, O: Decoder](name: String, params: Json) extends Call[Either[Failure[E], O]] {
    def encodeBatch: EncodeT[Vector[Request]] = State { index =>
      val req = Request(index, name, params)
      (index + 1, Vector(req))
    }

    def decodeBatch(response: Map[Int, Response]): DecodeT[Either[Failure[E], O]] =
      StateT { index =>
        val decoded = response(index) match
          case Response.Success(id, result)  =>
            result.as[O].map(Either.right)
          case Response.Failure(id, error)   =>
            error.data
              .traverse(_.as[E])
              .map(err => Left(Failure(error.code, error.message, err)))
          case Response.FailureV1(id, error) =>
            Left(
              Failure(
                error.hcursor.get[Int]("code").getOrElse(-1),
                error.hcursor.get[String]("message").getOrElse("Unknown error"),
                Some(error)
              )
            )
        decoded.tupleLeft(index + 1)
      }

  }

  final case class Rethrow[E <: Throwable, O](from: Call[Either[E, O]]) extends Call[O] {
    def encodeBatch: Call.EncodeT[Vector[Request]] =
      from.encodeBatch

    def decodeBatch(response: Map[Int, Response]): Call.DecodeT[O] =
      from.decodeBatch(response).flatMapF(identity)
  }

  final case class Combine[L, R](l: Call[L], r: Call[R]) extends Call[(L, R)] {
    def encodeBatch: State[Int, Vector[Request]] =
      (l.encodeBatch, r.encodeBatch).mapN(_ ++ _)

    def decodeBatch(
        response: Map[Int, Response]
    ): DecodeT[(L, R)] =
      (l.decodeBatch(response), r.decodeBatch(response)).tupled

  }

  final case class Batch[M[_]: Traverse, O](calls: M[Call[O]]) extends Call[M[O]] {
    def encodeBatch: EncodeT[Vector[Request]] =
      calls.foldMapM(_.encodeBatch)

    def decodeBatch(response: Map[Int, Response]): DecodeT[M[O]] =
      calls.traverse(_.decodeBatch(response))
  }

  def batch[M[_]: Traverse, O](calls: M[Call[O]]): Call[M[O]] =
    Batch(calls)

  extension [E <: Throwable, O](call: Call[Either[E, O]])
    def rethrow: Call[O] = Call.Rethrow(call)

    def adaptError[E2 <: Throwable](f: E => E2): Call[Either[E2, O]] =
      Call.FMap(call, _.left.map(f))

}

given Applicative[Call] = new Applicative[Call] {
  override def product[A, B](fa: Call[A], fb: Call[B]): Call[(A, B)] =
    Call.Combine(fa, fb)

  override def pure[A](x: A): Call[A] = Call.Pure(x)

  override def map[A, B](fa: Call[A])(f: A => B): Call[B] = Call.FMap(fa, f)

  override def map2[A, B, Z](fa: Call[A], fb: Call[B])(f: (A, B) => Z): Call[Z] = Call.FMap2(fa, fb, f)

  override def ap[A, B](ff: Call[A => B])(fa: Call[A]): Call[B] = Call.Ap(ff, fa)

}
