/*
 * Copyright 2019 ACINQ SAS
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *     http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

package fr.acinq.eclair.blockchain.electrum

import java.io.InputStream

import fr.acinq.bitcoin.{Block, BlockHeader, ByteVector32, encodeCompact}
import fr.acinq.eclair.blockchain.electrum.db.HeaderDb
import org.json4s.JsonAST.{JArray, JInt, JString}
import org.json4s.native.JsonMethods


case class CheckPoint(hash: ByteVector32, nextBits: Long)

object CheckPoint {
  import Blockchain.RETARGETING_PERIOD

  var loadFromChainHash: ByteVector32 => Vector[CheckPoint] = {
    case Block.LivenetGenesisBlock.hash => load(classOf[CheckPoint].getResourceAsStream("/electrum/checkpoints_mainnet.json"))
    case Block.Testnet3GenesisBlock.hash => load(classOf[CheckPoint].getResourceAsStream("/electrum/checkpoints_testnet3.json"))
    case Block.RegtestGenesisBlock.hash => Vector.empty[CheckPoint]
    case _ => throw new RuntimeException
  }

  def load(stream: InputStream): Vector[CheckPoint] = {
    val JArray(values) = JsonMethods.parse(stream)
    val checkpoints = values.collect {
      case JArray(JString(a) :: JInt(b) :: Nil) => CheckPoint(ByteVector32.fromValidHex(a).reverse, encodeCompact(b.bigInteger))
    }
    checkpoints.toVector
  }

  def load(chainHash: ByteVector32, headerDb: HeaderDb): Vector[CheckPoint] = extend(chainHash, CheckPoint.loadFromChainHash(chainHash), headerDb)

  // Adds a checkpoint for each full retargeting period of saved headers after the given checkpoints
  def extend(chainHash: ByteVector32, checkpoints: Vector[CheckPoint], headerDb: HeaderDb): Vector[CheckPoint] = {
    val checkpoints1 = headerDb.getTip match {
      case Some((height, _)) =>
        if (chainHash == Block.LivenetGenesisBlock.hash) {
          // checkpoints of a new version may cover headers which an old version has saved: a forged chain starts with the first header of a period, and it does not follow a checkpoint
          for (index <- 1 until checkpoints.size; first <- headerDb.getHeader(index * RETARGETING_PERIOD)) {
            require(first.hashPreviousBlock == checkpoints(index - 1).hash && first.bits == checkpoints(index - 1).nextBits, s"saved header at ${index * RETARGETING_PERIOD} does not follow its checkpoint")
          }
        }

        val heights = checkpoints.size * RETARGETING_PERIOD - 1 + RETARGETING_PERIOD to height - RETARGETING_PERIOD by RETARGETING_PERIOD
        heights.foldLeft(checkpoints) { case (checkpoints0, h) =>
          // we * should * have these headers in our db
          val cpheader = headerDb.getHeader(h).get
          val nextDiff = headerDb.getHeader(h + 1).get.bits

          if (chainHash == Block.LivenetGenesisBlock.hash) {
            // saved headers are trusted no more than new ones: a version which has saved them may have let a server pick the difficulty target of a new period
            val first = headerDb.getHeader(h + 1 - RETARGETING_PERIOD).get
            for (previous <- checkpoints0.lastOption) require(first.hashPreviousBlock == previous.hash && first.bits == previous.nextBits, s"saved header at ${h + 1 - RETARGETING_PERIOD} does not follow its checkpoint")
            require(nextDiff == BlockHeader.calculateNextWorkRequired(cpheader, first.time), s"saved header at ${h + 1} has invalid difficulty target")
          }

          checkpoints0 :+ CheckPoint(cpheader.hash, nextDiff)
        }
      case None => checkpoints
    }
    checkpoints1
  }
}
